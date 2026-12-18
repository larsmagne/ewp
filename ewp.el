;;; ewp.el --- Manage and Edit Wordpress Posts -*- lexical-binding: t -*-

;; Copyright (C) 2018-2025 Free Software Foundation, Inc.

;; Author: Lars Magne Ingebrigtsen <larsi@gnus.org>
;; Keywords: wordpress, blogs
;; Package: ewp
;; Version: 1.0
;; Package-Requires: ((emacs "29.0.59") (xml-rpc "1.6.15"))

;; ewp is free software; you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 2, or (at your option)
;; any later version.

;; ewp is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
;; or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public
;; License for more details.

;;; Commentary:

;; Install

;; xml-rpc from https://github.com/hexmode/xml-rpc-el

;; `M-x ewp' to get started.

;; To deal with image rotation, install exiftool.  To handle image and
;; videos you should have ImageMagick and ffmpeg installed.  To enable
;; screenshots of sites you link to, install cutycapt, so in total,
;; that's (in Debian):

;; apt install libimage-exiftool-perl ffmpeg imagemagick cutycapt

;; pip install shot-scraper --break-system-packages && shot-scraper install && playwright install

;; If you have several blogs you can list them all:

;; (setq ewp-blog-addresses '("my.example.com" "other.foo.bar"))


;;; Code:

(require 'cl-lib)
(require 'mm-url)
(require 'dired)
(require 'eww)
(require 'xml-rpc)
(require 'sgml-mode)
(require 'vtable)
(require 'image-crop)
(require 'exif)
(require 'filenotify)
(require 'iso8601)
(require 'yank-media)

(defvar ewp-blog-address nil
  "The name/address of the blog, like my.example.blog.")

(defvar ewp-blog-addresses nil
  "A list of name/address of several blogs.")

(defvar ewp-blog-id 1
  "The Wordpress ID of the blog, which is usually 1.")

(defvar ewp-edit-hook nil
  "Hook functions run when starting to edit a post.")

(defvar ewp-send-hook nil
  "Hook functions run after posting/editing a blog article.")

(defvar ewp-set-featured-image nil
  "Whether to set featured image automatically.")

(defvar ewp-image-width 840
  "What width to tell Wordpress to resize images to when displaying on the blog.")

(defvar ewp-floating-image-width 300
  "What size to use for images that float.")

(defvar ewp-video-width 840
  "What width to rescale videos to by default.")

(defvar ewp-embed-smaller-images nil
  "If non-nil, should be a regexp to match blog name to use -1024x768 in the <img>.")

(defvar ewp-display-width nil
  "Max width of imaged when editing.
If nil, use the frame width.")

(defvar ewp-exif-rotate nil
  "If non-nil, rotate images by updating exif data.
If nil, rotate the images \"physically\".")

(defvar ewp-html-tags
  '("b" "blockquote" "body" "div" "em" "h1" "h2" "h3" "h4" "h5" "h6"
    "i" "img" "ul" "li" "ol" "pre" "span" "table" "td" "tr" "u")
  "A list of HTML tags that you might want to complete over.")

(defvar ewp-address-map nil
  "Mapping from external to admin addresses.
This is useful if, for instance, the blog is behind Cloudflare, but
you want the xmlrpc stuff to go directly to the blog.")

(defvar ewp-upload-ssh-addresses nil
  "Directory to upload large video files to.
This is a list where every entry is on the form:

 (\"example.blog\"
  (* 20 1024 1024)
  \"foo@example.blog:/var/www/html/video/\"
  \"/video/\")

The first element is the blog name -- you can have different
upload addresses for different blogs.
Video files larger than the second element will be uploaded via ssh.
The third element is the ssh address to upload to.
The fourth element is the URL prefix to be used for the resulting URL.")

(defvar ewp-trim-video-command "~/src/vtrim/vtrim"
  "Command to be used to trim/crop a video.
It will be called with two parameters: The video file to be
 trimmed, and the name of the resulting output file.")

(defvar ewp-screenshot-function #'ewp-screenshot-gnome
  "Function called to insert a screenshot in the current buffer.
Possible functions are `ewp-screenshot-imagemagick' and
`ewp-screenshot-gnome'.")

(defvar ewp-screenshot-links nil
  "Whether to do screenshots of all links you post.")

(defvar ewp-screencast-directory "~/Screencasts/"
  "The directory where screencasts are stored.")

(defvar ewp-hide-links 'edit
  "When to hide links.
This can either be nil (never hide), `edit' (only when editing an
old post) or `always' (also when inserting new links).")

(defvar ewp-media-rank '(jpeg png webp)
  "Preferred media formats to use when yanking images.")

(defvar ewp-watch-directory nil
  "Directory to automatically insert images from.")

(defvar ewp-clipboard-save-image-command '("wl-copy" "-t")
  "Command to save things on the clipboard.
The command should take input from stdin, and will be called with
the MIME image type as a parameter.")

;; This uses a forked version of shot-scraper to add the "file " syntax.
;; https://github.com/larsmagne/shot-scraper

(defvar ewp-webshot-command
  (list
   "~/.local/bin/shot-scraper" "shot"
   ;;"-b" "firefox"
   "--bypass-csp"
   "--javascript"
   (concat "file "
	   (expand-file-name "~/src/ewp.el/resources/shot-scraper-filter.js"))
   ;;"--user-agent" "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/134.0.0.0 Safari/537.3"
   "-o" "-" "--wait" "5000" "%u")
  "Command to \"screenshot\" a web page.
It \"%u\" is replaced by the URL in question.  It should output
the resulting image on stdout.")

(defvar ewp-image-class "cimage"
  "Class to put on <a> links for images.")

(defvar ewp--timers nil)
(defvar ewp--deletable-files nil)
(defvar ewp--notification-descriptors nil)
(defvar ewp--edit-address nil)

(defvar ewp-post)
(defvar ewp-address)
(defvar ewp-categories)
(defvar ewp-comment)
(defvar ewp-edit)
(defvar ewp-marks)
(defvar ewp-deleted-comments)
(defvar ewp-deleted-posts)

(defvar-keymap ewp-list-mode-map
  "e" #'ewp-select-post
  "p" #'ewp-preview
  "M" #'ewp-list-media
  "n" #'ewp-new-post
  "N" #'ewp-new-page
  "g" #'ewp-blog
  "P" #'ewp-make-pingback
  "s" #'ewp-list-posts-with-status
  "RET" #'ewp-browse
  "w" #'ewp-copy-link
  "W" #'ewp-copy-title-and-image-to-clipboard
  "E" #'ewp-show-edit-date
  "d" #'ewp-trash-post
  ;;"u" #'ewp-undelete-post
  "c" #'ewp-make-comment
  "C" #'ewp-list-comments
  "A" #'ewp-list-posts-with-category
  "S" #'ewp-search-posts
  ">" #'ewp-load-more-posts)

(define-derived-mode ewp-list-mode special-mode "ewp"
  "Major mode for listing Wordpress posts.

All normal editing commands are switched off."
  :interactive nil
  (setq truncate-lines t)
  (setq-local ewp-deleted-posts nil))

(defun ewp--display-width ()
  (or ewp-display-width
      (truncate (* (frame-pixel-width) 0.9))))

(defmacro ewp-save-excursion (&rest body)
  (declare (indent 0))
  (let ((location (gensym)))
    `(let ((,location (ewp-get-location)))
       (prog1
	   ,@body
	 (ewp-restore-location ,location)))))

(defun ewp-get-location ()
  (list :point (point)
	:data (get-text-property (point) 'vtable-object)
	:size (buffer-size)
	:line (count-lines (point-min) (point))))

(defun ewp-restore-location (loc)
  (cond
   ;; We started with an empty buffer, so place point after the header
   ;; line.
   ((zerop (cl-getf loc :size))
    (goto-char (point-min))
    (unless (eobp)
      (forward-line 1)))
   ;; Find a specific element we were on.
   ((cl-getf loc :data)
    (goto-char (point-min))
    (while (and (not (eobp))
		(not (ewp-item-equal
		      (cl-getf loc :data)
		      (get-text-property (point) 'vtable-object))))
      (forward-line 1)))
   ;; Go to the same numeric line.
   (t
    (goto-char (point-min))
    (forward-line (cl-getf loc :line)))))

(defun ewp-item-equal (e1 e2)
  (cl-loop for name in '("page_id" "post_id" "comment_id" "attachment_id")
	   for v1 = (cdr (assoc name e1))
	   for v2 = (cdr (assoc name e2))
	   ;; We found the right type to compare.
	   if (and v1 v2)
	   return (equal v1 v2)))

(defun ewp-list-posts-with-status (status)
  "List posts with a specific status."
  (interactive (list (completing-read "List status: "
				      '("draft" "publish" "schedule")))
	       ewp-list-mode)
  (ewp-blog ewp-address nil status nil nil t))

(defun ewp-list-posts-with-category (category)
  "List posts with from a specific category."
  (interactive (list (completing-read "Category: " (ewp-categories)))
	       ewp-list-mode)
  (ewp-blog ewp-address nil nil category t t))

(defun ewp-load-more-posts (&optional all)
  "Load more posts from the blog.
If ALL (the prefix), load all the posts in the blog."
  (interactive "P" ewp-list-mode)
  (ewp-blog ewp-address (length (ewp-current-data)) nil nil all))

(defun ewp-get-pagelist (url user password blog-id)
  (xml-rpc-method-call url "wp.getPageList" blog-id user password))

(defun ewp-search-posts (string)
  "Search for posts that match a string."
  (interactive "sSearch for: " ewp-list-mode)
  (let ((address ewp-address)
	(posts (ewp-call 'ewp-get-posts ewp-address
			 300 nil nil nil string)))
    (unless posts
      (error "No posts matched %S" string))
    (switch-to-buffer (format "*%s search*" address))
    (ewp-save-excursion
      (let ((inhibit-read-only t))
	(erase-buffer)
	(ewp-list-mode)
	(setq-local ewp-address address)
	(ewp--prepare-post-list posts)))))

(defun ewp-blog (&optional address start-at status category all
			   inhibit-old-data)
  "List the posts on the blog."
  (interactive (list (cond
		      ((and (boundp 'ewp-address)
			    ewp-address)
		       ewp-address)
		      (ewp-blog-address)
		      (t
		       (read-string "Blog address (eg. my.example.com): "
				    nil 'ewp-history)))))
  (switch-to-buffer (format "*%s posts*" address))
  (ewp-save-excursion
    (let ((inhibit-read-only t)
	  (data (if inhibit-old-data
		    nil
		  (ewp-current-data))))
      (erase-buffer)
      (ewp-list-mode)
      (setq-local ewp-address address)
      (dolist (post (ewp-call 'ewp-get-posts address
			      (if all 30000 300)
			      start-at status))
	(when (or (null category)
		  (member category (ewp--categories post)))
	  (let* ((id (cdr (assoc "post_id" post)))
		 (old (seq-find (lambda (e)
				  (equal (cdr (assoc "post_id" e)) id))
				data)))
	    ;; If we have an old entry, then remove it.
	    (when old
	      (setq data (delq old data)))
	    (push post data))))
      ;; Also include Pages.
      (when (and (not start-at)
		 (not status)
		 (not category))
	(dolist (post (ewp-call 'ewp-get-pagelist address))
	  (let* ((id (cdr (assoc "page_id" post)))
		 (old (seq-find (lambda (e)
				  (equal (cdr (assoc "page_id" e)) id))
				data)))
	    ;; If we have an old entry, then remove it.
	    (when old
	      (setq data (delq old data)))
	    (push post data))))
      (ewp--prepare-post-list data))))

(defun ewp--prepare-post-list (data)
  ;; We're sorting by date, but we want the newest post per date
  ;; to be first.
  (setq data
	(sort data
	      (lambda (p1 p2)
		(> (ewp--post-date p1) (ewp--post-date p2)))))
  (make-vtable
   :columns '((:name "Date" :width 10 :primary descend)
	      (:name "Status" :width 10)
	      (:name "Categories" :width 15)
	      "Title")
   :objects data
   :getter
   (lambda (post column vtable)
     (let* ((prefix (if (assoc "page_title" post)
			"page"
		      "post"))
	    (date (or (caddr (assoc "post_date" post))
		      (caddr (assoc "date_created_gmt" post))))
	    (status (cdr (assoc (format "%s_status" prefix) post))))
       (when (and (equal status "publish")
		  (time-less-p (current-time) date))
	 (setq status "schedule"))
       (pcase (vtable-column vtable column)
	 ("Date" (format-time-string "%Y-%m-%d" date))
	 ("Status" (propertize (or status "")
			       'face '(:foreground "#a0a0a0")))
	 ("Categories"
	  (propertize
	   (mapconcat 'mm-url-decode-entities-string
		      (ewp--categories post) ",")
	   'face '(:foreground "#b0b0b0")))
	 ("Title"
	  (mm-url-decode-entities-string
	   (or (cdr (assoc (format "%s_title" prefix) post)) ""))))))
   :keymap ewp-list-mode-map))

(defun ewp--post-date (post)
  (float-time
   (or (caddr (assoc "post_date" post))
       (caddr (assoc "date_created_gmt" post)))))

(defun ewp--categories (post)
  (cl-loop for term in (cdr (assoc "terms" post))
	   when (equal (cdr (assoc "taxonomy" term)) "category")
	   collect (cdr (assoc "name" term))))

(defun ewp-auth (address)
  (let ((auth
         (nth 0 (auth-source-search
		 :max 1
		 :host address
		 :port "https"
		 :require '(:user :secret)
		 :create t))))
    (unless auth
      (error "No credentials for %s in the .authinfo file" address))
    auth))

(defun ewp-get-posts (blog-xmlrpc user-name password blog-id posts
				  &optional offset status
				  fields search)
  "Retrieves list of posts from the weblog system. Uses wp.getPosts."
  (xml-rpc-method-call blog-xmlrpc
                       "wp.getPosts"
                       blog-id
                       user-name
                       password
		       `(("number" . ,posts)
			 ("offset" . ,(or offset 0))
			 ,@(and status (list `("post_status" . ,status)))
			 ,@(and search (list `("s" . ,search))))
		       (or fields
			   ["post_title" "post_date" "post_status" "terms"
			    "link" "post_name" "post_modified_gmt"])))

(defun ewp-xmlrpc-url (address)
  (format "https://%s/xmlrpc.php"
	  (or (cadr (assoc address ewp-address-map))
	      address)))

(defun ewp-get-post (blog-xmlrpc user-name password blog-id post-id)
  "Retrieve a single post from the weblog system.  Uses wp.getPost."
  (xml-rpc-method-call blog-xmlrpc "wp.getPost" blog-id user-name password
                       post-id))

(defun ewp--get-post (address id &optional pagep)
  "Return the data for the post ID on ADDRESS.
If PAGEP, ID is a page instead."
  (if pagep
      (let ((auth (ewp-auth address)))
        (xml-rpc-method-call (ewp-xmlrpc-url address)
                             "wp.getPage" nil id
                             (cl-getf auth :user)
                             (funcall (cl-getf auth :secret))))
    (ewp-call 'ewp-get-post address id)))

(defun ewp--post-thumbnail-id (post)
  "Return the ID of the featured image of POST as a number, or nil."
  (let* ((thumbnail (cdr (assoc "post_thumbnail" post)))
         ;; wp.getPost returns the featured image as a media item
         ;; struct (or an empty array if there is none).
         (id (or (and (consp thumbnail)
                      (cdr (assoc "attachment_id" thumbnail)))
                 ;; Pages (from wp.getPage) use the old field name.
                 (cdr (assoc "wp_post_thumbnail" post)))))
    (cond
     ((numberp id)
      (and (plusp id) id))
     ((and (stringp id)
           (string-match-p "\\`[0-9]+\\'" id))
      (string-to-number id)))))

(defun ewp-get-post-content (address id &optional pagep)
  (let ((post (ewp--get-post (or address ewp-address) id pagep)))
    (cdr (assoc (if pagep "description" "post_content") post))))

(defvar ewp-post-data)

(defun ewp-select-post (&optional address id)
  "Edit the post under point."
  (interactive nil ewp-list-mode)
  (let* ((data (get-text-property (point) 'vtable-object))
         (pagep (assoc "page_id" data))
         (id (or id (if pagep
                        (cdr (assoc "page_id" data))
                      (cdr (assoc "post_id" data)))))
         (address (or address ewp-address))
         (post (ewp--get-post address id pagep))
         ;; wp.getPost calls it "post_date_gmt" and wp.getPage calls it
         ;; "date_created_gmt".
         (date (or (caddr (assoc "post_date_gmt" post))
                   (caddr (assoc "date_created_gmt" post))))
         (status (cdr (assoc (if pagep
                                 "page_status"
                               "post_status")
                             post))))
    (switch-to-buffer (format "*%s edit*" id))
    (erase-buffer)
    ;; Bind `ewp--edit-address' here so that the hook can do stuff
    ;; based on the current blog.  We do it this way because
    ;; `ewp-address' is buffer-local and cleared by the major mode.
    (let ((ewp--edit-address address))
      (ewp-edit-mode))
    (setq-local ewp-address address
                ewp-post-data data)
    (insert "Title: " (or (cdr (assoc (if pagep "title" "post_title") post))
                          "")
            "\n")
    (insert "Categories: "
            (mapconcat 'identity
                       (if pagep
                           (cdr (assoc "categories" post))
                         (ewp--categories post))
                       ",")
            "\n")
    (insert "Status: " status "\n")
    (when (and (equal status "publish")
               (time-less-p (current-time) date))
      (insert (format-time-string "Schedule: %FT%T\n"
                                  (+ (float-time date)
                                     (car (current-time-zone))))))
    (insert "\n")
    (if (not pagep)
        ;; wp.getPost has everything in one field.
        (insert (or (cdr (assoc "post_content" post)) ""))
      ;; wp.getPage divides things over two fields.
      (insert (or (cdr (assoc "description" post)) ""))
      (when-let ((more (cdr (assoc "mt_text_more" post))))
        (when (cl-plusp (length more))
          (ensure-empty-lines 1)
          (insert more))))
    (goto-char (point-min))
    (ewp-save-buffer id)
    (setq-local ewp-post post)
    (when ewp-hide-links
      (ewp--hide-links))))

(defun ewp-update-images (max)
  (ewp-update-image
   (cl-loop for img in (dom-by-tag (libxml-parse-html-region
				    (point) (point-max))
				   'img)
	    repeat (or max 100)
	    when (dom-attr img 'src)
	    collect (dom-attr img 'src))
   (current-buffer)))

(defun ewp-url-retrieve (url callback)
  (let ((cache (url-cache-create-filename url)))
    (if (file-exists-p cache)
	(with-current-buffer (generate-new-buffer " *ewp url cache*")
	  (erase-buffer)
	  (set-buffer-multibyte nil)
	  (insert-file-contents-literally cache)
	  (funcall callback nil))
      (ignore-errors
	(url-retrieve url callback nil t t)))))

(defun ewp-update-image (urls buffer)
  (when urls
    (let ((url (pop urls)))
      (ewp-url-retrieve
       (mm-url-decode-entities-string url)
       (lambda (_)
	 (goto-char (point-min))
	 (let ((buf (current-buffer)))
	   (when (search-forward "\n\n" nil t)
	     (url-store-in-cache)
	     (let ((image (buffer-substring (point) (point-max)))
		   (content-type
		    (save-excursion
		      (save-restriction
			(narrow-to-region (point-min) (point))
			(let ((content-type (mail-fetch-field "content-type")))
			  (and content-type
			       ;; Remove any comments in the type string.
			       (intern
				(replace-regexp-in-string ";.*" "" content-type)
				obarray)))))))
	       (when (buffer-live-p buffer)
		 (with-current-buffer buffer
		   (save-excursion
		     (goto-char (point-min))
		     (when (re-search-forward
			    (format "<a [^\n>]+?> *<img[^\n>]+?%s[^\n>]+> *</a>\\|<img[^\n>]+?%s[^\n>]*>"
				    (regexp-quote url)
				    (regexp-quote url))
			    nil t)
		       (with-silent-modifications
			 (add-text-properties
			  (match-beginning 0) (match-end 0)
			  (list 'display
				(create-image
				 image nil t
				 :max-width (ewp--display-width)
				 :max-height
				 (truncate (* (frame-pixel-height) 0.8))
				 :format content-type)
				'keymap image-map
				'inhibit-isearch t)))))))))
	   (kill-buffer buf))
	 (when (buffer-live-p buffer)
	   (ewp-update-image urls buffer)))))))

(defun ewp-sort-date (e1 e2)
  (time-less-p (caddr (assoc "post_date" e1))
	       (caddr (assoc "post_date" e2))))

(defvar-keymap ewp-edit-mode-map
  "C-c C-a" #'ewp-yank-with-href
  "C-c C-y" #'ewp-yank-link-with-text
  "C-c C-b" #'ewp-yank-with-blockquote
  "C-c C-p" #'ewp-yank-with-pre
  "C-c C-c" #'ewp-update-post
  "C-c C-d" #'ewp-download-and-insert-image
  "C-c C-i" #'ewp-insert-img
  "C-c C-M-t" #'ewp-insert-title
  "C-c C-v" #'ewp-insert-video-file
  "C-c C-S-v" #'ewp-insert-video-url
  "C-c C-S-s" #'ewp-insert-latest-screencast
  "C-c C-H-v" #'ewp-trim-video
  "C-c C-l" #'ewp-insert-lyte
  "C-c C-m" #'ewp-yank-html
  "C-c C-n" #'ewp-clean-link
  "C-c C-o" #'ewp-html-quote-region
  "C-c C-q" #'ewp-remove-image-thumbnails
  "C-c C-w" #'ewp-insert-image-thumbnails
  "C-c C-r" #'ewp-tag-region
  "C-c C-s" #'ewp-import-screenshot
  "C-c C-t" #'ewp-insert-tag
  "C-c C-u" #'ewp-unfill-paragraph
  "C-c C-z" #'ewp-schedule
  "C-c C-k" #'ewp-image-crop
  "C-c C-S-t" #'ewp-trim-image
  "C-c C-j" #'ewp-set-image-width
  "C-c C-#" #'ewp-archive-url
  "TAB" #'ewp-complete
  "C-c C-$" #'ewp-toggle-thumbnail)

(define-derived-mode ewp-edit-mode text-mode "ewp"
  "Major mode for editing Wordpress posts.

`ewp-address' is bound to the current blog being edited when
`ewp-edit-mode-hook' is called."
  ;; We want paragraph based editing, because Wordpress interprets
  ;; every line feed as a <p>.
  (setq-local word-wrap t)
  (setq-local normal-auto-fill-function 'ignore)
  ;; Make the headers like "Category:" complete with at TAB.
  (setq-local completion-at-point-functions
	      (cons
	       'ewp-complete-status
	       (cons 'ewp-complete-category completion-at-point-functions)))
  (setq-local image-crop-buffer-text-function #'ewp--update-image-crop)
  ;; This preserves the keymap on images, which is somewhat important
  ;; for ewp buffers.
  (setq-local yank-excluded-properties
	      (delete 'keymap yank-excluded-properties))
  (setq-local ewp--timers nil
	      ewp--notification-descriptors nil
	      ewp--deletable-files nil)
  (keymap-set image-map "i c" #'ewp-image-crop)
  (keymap-set image-map "i x" #'ewp-image-cut)
  (keymap-set image-map "i w" #'ewp-image-view)
  (keymap-set image-map "i g" #'ewp-image-gimp)
  (auto-save-mode 1)
  ;; Automatically insert images.
  (when ewp-watch-directory
    (ewp-watch-directory ewp-watch-directory))
  (yank-media-handler 'text/html #'html-mode--html-yank-handler)
  (yank-media-handler "image/.*" #'ewp--image-yank-handler)
  (let ((ewp-address ewp--edit-address))
    (run-hooks 'ewp-edit-hook)))

(defun ewp--update-image-crop (_text image)
  (format "<img src=\"data:%s;base64,%s\">"
	  (image-crop--content-type image)
	  ;; Get a base64 version of the image.
	  (with-temp-buffer
	    (set-buffer-multibyte nil)
	    (insert image)
	    (base64-encode-region (point-min) (point-max) t)
	    (buffer-string))))

(defun ewp--delete-files (files)
  "Delete FILES and if possible, also the parent director{y,ies} of FILES."
  (dolist (file files)
    (when file
      (when (file-exists-p file)
	(delete-file file))
      (let ((dir (file-name-directory file)))
	(when (and (file-exists-p dir)
		   (directory-empty-p dir))
	  (delete-directory dir))))))

(defun ewp-update-post ()
  "Update the post in the current buffer on Wordpress."
  (interactive nil ewp-list-mode)
  (mapc #'cancel-timer ewp--timers)
  (setq ewp--timers nil)
  (mapc #'file-notify-rm-watch ewp--notification-descriptors)
  (setq ewp--notification-descriptors nil)
  (run-hooks 'ewp-send-hook)
  (when (buffer-file-name)
    (save-buffer))
  (ewp-transform-and-upload-images ewp-address)
  (ewp-transform-and-upload-videos ewp-address)
  (ewp-transform-and-upload-links ewp-address)
  (if (and (boundp 'ewp-comment)
	   ewp-comment)
      (ewp-send-comment)
    (save-excursion
      (goto-char (point-min))
      (let ((headers nil)
	    ;; Put fresh entries first so that we don't alter
	    ;; `ewp-post' (or the entries returned from Wordpress).
	    (post (append (list (list "title")
				(list "description")
				(list "categories"))
			  (copy-sequence ewp-post)))
	    (pagep (assoc "page_id" ewp-post))
	    (auth (ewp-auth ewp-address)))
	(while (looking-at "\\([^\n:]+\\): \\(.*\\)")
	  (push (cons (match-string 1) (match-string 2)) headers)
	  (forward-line 1))
	(forward-line 1)
	(setcdr (assoc "description" post)
		(buffer-substring (point) (point-max)))
	(setcdr (assoc "title" post) (cdr (assoc "Title" headers)))
	(setcdr (assoc "categories" post)
		(or
		 (and (cl-plusp (length (cdr (assoc "Categories" headers))))
		      (mapcar #'string-trim
			      (split-string (cdr (assoc "Categories" headers))
					    ",")))
		 (list "Uncategorized")))
	(nconc post
	       (list (cons "date"
			   (ewp-current-time
			    ;; If we're going from "draft" to
			    ;; "publish", then use the current time.
			    ;; In all other cases, preserve the date
			    ;; header.
			    (if (and (equal (cdr (assoc "post_status" ewp-post))
					    "draft")
				     (equal (cdr (assoc "Status" headers))
					    "publish"))
				nil
			      post)
			    (cdr (assoc "Schedule" headers))))))
	(save-excursion
	  (let ((match (text-property-search-forward 'ewp-thumbnail)))
	    (when match
	      (let ((string (buffer-substring (prop-match-beginning match)
					      (prop-match-end match))))
		(and (string-match "wp-image-\\([0-9]+\\)" string)
		     (nconc post (list (cons "thumbnail"
					     (match-string 1 string)))))))))
	(ewp-blog-post
	 pagep
	 ;; The old post/page ID if it's an edit.
	 (or (cdr (assoc "page_id" post))
	     (cdr (assoc "post_id" post)))
	 (ewp-xmlrpc-url ewp-address)
	 (cl-getf auth :user)
	 (funcall (cl-getf auth :secret))
	 ewp-blog-id
	 post
	 ;; Publish if already published.
	 (equal (cdr (assoc "Status" headers)) "publish"))
	(set-buffer-modified-p nil)
	(message "%s the post"
		 (if ewp-post
		     "Edited"
		   "Posted"))
	(bury-buffer))))
  ;; Clean up /tmp/ storage.
  (ewp--delete-files ewp--deletable-files)
  (setq ewp--deletable-files nil))

(defun ewp-node (symbol &rest values)
  `(,symbol nil ,@(delq nil values)))

(defun ewp-param (&rest values)
  (ewp-node 'param (apply #'ewp-value values)))

(defun ewp-value (&rest values)
  (apply #'ewp-node 'value values))

(defun ewp-member (&rest values)
  (apply #'ewp-node 'member values))

(defun ewp--categories-value (categories)
  (ewp-value
   (ewp-node 'array
             (apply #'ewp-node
                    'data
                    (mapcar
                     (lambda (cat)
                       (ewp-value (ewp-node 'string cat)))
                     categories)))))

(defun ewp--page-struct (post)
  "Return the struct wp.newPage/wp.editPage wants for POST."
  (ewp-node
   'struct
   (ewp-member
    (ewp-node 'name "title")
    (ewp-value (ewp-get "title" post)))
   (ewp-member
    (ewp-node 'name "description")
    (ewp-value (ewp-get "description" post)))
   (ewp-member
    (ewp-node 'name "dateCreated")
    (ewp-node 'dateTime.iso8601 (ewp-get "date" post)))
   (and (ewp-get "categories" post)
        (ewp-member
         (ewp-node 'name "categories")
         (ewp--categories-value (ewp-get "categories" post))))))

(defun ewp--post-struct (post publishp)
  "Return the struct wp.newPost/wp.editPost wants for POST."
  (ewp-node
   'struct
   (ewp-member
    (ewp-node 'name "post_title")
    (ewp-value (or (ewp-get "title" post)
                   (ewp-get "post_title" post))))
   (ewp-member
    (ewp-node 'name "post_content")
    (ewp-value (or (ewp-get "description" post)
                   (ewp-get "post_content" post))))
   ;; wp.newPost/wp.editPost don't have a "publish" parameter; the
   ;; status goes in the struct instead.
   (ewp-member
    (ewp-node 'name "post_status")
    (ewp-value (if publishp "publish" "draft")))
   (ewp-member
    (ewp-node 'name "comment_status")
    (ewp-value (or (ewp-get "comment_status" post) "open")))
   (and (ewp-get "date" post)
        (ewp-member
         (ewp-node 'name "post_date_gmt")
         (ewp-value
          (ewp-node 'dateTime.iso8601 (ewp-get "date" post)))))
   ;; Categories are sent by name; this replaces the post's
   ;; categories with the ones listed.
   (and (ewp-get "categories" post)
        (ewp-member
         (ewp-node 'name "terms_names")
         (ewp-value
          (ewp-node
           'struct
           (ewp-member
            (ewp-node 'name "category")
            (ewp--categories-value (ewp-get "categories" post)))))))
   (let ((thumbnail-id (or
                        ;; Newly set.
                        (ewp-get "new_post_thumbnail" post)
                        ;; Previously set.
                        (ewp--post-thumbnail-id post)
                        (and ewp-set-featured-image
                             (ewp--automatic-featured-image)))))
     (and thumbnail-id
          ;; Wordpress doesn't like when we set the thumbnail to
          ;; what it already is.
          (not (equal thumbnail-id (ewp--post-thumbnail-id post)))
          (ewp-member
           (ewp-node 'name "post_thumbnail")
           (ewp-value
            (format "%d" thumbnail-id)))))))

(defun ewp-blog-post (pagep post-id url user password blog-id post publishp)
  (xml-rpc-xml-to-response
   (xml-rpc-request
    url
    (list
     (ewp-node
      'methodCall
      (ewp-node
       'methodName
       (cond ((and (not pagep) (not post-id)) "wp.newPost")
             ((and (not pagep) post-id) "wp.editPost")
             ((and pagep (not post-id)) "wp.newPage")
             ((and pagep post-id) "wp.editPage")))
      (ewp-node
       'params
       ;; All the wp.* methods take the blog-id first.
       (ewp-param (ewp-node 'string (format "%s" blog-id)))
       ;; wp.editPage wants the ID before the credentials...
       (and pagep post-id
            (ewp-param (ewp-node 'string (format "%s" post-id))))
       (ewp-param (ewp-node 'string user))
       (ewp-param (ewp-node 'string password))
       ;; ... while wp.editPost wants it after.
       (and (not pagep) post-id
            (ewp-param (ewp-node 'string (format "%s" post-id))))
       (ewp-param
        (if pagep
            (ewp--page-struct post)
          (ewp--post-struct post publishp)))
       ;; Only the page methods have the "publish" parameter.
       (and pagep
            (ewp-param (ewp-node 'boolean (if publishp "1" "0"))))))))))

(defun ewp--automatic-featured-image ()
  (save-excursion
    (goto-char (point-min))
    (when (re-search-forward "<\\(img\\|video\\) " nil t)
      (let ((type (match-string 1)))
	(cond
	 ;; If we have an <img>, the ID of the image is stashed in the
	 ;; HTML for easy lookup.
	 ((equal type "img")
	  (and (re-search-forward "wp-image-\\([0-9]+\\)" (pos-eol) t)
	       (string-to-number (match-string 1))))
	 ;; If we have a <video>, look up the ID of the poster
	 ;; element.
	 ((equal type "video")
	  (and (re-search-forward "poster=\"\\([^\"]+\\)\"" (pos-eol) t)
	       (string-to-number (ewp--get-media-id (match-string 1))))))))))

(defun ewp-external-time (time)
  (format-time-string "%Y%m%dT%H:%M:%S" time))

;; I ... think?  Wordpress uses universal time for the time stamps,
;; but I'm not sure.  They call it "GMT", though.  This code assumes
;; it, anyway.
(defun ewp-current-time (post scheduled)
  (ewp-external-time
   (if (plusp (length scheduled))
       (- (time-convert (encode-time (iso8601-parse scheduled)) 'integer)
	  (car (current-time-zone)))
     (or (caddr (assoc "post_date_gmt" post))
	 (caddr (assoc "date_created_gmt" post))
	 ;; Convert to universal.
	 (- (time-convert (current-time) 'integer)
	    (car (current-time-zone)))))))

(defun ewp-new-post (&optional address buffer
			       title categories status)
  "Start editing a new post."
  (interactive nil ewp-list-mode)
  (let ((address (or address ewp-address)))
    (switch-to-buffer (or buffer (generate-new-buffer "*Wordpress Post*")))
    (ewp-edit-mode)
    (setq-local ewp-post nil)
    (setq-local ewp-address address)
    (insert (format "Title: %s\nCategories: %s\nStatus: %s\n\n"
		    (or title "")
		    (or categories "")
		    (or status "draft")))
    (goto-char (point-min))
    (end-of-line)
    (ewp-save-buffer)))

(defun ewp-new-page ()
  "Start editing a new page."
  (interactive nil ewp-list-mode)
  (let ((address ewp-address))
    (switch-to-buffer (generate-new-buffer "*Wordpress Page*"))
    (ewp-edit-mode)
    (setq-local ewp-post (list (list "page_id")))
    (setq-local ewp-address address)
    (insert "Title: \nStatus: draft\n\n")
    (goto-char (point-min))
    (end-of-line)
    (ewp-save-buffer)))

(defun ewp--rpc-request (url xml)
  ;; This function uses curl to upload instead of the internal version
  ;; (just to see whether it's more efficient).
  (with-temp-buffer
    (insert "<?xml version=\"1.0\"  encoding=\"UTF-8\"?>\n")
    (xml-print xml)
    (insert "\n")
    (encode-coding-region (point-min) (point-max) 'utf-8)
    (call-process-region
     (point-min) (point-max) "curl"
     t t nil
     "--silent"
     "--show-headers"
     "-X" "POST" "--data-binary" "@-" url)
    (goto-char (point-min))
    (if (not (re-search-forward "^<\\?xml " nil t))
	(error "Unable to upload: %s" (buffer-string))
      (beginning-of-line)
      (delete-region (point-min) (point))
      (xml-rpc-request-process-buffer (current-buffer)))))

(defun ewp--upload-file (address name type bits &optional date)
  (let ((auth (ewp-auth address)))
    (xml-rpc-xml-to-response
     (xml-rpc-request
      (ewp-xmlrpc-url address)
      (list
       (ewp-node
	'methodCall
        (ewp-node 'methodName "wp.uploadFile")
	(ewp-node
	 'params
	 (ewp-param (ewp-node 'string (format "%s" ewp-blog-id)))
	 (ewp-param (ewp-node 'string (cl-getf auth :user)))
	 (ewp-param (ewp-node 'string (funcall (cl-getf auth :secret))))
         (ewp-param
          (ewp-node
	   'struct
           (ewp-member
            (ewp-node 'name "name")
            (ewp-value name))
	   (ewp-member 
	    (ewp-node 'name "bits")
            (ewp-node 'base64 bits))
	   (ewp-member
	    (ewp-node 'name "type")
	    (ewp-value type))
	   (ewp-member
	    (ewp-node 'name "overwrite")
	    (ewp-value "t"))
	   (ewp-member
            (ewp-node 'name "date")
	    (ewp-value (or date ""))))))))))))

(defun ewp-upload-file (address file &optional image image-name)
  (ewp--upload-file
   address
   (or image-name (file-name-nondirectory file))
   (mailcap-file-name-to-mime-type file)
   (with-temp-buffer
     (set-buffer-multibyte nil)
     (insert-file-contents-literally file)
     (ewp-possibly-rotate-buffer image)
     (base64-encode-region (point-min) (point-max))
     (buffer-string))))

(defun ewp-current-image ()
  "Return the image under point."
  (save-excursion
    (beginning-of-line)
    (when (re-search-forward "<img.*?src=\"\\([^\"]+\\)"
			     (pos-eol) t)
      (match-string-no-properties 1))))

(defun ewp--change-image-display (from to limit)
  (save-restriction
    (narrow-to-region (point) limit)
    (while-let ((match
		 (text-property-search-forward
		  'display
		  nil (lambda (_ prop)
			(equal prop from)))))
      (put-text-property (prop-match-beginning match)
			 (prop-match-end match)
			 'display to)
      (put-text-property (prop-match-beginning match)
			 (prop-match-end match)
			 'ewp-display to))))

(defun ewp--register-new-thumbnail (image-id)
  (if (assoc "new_post_thumbnail" ewp-post)
      (setcdr (assoc "new_post_thumbnail" ewp-post)
	      (string-to-number image-id))
    (setq ewp-post (append ewp-post
			   (list (cons "new_post_thumbnail"
				       (string-to-number image-id)))))))

(defun ewp-set-featured-image ()
  "Set the current post's featured image to the image under point."
  (interactive nil ewp-edit-mode)
  (save-excursion
    (beginning-of-line)
    (cond
     ;; Normal images have the ID stashed in the HTML.
     ((re-search-forward "wp-image-\\([0-9]+\\)" (pos-eol) t)
      (let ((image-id (match-string 1)))
	(ewp--register-new-thumbnail image-id)
	;; Remove old "featured" markers.
	(save-excursion
	  (goto-char (point-min))
	  (ewp--change-image-display "📸" "📷" (point-max)))
	;; Mark this as featured.
	(save-excursion
	  (beginning-of-line)
	  (ewp--change-image-display "📷" "📸" (pos-eol)))
	(message
	 (format "Featured image will be updated to %s upon `C-c C-c'"
		 image-id))))
     ;; If we have a video element, we have to look up the ID.
     ((re-search-forward "poster=\"\\([^\"]+\\)\"" (pos-eol) t)
      (let* ((url (match-string 1))
	     (image-id (ewp--get-media-id url)))
	(if (not image-id)
	    (user-error "Couldn't get the ID an image under point")
	(ewp--register-new-thumbnail image-id)
	(message
	 (format "Featured image will be updated to %s upon `C-c C-c'"
		 image-id)))))
     (t
      (user-error "No (uploaded) image at point")))))

(defun ewp-open-image-in-browser ()
  "Open the image under point in the secondary browser."
  (interactive nil ewp-edit-mode)
  (funcall browse-url-secondary-browser-function
	   (concat "file://" (ewp-current-image))))

(defun ewp-transform-and-upload-images (address)
  "Look for local <img> and upload images from those to Wordpress."
  (interactive (list ewp-address) ewp-edit-mode)
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward "\\(<a [^>]+>.*?\\)?\\(<img\\(.*?\\)src=\"\\)" nil t)
      (let* ((link-start (match-beginning 1))
	     (start (match-beginning 2))
	     (attributes (substring-no-properties (or (match-string 3) "")))
	     (url (buffer-substring-no-properties
		   (point) (progn
			     (re-search-forward "\".*?>" nil t)
			     (match-beginning 0))))
	     (end (point))
	     (link-end (and (looking-at "</a>")
			    (match-end 0)))
	     ;; We're avoiding `url-generic-parse-url' and other
	     ;; regepx-based parsers here because data: URLs can be
	     ;; huge and blows up the regexp parser.
	     (type (and (string-match "^[a-z]+:" url)
			(substring url 0 (1- (match-end 0)))))
	     (image (get-text-property start 'display))
	     (floatp (save-excursion
		       (beginning-of-line)
		       (looking-at "<p style=.clear: both;.>")))
	     result size)
	;; Update display so that we can see progress.
	(unless (equal type "https")
	  (redisplay t)
	  (sit-for 0.1))
	(cond
	 ;; Local file.
	 ((equal type "file")
	  (let* ((file (url-filename (url-generic-parse-url url)))
		 (data
		  (with-temp-buffer
		    (set-buffer-multibyte nil)
		    (insert-file-contents-literally file)
		    (ewp-possibly-rotate-buffer image)
		    (base64-encode-region (point-min) (point-max))
		    (buffer-string))))
	    (setq result
		  (ewp--upload-file address
				    (file-name-nondirectory file)
				    (mailcap-file-name-to-mime-type file)
				    data))
	    (setq size (ewp-image-size (create-image
					(with-temp-buffer
					  (set-buffer-multibyte nil)
					  (insert data)
					  (base64-decode-region
					   (point-min) (point-max))
					  (buffer-string))
					nil t)))))
	 ;; data: URL where the image is in the src bit.
	 ((and (equal type "data")
	       (string-match "^data:\\([^;]+\\);base64," url))
	  (let ((mime-type (match-string 1 url))
		(data (with-temp-buffer
			(set-buffer-multibyte nil)
			(insert (substring-no-properties url))
			(goto-char (point-min))
			(search-forward ",")
			(delete-region (point-min) (point))
			(base64-decode-region (point-min) (point-max))
			(ewp-possibly-rotate-buffer image)
			(base64-encode-region (point-min) (point-max))
			(buffer-string))))
	    (setq result
		  (ewp--upload-file
		   address
		   (format "%s.%s"
			   (format-time-string "%F")
			   (cadr (split-string mime-type "/")))
		   mime-type
		   data))
	    (setq size (ewp-image-size (create-image
					(with-temp-buffer
					  (set-buffer-multibyte nil)
					  (insert data)
					  (base64-decode-region
					   (point-min) (point-max))
					  (buffer-string))
					nil t)))))
	 ;; We have a normal <img src="http..."> image, but it's been
	 ;; rotated.
	 ((and image
	       (consp image)
	       (eq (car image) 'image)
	       (image-property image :rotation))
	  (let* ((data
		  (with-temp-buffer
		    (set-buffer-multibyte nil)
		    (insert (ewp--image-data image))
		    (ewp-possibly-rotate-buffer image)
		    (buffer-string)))
		 (content-type (ewp-content-type data)))
	    (setq result
		  (ewp--upload-file
		   address
		   (format "%s.%s"
			   (format-time-string "%F")
			   (cadr (split-string content-type "/")))
		   content-type
		   (base64-encode-string data)))
	    (setq size (ewp-image-size (create-image data nil t)))
	    ;; Remove the <a> that we slap around images.
	    (when (and link-start
		       link-end)
	      (setq start link-start
		    end link-end)))))

	(when result
	  (let* ((url (cdr (assoc "url" result)))
		 (unscaled-url 
		  ;; Link to the unscaled version of the image.
		  (replace-regexp-in-string
		   "-scaled\\([.][^.]+\\'\\)" "\\1" url))
		 (thumbnailp (get-text-property start 'ewp-thumbnail))
		 (limit-width (if floatp
				  ewp-floating-image-width
				ewp-image-width))
		 factor)
	    (when (> (car size) limit-width)
	      (setq factor (/ (* limit-width 1.0) (car size))))
	    (when url
	      (delete-region start end)
	      (goto-char start)
	      (if (and ewp-embed-smaller-images
		       (string-match ewp-embed-smaller-images ewp-address))
		  (insert
		   (format
		    "<a class=%S href=%S><img%s src=%S alt=\"\" wp-image-%s /></a>"
		    ewp-image-class unscaled-url attributes
		    (if (> (car size) 768)
			(replace-regexp-in-string "\\([.][a-z]+\\)\\'"
						  (if (> (car size) (cdr size))
						      "-1024x768\\1"
						    "-768x1024\\1")
						  url)
		      url)
		    (cdr (assoc "id" result))))
		(insert
		 (format
		  "<a class=%S href=%S><img%s src=%S alt=\"\" width=\"%d\" height=\"%d\" class=\"alignnone size-full wp-image-%s\" /></a>"
		  ewp-image-class unscaled-url attributes url
		  (if factor
		      limit-width
		    (car size))
		  (if factor
		      (* (cdr size) factor)
		    (cdr size))
		  (cdr (assoc "id" result)))))
	      ;; Preserve the thumnail designation.
	      (when thumbnailp
		(put-text-property start (point)
				   'ewp-thumbnail thumbnailp)))))))))

(defun ewp--upload-via-ssh (file address)
  (let* (frag
	 (target
	  ;; Check whether the file exists, and if it does, make a new,
	  ;; unique name.
	  (cl-loop with extension = (file-name-extension file)
		   and base = (file-name-sans-extension
			       (file-name-nondirectory file))
		   for i from 0
		   for counter = "" then (format "-%d" i)
		   for fragment = (concat (format-time-string "%Y/%m/")
					  base counter "." extension)
		   for target = (concat address fragment)
		   while (file-exists-p (concat "/ssh:" target))
		   finally (progn
			     (setq frag fragment)
			     (cl-return target)))))
    (unless (file-exists-p (file-name-directory (concat "/ssh:" target)))
      (make-directory (concat "/ssh:" (file-name-directory target)) t))
    (with-temp-buffer
      (unless (zerop (call-process "scp" nil t nil
				   (expand-file-name file) target))
	(error "Failed uploading: %s" (string-trim (buffer-string)))))
    frag))

(defun ewp--possibly-upload-via-ssh (file address)
  (when-let ((elem (assoc address ewp-upload-ssh-addresses)))
    (when (> (file-attribute-size (file-attributes file))
	     (nth 1 elem))
      (let ((fragment (ewp--upload-via-ssh file (nth 2 elem))))
	(format "https://%s%s%s" ewp-address (nth 3 elem) fragment)))))

(defun ewp--marker (point)
  (let ((m (make-marker)))
    (set-marker m point)
    m))

(defun ewp-transform-and-upload-videos (address)
  "Look for local <video ...> and upload mp4s from those to Wordpress."
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward "<video .*?src=\"\\([^\"]+\\)\"" nil t)
      (let* ((url (match-string 1))
	     (start (ewp--marker (match-beginning 1)))
	     (end (ewp--marker (match-end 1)))
	     (video-start (match-beginning 0))
	     (parsed (url-generic-parse-url url))
	     (file (url-filename parsed))
	     new-url)
	;; If there's already a poster here, don't make a new one.
	(unless (save-excursion
		  (goto-char video-start)
		  (re-search-forward "poster=\"\\([^\"]+\\)\""
				     (max end (line-end-position)) t))
	  ;; Non-local URL -- download it.
	  (unless (equal (url-type parsed) "file")
	    (with-current-buffer (url-retrieve-synchronously url t)
	      (goto-char (point-min))
	      (when (re-search-forward "\n\n" nil t)
		(setq file (concat (make-temp-name "/tmp/ewp")
				   "."
				   (or (file-name-extension file) "mp4")))
		(push file ewp--deletable-files)
		(write-region (point) (point-max) file nil 'silent))
	      (kill-buffer (current-buffer))))
	  (push (ewp--add-video-poster file video-start) ewp--deletable-files))
	;; Local file -- upload.
	(when (equal (url-type parsed) "file")
	  (when (or (setq new-url (ewp--possibly-upload-via-ssh file address))
		    (when-let* ((result
				 (ewp--upload-file
				  address
				  (file-name-nondirectory file)
				  (mailcap-file-name-to-mime-type file)
				  (with-temp-buffer
				    (set-buffer-multibyte nil)
				    (insert-file-contents-literally file)
				    (base64-encode-region (point-min)
							  (point-max))
				    (buffer-string)))))
		      (setq new-url (cdr (assoc "url" result)))))
	    (delete-region start end)
	    (goto-char start)
	    (insert new-url)))
	;; Check for <video ... poster="">.
	(save-excursion
	  (goto-char video-start)
	  (when (re-search-forward "poster=\"\\([^\"]+\\)\""
				   (max end (line-end-position)) t)
	    (let* ((url (match-string 1))
		   (start (match-beginning 1))
		   (end (match-end 1))
		   (parsed (url-generic-parse-url url))
		   (file (url-filename parsed)))
	      ;; Local file; upload it.
	      (when (equal (url-type parsed) "file")
		(when-let* ((result
			     (ewp--upload-file
			      address
			      (file-name-nondirectory file)
			      (mailcap-file-name-to-mime-type file)
			      (with-temp-buffer
				(set-buffer-multibyte nil)
				(insert-file-contents-literally file)
				(base64-encode-region (point-min)
						      (point-max))
				(buffer-string))))
			    (url (cdr (assoc "url" result))))
		  (delete-region start end)
		  (goto-char start)
		  (insert url))))))))))

(defun ewp--add-video-poster (file video-start)
  (when (executable-find "ffmpeg")
    (let ((prefix (ewp--temp-name "poster")))
      (when (zerop
	     (call-process
	      "ffmpeg" nil nil nil
	      "-i" (expand-file-name file)
	      "-r" "30" "-f" "image2"
	      "-frames:v" "1" "-ss" "0"
	      "-vf" "thumbnail,scale=-1:720"
	      (concat prefix "%03d.jpg")))
	(let ((output (concat prefix "001.jpg")))
	  ;; Put the poster="..." at the end of the <video ...> element.
	  (save-excursion
	    (goto-char video-start)
	    (search-forward ">")
	    (forward-char -1)
	    (insert (format " poster=%S" (concat "file://" output))))
	  output)))))

(defun ewp--multi-webshot (url methods)
  (cl-loop for method in methods
	   for file = (let ((ewp-webshot-command method))
			(ewp--webshot url))
	   for size = (and file (ewp-image-size file))
	   when (and size (> (cdr size) (car size)))
	   do (call-process "mogrify" nil nil nil
			    "-crop"
			    (format "%dx%d-0-0" (car size) (car size))
			    file)
	   collect file))

(defun ewp--expand-webshot (command url file)
  (cl-loop for elem in command
	   collect (format-spec elem
				`((?f . ,file)
				  (?u . ,url)))))

(defun ewp--webshot (url)
  (message "Capturing %s..." url)
  (when (and (equal (car ewp-webshot-command) "~/.local/bin/shot-scraper")
	     (not (file-exists-p
		   "~/src/ewp.el/resources/shot-scraper-filter.js")))
    (ewp--create-scraper-js))
  (prog1
      (let ((file (ewp--unique-name "cache-" (format-time-string "%F")
				    "-web.png"))
	    (exec-path (cons (file-name-directory (locate-library "ewp"))
			     exec-path)))
	(with-temp-buffer
	  (set-buffer-multibyte nil)
	  (let ((proc
		 (make-process
		  :name "capture" 
		  :command (ewp--expand-webshot ewp-webshot-command url file)
		  :stderr (get-buffer-create "*errors*")
		  :sentinel (lambda (&rest _))
		  :buffer (current-buffer)))
		(time (float-time)))
	    ;; Wait for half a minute for the process to terminate.
	    ;; This may seem excessive, but there are some really,
	    ;; really slow web pages out there.
	    (while (and (process-live-p proc)
			(< (- (float-time) time) 30))
	      (sit-for 0.1))
	    (if (process-live-p proc)
		(progn
		  (delete-process proc)
		  nil)
	      (unless (zerop (buffer-size))
		(let ((webp (ewp--uniqify-file-name
			     (file-name-with-extension file "webp"))))
		  (if (zerop (call-process-region
			      (point-min) (point-max)
			      "convert" nil nil nil
			      ;; Webp has a max height of 16K, so
			      ;; resize if bigger.
			      "-resize" "x16383>"
			      "png:-" webp))
		      webp
		    (write-region (point-min) (point-max)
				  file nil 'silent)
		    file)))))))
    (message "Capturing %s...done" url)))

(defun ewp-transform-and-upload-links (address)
  "Look for external links and create cached screenshots for those."
  (when (let ((exec-path (cons (file-name-directory (locate-library "ewp"))
			       exec-path)))
	  (executable-find (car ewp-webshot-command)))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "<a shot " nil t)
	(let ((start (match-beginning 0)))
	  (goto-char start)
	  (with-syntax-table sgml-mode-syntax-table
	    (forward-sexp))
	  (let* ((dom (nth 2 (nth 2 (libxml-parse-html-region start (point)))))
		 (url (url-generic-parse-url (dom-attr dom 'href)))
		 file)
	    ;; Local file.
	    (when (and (not (equal (url-host url) address))
		       (not (dom-attr dom 'data-cached-time)))
	      (if (not (setq file (ewp--webshot (dom-attr dom 'href))))
		  (save-excursion
		    (message "Couldn't capture %s" (dom-attr dom 'href))
		    (goto-char start)
		    (when (looking-at "<a shot ")
		      (replace-match "<a ")))
		(when-let* ((result
			     (ewp--upload-file
			      address
			      (file-name-nondirectory file)
			      (mailcap-file-name-to-mime-type file)
			      (with-temp-buffer
				(set-buffer-multibyte nil)
				(insert-file-contents-literally
				 file)
				(base64-encode-region (point-min)
						      (point-max))
				(buffer-string))))
			    (image-url (cdr (assoc "url" result))))
		  (delete-region start (point))
		  (dom-remove-attribute dom 'shot)
		  (dom-set-attribute dom 'data-cached-time
				     (format-time-string "%FT%T"))
		  (dom-set-attribute dom 'data-cached-image
				     (replace-regexp-in-string
				      "-scaled.webp" ".webp"
				      image-url))
		  (ewp-print-html dom t)
		  (delete-file file))))))))))

(defun dom-remove-attribute (node attribute)
  "Remove ATTRIBUTE from NODE."
  (setq node (dom-ensure-node node))
  (when-let ((old (assoc attribute (cadr node))))
    (setcar (cdr node) (delq old (cadr node)))))

(defun ewp-possibly-rotate-buffer (image &optional rotation)
  (when (and image
	     (consp image)
	     (eq (car image) 'image))
    (setq rotation (or rotation (image-property image :rotation)))
    (when rotation
      (let ((content-type (ewp-content-type (buffer-string))))
	(cond
	 ;; We can rotate jpegs losslessly by setting the correct
	 ;; orientation.
	 ((and ewp-exif-rotate
	       (equal content-type "image/jpeg")
	       (executable-find "exiftool"))
	  (call-process-region
	   (point-min) (point-max) "exiftool" t (list (current-buffer) nil) nil
	   (format "-Orientation#=%d"
		   (cl-case (truncate rotation)
		     (0 0)
		     (90 6)
		     (180 3)
		     (270 8)
		     (otherwise 0)))
	   "-o" "-"
	   "-"))
	 ;; Most other image formats have to be reencoded to do
	 ;; rotation.
	 ((executable-find "convert")
	  (call-process-region
	   (point-min) (point-max) "convert" t (list (current-buffer) nil) nil
	   "-strip"
	   "-rotate" (format "%d" rotation)
	   "-" "-")
	  ;; This is apparently necessary to avoid having Twitter
	  ;; believe that the picture should be rotated again.
	  (when (and (equal content-type "image/jpeg")
		     (executable-find "exiftool"))
	    (call-process-region
	     (point-min) (point-max) "exiftool" t (list (current-buffer) nil)
	     nil
	     "-Orientation#=0"
	     "-CameraOrientation#=0"
	     "-o" "-" "-"))))))
    (when (and (image-property image :width)
	       (executable-find "convert"))
      (call-process-region
       (point-min) (point-max) "convert" t (list (current-buffer) nil) nil
       "-resize" (format "%dx" (image-property image :width))
       "-" "-"))))

(defun ewp-insert-image-thumbnails (&optional max)
  "Insert thumbnails.
If MAX (the numerical prefix), just do that many thumbnails."
  (interactive (list (and current-prefix-arg
			  (prefix-numeric-value current-prefix-arg)))
	       ewp-edit-mode)
  (ewp-update-images max)
  (message "Inserting image thumbnails..."))

(defun ewp--image-id ()
  "Return the ID of the image under point."
  (save-excursion
    (beginning-of-line)
    (and (re-search-forward "\\bwp-image-\\([0-9]+\\)" (pos-eol) t)
	 (string-to-number (match-string 1)))))

(defun ewp--hide-links ()
  (save-excursion
    (with-buffer-unmodified-if-unchanged
      ;; Hide <a> links.
      (goto-char (point-min))
      (while (re-search-forward "<a[ \n]" nil t)
	(goto-char (match-beginning 0))
	(let ((start (point))
	      (thumbnail-id (ewp--post-thumbnail-id ewp-post)))
	  (when (with-syntax-table sgml-mode-syntax-table
		  (ignore-errors
		    (forward-sexp)
		    t))
	    ;; Images in WordPress are typically represented as
	    ;; <a ...><img ...></a> so that you can click on them
	    ;; to see a bigger version.  Handle this specially so we only
	    ;; get one symbol for the entire construction instead of three.
	    (if-let ((end
		      (save-excursion
			(and (looking-at " *<img[ \n]")
			     (progn
			       (with-syntax-table sgml-mode-syntax-table
				 (forward-sexp))
			       (looking-at " *</a>"))
			     (match-end 0)))))
		(progn
		  (goto-char end)
		  (ewp--hide-region
		   (if (and thumbnail-id (equal (ewp--image-id) thumbnail-id))
		       "📸"
		     "📷")
		   start end))
	      (ewp--hide-region "[" start (point))))))
      ;; Hide </a>.
      (goto-char (point-min))
      (while (re-search-forward "</a>" nil t)
	(unless (get-text-property (match-beginning 0) 'ewp-element)
	  (ewp--hide-region "]" (match-beginning 0) (match-end 0))))
      ;; Hide <img>.
      (goto-char (point-min))
      (while (re-search-forward "<img[ \n]" nil t)
	(unless (get-text-property (match-end 0) 'ewp-element)
	  (goto-char (match-beginning 0))
	  (let ((start (point)))
	    (when (with-syntax-table sgml-mode-syntax-table
		    (ignore-errors
		      (forward-sexp)
		      t))
	      (ewp--hide-region "⬜" start (point))))))
      ;; Hide <video>.
      (goto-char (point-min))
      (while (re-search-forward "<video[ \n]" nil t)
	(unless (get-text-property (match-beginning 0) 'ewp-element)
	  (goto-char (match-beginning 0))
	  (let ((start (point)))
	    (search-forward "</video>")
	    (ewp--hide-region "🎥" start (point))))))))

(defvar ewp--element-id 0)

(defun ewp--hide-region (string start end)
  (put-text-property start end 'ewp-element (cl-incf ewp--element-id))
  (let ((st (propertize string 'face 'font-lock-keyword-face)))
    (put-text-property start end 'ewp-display st)
    (put-text-property start end 'display st)
    (put-text-property (1- end) end 'rear-nonsticky t)))

(defun ewp--toggle-element-display ()
  (let ((end (prop-match-end (text-property-search-forward 'ewp-element)))
	(start (prop-match-beginning
		(text-property-search-backward 'ewp-element))))
    (with-buffer-unmodified-if-unchanged
      (cond
       ((stringp (get-text-property (point) 'display))
	(put-text-property start end 'display nil)
	;; See if we have an image to expand.
	(when-let* ((dom (libxml-parse-html-region start end))
		    (img (dom-by-tag dom 'img)))
	  (ewp-update-image (list (dom-attr img 'src))
			    (current-buffer))))
       ((imagep (get-text-property (point) 'display))
	(put-text-property start end 'display nil)
	;; Also remove the image keymap.
	(put-text-property start end 'keymap nil))
       (t
	(put-text-property start end 'display
			   (get-text-property start 'ewp-display)))))))

(defun ewp-remove-image-thumbnails ()
  "Remove thumbnails and display hidden HTML."
  (interactive nil ewp-edit-mode)
  (with-silent-modifications
    (save-excursion
      (goto-char (point-min))
      (while-let ((props (text-property-search-forward 'display)))
	(when (or (imagep (prop-match-value props))
		  (stringp (prop-match-value props)))
	  (put-text-property (prop-match-beginning props)
			     (prop-match-end props)
			     'display nil))))))

(defun ewp-browse ()
  "Display the blog post under point with `eww'."
  (interactive nil ewp-list-mode)
  (let ((data (get-text-property (point) 'vtable-object)))
    (unless data
      (error "No post under point"))
    (eww (or (cdr (assoc "short_url" data))
	     (cdr (assoc "link" data))))))

(defun ewp--dom (url)
  (with-current-buffer (url-retrieve-synchronously url)
    (goto-char (point-min))
    (prog1
	(and (search-forward "\n\n" nil t)
	     (libxml-parse-html-region (point) (point-max)))
      (kill-buffer (current-buffer)))))

(defun ewp-copy-title-and-image-to-clipboard ()
  "Copy the title and URL to primary selection and the first image to clipboard."
  (interactive nil ewp-list-mode)
  (let ((data (vtable-current-object))
	(address ewp-address))
    (unless data
      (error "No post under point"))
    (kill-new (concat
	       (cdr (assoc "post_title" data))
	       " "
	       (cdr (assoc "link" data))))
    (with-temp-buffer
      (insert (ewp-get-post-content address (cdr (assoc "post_id" data))))
      (with-current-buffer (url-retrieve-synchronously
			    (dom-attr
			     (car (dom-by-tag (libxml-parse-html-region
					       (point-min) (point-max))
					      'img))
			     'src))
	(goto-char (point-min))
	(search-forward "\n\n")
	(let ((image (buffer-substring (point) (point-max))))
	  (with-temp-buffer
	    (set-buffer-multibyte nil)
	    (insert image)
	    ;; We need to get the image in PNG form, because that's
	    ;; what most web sites that accepts image pastes expect,
	    ;; apparently.
	    (call-process-region (point-min) (point-max)
				 "convert" t t nil
				 "jpeg:-" "png:-")
	    (ewp--clipboard-buffer "image/png")))
	(kill-buffer (current-buffer))))
    (message "Copied title/link to primary and image to clipboard")))

(defun ewp-preview ()
  "Preview the blog post under point."
  (interactive nil ewp-list-mode)
  (let ((data (get-text-property (point) 'vtable-object)))
    (unless data
      (error "No post under point"))
    (funcall browse-url-secondary-browser-function
	     (format "https://%s/?p=%s&preview=true"
		     ewp-address
		     (cdr (assoc "post_id" data))))))

(defun ewp-make-post-with-image-files (files)
  "Make a post containing the current dired-marked image files."
  (interactive (list (dired-get-marked-files nil current-prefix-arg))
	       ewp-list-mode)
  (ewp-new-post)
  (goto-char (point-max))
  (dolist (file files)
    (ewp-insert-image-data file t)
    (insert "\n\n"))
  (goto-char (point-min))
  (end-of-line))

(defun ewp-save-buffer (&optional post-id)
  "Associate the current buffer with a file."
  (let ((file (format "~/.emacs.d/ewp/%s/%s"
		      ewp-address
		      (or post-id (make-temp-name "ewp-")))))
    (unless (file-exists-p (file-name-directory file))
      (make-directory (file-name-directory file) t))
    (write-region (point-min) (point-max) file nil t)
    (setq-local buffer-auto-save-file-name
		(expand-file-name
		 (concat "#" (file-name-nondirectory file) "#")
		 (file-name-directory file)))))

(defun ewp ()
  "List all blogs you have.
Uses `ewp-blog-addresses'."
  (interactive)
  (switch-to-buffer "*ewp*")
  (ewp-list-blogs-mode)
  (let ((inhibit-read-only t))
    (erase-buffer)
    (make-vtable
     :columns '("Blog")
     :objects ewp-blog-addresses
     :actions '("RET" ewp-blog)
     :keymap (define-keymap
	       "g" #'ewp))))

(define-derived-mode ewp-list-blogs-mode special-mode "ewp"
  "Major mode for listing Wordpress blogs.

All normal editing commands are switched off.
\\<ewp-list-blogs-mode-map>"
  :interactive nil
  (setq truncate-lines t))

(defun ewp-complete ()
  "Complete categories in that header."
  (interactive nil ewp-edit-mode)
  (cond
   ((let ((completion-fail-discreetly t))
      (completion-at-point))
    ;; Completion was performed; nothing else to do.
    nil)
   ((get-text-property (point) 'ewp-element)
    (ewp--toggle-element-display))
   (t
    (indent-relative))))

(defun ewp-complete-category ()
  (and (save-excursion
	 (beginning-of-line)
	 (looking-at "Categories: "))
       (lambda ()
	 (let ((categories (mapcar #'car (ewp-categories)))
	       (b (save-excursion
		    (save-restriction
		      (narrow-to-region
		       (save-excursion
			 (beginning-of-line)
			 (skip-chars-forward "^:")
			 (1+ (point)))
		       (point))
		      (skip-chars-backward "^, \t\n") (point))))
	       (e (progn (skip-chars-forward "^,\t\n ") (point)))
	       (completion-ignore-case t))
	   (completion-in-region b e categories)
	   'completion-attempted))))

(defun ewp-complete-status ()
  (and (save-excursion
	 (beginning-of-line)
	 (looking-at "Status: "))
       (lambda ()
	 (let ((statuses '("draft" "publish"))
	       (b (save-excursion
		    (beginning-of-line)
		    (search-forward ": ")))
	       (completion-ignore-case t))
	   (completion-in-region b (line-end-position) statuses)
	   'completion-attempted))))

(defun ewp-get-categories (address)
  (let ((auth (ewp-auth address)))
    (xml-rpc-method-call (ewp-xmlrpc-url address)
                       "wp.getCategories"
                       (format "%s" ewp-blog-id)
		       (cl-getf auth :user) (funcall (cl-getf auth :secret)))))

(defun ewp-categories ()
  (if (boundp 'ewp-categories)
      ewp-categories
    (setq-local ewp-categories
		(cl-loop for elem in (ewp-get-categories ewp-address)
			 collect (cons (cdr (assoc "categoryName" elem))
				       (cdr (assoc "categoryId" elem)))))))

(defun ewp-yank-with-href (&optional surround)
  "Yank the current kill ring item as an <a href>.
If SURROUND (the prefix interactively), put the <a ...></a>
around the text between mark and point."
  (interactive "P" ewp-edit-mode)
  (let ((text ""))
    (when surround
      (setq text (buffer-substring (mark) (point)))
      (delete-region (mark) (point)))
    (set-mark (point))
    (let ((length (ewp--insert-link (current-kill 0) text)))
      (unless surround
	(goto-char (+ (mark) length))))))

(defun ewp-insert-lyte ()
  "Insert a [lyte] tag."
  (interactive nil ewp-edit-mode)
  (ensure-empty-lines 1)
  (insert
   (format "[lyte id='%s']\n\n"
	   (replace-regexp-in-string
	    "\\https?:.*v=" ""
	    (substring-no-properties (current-kill 0))))))

(defun ewp-yank-with-blockquote (&optional clipboard)
  "Yank the current kill ring item as a <blockquote>.
If given a prefix, yank from the clipboard."
  (interactive "P" ewp-edit-mode)
  (ewp--yank-block clipboard "blockquote"))

(defun ewp--yank-block (clipboard tag &optional attributes)
  (set-mark (point))
  (let ((point nil))
    (when-let ((url (x-get-selection-internal 'PRIMARY 'text/x-moz-url-priv)))
      (setq point (+ (point)
		     (ewp--insert-link (ewp-decode-text-selection url) "")))
      (insert ":\n\n"))
    (insert "<" tag (if attributes (concat " " attributes) "") ">")
    (if clipboard
	(insert (string-trim
		 (decode-coding-string (x-get-selection-internal
					'CLIPBOARD 'text/plain\;charset=utf-8)
				       'utf-8)))
      (insert (string-trim (substring-no-properties (current-kill 0)))))
    (insert "</" tag ">\n\n")
    (when point
      (goto-char point))))

(defun ewp-yank-with-pre (&optional clipboard)
  "Yank the current kill ring item as a <pre>.
If given a prefix, yank from the clipboard."
  (interactive "P" ewp-edit-mode)
  (ewp--yank-block clipboard "pre" "style=\"white-space: preserve nowrap;\""))

(defun ewp-yank-link-with-text ()
  "Yank the current kill ring item as <a href=URL>\"TEXT\"</a>.
Hitting the undo key once will remove the quote characters."
  (interactive nil ewp-edit-mode)
  (set-mark (point))
  (let ((url (x-get-selection-internal 'PRIMARY 'text/x-moz-url-priv))
	(text (current-kill 0)))
    (unless url
      (error "No URL in the current kill"))
    (ewp--insert-link
     (ewp-decode-text-selection url)
     (propertize (string-clean-whitespace text) 'ewp-yanked t))
    (undo-boundary)
    (save-excursion
      (let ((match (text-property-search-backward 'ewp-yanked)))
	(goto-char (prop-match-end match))
	(insert "\"")
	(goto-char (prop-match-beginning match))
	(insert "\"")))))

(defun ewp--insert-link (url text &optional return)
  (let* ((link (format "<a %shref=%S>"
		       (if ewp-screenshot-links
			   "shot "
			 "")
		       (substring-no-properties url)))
	 (text
	  (if (not (eq ewp-hide-links 'always))
	      (format "%s%s</a>" link text)
	    (with-temp-buffer
	      (insert link)
	      (ewp--hide-region "[" (point-min) (point))
	      (insert text)
	      (let ((start (point)))
		(insert "</a>")
		(ewp--hide-region "]" start (point)))
	      (buffer-string)))))
    (if return
	text
      (insert text)
      (length link))))

(defun ewp-insert-img (file)
  "Prompt for a file and insert an <img>."
  (interactive "fImage file: " ewp-edit-mode)
  (ewp-insert-image-data (expand-file-name file) t)
  (insert "\n\n"))

(defun ewp-insert-title (title)
  "Prompt for a title and insert it in the closest <img>."
  (interactive (list (read-string "Title: " (ewp--current-title)))
	       ewp-edit-mode)
  (save-excursion
    (ewp--current-title t)
    (search-forward "<img" (pos-eol))
    (insert (apply #'propertize (format " title=%S"
					(substring-no-properties title))
		   (text-properties-at (match-beginning 0))))))

(defun ewp--current-title (&optional delete)
  (save-excursion
  (beginning-of-line)
  (if (not (search-forward "<img" (pos-eol) t))
      (error "No <img> on the current line")
    (goto-char (match-beginning 0))
    (let ((start (point))
	  end)
      (with-syntax-table sgml-mode-syntax-table
	(forward-sexp))
      (setq end (point))
      (goto-char start)
      (when (re-search-forward " +title=\"" end t)
	(let ((tstart (match-beginning 0))
	      (tend (match-end 0)))
	  (forward-char -1)
	  (with-syntax-table sgml-mode-syntax-table
	    (forward-sexp))
	  (if delete
	      (delete-region tstart (point))
	    (buffer-substring-no-properties tend (1- (point))))))))))

(defun ewp-insert-latest-screencast ()
  "Insert the latest screencast as a <video> element."
  (interactive nil ewp-edit-mode)
  (ewp-insert-video-file
   (car (sort (directory-files ewp-screencast-directory
			       t "[.]\\(webm\\|mp4\\)\\'")
	      #'file-newer-than-file-p))))

(defun ewp-insert-video-file (file &optional rescale)
  "Prompt for a file and insert a <video> tag.
If RESCALE (interactively, the prefix, non-interactively the
width), rescale and convert the file to mp4."
  (interactive "fVideo file: \nP" ewp-edit-mode)
  (if ewp-video-width
      (setq rescale (if rescale nil ewp-video-width))
    (setq rescale (if rescale ewp-video-width nil)))
  (when rescale
    (unless (numberp rescale)
      (setq rescale (read-number "Rescale video to width (in pixels): ")))
    (setq file (ewp-rescale-video file rescale))
    (push file ewp--deletable-files))
  (insert (format "<video autoplay loop muted><source src=%S type=\"video/mp4\"></video>\n\n"
		  (concat "file://" (substring-no-properties file)))))

(defun ewp-insert-video-url (url)
  "Prompt for an URL and insert a <video> tag."
  (interactive "sVideo URL: " ewp-edit-mode)
  (insert (format "<video autoplay loop muted><source src=%S type=\"video/mp4\"></video>\n\n"
		  (substring-no-properties url))))

(defvar ewp--insert-tag-history nil)

(defun ewp-insert-tag (tag)
  "Insert a balanced pair of tags."
  (interactive (list (completing-read "Tag: " ewp-html-tags
				      nil nil nil 'ewp--insert-tag-history))
	       ewp-edit-mode)
  (when (zerop (length tag))
    (if ewp--insert-tag-history
	(setq tag (car ewp--insert-tag-history))
      (user-error "No tag given")))
  (insert "<" tag ">")
  (let ((point (point)))
    (insert "</" tag ">")
    (goto-char point)))

(defvar ewp-default-tag "tt"
  "Default tag to insert by `ewp-tag-region'.")

(defun ewp-tag-region (start end tag)
  "Insert a balanced pair of tags around the region.
By default, `ewp-default-tag' is inserted, but if given a prefix,
prompt for the tag."
  (interactive (list (mark) (point)
		     (if current-prefix-arg
			 (completing-read "Tag: " ewp-html-tags)
		       ewp-default-tag))
	       ewp-edit-mode)
  (insert "</" tag ">")
  (setq end (point))
  (goto-char start)
  (let ((string (concat "<" tag ">")))
    (insert string)
    (goto-char (+ end (length string)))))

(defun ewp-unfill-paragraph ()
  "Remove newlines from the current paragraph."
  (interactive nil ewp-edit-mode)
  (save-excursion
    (let ((start (progn (forward-paragraph -1) (point)))
	  (end (progn (forward-paragraph 1) (point))))
      (goto-char start)
      (unless (bobp)
	(forward-line 1))
      (while (re-search-forward " *\n *" (1- end) t)
	(replace-match " " t t)))))

(defun ewp-download-and-insert-image ()
  "Download and insert the image from the URL in the kill ring."
  (interactive nil ewp-edit-mode)
  (let ((media (yank-media--find-matching-media "image/.*")))
    ;; The user has either chosen "Copy image" or "Copy image link" in
    ;; the browser.  If it's the former, we get the image from the
    ;; clipboard, and if it's the latter, download the URL.
    (if media
	(ewp--image-yank-handler media)
      (ewp-download-and-insert-image-1
       (substring-no-properties (current-kill 0))
       (current-buffer) (point)))))

(defun ewp-download-and-insert-image-1 (url buffer point &optional callback)
  (url-retrieve
   url
   (lambda (_)
     (goto-char (point-min))
     (let (image)
       (when (search-forward "\n\n")
	 (setq image (buffer-substring (point) (point-max))))
       (kill-buffer (current-buffer))
       (when (and image
		  (buffer-live-p buffer))
	 (with-current-buffer buffer
	   (save-excursion
	     (goto-char (min point (point-max)))
	     (ewp-insert-image-data image)
	     (insert "\n\n"))
	   (when callback
	     (funcall callback))))))))

(defun ewp--image-yank-handler (types &optional image)
  (if image
      ;; We're called from the `yank-media' command.
      (ewp-insert-image-data image)
    ;; We're called from `C-c C-d' to insert a "Copy image" from the
    ;; browser.  We usually have several types available, so choose the best.
    (ewp-insert-image-data (ewp--preferred-media types))))

(defun ewp--preferred-media (types)
  (gui-backend-get-selection
   'CLIPBOARD (car (sort types (lambda (t1 t2)
				 (< (ewp--media-rank t1)
				    (ewp--media-rank t2)))))))

(defun ewp--media-rank (type)
  (or (seq-position ewp-media-rank
		    (intern (cadr (split-string (symbol-name type) "/"))))
      most-positive-fixnum))

(defun ewp-insert-image-data (image &optional filep)
  (let* ((actual-src image)
	 (size (ewp-image-size image (not filep)))
	 (start (point))
	 (im
	  ;; Displaying large images in Emacs is very slow.  So if the image
	  ;; is large, show a smaller image, but use the original, large
	  ;; image in other circumstances.
	  (if (> (car size) (ewp--display-width))
	      (let (rotation)
		(with-temp-buffer
		  (set-buffer-multibyte nil)
		  (if filep
		      (progn
			(call-process "convert" nil t nil
				      "-resize" "800x"
				      image "jpg:-")
			(setq rotation
			      (exif-orientation
			       (ignore-error exif-error
				 (exif-parse-file image)))))
		    (insert image)
		    (goto-char (point-min))
		    (setq rotation
			  (exif-orientation
			   (ignore-error exif-error
			     (exif-parse-buffer))))
		    (call-process-region
		     (point-min) (point-max)
		     "convert" t t nil "-resize" "800x"
		     (format "%s:-"
			     (cadr (split-string (ewp-content-type image) "/")))
		     "jpg:-"))
		  (create-image (buffer-string) nil t
				:max-width (truncate (ewp--display-width))
				:max-height (- (frame-pixel-height) 500)
				:rotation rotation)))
	    ;; No resizing needed.
	    (setq actual-src nil)
	    (create-image image nil (not filep)
			  :max-width (truncate (ewp--display-width))
			  :max-height (- (frame-pixel-height) 500)
			  :rotation
			  (and filep
			       (exif-orientation
				(ignore-error exif-error
				  (exif-parse-file image))))))))
    (insert-image
     im
     (if filep
	 (format "<img src=%S>"
		 (concat "file://" (expand-file-name image)))
       (format "<img src=\"data:%s;base64,%s\">"
	       (ewp-content-type image)
	       ;; Get a base64 version of the image.
	       (with-temp-buffer
		 (set-buffer-multibyte nil)
		 (insert image)
		 (base64-encode-region (point-min) (point-max) t)
		 (buffer-string))))
     nil nil t)
    (when filep
      (put-text-property start (point) 'help-echo (or actual-src image)))
    (when actual-src
      (plist-put (cdr (get-text-property start 'display))
		 :original-file actual-src)
      (plist-put (cdr (get-text-property start 'display))
		 :original-datap (not filep)))
    (put-text-property start (point) 'ewp-element (cl-incf ewp--element-id))
    (put-text-property start (point) 'ewp-display im)
    im))

(defun ewp-content-type (image)
  ;; Get the MIME type by running "file" over it.
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert image)
    (call-process-region (point-min) (point-max)
			 "file" t (current-buffer) nil
			 "--mime-type" "-")
    (cadr (split-string (buffer-string)))))

(defun ewp-yank-html ()
  "Yank the contents of the current X text/html selection, if any."
  (interactive nil ewp-edit-mode)
  (let ((data (cl-loop for type in '(PRIMARY CLIPBOARD)
		       for data = (x-get-selection-internal type 'text/html)
		       when data
		       return data)))
    (if (not data)
	(message "No text/html data in the current selection")
      (set-mark (point))
      (save-restriction
	(let ((start (point)))
	  (insert (ewp-decode-text-selection data))
	  (narrow-to-region start (point))
	  (ignore-errors
	    (sgml-pretty-print (point-min) (point-max)))
	  (goto-char (point-min))
	  (while (looking-at "<meta .*")
	    (delete-line))
	  (goto-char (point-max)))))))

(defun ewp-decode-text-selection (data)
  (if (and (> (length data) 2)
	   (= (aref data 0) 255)
	   (= (aref data 1) 254))
      ;; Somehow the selection is UTF-16 when selecting text in
      ;; Firefox.
      (decode-coding-string data 'utf-16-le)
    ;; But some sources add a nul to the end of the data.
    (decode-coding-string
     (replace-regexp-in-string (string 0) "" data)
     'utf-8)))

(defun ewp-remove-html-layer ()
  "Remove one layer of HTML tagging."
  (interactive nil ewp-edit-mode)
  (save-excursion
    (unless (looking-at "<\\([^ ]+\\)[^>]+>")
      (search-backward "<" nil t))
    (when (looking-at "<\\([^ ]+\\)[^>]+>")
      (let ((tag (match-string 1)))
	(delete-region (match-beginning 0) (match-end 0))
	(when (re-search-forward (concat "</" (regexp-quote tag)
					 "\\(>\\| .*>\\)")
				 nil t)
	  (delete-region (match-beginning 0) (match-end 0)))))))

(defun ewp-clean-link (beg end)
  "Remove everything but the <a href=...>...</a> from the region."
  (interactive "r" ewp-edit-mode)
  (let ((a (car (dom-by-tag (libxml-parse-html-region beg end) 'a))))
    (if (not a)
	(error "No link in the region")
      (dom-set-attributes a (list (cons 'href (dom-attr a 'href))))
      (delete-region beg end)
      (ewp-print-html a))))

(defun ewp-print-html (dom &optional no-end-tag)
  "Convert DOM into a string containing the xml representation."
  (if (stringp dom)
      (insert dom)
    (insert (format "<%s" (car dom)))
    (dolist (attr (nth 1 dom))
      ;; Ignore attributes that start with a colon.
      (unless (= (aref (format "%s" (car attr)) 0) ?:)
        (insert (format " %s=\"%s\"" (car attr) (cdr attr)))))
    (insert ">")
    (dolist (elem (nthcdr 2 dom))
      (svg-print elem))
    (unless no-end-tag
      (insert (format "</%s>" (car dom))))))

(defun ewp-get-media-library (blog-xmlrpc user-name password blog-id count
					  &optional offset)
  "Retrieves list of images etc from the weblog system. Uses wp.getMediaLibrary."
  (xml-rpc-method-call blog-xmlrpc
                       "wp.getMediaLibrary"
                       blog-id
                       user-name
                       password
		       `(("number" . ,count)
			 ("offset" . ,(or offset 0)))))

(defconst ewp--thumbnail-placeholder
  (propertize
   " "
   'display (svg-image
	     (let ((svg (svg-create 150 150)))
	       (svg-gradient svg "gradient" 'linear
			     '((0 . "#202020") (100 . "#303030")))
	       (svg-rectangle svg 0 0 150 150 :gradient "gradient")
	       svg)
	     :scale 1)))

(defvar-keymap ewp-list-media-mode-map
  "g" #'ewp-list-media
  "w" #'ewp-copy-media
  "u" #'ewp-copy-url
  "m" #'ewp-upload-media
  "d" #'ewp-download-media
  "c" #'ewp-download-and-upload-clipboard
  "v" #'ewp-rescale-and-upload-video
  "V" #'ewp-media-rescale-video
  "r" #'ewp-rotate-media
  "p" #'ewp-preview-media
  "W" #'ewp-clipboard-media
  "RET" #'ewp-show-media
  "DEL" #'ewp-delete-media
  "n" #'ewp-show-media-goto-next
  "SPC" #'ewp-toggle-media-mark
  "U" #'ewp-remove-media-marks
  ">" #'ewp-load-more-media)

(define-derived-mode ewp-list-media-mode special-mode "ewp"
  "Major mode for listing Wordpress media.

All normal editing commands are switched off.
\\<ewp-list-media-mode-map>"
  :interactive nil
  (setq truncate-lines t)
  (setq-local ewp-marks nil))

(defun ewp-list-media (&optional address old-media)
  "List the media on the ADDRESS blog."  
  (interactive)
  (let* ((address (or address ewp-address))
	 (media (nconc old-media
		       (ewp-call 'ewp-get-media-library address 100
				 (length old-media))))
	 marks)
    (switch-to-buffer (format "*%s media*" address))
    (setq marks (and (boundp 'ewp-marks) ewp-marks))
    (ewp-save-excursion
      (let ((inhibit-read-only t))
	(erase-buffer)
	(ewp-list-media-mode)
	(setq ewp-marks marks)
	(setq-local ewp-address address)
	(make-vtable
	 :columns '((:name "" :width 1)
		    (:name "Date" :width 10)
		    (:name "Thumbnail" :width "150px")
		    (:name "Name"))
	 :objects media
	 :getter
	 (lambda (post column vtable)
	   (pcase (vtable-column vtable column)
	     ("" (if (ewp-find-mark
		      (cdr (assoc "attachment_id" post)))
		     "*"
		   " "))
	     ("Date"
	      (format-time-string
	       "%Y-%m-%d"
	       (caddr (assoc "date_created_gmt" post))))
	     ("Thumbnail"
	      (if (string-match "^image/" (or (cdr (assoc "type" post)) ""))
		  (progn
		    (let* ((url (cdr (assoc "thumbnail" post)))
			   (cache (ewp--cache-file url)))
		      (if (file-exists-p cache)
			  (propertize
			   " "
			   'display (create-image cache nil nil :scale 1
						  :max-width 180
						  :max-height 180)
			   'local-map image-map)
			(propertize
			 ewp--thumbnail-placeholder
			 'thumbnail url))))
		(propertize
		 (let ((type (cdr (assoc "type" post))))
		   (cond
		    ((null type)
		     "")
		    ((string-match "^video/\\(.*\\)" type)
		     (match-string 1 type))
		    (t type)))
		 'face '(:foreground "#808080"))))
	     ("Name"
	      (cdr (assoc "title" post)))))
	 :keymap ewp-list-media-mode-map)))
    (ewp--insert-media-thumbnails)))

(defun ewp--insert-media-thumbnails ()
  (let ((buffer (current-buffer))
	func)
    (setq func
	  (lambda ()
	    (when (buffer-live-p buffer)
	      (with-current-buffer buffer
		(save-excursion
		  (goto-char (point-min))
		  (when-let ((match (text-property-search-forward 'thumbnail))
			     (url (prop-match-value match))
			     (cache (ewp--cache-file url)))
		    (if (file-exists-p cache)
			(progn
			  (ewp--insert-thumbnail
			   match buffer (create-image cache nil t :scale 1))
			  (run-at-time 0.1 nil func))
		      (ewp-url-retrieve
		       url
		       (lambda (&rest _)
			 (goto-char (point-min))
			 ;; These resources are pretty constant, so
			 ;; avoid re-fetching them.
			 (insert "Expires: Thu, 18 Apr 2224 10:52:21 +0200\n")
			 (url-store-in-cache)
			 (let (img)
			   (when (search-forward "\n\n" nil t)
			     (setq img (create-image
					(buffer-substring (point) (point-max))
					nil t :scale 1
					:max-width 180
					:max-height 180))
			     (let ((dir (file-name-directory cache)))
			       (unless (file-exists-p dir)
				 (make-directory dir t)))
			     (write-region (point) (point-max)
					   cache nil 'silent))
			   (kill-buffer (current-buffer))
			   (when (buffer-live-p buffer)
			     (ewp--insert-thumbnail match buffer img)
			     (run-at-time 0.1 nil func))))))))))))
    (run-at-time 0.1 nil func)))

(defun ewp--cache-file (url)
  (expand-file-name (concat (substring (sha1 url) 0 2)
			    "/"
			    (substring (sha1 url) 2))
		    "~/.cache/ewp/media/"))

(defun ewp--insert-thumbnail (match buffer img)
  (with-current-buffer buffer
    (save-excursion
      (goto-char (prop-match-beginning match))
      (let ((inhibit-read-only t))
	(put-text-property (point)
			   (prop-match-end match)
			   'thumbnail nil)
	(when img
	  (add-text-properties
	   (point) (prop-match-end match)
	   (list 'display img
		 'local-map image-map)))))))

(defun ewp-load-more-media ()
  "Load more media from the blog."
  (interactive nil ewp-list-media-mode)
  (ewp-list-media ewp-address (ewp-current-data)))

(defun ewp-upload-media (file address)
  "Upload media files to Wordpress."
  (interactive
   (list (read-file-name "File to upload: ")
	 (or (and (boundp 'ewp-address) ewp-address)
	     (completing-read "Blog address: " ewp-blog-addresses)))
   ewp-list-media-mode)
  (let* ((result (ewp-upload-file address file))
	 (url (cdr (assoc "url" result))))
    (setq url (replace-regexp-in-string "-scaled" "" url))
    (message "Uploaded %s to %s (copied to clipboard)"
	     file address)
    (with-temp-buffer
      (insert url)
      (copy-region-as-kill (point-min) (point-max)))))

(defun ewp-download-and-upload-clipboard ()
  "Download the image (or image link) from the clipboard, and then upload it.
Put the resulting URL into the kill ring."
  (interactive nil ewp-list-media-mode)
  (let ((media (yank-media--find-matching-media "image/.*"))
	(url (gui-get-selection 'CLIPBOARD 'text/plain))
	(address ewp-address))
    (unless (or media url)
      (user-error "We have nothing on the clipboard to dowload"))
    (if (not media)
	;; We don't have a "copy image" clipboard; download the image
	;; first.
	(url-retrieve
	 url
	 (lambda (_)
	   (goto-char (point-min))
	   (let (image)
	     (when (search-forward "\n\n")
	       (setq image (buffer-substring (point) (point-max))))
	     (kill-buffer (current-buffer))
	     (ewp--upload-and-copy-url
	      address image
	      (file-name-nondirectory (url-filename
				       (url-generic-parse-url url)))))))
      ;; We have a "copy image"; upload it.
      (ewp--upload-and-copy-url
       address (ewp--preferred-media media)
       ;; Find the image name based on the HTML on the clipboard.
       (with-temp-buffer
	 (insert (gui-backend-get-selection 'CLIPBOARD 'text/html))
	 (let* ((dom (libxml-parse-html-region (point-min) (point)))
		(img (car (dom-by-tag dom 'img))))
	   (and img
		(file-name-nondirectory
		 (url-filename (url-generic-parse-url
				(dom-attr img 'src)))))))))))

(defun ewp--upload-and-copy-url (address image name)
  (let* ((result
	  (ewp--upload-file
	   address
	   name
	   (mailcap-file-name-to-mime-type name)
	   (with-temp-buffer
	     (set-buffer-multibyte nil)
	     (insert image)
	     (base64-encode-region (point-min) (point-max))
	     (buffer-string))))
	 (url (format "https://%s/?p=%s"
		      address (cdr (assoc "attachment_id" result)))))
    (ewp-list-media)
    (kill-new url)
    (message "Copied %s" url)))

(defun ewp-rescale-and-upload-video (file width)
  (interactive "fVideo file: \nnWidth: " ewp-list-media-mode)
  (ewp-upload-media (ewp-rescale-video file width) ewp-address))

(defun ewp-show-media-goto-next ()
  "Show the media under point.
If media is currently shown, advance to the next line and show
the media there instead."
  (interactive nil ewp-list-media-mode)
  (when (eq last-command 'ewp-show-media-goto-next)
    (forward-line 1))
  (ewp-show-media))

(defun ewp-preview-media ()
  "Open the media in a browser."
  (interactive nil ewp-list-media-mode)
  (let* ((data (get-text-property (point) 'vtable-object))
	 (url (cdr (assoc "link" data))))
    (unless data
      (error "No media under point"))
    (funcall browse-url-secondary-browser-function url)))

(defun ewp-show-media ()
  "Show the media under point."
  (interactive nil ewp-list-media-mode)
  (let* ((data (get-text-property (point) 'vtable-object))
	 (url (cdr (assoc "link" data))))
    (cond
     ((not data)
      (error "No media under point"))
     ;; View a movie.
     ((string-match-p "[.]mp4\\'" url)
      (start-process "mpv" nil "mpv" url))
     ;; Download and view an image.
     (t
      (url-retrieve
       url
       (lambda (_)
	 (goto-char (point-min))
	 (let (image)
	   (when (search-forward "\n\n" nil t)
	     (setq image (buffer-substring (point) (point-max))))
	   (kill-buffer (current-buffer))
	   (when image
	     (with-temp-buffer
	       (insert-image
		(create-image
		 image nil t
		 :max-width (truncate (* 0.95 (frame-pixel-width)))
		 :max-height (truncate (* 0.9 (frame-pixel-height)))))
	       (let ((max-mini-window-height 0.9))
		 (message "%s" (buffer-string))))))))))))

(defun ewp-download-media (directory)
  "Download the media under point and write it to DIRECTORY."
  (interactive "DDownload media to directory: " ewp-list-media-mode)
  (let* ((data (get-text-property (point) 'vtable-object))
	 (url (cdr (assoc "link" data))))
    (unless data
      (error "No media under point"))
    (url-retrieve
     url
     (lambda (_)
       (goto-char (point-min))
       (unwind-protect
	   (when (search-forward "\n\n" nil t)
	     (write-region (point) (point-max)
			   (expand-file-name
			    (file-name-nondirectory
			     (url-filename (url-generic-parse-url url)))
			    directory)))
	 (kill-buffer (current-buffer)))))))

(defun ewp-clipboard-media (&optional type)
  "Copy the media under point to the clipboard.
If TYPE, it should be a MIME image type like \"image/jpeg\".
This defaults to \"image/png\"."
  (interactive (list (and current-prefix-arg
			  (completing-read "Image type: "
					   '("image/jpeg" "image/png"))))
	       ewp-list-media-mode)
  (let* ((data (get-text-property (point) 'vtable-object))
	 (type (or type "image/png"))
	 (url (cdr (assoc "link" data))))
    (unless data
      (error "No media under point"))
    (url-retrieve
     url
     (lambda (_)
       (goto-char (point-min))
       (when (search-forward "\n\n")
	 (delete-region (point-min) (point))
	 ;; We need to get the image in PNG form, because that's
	 ;; what most web sites that accepts image pastes expect,
	 ;; apparently.
	 (let ((from (format "%s:-" (car (split-string (cdr (assoc "type" data))
						       "/"))))
	       (to (format "%s:-" (car (split-string type "/")))))
	   (unless (equal from to)
	     (call-process-region (point-min) (point-max)
				  "convert" t t nil from to)))
	 (ewp--clipboard-buffer type)
	 (kill-buffer (current-buffer))
	 (message "Copied the image to the clipboard"))))))

(defun ewp--clipboard-buffer (type)
  (apply #'call-process-region (point-min) (point-max)
	 (car ewp-clipboard-save-image-command) nil 0 nil
	 (append (cdr ewp-clipboard-save-image-command)
		 (list type))))

(defun ewp-delete-media-1 (url user password blog-id id)
  (xml-rpc-method-call url "wp.deletePost" blog-id user password
		       id))

(defun ewp-delete-media ()
  "Delete the media under point."
  (interactive nil ewp-list-media-mode)
  (let ((data (get-text-property (point) 'vtable-object)))
    (if (not data)
	(error "No media under point")
      (let ((id (cdr (assoc "attachment_id" data))))
	(when (yes-or-no-p (format "Are you sure you want to delete media %s?"
				   id))
	  (let ((result (ewp-call 'ewp-delete-media-1 ewp-address id)))
	    (if (not (eq result t))
		(message "Got an error: %s" result)
	      (message "Media deleted")
	      (vtable-remove-object (vtable-current-table) data))))))))

(defun ewp-media-rescale-video (width)
  "Resize the mp4 file under point and re-upload it."
  (interactive "nNew width: " ewp-list-media-mode)
  (let ((data (get-text-property (point) 'vtable-object))
	(address ewp-address))
    (if (not data)
	(error "No media under point")
      (let* ((url (cdr (assoc "link" data)))
	     (file (ewp--unique-name (cdr (assoc "title" data)))))
	(url-retrieve
	 url
	 (lambda (_)
	   (goto-char (point-min))
	   (unwind-protect
	       (when (search-forward "\n\n")
		 (write-region (point) (point-max) file nil 'silent)
		 (let ((ewp-address address))
		   (ewp-rescale-and-upload-video file width)))
	     (kill-buffer (current-buffer))
	     (when (file-exists-p file)
	       (delete-file file)))))))))

(defun ewp-copy-urls-as-curl ()
  "Copy URLs as a series of curl commands."
  (interactive nil ewp-list-media-mode)
  (let ((data (get-text-property (point) 'vtable-object)))
    (if (not (or ewp-marks data))
	(error "No media under point")
      (kill-new
       (mapconcat (lambda (elem)
		    (format "curl -O %S"
			    (replace-regexp-in-string
			     "-scaled" ""
			     (cdr (assoc "link" elem)))))
		  (or ewp-marks (list data))
		  "; "))
      (message "Copied"))))

(defun ewp-copy-media ()
  "Copy the media under point to the kill ring."
  (interactive nil ewp-list-media-mode)
  (let ((data (get-text-property (point) 'vtable-object)))
    (if (not (or ewp-marks data))
	(error "No media under point")
      (ewp-copy-media-1 (or ewp-marks (list data))
			(length (or ewp-marks (list data)))))))

(defun ewp-copy-media-1 (elems length &optional prev)
  (setq elems (reverse elems))
  (let* ((elem (pop elems))
	 (url (cdr (assoc "link" elem)))
	 (id (cdr (assoc "attachment_id" elem))))
    (url-retrieve
     url
     (lambda (_)
       (goto-char (point-min))
       (let (image)
	 (when (search-forward "\n\n")
	   (setq image (buffer-substring (point) (point-max))))
	 (kill-buffer (current-buffer))
	 (when image
	   (with-temp-buffer
	     (when prev
	       (insert prev))
	     (insert-image
	      (create-image
	       image nil t
	       :max-width (ewp--display-width)
	       :max-height
	       (truncate (* (frame-pixel-height) 0.8)))
	      (format "<a href=%S><img src=%S class=\"wp-image-%s\"></a>\n"
		      (replace-regexp-in-string "-scaled" "" url)
		      url id))
	     (insert "\n\n")
	     (if elems
		 (ewp-copy-media-1 elems length (buffer-string))
	       (copy-region-as-kill (point-min) (point-max))
	       (message "Copied %s image%s to the kill ring"
			length (if (= length 1) "" "s"))))))))))

(defun ewp-copy-url (&optional shortlink)
  "Copy the URL under point to the kill ring.
If SHORTLINK (interactively, the prefix), get a shortlink instead."
  (interactive "P" ewp-list-media-mode)
  (let* ((data (get-text-property (point) 'vtable-object))
	 (url (cdr (assoc "link" data))))
    ;; Link to the unscaled version of the image.
    (setq url (replace-regexp-in-string "-scaled\\([.][^.]+\\'\\)" "\\1"
					url))
    (if (not data)
	(error "No media under point")
      (when shortlink
	(setq url (format "https://%s/?p=%s"
			  (url-host (url-generic-parse-url url))
			  (cdr (assoc "attachment_id" data)))))
      (with-temp-buffer
	(insert url)
	(copy-region-as-kill (point-min) (point-max))
	(message "Copied %s to the kill ring" url)))))

(defun ewp-rotate-media ()
  "Rotate the media under point.
The image should be rotated with `i r' first."
  (interactive nil ewp-list-media-mode)
  (let* ((data (get-text-property (point) 'vtable-object))
	 (image (get-text-property (point) 'display))
	 (url (cdr (assoc "link" data)))
	 (image-name (cdr (assoc "title" data)))
	 (address ewp-address))
    ;; Link to the unscaled version of the image.
    (setq url (replace-regexp-in-string "-scaled\\([.][^.]+\\'\\)" "\\1"
					url))
    (if (or (not data)
	    (not image)
	    (not (eq (car image) 'image)))
	(error "No media under point")
      (url-retrieve
       url
       (lambda (_)
	 (goto-char (point-min))
	 (let (idata)
	   (when (search-forward "\n\n")
	     (setq idata (buffer-substring (point) (point-max))))
	   (kill-buffer (current-buffer))
	   (when idata
	     ;; When uploading an image via xmlrpc, it needs to have
	     ;; an extension that sounds image-like.  So if an image
	     ;; without extension has been uploaded (via other means),
	     ;; we have to add an extension...
	     (unless (file-name-extension image-name)
	       (setq image-name
		     (concat image-name "."
			     (cadr (split-string
				    (ewp-content-type idata) "/")))))
	     (let* ((result
		     (ewp--upload-file
		      address
		      image-name
		      (mailcap-file-name-to-mime-type image-name)
		      (with-temp-buffer
			(set-buffer-multibyte nil)
			(insert idata)
			(ewp-possibly-rotate-buffer image)
			(base64-encode-region (point-min) (point-max))
			(buffer-string))))
		    (url (replace-regexp-in-string "-scaled" ""
						   (cdr (assoc "url" result)))))
	       (kill-new url)
	       (message "Copied %s" url)))))))))

(defun ewp-import-screenshot (delay)
  "Take a screenshot and insert in the current buffer.
DELAY (the numeric prefix) says how many seconds to wait before
starting the screenshotting process."
  (interactive "p" ewp-edit-mode)
  (let ((image (ewp--take-screenshot delay)))
    (set-mark (point))
    (ewp-insert-image-data image)
    (insert "\n\n")
    (message "")))

(defun ewp-import-file (file)
  "Insert FILE as a data: <img>."
  (interactive "fImage: " ewp-edit-mode)
  (ewp-insert-image-data (with-temp-buffer
			   (set-buffer-multibyte nil)
			   (insert-file-contents-literally file)
			   (buffer-string)))
  (insert "\n\n"))

(defun ewp-screenshot-imagemagick ()
  (call-process "import" nil (current-buffer) nil "jpeg:-"))

(defun ewp-screenshot-gnome ()
  (let ((file (ewp--temp-name "ewp-screenshot" ".jpg")))
    (unwind-protect
	(call-process "gnome-screenshot" nil nil nil
		      "-a" "-f" file)
      (when (file-exists-p file)
	(insert-file-contents-literally file)
	(delete-file file)))))

(defun ewp--take-screenshot (delay)
  (unless (executable-find "import")
    (error "Can't find ImageMagick import command on this system"))
  (cl-decf delay)
  (unless (zerop delay)
    (dotimes (i delay)
      (message "Sleeping %d second%s..."
	       (- delay i)
	       (if (= (- delay i) 1)
		   ""
		 "s"))
      (sleep-for 1)))
  (message "Take screenshot")
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (funcall ewp-screenshot-function)
    (buffer-string)))

(defun ewp-upload-screenshot (delay &optional address shortlink)
  "Take a screenshot and upload to the current Wordpress address.
DELAY (the numeric prefix) says how many seconds to wait before
starting the screenshotting process.

If SHORTLINK, return a \"/?p=42434\" link instead of the full URL."
  (interactive "p")
  (let* ((image (ewp--take-screenshot delay))
	 (result (ewp--upload-file
		  (or address ewp-address)
		  (format-time-string "%Y-%m-%d.jpg")
		  "image/jpeg"
		  (with-temp-buffer
		    (set-buffer-multibyte nil)
		    (insert image)
		    (base64-encode-region (point-min) (point-max))
		    (buffer-string))))
	 (url 
	  ;; Link to the unscaled version of the image.
	  (replace-regexp-in-string "-scaled\\([.][^.]+\\'\\)" "\\1"
				    (cdr (assoc "url" result)))))
    (when shortlink
      (setq url (format "https://%s/?p=%s"
			(url-host (url-generic-parse-url url))
			(cdr (assoc "attachment_id" result)))))
    (kill-new url)
    (message "Copied %s %S"
	     (propertize
	      " "
	      'display
	      (create-image image
			    'jpeg t
			    :max-width (/ (frame-pixel-width) 4)
			    :max-height (/ (frame-pixel-height) 4)))
	     url)))

;; Emacs can get slow when displaying very large images, so it's
;; convenient to be able to display a rescaled, smaller image.  But
;; when we're looking to interact with the image (to crop it, for
;; instance), we want to work on the original image.
(defun ewp--image-file (image)
  (or (plist-get (cdr image) :original-file)
      (plist-get (cdr image) :file)))

(defun ewp--image-data (image)
  (or (and (plist-get (cdr image) :original-datap)
	   (plist-get (cdr image) :original-file))
      (plist-get (cdr image) :data)))

(defun ewp--identify (image &optional datap)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (cond
     (datap
      (insert image))
     ((stringp image)
      (insert-file-contents-literally image))
     ((plist-get (cdr image) :file)
      (insert-file-contents-literally (ewp--image-file image)))
     (t
      (insert (ewp--image-data image))))
    (call-process-region (point-min) (point-max) "identify" t (current-buffer)
			 nil "-")
    (buffer-string)))

(defun ewp-image-size (image &optional datap)
  (let ((size (mapcar #'string-to-number
		      (split-string
		       (nth 2 (split-string (ewp--identify image datap)))
		       "x"))))
    (cons (car size) (cadr size))))

(defun ewp-schedule ()
  "Insert a Schedule header with the current time."
  (interactive nil ewp-edit-mode)
  (save-excursion
    (goto-char (point-min))
    (search-forward "\n\n")
    (forward-line -1)
    (insert (format-time-string "Schedule: %FT%T\n"))
    (goto-char (point-min))
    (when (re-search-forward "^Status: draft" nil t)
      (replace-match "Status: publish"))))

(defun ewp-copy-link ()
  "Copy the URL of the blog post under point to the kill ring."
  (interactive nil ewp-list-mode)
  (let ((data (get-text-property (point) 'vtable-object)))
    (unless data
      (error "No post under point"))
    (let* ((link (cdr (assoc "link" data)))
	   (date (caddr (assoc "post_date" data)))
	   (url
	    (if (not (string-match "/[?]p=" link))
		;; This is not a draft to be published in the future.
		(replace-regexp-in-string "^http:" "https:" link)
	      (let ((parse (url-generic-parse-url link)))
		(format "https://%s/%s/%s/" (url-host parse)
			(format-time-string "%Y/%m/%d" date)
			(cdr (assoc "post_name" data)))))))
      (kill-new url)
      (message "Copied %S" url))))

(defun ewp-html-quote-region (start end)
  "Quote some HTML entities in the region."
  (interactive "r" ewp-edit-mode)
  (save-excursion
    (save-restriction
      (goto-char start)
      (narrow-to-region start end)
      (while (re-search-forward "[<>&]" nil t)
	(replace-match
	 (pcase (match-string 0)
	   ("<" "&lt;")
	   (">" "&gt;")
	   ("&" "&amp;")))))))

(defun ewp-get-comments (blog-xmlrpc user-name password blog-id comments
				     &optional offset post-id status)
  "Retrieves list of posts from the weblog system. Uses wp.getComments."
  (xml-rpc-method-call blog-xmlrpc
                       "wp.getComments"
                       blog-id
                       user-name
                       password
		       `(("number" . ,comments)
			 ("offset" . ,(or offset 0))
			 ,@(and post-id `(("post_id" . ,post-id)))
			 ;; Return only comments with a specific status.
			 ,@(and status `(("status" . ,status))))))

(defvar-keymap ewp-list-comments-mode-map
  "g" #'ewp-list-comments
  "RET" #'ewp-display-comment
  "a" #'ewp-approve-comment
  "h" #'ewp-hold-comment
  "d" #'ewp-trash-comment
  "u" #'ewp-undelete-comment
  "r" #'ewp-make-comment
  "e" #'ewp-make-comment-edit
  ">" #'ewp-load-more-comments)

(define-derived-mode ewp-list-comments-mode special-mode "ewp"
  "Major mode for listing Wordpress comments.

All normal editing commands are switched off.
\\<ewp-list-comments-mode-map>"
  :interactive nil
  (buffer-disable-undo)
  (setq-local ewp-deleted-comments nil)
  (setq truncate-lines t))

(defun ewp-list-comments (&optional address old-data)
  "List the recent comments for the blog."
  (interactive nil ewp-list-mode)
  (let ((address (or address ewp-address)))
    (switch-to-buffer (format "*%s comments*" address))
    (ewp-list-comments-mode)
    (setq-local ewp-address address)
    (ewp-save-excursion
      (let ((inhibit-read-only t))
	(erase-buffer)
	(make-vtable 
	 :columns '((:name "Date")
		    (:name "Status" :width 10)
		    (:name "Author" :width 10)
		    (:name "Title" :width 15)
		    (:name "Comment" :width 100))
	 :objects (nconc old-data
			 (ewp-call 'ewp-get-comments address 100
				   (length old-data)))
	 :getter
	 (lambda (comment column vtable)
	   (pcase (vtable-column vtable column)
	     ("Date" 
	      (format-time-string "%Y-%m-%d"
				  (caddr (assoc "date_created_gmt" comment))))
	     ("Status"
	      (let ((status (cdr (assoc "status" comment))))
		(when (equal status "approve")
		  (setq status "approved"))
		(propertize status 'face '(:foreground "#a0a0a0"))))
	     ("Author"
	      (propertize
	       (mm-url-decode-entities-string
		(or (cdr (assoc "author" comment)) ""))
	       'face `( :foreground "#b0b0b0"
			,@(if (not (equal (cdr (assoc "type" comment))
					  "pingback"))
			      (list :background "#505050")))))
	     ("Title"
	      (mm-url-decode-entities-string
	       (or (cdr (assoc "post_title" comment)) "")))
	     ("Comment"
	      (mm-url-decode-entities-string
	       (replace-regexp-in-string
		"[\n ]+" " " (or (cdr (assoc "content" comment)) ""))))))
	 :keymap ewp-list-comments-mode-map)))))

(defun ewp-load-more-comments ()
  "Load more comments from the blog."
  (interactive nil ewp-list-comments-mode)
  (ewp-list-comments nil (ewp-current-data)))

(defun ewp-current-data ()
  (let ((data nil))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
	(when-let ((elem (get-text-property (point) 'vtable-object)))
	  (push elem data))
	(forward-line 1)))
    (nreverse data)))

(defun ewp-display-comment (comment)
  "Display the comment under point."
  (interactive (list (get-text-property (point) 'vtable-object))
	       ewp-list-comments-mode)
  (unless comment
    (error "No comment under point"))
  (switch-to-buffer (format "*%s comment*" (cdr (assoc "comment_id" comment))))
  (eww-mode)
  (let ((inhibit-read-only t))
    (erase-buffer)
    (eww-display-html
     'utf-8 "data:" 
     (with-temp-buffer
       (insert
	(if (cdr (assoc "author_url" comment))
	    (format "<a href=%S>%s</a>"
		    (cdr (assoc "author_url" comment))
		    (or (cdr (assoc "author" comment)) "Somebody"))
	  (format "%s" (or (cdr (assoc "author" comment)) "Somebody"))))
       (insert (format " writes as a comment to <a href=%S>%s</a>:<p>"
		       (cdr (assoc "link" comment))
		       (cdr (assoc "post_title" comment))))
       (insert (cdr (assoc "content" comment)))
       (libxml-parse-html-region (point-min) (point-max)))
     (point-min) (current-buffer))
    (goto-char (point-min))))

(defvar ewp-comment-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    map))

(define-derived-mode ewp-comment-mode special-mode "ewp"
  "Major mode for displaying a Wordpress comment.

All normal editing commands are switched off.
\\<ewp-comment-mode-map>"
  :interactive nil
  (setq truncate-lines t))

(defun ewp-edit-comment (blog-xmlrpc user-name password blog-id comment-id data)
  "Edits an exiting comment."
  (xml-rpc-xml-to-response
   (xml-rpc-request
    blog-xmlrpc
    `((methodCall
       nil
       (methodName nil "wp.editComment")
       (params
	nil
        (param nil (value nil (string nil ,blog-id)))
        (param nil (value nil (string nil ,user-name)))
        (param nil (value nil (string nil ,password)))
        (param nil (value nil (string nil ,comment-id)))
        (param
	 nil
	 (value
	  nil
          (struct
           nil
           (member nil
                   (name nil "status")
                   (value nil ,(cdr (assoc "status" data))))
           (member nil
                   (name nil "dateCreated")
                   (value nil ,(ewp-external-time
				(caddr (assoc "date_created_gmt" data)))))
           (member nil
                   (name nil "content")
                   (value nil ,(cdr (assoc "content" data))))
           (member nil
                   (name nil "author")
                   (value nil ,(cdr (assoc "author" data))))
           (member nil
                   (name nil "author_url")
                   (value nil ,(cdr (assoc "author_url" data))))
           (member nil
                   (name nil "author_email")
                   (value nil ,(cdr (assoc "author_email" data)))))))))))))

(defun ewp-approve-comment ()
  "Approve the comment under point."
  (interactive nil ewp-list-comments-mode)
  (ewp-change-status "approve")
  (forward-line 1))

(defun ewp-hold-comment ()
  "Unapprove the comment under point."
  (interactive nil ewp-list-comments-mode)
  (ewp-change-status "hold")
  (forward-line 1))

(defun ewp-change-status (status)
  (let ((data (get-text-property (point) 'vtable-object)))
    (unless data
      (error "No comment under point"))
    (setcdr (assoc "status" data) status)
    (let ((result (ewp-call 'ewp-edit-comment ewp-address
			    (cdr (assoc "comment_id" data)) data))
	  (inhibit-read-only t))
      (if (not (eq result t))
	  (message "Got an error: %s" result)
	(message "Updated comment successfully")
	(setcdr (assoc "status" data) status)
	(vtable-update-object (vtable-current-table) data data)))))

(defun ewp-delete-comment (blog-xmlrpc user-name password blog-id comment-id)
  "Deletes a comment system. Uses wp.deleteComment."
  (xml-rpc-method-call blog-xmlrpc
                       "wp.deleteComment"
                       blog-id
                       user-name
                       password
		       comment-id))

(defun ewp-trash-comment ()
  "Trash (i.e., delete) the comment under point."
  (interactive nil ewp-list-comments-mode)
  (let ((data (get-text-property (point) 'vtable-object)))
    (unless data
      (error "No comment under point"))
    (let ((result (ewp-call 'ewp-delete-comment ewp-address
			    (cdr (assoc "comment_id" data)))))
      (if (not (eq result t))
	  (message "Got an error: %s" result)
	(message "Comment deleted")
	(let ((inhibit-read-only t))
	  (push (buffer-substring (line-beginning-position)
				  (save-excursion
				    (forward-line 1) (point)))
		ewp-deleted-comments)
	  (delete-region (line-beginning-position)
			 (save-excursion
			   (forward-line 1) (point))))))))

(defun ewp-undelete-comment ()
  "Ressurrect the previously deleted comment."
  (interactive nil ewp-list-comments-mode)
  (unless ewp-deleted-comments
    (error "No deleted comments in the undo queue"))
  (let* ((line (pop ewp-deleted-comments))
	 (data (get-text-property 1 'vtable-object line))
	 (inhibit-read-only t)
	 (result
	  (ewp-call 'ewp-edit-comment ewp-address
		    (cdr (assoc "comment_id" data))
		    data)))
    (if (not (eq result t))
	(message "Error: %s" result)
      (beginning-of-line)
      (insert line))))
  
(defun ewp-make-comment (comment &optional editp)
  "Reply to the comment/post under point."
  (interactive (list (get-text-property (point) 'vtable-object))
	       ewp-list-comments-mode)
  (let ((address ewp-address))
    (unless comment
      (error "No comment under point"))
    (switch-to-buffer (format "*comment %s*" (cdr (assoc "post_id" comment))))
    (erase-buffer)
    (ewp-edit-mode)
    (when editp
      (setq-local ewp-edit comment)
      (insert (cdr (assoc "content" comment)))
      (goto-char (point-min)))
    (setq-local ewp-comment comment)
    (setq-local ewp-post comment)
    (setq-local ewp-address address)))

(defun ewp-make-comment-edit (comment)
  "Edit a comment."
  (interactive (list (get-text-property (point) 'vtable-object))
	       ewp-list-comments-mode)
  (ewp-make-comment comment t))

(defun ewp-send-comment ()
  (let* ((editp (and (boundp 'ewp-edit)
		     ewp-edit))
	 (result
	  (if editp
	      (progn
		(setcdr (assoc "content" ewp-edit) (buffer-string))
		(ewp-call 'ewp-edit-comment ewp-address
			  (cdr (assoc "comment_id" ewp-edit))
			  ewp-edit))
	    (ewp-call 'ewp-new-comment ewp-address
		      (cdr (assoc "post_id" ewp-post))
		      `(("content" . ,(buffer-string))
			("author" . ,user-full-name))
		      (cdr (assoc "comment_id" ewp-comment))))))
    (if (or (numberp result)
	    (eq result t))
	(progn
	  (message "Comment %s" (if editp "edited" "posted"))
	  (bury-buffer))
      (message "Error while posting: %s" result))))

(defun ewp--get-domain (host)
  "Return the shortest domain that refers to an entity.
I.e., \"google.com\" or \"google.co.uk\"."
  (let* ((bits (reverse (split-string host "[.]")))
	 (domain (pop bits)))
    (cl-loop while (and bits
			(not (url-domsuf-cookie-allowed-p domain)))
	     do (setq domain (concat (pop bits) "." domain)))
    domain))

(defun ewp-make-pingback (post-id url &optional address)
  "Make URL a pingback to POST-ID."
  (interactive (list (cdr (assoc "post_id" (vtable-current-object)))
		     (read-string "Pingback URL: "))
	       ewp-list-mode)
  (setq address (or address ewp-address))
  (when (or (zerop (length url))
	    (not (string-match "\\`http" url)))
    (user-error "%s is not a valid pingback URL" url))
  (let* ((content
	  (with-temp-buffer
	    (insert
	     (format "Pingback: <a shot class=\"pingback\" href=%S>%s</a>"
		     url
		     (ewp--get-domain
		      (url-host (url-generic-parse-url url)))))
	    (ewp-transform-and-upload-links address)
	    (buffer-string)))
	 (result
	  (ewp-call 'ewp-new-comment address
		    post-id
		    `(("content" . ,content)
		      ("author" . "")
		      ("author_url" . "")))))
    (if (or (numberp result)
	    (eq result t))
	(message "Posted pingback")
      (message "Error while posting pingback: %s" result))))

(defun ewp--find-post-id (url)
  "Return the post ID of URL."
  (cl-loop for post in (ewp-call 'ewp-get-posts
				 (url-host (url-generic-parse-url url))
				 30000 nil nil ["link"])
	   when (equal url (cdr (assoc "link" post)))
	   return (cdr (assoc "post_id" post))))

(defun ewp--get-post-comments (address post-id)
  (ewp-call #'ewp-get-comments address 1000 nil post-id))

(defun ewp-check-pingback (post-url url)
  (let* ((post-id (ewp--find-post-id post-url))
	 (address (url-host (url-generic-parse-url post-url))))
    (cl-loop for comment in (ewp--get-post-comments address post-id)
	     when (or (string-search
		       url (or (cdr (assoc "content" comment)) ""))
		      (string-search
		       url (or (cdr (assoc "author_url" comment)) "")))
	     return t)))

(defun ewp-possibly-make-pingback (post-url url &optional post-id)
  "Make a pingback to POST-URL from URL."
  (interactive "sPost URL: \nsURL: ")
  (let* ((post-id (or post-id (ewp--find-post-id post-url)))
	 (address (url-host (url-generic-parse-url post-url))))
    (if (cl-loop for comment in (ewp--get-post-comments address post-id)
		 when (or (string-search
			   url (or (cdr (assoc "content" comment)) ""))
			  (string-search
			   url (or (cdr (assoc "author_url" comment)) "")))
		 return t)
	(message "Pingback already exists")
      (ewp-make-pingback post-id url address))))

(defun ewp-new-comment (blog-xmlrpc user-name password blog-id post-id
				    data &optional comment-parent)
  "Edits an existing comment."
  (xml-rpc-xml-to-response
   (xml-rpc-request
    blog-xmlrpc
    `((methodCall
       nil
       (methodName nil "wp.newComment")
       (params
	nil
        (param nil (value nil (string nil ,blog-id)))
        (param nil (value nil (string nil ,user-name)))
        (param nil (value nil (string nil ,password)))
        (param nil (value nil (string nil ,post-id)))
        (param
	 nil
	 (value
	  nil
          (struct
           nil
           (member nil
                   (name nil "comment_parent")
                   (value nil ,comment-parent))
           (member nil
                   (name nil "content")
                   (value nil ,(cdr (assoc "content" data))))
           (member nil
                   (name nil "author")
                   (value nil ,(cdr (assoc "author" data))))
           (member nil
                   (name nil "author_url")
                   (value nil ,(cdr (assoc "author_url" data))))
           (member nil
                   (name nil "author_email")
                   (value nil ,(cdr (assoc "author_email" data))))
           (member nil
                   (name nil "type")
                   (value nil ,(or (cdr (assoc "type" data))
				   "comment"))))))))))))

(defun ewp-call (func address &rest args)
  (let ((auth (ewp-auth address)))
    (apply func
	   (ewp-xmlrpc-url address)
	   (cl-getf auth :user) (funcall (cl-getf auth :secret))
	   (format "%s" ewp-blog-id)
	   args)))

(defun ewp-dired-copy-as-kill (files &optional direct)
  "Copy the marked images to the kill ring.
If DIRECT (interactively, the prefix), refer directly to the file
names instead of the file contents.

This works in both Dired and image-triage buffers."
  (interactive (list (if (eq major-mode 'dired-mode)
			 (dired-get-marked-files)
		       (image-triage-marked-files))
		      current-prefix-arg)
	       dired-mode image-triage-list-mode)
  (with-temp-buffer
    (dolist (file files)
      (if direct
	  (ewp-insert-image-data file t)
	(ewp-insert-image-data
	 (with-temp-buffer
	   (set-buffer-multibyte nil)
	   (insert-file-contents-literally file)
	   (buffer-string))))
      (insert "\n\n\n\n"))
    (copy-region-as-kill (point-min) (point-max))
    (message "Copied %s image%s to the kill ring"
	     (length files) (if (= (length files) 1)
				""
			      "s"))))

(defun ewp-dired-upload-media (files)
  "Upload media files to Wordpress.
This works in both Dired and image-triage buffers."
  (interactive (list (if (eq major-mode 'dired-mode)
			 (dired-get-marked-files)
		       (image-triage-marked-files)))
	       dired-mode image-triage-list-mode)
  (let ((address
	 (if (> (length ewp-blog-addresses) 1)
	     (completing-read "Upload to blog: " ewp-blog-addresses nil t)
	   (car ewp-blog-addresses)))
	(results nil))
    (dolist (file files)
      (push (ewp-upload-file address file) results))
    (message "Uploaded %s file%s to %s (copied to clipboard)"
	     (length files)
	     (if (= (length files) 1)
		 ""
	       "s")
	     address)
    (with-temp-buffer
      (dolist (result (reverse results))
	(insert (cdr (assoc "url" result)) "\n"))
      (delete-char -1)
      (copy-region-as-kill (point-min) (point-max)))))

(defun ewp-toggle-media-mark ()
  "Toggle the mark on the media under point."
  (interactive nil ewp-list-media-mode)
  (let* ((data (get-text-property (point) 'vtable-object))
	 (id (cdr (assoc "attachment_id" data))))
    (unless data
      (error "No media under point"))
    (if (ewp-find-mark id)
	(setq ewp-marks (delq (ewp-find-mark id) ewp-marks))
      (push data ewp-marks))
    (vtable-update-object (vtable-current-table)
			  data data)))

(defun ewp-remove-media-marks ()
  "Remove the mark from all media items."
  (interactive nil ewp-list-media-mode)
  (save-excursion
    (dolist (elem (copy-sequence ewp-marks))
      (when (ewp--goto-media (cdr (assoc "attachment_id" elem)))
	(ewp-toggle-media-mark)))))

(defun ewp--goto-media (id)
  (let ((point (point)))
    (goto-char (point-min))
    (if (cl-loop while (not (eobp))
		 for current-id = (cdr (assoc "attachment_id"
					      (vtable-current-object)))
		 when (equal current-id id)
		 return t
		 do (forward-line 1))
	t
      (goto-char point)
      nil)))
    
(defun ewp-find-mark (id)
  (cl-loop for elem in ewp-marks
	   when (equal (cdr (assoc "attachment_id" elem)) id)
	   return elem))

(defun ewp-float-image (&optional right)
  "Float the image under point to the left (and make it smaller visually).
If given a prefix, float to the right instead."
  (interactive "P" ewp-edit-mode)
  (beginning-of-line)
  (let ((image (get-text-property (point) 'display))
	(start (point)))
    (unless image
      (error "No image under point to float"))
    (insert (format "<p style=\"clear: both;\"><p class=\"%s-img\">"
		    (if right "right" "left")))
    (put-text-property start (point)
		       'display (if right "⇢" "⇠")))
  (message "Floating image to the %s" (if right "right" "left")))

(defun ewp-fix-aspect-ratio ()
  "Fix the aspect ratio of the image under point."
  (interactive nil ewp-edit-mode)
  (let ((image (get-text-property (point) 'display))
	new-data)
    (when (or (not image)
	      (not (consp image))
	      (not (eq (car image) 'image)))
      (error "No image under point"))
    (let* ((data (ewp--image-data image))
	   (inhibit-read-only t))
      (when (null data)
	(with-temp-buffer
	  (set-buffer-multibyte nil)
	  (insert-file-contents-literally (ewp--image-file image))
	  (setq data (buffer-string))))
      (with-temp-buffer
	(set-buffer-multibyte nil)
	(insert data)
	(call-process-region (point-min) (point-max)
			     "convert" t (current-buffer) nil
			     "-resize" "650x503!"
			     (format "%s:-" (car (last (split-string
							(ewp-content-type data)
							"/"))))
			     "jpg:-")
	(setq new-data (buffer-string)))
      (delete-region (line-beginning-position) (line-end-position))
      (ewp-insert-image-data new-data))))

(defun ewp-extend-image ()
  "Make the image under point taller."
  (interactive nil ewp-edit-mode)
  (let ((image (get-text-property (point) 'display))
	new-data)
    (when (or (not image)
	      (not (consp image))
	      (not (eq (car image) 'image)))
      (error "No image under point"))
    (let ((data (ewp--image-data image))
	  (inhibit-read-only t))
      (when (null data)
	(with-temp-buffer
	  (set-buffer-multibyte nil)
	  (insert-file-contents-literally (ewp--image-file image))
	  (setq data (buffer-string))))
      (with-temp-buffer
	(set-buffer-multibyte nil)
	(insert data)
	;; Border above.
	(call-process-region
	 (point-min) (point-max)
	 "convert" t (current-buffer) nil
	 "-gravity" "north" "-background" 
	 (image-crop--pick-color (/ (car (ewp-image-size image)) 2) 0)
	 "-splice" "0x100"
	 (format "%s:-" (car (last (split-string
				    (ewp-content-type data)
				    "/"))))
	 "jpg:-")
	;; Border below.
	(call-process-region
	 (point-min) (point-max)
	 "convert" t (current-buffer) nil
	 "-gravity" "south" "-background" 
	 (image-crop--pick-color (+ 2 (/ (car (ewp-image-size image)) 2))
				 (1- (cdr (ewp-image-size image))))
	 "-splice" "0x100"
	 (format "%s:-" (car (last (split-string
				    (ewp-content-type data)
				    "/"))))
	 "jpg:-")
	(setq new-data (buffer-string)))
      (delete-region (line-beginning-position) (line-end-position))
      (ewp-insert-image-data new-data))))

(defun ewp-save-image (filename)
  "Save the image under point."
  (interactive "FFilename: " ewp-edit-mode)
  (let ((image (get-text-property (point) 'display)))
    (when (or (not image)
	      (not (consp image))
	      (not (eq (car image) 'image)))
      (error "No image under point"))
    (let* ((data (ewp--image-data image))
	   (inhibit-read-only t))
      (when (null data)
	(with-temp-buffer
	  (set-buffer-multibyte nil)
	  (insert-file-contents-literally (ewp--image-file image))
	  (setq data (buffer-string))))
      (with-temp-buffer
	(set-buffer-multibyte nil)
	(insert data)
	(write-region (point-min) (point-max) filename))
      (delete-region (line-beginning-position) (line-end-position 2)))))

(defun ewp-delete-post (blog-xmlrpc user-name password blog-id post-id)
  "Delete an entry from the weblog system.  Uses wp.deletePost."
  (xml-rpc-method-call blog-xmlrpc
                       "wp.deletePost"
                       blog-id user-name password post-id))

(defun ewp-trash-post ()
  "Trash (i.e., delete) the post under point."
  (interactive nil ewp-list-mode)
  (let ((data (get-text-property (point) 'vtable-object))
	(inhibit-read-only t))
    (unless data
      (error "No post under point"))
    (when (yes-or-no-p "Really delete this post? ")
      (let ((all-data (ewp--get-post ewp-address
					(cdr (assoc "post_id" data)))))
	(put-text-property (line-beginning-position)
			   (line-end-position)
			   'all-data all-data)
	(let ((result (ewp-call 'ewp-delete-post ewp-address
				(cdr (assoc "post_id" data)))))
	  (if (not (eq result t))
	      (message "Got an error: %s" result)
	    (message "Post deleted")
	    (push (buffer-substring (line-beginning-position)
				    (save-excursion
				      (forward-line 1) (point)))
		  ewp-deleted-posts)
	    (delete-region (line-beginning-position)
			   (save-excursion
			     (forward-line 1) (point)))))))))

(defun ewp-undelete-post ()
  "Ressurrect the previously deleted post."
  (interactive nil ewp-list-mode)
  (unless ewp-deleted-posts
    (error "No deleted posts in the undo queue"))
  (let* ((line (pop ewp-deleted-posts))
	 (data (get-text-property 1 'all-data line))
	 (inhibit-read-only t)
	 (auth (ewp-auth ewp-address))
	 (result
	  (ewp-blog-post
	   nil (ewp-get "post_id" data)
	   (ewp-xmlrpc-url ewp-address)
	   (cl-getf auth :user)
	   (funcall (cl-getf auth :secret))
	   ewp-blog-id data nil)))
    (if (not (eq result t))
	(message "Error: %s" result)
      (beginning-of-line)
      (insert line))))

(defun ewp-set-image-width (width)
  "Set the width of the image under point."
  (interactive "nImage width: " ewp-edit-mode)
  (let ((image (get-text-property (point) 'display)))
    (when (or (not image)
	      (not (consp image))
	      (not (eq (car image) 'image)))
      (error "No image under point"))
    (setf (cl-getf (cdr image) :width) width)))

(defun ewp-get-post-data (address &optional category max)
  (cl-loop for elem in
	   (cl-loop for offset from 0 upto (or max 10000) by 100
		    for posts = (ewp-call
				 'ewp-get-posts address (or max 100) offset nil
				 ["post_title" "post_date" "post_status"
				  "terms" "link" "post_name" "post_content"])
		    while posts
		    append posts)
	   when (or (null category)
		    (member category (ewp--categories elem)))
	   collect elem))

(defun ewp-toggle-thumbnail ()
  "Toggle whether the image under point is the thumbnail for the post."
  (interactive nil ewp-edit-mode)
  (let ((image (get-text-property (point) 'display))
	match status)
    (when (or (not image)
	      (not (consp image))
	      (not (eq (car image) 'image)))
      (error "No image under point"))
    (if (setq status (get-text-property (point) 'ewp-thumbnail))
	(put-text-property (point) (1+ (point)) 'ewp-thumbnail nil)
      (save-excursion
	(while (setq match (text-property-search-forward 'ewp-thumbnail))
	  (put-text-property (prop-match-beginning match)
			     (prop-match-end match)
			     'ewp-thumbnail nil)))
      (put-text-property (point) (1+ (point)) 'ewp-thumbnail t))
    (message "Made image under point %s" (if status "not the thumbnail"
					   "the thumbnail"))))

(defun ewp-reupload-images ()
  (goto-char (point-min))
  (while (re-search-forward "<img [^>\n]+>" nil t)
    (let* ((address ewp-address)
	   (start (match-beginning 0))
	   (end (match-end 0))
	   (dom (nth 2 (nth 2 (libxml-parse-html-region start end))))
	   (url (dom-attr dom 'src))
	   (class (dom-attr dom 'class)))
      ;; Do just PNGs and JPGs -- animated GIFs and the like probably
      ;; don't need this treatment.
      (when (and url
		 (string-match (format "\\`https://%s/wp-content/uploads/\\([0-9][0-9][0-9][0-9]/[0-9][0-9]\\)/\\(.*?\\(jpe?g\\|png\\)\\)\\(\\'\\|[?]\\)"
				       address)
			       url))
	(let ((date (match-string 1 url))
	      (file (match-string 2 url))
	      result)
	  (message "Fetching %s..." url)
	  (with-current-buffer (url-retrieve-synchronously url t)
	    (goto-char (point-min))
	    (when (re-search-forward "\n\n" nil t)
	      (base64-encode-region (point) (point-max))
	      (message "Uploading %s..." url)
	      (setq result
		    (ewp--upload-file
		     address file
		     (mailcap-file-name-to-mime-type file)
		     (buffer-substring (point) (point-max))
		     date)))
	    (kill-buffer (current-buffer)))
	  (when result
	    (let ((new-id (format "wp-image-%s" (cdr (assoc "id" result)))))
	      (goto-char start)
	      (delete-region start end)
	      ;; In normal Wordpress, the URL will change here, but if
	      ;; you're using this, you should alter Wordpress to
	      ;; overwrite the media file here.
	      (dom-set-attribute dom 'src (cdr (assoc "url" result)))
	      (dom-set-attribute
	       dom 'class
	       (cond
		;; Change the old ID.
		((and class
		      (string-match "wp-image-\\([0-9]+\\)" class))
		 (replace-regexp-in-string "wp-image-\\([0-9]+\\)"
					   new-id class))
		(class
		 (concat class " " new-id))
		(t
		 new-id)))
	      ;; Insert the new data.
	      (dom-print dom))))))))

(defun ewp-reupload-article (times)
  (dotimes (_ times)
    (let ((point (point))
	  (buffer (current-buffer)))
      (ewp-select-post)
      (ewp-reupload-images)
      (ewp-update-post)
      (set-buffer buffer)
      (goto-char point)
      (forward-line -1)
      (set-window-point (selected-window) (point)))))

(defun ewp-edit-url (url)
  "Parse URL and try to find the correct blog and post to edit."
  (interactive "sEdit URL: ")
  (let ((parsed (url-generic-parse-url url)))
    (unless (member (url-host parsed) ewp-blog-addresses)
      (error "Can't find %s in `ewp-blog-addresses'" (url-host parsed)))
    (with-current-buffer (url-retrieve-synchronously url)
      (goto-char (point-min))
      (unless (re-search-forward "<body.*postid-\\([0-9]+\\)" nil t)
	(kill-buffer (current-buffer))
	(error "Couldn't find the blog post id"))
      (let ((id (match-string 1)))
	(kill-buffer (current-buffer))
	(ewp-select-post (url-host parsed) id)))))

(defun ewp-composite-image (logo size-ratio placement &optional callback)
  "Composite LOGO (a file) on top of the image under point.
SIZE-RATIO should be a floating point number smaller than 1.

PLACEMENT should be a function that returns x/y coordinates.
It's called with four parameters: width/height of the image, and
width/height of the logo.

If given, CALLBACK should be a function that will be called with
the SVG object and width/height of the SVG, and should return an
SVG object (possibly the same)."
  (let ((image (get-text-property (point) 'display))
	lpos)
    (when (or (not image)
	      (not (consp image))
	      (not (eq (car image) 'image)))
      (error "No image under point"))
    (setq image (copy-sequence image))
    (setf (plist-get (cdr image) :max-height) nil)
    (setf (plist-get (cdr image) :max-width) nil)
    (setf (plist-get (cdr image) :scale) nil)
    (let* ((data (ewp--image-data image))
	   (type (cond
		  ((cl-getf (cdr image) :format)
		   (format "%s" (cl-getf (cdr image) :format)))
		  (data
		   (ewp-content-type data))))
	   svg logo-type logo-size lwidth lheight size)
      (with-temp-buffer
	(set-buffer-multibyte nil)
	(if (null data)
	    (insert-file-contents-literally (ewp--image-file image))
	  (insert data))
	(let ((ewp-exif-rotate nil))
	  (ewp-possibly-rotate-buffer image))
	(setq data (buffer-string))
	(setq type (ewp-content-type data)))
      (setq size (image-size (create-image data nil t :scale 1) t))
      (setq svg
	    (svg-create (car size) (cdr size)
			:xmlns:xlink "http://www.w3.org/1999/xlink"
			:stroke-width 5))
      (svg-embed svg data type t
		 :width (car size)
		 :height (cdr size))
      (svg-embed svg
		 (with-temp-buffer
		   (insert-file-contents-literally logo)
		   (setq logo-type (ewp-content-type data))
		   (setq logo-size (image-size
				    (create-image logo nil nil
						  :scale 1)
				    t))
		   (buffer-string))
		 logo-type t
		 :width (setq lwidth (* (car size) size-ratio))
		 :height (setq lheight
			       (* (/ lwidth (float (car logo-size)))
				  (cdr logo-size)))
		 :x (progn
		      (setq lpos (funcall placement
					  (car size) (cdr size)
					  lwidth lheight))
		      (car lpos))
		 :y (cdr lpos))
      (when callback
	(setq svg (funcall callback svg (car size) (cdr size))))
      (delete-region (line-beginning-position)
		     (line-end-position))
      (ewp-insert-image-data
       (with-temp-buffer
	 (set-buffer-multibyte nil)
	 (svg-print svg)
	 (write-region (point-min) (point-max) "/tmp/ewp.svg")
	 (erase-buffer)
	 (call-process "convert" nil nil nil
		       "/tmp/ewp.svg" "/tmp/ewp.jpg")
	 (insert-file-contents-literally "/tmp/ewp.jpg")
	 (delete-file "/tmp/ewp.jpg")
	 (delete-file "/tmp/ewp.svg")
	 (buffer-string))))))

(defun ewp-get (key alist)
  (cdr (assoc key alist)))

(defun ewp-trim-image (fuzz)
  "Trim (i.e., remove black borders) the image under point.
FUZZ (the numerical prefix) says how much fuzz to apply."
  (interactive "p" ewp-edit-mode)
  (let ((image (get-text-property (point) 'display))
	new-data)
    (when (or (not image)
	      (not (consp image))
	      (not (eq (car image) 'image)))
      (error "No image under point"))
    (let* ((data (ewp--image-data image))
	   (inhibit-read-only t))
      (when (null data)
	(with-temp-buffer
	  (set-buffer-multibyte nil)
	  (insert-file-contents-literally (ewp--image-file image))
	  (setq data (buffer-string))))
      (with-temp-buffer
	(set-buffer-multibyte nil)
	(insert data)
	(call-process-region (point-min) (point-max)
			     "convert" t (current-buffer) nil
			     "-trim" "+repage"
			     "-fuzz" (format "%d%%" fuzz)
			     (format "%s:-" (car (last (split-string
							(ewp-content-type data)
							"/"))))
			     "jpg:-")
	(setq new-data (buffer-string)))
      (delete-region (line-beginning-position) (line-end-position))
      (ewp-insert-image-data new-data))))

(defun ewp-scale-image (width)
  "Resize the image under point to have a width of WIDTH."
  (interactive "nNew width: " ewp-edit-mode)
  (let ((image (get-text-property (point) 'display))
	new-data)
    (when (or (not image)
	      (not (consp image))
	      (not (eq (car image) 'image)))
      (user-error "No image under point"))
    (let* ((data (ewp--image-data image))
	   (inhibit-read-only t))
      (when (null data)
	(with-temp-buffer
	  (set-buffer-multibyte nil)
	  (insert-file-contents-literally (ewp--image-file image))
	  (setq data (buffer-string))))
      (with-temp-buffer
	(set-buffer-multibyte nil)
	(insert data)
	(call-process-region (point-min) (point-max)
			     "convert" t (current-buffer) nil
			     "-resize" (format "%dx" width)
			     (format "%s:-" (car (last (split-string
							(ewp-content-type data)
							"/"))))
			     "jpg:-")
	(setq new-data (buffer-string)))
      (delete-region (line-beginning-position) (line-end-position))
      (ewp-insert-image-data new-data))))

(defun ewp-copy-title-and-url ()
  "Copy the title and the URL of the post under point."
  (interactive nil ewp-list-mode)
  (let ((data (get-text-property (point) 'vtable-object)))
    (unless data
      (error "No post under point"))
    (let* ((link (cdr (assoc "link" data)))
	   (date (caddr (assoc "post_date" data)))
	   (url
	    (if (not (string-match "/[?]p=" link))
		;; This is not a draft to be published in the future.
		(replace-regexp-in-string "^http:" "https:" link)
	      (let ((parse (url-generic-parse-url link)))
		(format "https://%s/%s/%s/" (url-host parse)
			(format-time-string "%Y/%m/%d" date)
			(cdr (assoc "post_name" data))))))
	   (string (concat (cdr (assoc "post_title" data))
			   "\n\n"
			   url)))
      (kill-new string)
      (message "Copied %S" string))))

(defun ewp-image-cut (&optional color)
  "Wrapper for `image-cut'."
  (interactive (list (and current-prefix-arg (read-color "Use color: ")))
	       ewp-edit-mode)
  (ewp-image-crop
   (cond
    ((not color)
     image-cut-color)
    ((equal color "")
     'pick)
    (t
     (setq image-cut-color color)))))

(defun ewp-image-crop (&optional cut)
  "Wrapper for `image-crop'."
  (interactive nil ewp-image-mode)
  ;; Swap back the original image file if we're displaying a smaller
  ;; resized one.
  (when-let ((image (get-text-property (point) 'display)))
    (when (and (consp image)
	       (eq (car image) 'image))
      (when-let ((file (and (not (plist-get (cdr image) :original-datap))
			    (plist-get (cdr image) :original-file))))
	(if (plist-get (cdr image) :file)
	    (plist-put (cdr image) :file file)
	  (plist-put (cdr image) :data
		     (with-temp-buffer
		       (set-buffer-multibyte nil)
		       (insert-file-contents-literally file)
		       (buffer-string)))))
      (when-let ((data (and (plist-get (cdr image) :data)
			    (plist-get (cdr image) :original-datap)
			    (plist-get (cdr image) :original-file))))
	(plist-put (cdr image) :data data))))
  (image-crop cut))

(defun ewp--image-file-at-point ()
  (let ((image (get-text-property (point) 'display)))
    (and (consp image)
	 (eq (car image) 'image)
	 (or (ewp--image-file image)
	     (when-let ((data (ewp--image-data image)))
	       (with-temp-buffer
		 (set-buffer-multibyte nil)
		 (insert data)
		 (let ((name 
			(ewp--temp-name
			 "edit"
			 (format ".%s" (plist-get (cdr image) :type)))))
		   (write-region (point-min) (point-max)
				 name nil 'silent)
		   name)))))))

(defun ewp-image-view ()
  "View the image under point with an external viewer."
  (interactive nil ewp-edit-mode)
  (let ((file (ewp--image-file-at-point)))
    (unless file
      (user-error "No image with a file under point"))
    (start-process "feh" nil "feh" "-ZF" file)))

(defun ewp-image-gimp ()
  "Edit the image under point with Gimp.
After Gimp exits, the image under point will be updated to the
overwritten temporary file from Gimp (so choose \"overwrite\" in
Gimp, and then exit when done)."
  (interactive nil ewp-edit-mode)
  (let ((file (ewp--image-file-at-point))
	(start (set-marker (make-marker) (pos-bol)))
	(end (set-marker (make-marker) (pos-bol 2))))
    (unless file
      (user-error "No image with a file under point"))
    (set-process-sentinel
     (start-process "gimp" nil "gimp" file)
     (lambda (_ change)
       (when (string-match-p "finished" change)
	 (delete-region start end)
	 (ewp-insert-image-data file t)
	 (insert "\n"))))))

(defun ewp-rotate-all-images ()
  "Rotate all images 270 degrees."
  (interactive nil ewp-edit-mode)
  (while-let ((match (text-property-search-forward
		      'display nil (lambda (_ prop)
				     (and (consp prop)
					  (eq (car prop) 'image))))))
    (setf (image-property (prop-match-value match) :rotation)
	  (float 270))))

(defvar ewp-watch-directory-rescale nil
  "Size to rescale images to when inserting.
This should be a string like \"2048x\".")
  
(defvar ewp-watch-directory-trim-fuzz "4%"
  "Fuzz to use when trimming images.")

(defun ewp-watch-directory (directory &optional match no-ignore-existing
				      separator trim)
  "Watch DIRECTORY for new files and insert them in the buffer when they appear.
If MATCH, insert the files that match this name.  Defaults to .JPG.

If NO-IGNORE-EXISTING, don't ignore existing files in DIRECTORY.

If SEPARATOR, it should be a string to insert after inserting an image.

If TRIM, automatically crop images.  This is useful for
screenshots from TV, for instance."
  (interactive "DDirectory to watch: " ewp-edit-mode)
  (let* ((data (make-vector 1 nil))
	 (files (if no-ignore-existing
		    nil
		  (directory-files directory t)))
	 (buffer (current-buffer))
	 desc)
    (setf (elt data 0) files)
    ;; Handle initial files, if requested.
    (when no-ignore-existing
      (dolist (file (directory-files directory t match))
	(ewp--watch-directory
	 file data files directory buffer match
	 separator trim)))
    (setq desc (file-notify-add-watch
		directory '(change attribute-change)
		(lambda (event)
		  (cond
		   ((eq (cadr event) 'stopped)
		    nil)
		   ((not (buffer-live-p buffer))
		    ;; Cancel ourself if the buffer is killed.
		    (file-notify-rm-watch (car event)))
		   ((memq (cadr event) '(created changed renamed))
		    (ewp--watch-directory
		     ;; rsync (for instance) will first write a file
		     ;; to ...foo.jpg.bQlBGy and then rename to
		     ;; ...foo.jpg.  In that case, the file name is in
		     ;; the last element.
		     (if (eq (cadr event) 'renamed)
			 (nth 3 event)
		       (nth 2 event))
		     data files directory buffer match
		     separator trim))))))
    (push desc ewp--notification-descriptors)
    desc))

(defun ewp--watch-directory (file data orig-files directory buffer match
				  separator trim)
  (let ((files (elt data 0))
	new)
    (when (and (not (member file files))
	       (string-match (or match "[.][Jj][Pp][Gg]\\'")
			     (file-name-nondirectory file))
	       (plusp (file-attribute-size (file-attributes file)))
	       (ewp--file-complete-p file))
      (when (or ewp-watch-directory-rescale trim)
	(let ((crop (and trim
			 (ewp--find-crop
			  buffer directory (or match "[.][Jj][Pp][Gg]\\'")
			  orig-files))))
	  (setq new (ewp--unique-name file))
	  (apply
	   #'call-process
	   `("convert" nil nil nil
	     ,@(if ewp-watch-directory-rescale
		   `("-scale" ,ewp-watch-directory-rescale))
	     ,@(if trim
		   (if crop
		       ;; If we have a crop factor, use it.
		       (list "-crop"
			     (apply #'format "%dx%d+%d+%d" crop))
		     ;; If not, auto-fuzz.
		     (list "-trim" "-fuzz"
			   ewp-watch-directory-trim-fuzz)))
	     ,file ,new)))
	(push file files)
	(setq file new)
	(push new ewp--deletable-files))
      (with-current-buffer buffer
	(save-excursion
	  (goto-char (point-max))
	  ;; If we're just after an image, leave
	  ;; several empty lines (to type in).  If not,
	  ;; just one empty line.
	  (if (save-excursion
		(and (re-search-backward "^[^\n]" nil t)
		     (looking-at "<img")))
	      (ensure-empty-lines 3)
	    (ensure-empty-lines 1))
	  (ewp-insert-image-data file t)
	  (insert "\n\n\n")
	  (when separator
	    (insert separator))))
      ;; Keep track of the inserted files.
      (push file files)
      (setf (elt data 0) files))))

(defun ewp--file-complete-p (file)
  "Say whether FILE has been completely written to file."
  (with-temp-buffer
    (call-process "jpeginfo" nil t nil "-c" file)
    (goto-char (point-min))
    (re-search-forward " OK *$" nil t)))

(defvar-local ewp--crop-factor nil)

(defun ewp--find-crop (buffer dir match &optional ignore-files)
  "Find a crop factor based on the files in DIR matching MATCH."
  (with-current-buffer buffer
    (or ewp--crop-factor
	(when-let* ((files (seq-take (reverse
				      (seq-difference
				       (directory-files dir t match)
				       ignore-files))
				     10))
		    (crop (meme--find-crop-1 files)))
	  ;; If we have a reasonable number of files, then cache the
	  ;; results so that things are less slow.
	  (when (> (length files) 9)
	    (setq-local ewp--crop-factor crop))
	  crop))))

(defun meme--find-crop-1 (files)
  (let ((crops nil))
    (dolist (file files)
      (with-temp-buffer
	(call-process
	 "convert" nil '(t nil) nil
	 "-trim" "-fuzz" ewp-watch-directory-trim-fuzz
	 file "json:-")
	(goto-char (point-min))
	(let ((json (plist-get (elt (json-parse-buffer :object-type 'plist) 0)
			       :image)))
	  (push (list (plist-get (plist-get json :geometry) :width)
		      (plist-get (plist-get json :geometry) :height)
		      (plist-get (plist-get json :pageGeometry) :x)
		      (plist-get (plist-get json :pageGeometry) :y))
		crops))))
    ;; We now have a number of crops -- pick the most likely
    ;; one.  Sort by width first.
    (setq crops (sort crops
		      (lambda (c1 c2)
			(< (car c1) (car c2)))))
    ;; Pick the ones with the median size.
    (let* ((m (nth (/ (length crops) 2) crops))
	   (median (* (car m) (cadr m))))
      (setq crops (seq-filter (lambda (c)
				(= (* (car c) (cadr c)) median))
			      crops)))
    ;; Pick the median offset.
    (setq crops (sort crops
		      (lambda (c1 c2)
			(< (nth 2 c1) (nth 2 c2)))))
    (nth (/ (length crops) 2) crops)))

(defun ewp--uniqify-file-name (file)
  (let ((num 2))
    (while (file-exists-p file)
      (setq file (replace-regexp-in-string "\\(-[0-9]+\\)?[.]"
					   (format "-%d." num) file))
      (cl-incf num)))
  file)

(defun ewp--unique-name (&rest bits)
  (let* ((dir "/tmp/ewp/")
	 (file (string-join bits)))
    (unless (file-exists-p dir)
      (make-directory dir))
    (ewp--uniqify-file-name (expand-file-name file dir))))

(defun ewp--temp-name (prefix &rest bits)
  (let* ((dir "/tmp/ewp/")
	 (file (apply #'concat
		      (make-temp-name (expand-file-name prefix dir))
		      bits)))
    (unless (file-exists-p dir)
      (make-directory dir))
    (expand-file-name file dir)))

(defun ewp-rescale-video (file width)
  "Rescale FILE and convert into mp4."
  (interactive "fVideo file: \nnWidth (in pixels): " ewp-edit-mode)
  (let ((output (ewp--temp-name "video-" ".mp4")))
    (call-process "ffmpeg" nil (get-buffer-create "*video convert*") nil
		  "-i" (expand-file-name file)
		  "-vf" (format "scale=%d:-1" width)
		  "-vf" "pad=ceil(iw/2)*2:ceil(ih/2)*2"
		  output)
    output))

(defun ewp-time-trim-video (file seconds &optional end)
  "Trim SECONDS seconds from the start of FILE and convert into mp4.
If END, trim from the end instead."
  (interactive "fVideo file: \nnTrim seconds: \nP" ewp-edit-mode)
  (let ((output (ewp--temp-name "video-" ".mp4")))
    (if (not end)
	;; Chop of the first few seconds.
	(call-process "ffmpeg" nil nil nil
		      "-i" (expand-file-name file)
		      "-ss" (format "00:%02d:%02d"
				    (/ seconds 60)
				    (mod seconds 60))
		      output)
      (with-temp-buffer
	;; First find the duration of the file.
	(call-process "ffprobe" nil t nil
		      "-i" (expand-file-name file)
		      "-v" "error"
		      "-show_entries"
		      "format=duration"
		      "-output_format" "json")
	(goto-char (point-min))
	(let ((duration
	       (string-to-number
		(plist-get (plist-get (json-parse-buffer :object-type 'plist)
				      :format)
			   :duration))))
	  ;; Then chop off the end.
	  (call-process "ffmpeg" nil nil nil
			"-i" (expand-file-name file)
			"-t" (format "%.2f" (- duration seconds))
			output))))
    (ewp-insert-video-file output)))

(defun ewp-trim-video ()
  "Trim and crop the video under point.
This uses the external `ewp-trim-video-command' program to do the
edit."
  (interactive nil ewp-edit-mode)
  (let ((video (dom-attr (dom-by-tag (libxml-parse-html-region
				      (pos-bol) (pos-eol))
				     'source)
			 'src)))
    (unless video
      (user-error "No video under point"))
    (when (or (not ewp-trim-video-command)
	      (not (file-exists-p ewp-trim-video-command)))
      (user-error "Put a video editor in `ewp-trim-video-command'"))
    (let ((url (url-generic-parse-url video))
	  (buffer (current-buffer))
	  (point (set-marker (make-marker) (point)))
	  file)
      (if (equal (url-type url) "file")
	  (ewp--trim-video (url-filename url) buffer point)
	;; We have to download the video first.
	(setq file (concat "/tmp/ewp/"
			   (file-name-nondirectory (url-filename url))))
	(unless (file-exists-p "/tmp/ewp/")
	  (make-directory "/tmp/ewp/"))
	(url-retrieve
	 video
	 (lambda (_)
	   (unwind-protect
	       (progn
		 (goto-char (point-min))
		 (if (not (search-forward "\n\n" nil t))
		     (user-error "Unable to download %s" video)
		   (write-region (point) (point-max) file nil 'silent)
		   (ewp--trim-video file buffer point)))
	     (kill-buffer (current-buffer)))))))))

(defun ewp--trim-video (file buffer point)
  "Start editing FILE in an external program.
Afterwards, update the <video> element in BUFFER near POINT."
  (let ((output-file (ewp--temp-name
		      "video-" (concat "." (file-name-extension file)))))
    (make-process
     :name "vtrim"
     :command (list ewp-trim-video-command file output-file)
     :sentinel
     (lambda (&rest _)
       (if (not (file-exists-p output-file))
	   ;; The user hit `C-c' or something in the editor.
	   (message "Trimming/cropping edit aborted")
	 ;; Update the <video> element with the new file name.
	 (when (buffer-live-p buffer)
	   (with-current-buffer buffer
	     (save-excursion
	       (goto-char point)
	       (beginning-of-line)
	       (when (re-search-forward "<source.*src=\"\\([^\"]+\\)\""
					(pos-eol) t)
		 (replace-match (concat "file://" output-file)
				nil t nil 1)
		 (message "Updated <video> element"))))))))))

(defun ewp-concatenate-images ()
  "Concatenate the images after point."
  (interactive)
  (let ((cfiles (ewp--image-files-in-buffer)))
    (let* ((size (ewp-image-size (car cfiles)))
	   (ratio (/ (float (car size)) (cdr size)))
	   (ffiles (list (pop cfiles))))
      ;; We want to crop all the files to have the same form factor as
      ;; the first one.
      (cl-dolist (file cfiles)
	(let* ((tsize (ewp-image-size file))
	       (tratio (/ (float (car tsize)) (cdr tsize)))
	       (ofile (ewp--unique-name "ratio.png")))
	  (if (> ratio tratio)
	      (call-process
	       "convert" nil nil nil
	       "-crop" (format "%dx%d+0+%d"
			       (car tsize)
			       (* (car tsize) ratio)
			       (/ (- (cdr tsize) (* (car tsize) ratio)) 2))
	       "-resize" (format "%dx" (car size))
	       file ofile)
	    (call-process
	     "convert" nil nil nil
	     "-crop" (format "%dx%d+%d+0"
			     (* (cdr tsize) ratio)
			     (/ (- (car tsize) (* (cdr tsize) ratio)) 2)
			     (cdr tsize))
	     "-resize" (format "%dx" (car size))
	     file ofile))
	  (push ofile ffiles)
	  (push ofile ewp--deletable-files)))
      ;; We now have all the files in the same size.
      (let ((result (ewp--unique-name "ewp.jpg")))
	(push result ewp--deletable-files)
	(apply #'call-process
	       `("convert" nil nil nil
		 "+append" ,@(nreverse ffiles) ,result))
	(goto-char (point-max))
	(let ((point (point)))
	  (ensure-empty-lines 1)
	  (ewp-insert-img result)
	  (goto-char point))))))

(defun ewp--image-files-in-buffer ()
  (let (cfiles)
    (save-excursion
      (while (re-search-forward "\\(<img.*?src=\"\\)" nil t)
	(let* ((start (match-beginning 1))
	       (file (buffer-substring-no-properties
		      (point) (progn
				(re-search-forward "\".*?>" nil t)
				(match-beginning 0))))
	       (type (and (string-match "^[a-z]+:" file)
			  (substring file 0 (1- (match-end 0)))))
	       (image (get-text-property start 'display))
	       cfile)
	  (with-temp-buffer
	    (set-buffer-multibyte nil)
	    (cond
	     ;; Local file.
	     ((null type)
	      (insert-file-contents-literally file))
	     ;; file: file.
	     ((equal type "file")
	      (insert-file-contents-literally (substring file 5)))
	     ;; data: URL where the image is in the src bit.
	     ((and (equal type "data")
		   (string-match "^data:\\([^;]+\\);base64," file))
	      (insert (substring-no-properties file))
	      (goto-char (point-min))
	      (search-forward ",")
	      (delete-region (point-min) (point))
	      (base64-decode-region (point-min) (point-max)))
	     ;; We have a normal <img src="http..."> image.
	     (t
	      (insert (ewp--image-data image))))
	    (ewp-possibly-rotate-buffer image)
	    (setq cfile
		  (ewp--unique-name
		   "concat."
		   (car (last (split-string (ewp-content-type (buffer-string))
					    "/")))))
	    (write-region (point-min) (point-max) cfile nil 'silent))
	  (push cfile cfiles)
	  (push cfile ewp--deletable-files))))
    (nreverse cfiles)))

(defun ewp-concatenate-images-same-size ()
  "Concatenate the images (of the same size) after point."
  (interactive nil ewp-edit-mode)
  (let ((cfiles (ewp--image-files-in-buffer)))
    ;; Now we have all the image files.
    (let ((result (ewp--unique-name "ewp.jpg")))
      (push result ewp--deletable-files)
      (apply #'call-process
	     `("convert" nil nil nil "+append" ,@cfiles ,result))
      (goto-char (point-max))
      (let ((point (point)))
	(ensure-empty-lines 1)
	(ewp-insert-img result)
	(goto-char point)))))

(defun ewp-concatenate-images-vertical-same-size ()
  "Concatenate the images (of the same size) vertically after point."
  (interactive nil ewp-edit-mode)
  (let ((cfiles (ewp--image-files-in-buffer)))
    ;; Now we have all the image files.
    (let ((result (ewp--unique-name "ewp.jpg")))
      (push result ewp--deletable-files)
      (apply #'call-process
	     `("convert" nil nil nil "-append" ,@cfiles ,result))
      (goto-char (point-max))
      (let ((point (point)))
	(ensure-empty-lines 1)
	(ewp-insert-img result)
	(goto-char point)))))

(defun ewp-copy-lastest-media-url-to-kill-ring (&optional address)
  "Copy the URL of the latest media to the kill ring."
  (interactive nil ewp-edit-mode)
  (let* ((address (or address ewp-address))
	 (data (car (ewp-call 'ewp-get-media-library address 1 0))))
    (unless data
      (user-error "No media for this blog"))
    (let ((url (format "https://%s/?p=%s" address
		       (cdr (assoc "attachment_id" data)))))
      (url-retrieve
       (cdr (assoc "thumbnail" data))
       (lambda (&rest _)
	 (kill-new url)
	 (goto-char (point-min))
	 (if (search-forward "\n\n" nil t)
	     (message "Copied %s (%s)"
		      (propertize " " 'display
				  (create-image
				   (buffer-substring (point) (point-max))
				   nil t
				   :max-width (frame-pixel-width)
				   :max-height (/ (frame-pixel-height) 4)))
		      url)
	   (message "Copied %s" url))
	 (kill-buffer (current-buffer)))))))

(defun ewp--download-media-library ()
  (let ((dir (format "~/.emacs.d/ewp/%s/media/" ewp-address)))
    (unless (file-exists-p dir)
      (make-directory dir t))
    (cl-loop with count = 100
	     for start from 0 by count
	     while
	     (cl-loop for elem in (ewp-call 'ewp-get-media-library ewp-address
					    count start)
		      ;; Not appearing in any blog post.
		      when (equal (cdr (assoc "parent" elem)) 0)
		      do (let* ((url (string-replace "-scaled." "."
						     (cdr (assoc "link" elem))))
				(file (expand-file-name
				       (concat dir
					       (replace-regexp-in-string
						"\\`.*/uploads/" "" url)))))
			   (unless (file-exists-p file)
			     (message "Downloading %s to %s..." url file)
			     (call-process "curl" nil nil nil
					   "--create-dirs"
					   "-o" file
					   url))
			   file)
		      collect elem))))

(defun ewp--unattached-media-library ()
  (cl-loop with count = 100
	   for start from 0 by count
	   while
	   (cl-loop for elem in (ewp-call 'ewp-get-media-library ewp-address
					  count start)
		    for url = (string-replace "-scaled." "."
					      (cdr (assoc "link" elem)))
		    ;; Not appearing in any blog post.
		    when (equal (cdr (assoc "parent" elem)) 0)
		    do (insert (format "<img src=%S>\n" url))
		    when (> (and (string-match "/uploads/\\([0-9]+\\)" url)
				 (string-to-number (match-string 1 url)))
			    2021)
		    collect url)))

(defvar ewp--block-lists
  '("https://secure.fanboy.co.nz/fanboy-annoyance.txt"
    "https://filters.adtidy.org/extension/ublock/filters/18.txt"
    "https://raw.githubusercontent.com/AdguardTeam/AdguardFilters/refs/heads/master/AnnoyancesFilter/Other/sections/annoyances.txt"))

(defun ewp--create-scraper-js (&optional disable-download)
  (unless disable-download
    (dolist (url ewp--block-lists)
      (call-process "curl" nil nil nil
		    "-o" (expand-file-name
			  (file-name-nondirectory url) "~/src/ewp.el/resources")
		    url)))
  (with-temp-buffer
    (insert "(() => {\n")
    (insert-file-contents "~/src/ewp.el/resources/shot-scraper-func.js")
    (goto-char (point-max))
    (cl-loop
     for (domain selector extended) in
     (with-temp-buffer
       (dolist (url (cons "extras.txt" (reverse ewp--block-lists)))
	 (insert-file-contents
	  (expand-file-name
	   (file-name-nondirectory url) "~/src/ewp.el/resources/")))
       (cl-loop while (re-search-forward "^\\([^#\n]*\\)#\\([?]\\)?#\\(.*\\)" nil t)
		collect (list (match-string 1) (match-string 3)
			      (match-string 2))))
     do
     ;; Ignore stuff like
     ;; webronza.asahi.com##+js(remove-class, no_scroll, body.no_scroll)
     (unless (string-match-p "\\`\\+" selector)
       (if (length> domain 0)
	   ;; The domain might be a list of domains.
	   (dolist (dom (split-string domain ","))
	     (insert (format "%s(%S,%S);"
			     (if (or (length> extended 0)
				     (string-match-p ":has\\|:has-text\\|:matches-attr\\|:matches-css\\|:matches-css-before\\|:matches-css-after\\|:matches-media\\|:matches-path\\|:matches-prop\\|:min-text-length\\|:not\\|:others\\|:upward\\|:watch-attr\\|:xpath" selector))
				 "e" "d")
			     dom selector)))
	 (insert (format "r(%S);" selector)))))
    (insert "})();")
    (write-region (point-min) (point-max)
		  "~/src/ewp.el/resources/shot-scraper-filter.js")))

(defun ewp-archive-url ()
  "Change the URL at point to a Wayback Machine (archive.org) URL.
If the article being edited is an old one, find an archived
version of the URL that's from the same time period."
  (interactive nil ewp-edit-mode)
  (let ((url (thing-at-point 'url t))
	(posted-date
	 (format-time-string "%Y%m%d%H%M%S"
			     (or
			      (cadr (ewp-get "post_date" ewp-post-data))
			      ;; If this hasn't been posted yet, use
			      ;; the current time.
			      (current-time)))))
    (unless url
      (user-error "No URL at point"))
    (let ((bounds (bounds-of-thing-at-point 'url))
	  ;; Don't allow redirections, because we want the redirect URL.
	  (url-max-redirections 0)
	  (parsed (url-generic-parse-url url))
	  archive-url)
      ;; Is already on the Wayback Machine.
      (when (equal (url-host parsed) "web.archive.org")
	(setq url (replace-regexp-in-string "\\`/web/[0-9]+/" ""
					    (url-filename parsed))))
      (with-current-buffer (url-retrieve-synchronously
			    ;; We want a version of the page from around
			    ;; the time we linked to it.
			    (concat "https://web.archive.org/web/"
				    posted-date
				    "/" url))
	(goto-char (point-min))
	;; Get the closest archived URL to the article posted date.
	;; We don't want the newest version, because sites are often
	;; taken over by shady companies, and we don't want the
	;; earliest version, either, because there might just be
	;; scaffolding there.
	(when (re-search-forward "^location: \\(.*\\)" nil t)
	  (setq archive-url (match-string 1)))
	(kill-buffer (current-buffer)))
      (unless archive-url
	(error "Couldn't find %s on the Wayback Machine" url))
      (save-excursion
	(goto-char (car bounds))
	(delete-region (car bounds) (cdr bounds))
	(insert archive-url)))))

(defun ewp-show-edit-date ()
  "Show the edit date of the current post."
  (interactive nil ewp-list-mode)
  (let ((data (vtable-current-object)))
    (unless data
      (user-error "No post on the current line"))
    (message
     (format-time-string "Last edited on %F %T"
			 (nth 2 (assoc "post_modified_gmt" data))))))

(defun ewp--get-media-id (url)
  (cl-loop for elem in (ewp-call #'ewp-get-media-library
				 (url-host (url-generic-parse-url url))
				 ;; Only look through the 1000 most recent
				 ;; images.
				 1000)
	   when (equal url (cdr (assoc "link" elem)))
	   return (cdr (assoc "attachment_id" elem))))

(provide 'ewp)

;;; ewp.el ends here
