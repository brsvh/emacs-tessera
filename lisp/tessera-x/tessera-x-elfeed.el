;;; tessera-x-elfeed.el --- Experimental Tessera features for Elfeed  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bingshan Chang <chang@bingshan.org>

;; Author: Bingshan Chang <chang@bingshan.org>
;; Maintainer: Bingshan Chang <chang@bingshan.org>
;; Keywords: convenience, mail, news
;; URL: https://github.com/brsvh/emacs-tessera

;; This file is not part of GNU Emacs.

;; This file is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published
;; by the Free Software Foundation, either version 3 of the License,
;; or (at your option) any later version.

;; This file is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this file.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Experimental Tessera features for Elfeed.
;; The `x' in the package name stands for experimental.
;; Currently provides context snapshots independent of layout modes.

;;; Code:

(require 'cl-lib)
(require 'dom)
(require 'mail-parse)
(require 'mail-utils)
(require 'url-http)
(require 'tessera-x)

(defvar elfeed-db-index)
(defvar elfeed-search-filter)
(defvar elfeed-tree-filter)

(declare-function avl-tree-mapc
                  "avl-tree" (map-function tree &optional reverse))

(declare-function elfeed-db-ensure "elfeed-db" ())
(declare-function elfeed-db-get-entry "elfeed-db" (id))
(declare-function elfeed-deref "elfeed-db" (ref))
(declare-function elfeed-entry-content "elfeed-db" (entry))
(declare-function elfeed-entry-content-type "elfeed-db" (entry))
(declare-function elfeed-entry-date "elfeed-db" (entry))
(declare-function elfeed-entry-enclosures "elfeed-db" (entry))
(declare-function elfeed-entry-feed "elfeed-db" (entry))
(declare-function elfeed-entry-id "elfeed-db" (entry))
(declare-function elfeed-entry-link "elfeed-db" (entry))
(declare-function elfeed-entry-tags "elfeed-db" (entry))
(declare-function elfeed-entry-title "elfeed-db" (entry))
(declare-function elfeed-feed-title "elfeed-db" (feed))
(declare-function elfeed-feed-url "elfeed-db" (feed))
(declare-function elfeed-meta
                  "elfeed-db" (thing key &optional default))
(declare-function elfeed-search-compile-filter
                  "elfeed-search" (filter))
(declare-function elfeed-search-parse-filter "elfeed-search" (filter))
(declare-function elfeed-search-selected
                  "elfeed-search" (&optional ignore-region))

(defgroup tessera-x-elfeed nil
  "Experimental Tessera features for Elfeed."
  :group 'tessera-x
  :prefix "tessera-x-elfeed-")

;;;; Context options

(defcustom tessera-x-elfeed-fetch-linked-content t
  "Whether selected-entry contexts fetch linked HTTP content.
Today contexts always use locally stored feed bodies."
  :type 'boolean
  :group 'tessera-x-elfeed)

(defcustom tessera-x-elfeed-fetch-minimum-characters nil
  "Skip context HTTP retrieval for stored bodies of this size.
Nil means fetch every selected HTTP link when fetching is enabled."
  :type '(choice (const nil) natnum)
  :group 'tessera-x-elfeed)

(defcustom tessera-x-elfeed-fetch-timeout 15
  "Seconds to fetch a context body before using stored feed content."
  :type 'natnum
  :group 'tessera-x-elfeed)

(defcustom tessera-x-elfeed-fetch-concurrency 4
  "Maximum simultaneous linked-page requests for one context."
  :type 'natnum
  :group 'tessera-x-elfeed)

(defcustom tessera-x-elfeed-fetch-max-bytes (* 2 1024 1024)
  "Maximum linked response body size to decode and parse, in bytes.
Larger responses retain the stored feed body.  Nil disables this
limit.  This bounds parsing input, not the preceding HTTP transfer."
  :type '(choice (const :tag "Unlimited" nil) natnum)
  :group 'tessera-x-elfeed)

;;;; Request state

(defun tessera-x-elfeed--max-redirects ()
  "Return the current non-negative HTTP redirect limit."
  (if (and (integerp url-max-redirections)
           (>= url-max-redirections 0))
      url-max-redirections
    0))

(cl-defstruct tessera-x-elfeed--request
  "Bounded HTTP work for a context snapshot."
  context queue active dispatching (limit 4) timeout max-bytes
  (max-redirects (tessera-x-elfeed--max-redirects)))

(cl-defstruct tessera-x-elfeed--fetch
  "One HTTP transfer, completed at most once."
  request item buffer timer done (redirects 0) (max-redirects 0))

(defvar tessera-x-elfeed--auth-users nil
  "Active Elfeed transfers suppressing `url-http' authentication.")

;;;; Entry metadata and selection

(defun tessera-x-elfeed--authors (authors)
  "Format Elfeed AUTHORS metadata as a single string, or nil."
  (cl-flet ((text (value)
              (when (stringp value)
                (let ((trimmed (string-trim value)))
                  (unless (string-empty-p trimmed) trimmed)))))
    (cond
     ((stringp authors) (text authors))
     ((proper-list-p authors)
      (let ((formatted
             (delq
              nil
              (mapcar
               (lambda (author)
                 (cond
                  ((stringp author) (text author))
                  ((plistp author)
                   (let ((name (text (plist-get author :name)))
                         (email (text (plist-get author :email)))
                         (uri (text (plist-get author :uri))))
                     (cond
                      ((and name email uri)
                       (format "%s <%s> (%s)" name email uri))
                      ((and name email)
                       (format "%s <%s>" name email))
                      ((and name uri)
                       (format "%s (%s)" name uri))
                      ((and email uri)
                       (format "%s (%s)" email uri))
                      (name)
                      (email)
                      (uri))))))
               (if (keywordp (car-safe authors))
                   (list authors)
                 authors)))))
        (when formatted (string-join formatted ", ")))))))

(defun tessera-x-elfeed--item (entry)
  "Snapshot ENTRY and its stored feed content."
  (let* ((feed (elfeed-entry-feed entry))
         (content (or (elfeed-deref (elfeed-entry-content entry)) ""))
         (item
          (make-tessera-x-item
           :id (copy-tree (elfeed-entry-id entry))
           :subject (or (elfeed-meta entry :title)
                        (elfeed-entry-title entry))
           :date (elfeed-entry-date entry)
           :group (or (elfeed-meta feed :title)
                      (elfeed-feed-title feed))
           :data (elfeed-entry-link entry)
           :metadata
           (list (cons "URL" (elfeed-entry-link entry))
                 (cons "Feed URL" (elfeed-feed-url feed))
                 (cons "Authors"
                       (tessera-x-elfeed--authors
                        (elfeed-meta entry :authors)))
                 (cons "Enclosures"
                       (mapconcat
                        (lambda (enclosure)
                          (format "%s (%s)" (car enclosure)
                                  (cadr enclosure)))
                        (elfeed-entry-enclosures entry) "; "))
                 (cons "Labels"
                       (mapconcat #'symbol-name
                                  (elfeed-entry-tags entry) ",")))
           :body (if (eq (elfeed-entry-content-type entry) 'html)
                     (tessera-x-html-text content)
                   (substring-no-properties content)))))
    (when (string-empty-p (tessera-x-item-body item))
      (setf (tessera-x-item-note item) "No stored feed body"))
    item))

(defun tessera-x-elfeed--group-feeds (items)
  "Group ITEMS by feed identity, retaining their order per feed."
  (apply #'nconc
         (tessera-x--group-by
          items
          (lambda (item)
            (cdr (assoc "Feed URL"
                        (tessera-x-item-metadata item)))))))

;;;; Linked content decoding

(defun tessera-x-elfeed--bom-charset (body-start)
  "Return the coding system identified by the BOM at BODY-START."
  (save-excursion
    (goto-char body-start)
    (cond
     ((looking-at-p "\xEF\xBB\xBF") 'utf-8-with-signature)
     ((looking-at-p "\xFE\xFF") 'utf-16be-with-signature)
     ((looking-at-p "\xFF\xFE") 'utf-16le-with-signature))))

(defun tessera-x-elfeed--meta-charset (meta)
  "Return the coding system declared by the HTML META element."
  (let* ((pragma (dom-attr meta 'http-equiv))
         (content (dom-attr meta 'content))
         (charset
          (or (dom-attr meta 'charset)
              (and pragma content
                   (equal (downcase pragma) "content-type")
                   (mail-content-type-get
                    (mail-header-parse-content-type content)
                    'charset)))))
    (tessera-x--charset-coding charset)))

(defun tessera-x-elfeed--document-charset (type body-start)
  "Return the coding system declared in the HTTP body of TYPE.
Inspect declarations only within 1024 bytes from BODY-START."
  (when (member type '("text/html" "application/xhtml+xml"))
    (let ((bytes (buffer-substring-no-properties
                  body-start (min (+ body-start 1024) (point-max)))))
      (or (when (equal type "application/xhtml+xml")
            (let ((case-fold-search nil))
              (when (string-match
                     (concat "\\`[ \t\r\n]*<\\?xml[ \t\r\n]+"
                             "\\(?:[^?]\\|\\?[^>]\\)*\\?>")
                     bytes)
                (let ((decl (match-string 0 bytes)))
                  (when (string-match
                         (concat "[ \t\r\n]+encoding"
                                 "[ \t\r\n]*=[ \t\r\n]*"
                                 "\\([\"']\\)\\([^\"']+\\)\\1")
                         decl)
                    (tessera-x--charset-coding
                     (match-string 2 decl)))))))
          (let ((document
                 (with-temp-buffer
                   ;; Preserve ASCII before decoding the body.
                   (insert (decode-coding-string bytes 'iso-latin-1))
                   (libxml-parse-html-region
                    (point-min) (point-max)))))
            (cl-some #'tessera-x-elfeed--meta-charset
                     (dom-by-tag document 'meta)))))))

;;;; Fetch lifecycle and callbacks

(defun tessera-x-elfeed--http-url-p (url)
  "Return non-nil when URL uses an HTTP or HTTPS scheme."
  (and (stringp url)
       (let ((case-fold-search t))
         (string-match-p "\\`https?://" url))))

(defun tessera-x-elfeed--skip-authentication
    (function &rest arguments)
  "Skip HTTP authentication challenges for Elfeed context fetches.
Delegate unrelated URL buffers to FUNCTION with ARGUMENTS."
  (if (eq (bound-and-true-p url-callback-function)
          #'tessera-x-elfeed--response)
      t
    (apply function arguments)))

(defun tessera-x-elfeed--skip-credentials (function &rest arguments)
  "Suppress cached credentials for Elfeed context fetches.
Delegate unrelated URL buffers to FUNCTION with ARGUMENTS."
  (unless (eq (bound-and-true-p url-callback-function)
              #'tessera-x-elfeed--response)
    (apply function arguments)))

(defun tessera-x-elfeed--toggle-auth-advice (enable)
  "Install or remove URL authentication advice according to ENABLE."
  (if enable
      (progn
        (advice-add 'url-http-handle-authentication
                    :around #'tessera-x-elfeed--skip-authentication)
        (advice-add 'url-get-authentication
                    :around #'tessera-x-elfeed--skip-credentials))
    (advice-remove 'url-http-handle-authentication
                   #'tessera-x-elfeed--skip-authentication)
    (advice-remove 'url-get-authentication
                   #'tessera-x-elfeed--skip-credentials)))

(defun tessera-x-elfeed--auth-retain (token)
  "Keep URL authentication suppressed while TOKEN is active."
  (unless (memq token tessera-x-elfeed--auth-users)
    (let ((inhibit-quit t))
      (unless tessera-x-elfeed--auth-users
        (tessera-x-elfeed--toggle-auth-advice t))
      (push token tessera-x-elfeed--auth-users))))

(defun tessera-x-elfeed--auth-release (token)
  "Stop suppressing URL authentication for TOKEN."
  (when (memq token tessera-x-elfeed--auth-users)
    (let ((inhibit-quit t))
      (setq tessera-x-elfeed--auth-users
            (delq token tessera-x-elfeed--auth-users))
      (unless tessera-x-elfeed--auth-users
        (tessera-x-elfeed--toggle-auth-advice nil)))))

(defun tessera-x-elfeed--stop-fetch (fetch)
  "Release FETCH's timer, response buffers and redirected transfers."
  (when (timerp (tessera-x-elfeed--fetch-timer fetch))
    (tessera-x--cleanup-call
     #'cancel-timer (tessera-x-elfeed--fetch-timer fetch)))
  ;; URL may collect earlier redirect buffers before the response.
  ;; Callback arguments retain ownership even when that chain breaks.
  (let ((buffers (list (tessera-x-elfeed--fetch-buffer fetch)))
        (seen (make-hash-table :test #'eq)))
    (dolist (buffer (buffer-list))
      (when (and (local-variable-p 'url-callback-arguments buffer)
                 (local-variable-p 'url-callback-function buffer)
                 (eq (buffer-local-value
                      'url-callback-function buffer)
                     #'tessera-x-elfeed--response)
                 (eq (cadr (buffer-local-value
                            'url-callback-arguments buffer))
                     fetch))
        (push buffer buffers)))
    (dolist (buffer buffers)
      (while (and (buffer-live-p buffer) (not (gethash buffer seen)))
        (puthash buffer t seen)
        (let ((next (buffer-local-value 'url-redirect-buffer buffer)))
          (tessera-x--kill-buffer buffer)
          (setq buffer next)))))
  (setf (tessera-x-elfeed--fetch-timer fetch) nil
        (tessera-x-elfeed--fetch-buffer fetch) nil)
  (tessera-x--cleanup-call #'tessera-x-elfeed--auth-release fetch))

(defun tessera-x-elfeed--cancel (request)
  "Cancel every pending transfer in REQUEST."
  (setf (tessera-x-elfeed--request-queue request) nil)
  (dolist (fetch (tessera-x-elfeed--request-active request))
    (setf (tessera-x-elfeed--fetch-done fetch) t)
    (tessera-x--cleanup-call #'tessera-x-elfeed--stop-fetch fetch))
  (setf (tessera-x-elfeed--request-active request) nil))

(defun tessera-x-elfeed--complete (fetch text note)
  "Complete FETCH with TEXT or feed fallback and NOTE exactly once."
  (unless (tessera-x-elfeed--fetch-done fetch)
    (setf (tessera-x-elfeed--fetch-done fetch) t)
    (let* ((request (tessera-x-elfeed--fetch-request fetch))
           (context (tessera-x-elfeed--request-context request))
           (item (tessera-x-elfeed--fetch-item fetch)))
      (setf (tessera-x-elfeed--request-active request)
            (delq fetch (tessera-x-elfeed--request-active request)))
      (tessera-x--cleanup-call #'tessera-x-elfeed--stop-fetch fetch)
      (when (tessera-x-context-pending-p context)
        (if (and text (not (string-empty-p text)))
            (setf (tessera-x-item-body item) text
                  (tessera-x-item-note item) "Fetched linked page")
          (setf (tessera-x-item-note item)
                (concat "Using stored feed content: " note)))
        (tessera-x-elfeed--dispatch request)))))

(defun tessera-x-elfeed--timeout (fetch)
  "Complete timed out FETCH using its stored feed content."
  (tessera-x-elfeed--complete fetch nil "HTTP timeout"))

(defun tessera-x-elfeed--retrieve (fetch url)
  "Issue one non-redirecting HTTP transfer for FETCH to URL.
Return the live transfer buffer, or nil if FETCH already finished."
  (let ((hop (tessera-x-elfeed--fetch-redirects fetch))
        (call (cons 'retrieve fetch))
        (url-current-lastloc nil)
        (url-max-redirections 0)
        (url-request-method "GET")
        (url-request-data nil)
        (url-request-extra-headers
         (list (cons "Pragma" "no-cache")))
        (url-request-noninteractive t)
        (nsm-noninteractive t)
        buffer)
    (unwind-protect
        (progn
          (tessera-x-elfeed--auth-retain fetch)
          (tessera-x-elfeed--auth-retain call)
          (setq buffer
                (url-retrieve
                 url #'tessera-x-elfeed--response (list fetch) t t)))
      (when (or (tessera-x-elfeed--fetch-done fetch)
                (and (= (tessera-x-elfeed--fetch-redirects fetch) hop)
                     (not (buffer-live-p buffer))))
        (when (buffer-live-p buffer)
          (setf (tessera-x-elfeed--fetch-buffer fetch) buffer))
        (tessera-x--cleanup-call
         #'tessera-x-elfeed--stop-fetch fetch))
      (tessera-x--cleanup-call
       #'tessera-x-elfeed--auth-release call))
    (cond
     ((tessera-x-elfeed--fetch-done fetch) nil)
     ((/= (tessera-x-elfeed--fetch-redirects fetch) hop)
      (tessera-x-elfeed--fetch-buffer fetch))
     ((not (buffer-live-p buffer))
      (error "Unable to start HTTP request"))
     (t
      (setf (tessera-x-elfeed--fetch-buffer fetch) buffer)
      buffer))))

(defun tessera-x-elfeed--redirect (fetch target)
  "Follow one HTTP redirect for FETCH to TARGET, or signal an error."
  (unless (tessera-x-elfeed--http-url-p target)
    (error "Unsupported redirect scheme"))
  (when (>= (tessera-x-elfeed--fetch-redirects fetch)
            (tessera-x-elfeed--fetch-max-redirects fetch))
    (error "Too many redirects"))
  (cl-incf (tessera-x-elfeed--fetch-redirects fetch))
  (let ((buffer (current-buffer)))
    (setf (tessera-x-elfeed--fetch-buffer fetch) nil)
    (tessera-x--kill-buffer buffer))
  (unless (tessera-x-elfeed--fetch-done fetch)
    (tessera-x-elfeed--retrieve fetch target)))

(defun tessera-x-elfeed--response (status fetch)
  "Handle URL STATUS for FETCH without selecting its source."
  (if (tessera-x-elfeed--fetch-done fetch)
      (tessera-x--kill-buffer (current-buffer))
    (setf (tessera-x-elfeed--fetch-buffer fetch) (current-buffer))
    (condition-case err
        (let ((status-error (plist-get status :error))
              (response-status
               (bound-and-true-p url-http-response-status))
              (end-of-headers
               (bound-and-true-p url-http-end-of-headers)))
          (cond
           ((eq (car-safe (cdr-safe status-error))
                'http-redirect-limit)
            (tessera-x-elfeed--redirect fetch (nth 2 status-error)))
           ((not (and (not status-error)
                      (numberp response-status)
                      (<= 200 response-status 299)
                      (markerp end-of-headers)))
            (error "HTTP failure %s" response-status))
           (t
            (let ((body-start
                   (min (1+ end-of-headers) (point-max))))
              (when-let* ((limit
                           (tessera-x-elfeed--request-max-bytes
                            (tessera-x-elfeed--fetch-request fetch)))
                          (size (- (position-bytes (point-max))
                                   (position-bytes body-start)))
                          (_ (> size limit)))
                (error "Linked body exceeds %d bytes" limit))
              (let* ((header
                      (save-restriction
                        (narrow-to-region
                         (point-min) end-of-headers)
                        (mail-fetch-field "Content-Type")))
                     (content-type
                      (mail-header-parse-content-type
                       (or header "text/html")))
                     (type (car content-type)))
                (unless (member type '("text/html" "text/plain"
                                       "application/xhtml+xml"))
                  (error "Unsupported linked content type %s" type))
                (let ((coding
                       (unless enable-multibyte-characters
                         (or (tessera-x-elfeed--bom-charset
                              body-start)
                             (tessera-x--charset-coding
                              (mail-content-type-get
                               content-type 'charset))
                             (tessera-x-elfeed--document-charset
                              type body-start))))
                      (body (buffer-substring-no-properties
                             body-start (point-max))))
                  (tessera-x-elfeed--complete
                   fetch (tessera-x--decode-text body type coding)
                   "Empty linked page")))))))
      (quit
       (tessera-x-context-cancel
        (tessera-x-elfeed--request-context
         (tessera-x-elfeed--fetch-request fetch)))
       (signal (car err) (cdr err)))
      (error (tessera-x-elfeed--complete
              fetch nil (error-message-string err))))))

(defun tessera-x-elfeed--start-fetch (request item)
  "Start REQUEST's transfer for ITEM, falling back on startup errors."
  (let ((fetch (make-tessera-x-elfeed--fetch
                :request request
                :item item
                :max-redirects
                (tessera-x-elfeed--request-max-redirects request))))
    (push fetch (tessera-x-elfeed--request-active request))
    (condition-case err
        (when (tessera-x-elfeed--retrieve
               fetch (tessera-x-item-data item))
          (setf (tessera-x-elfeed--fetch-timer fetch)
                (run-at-time
                 (tessera-x-elfeed--request-timeout request)
                 nil #'tessera-x-elfeed--timeout fetch)))
      (quit
       (tessera-x-context-cancel
        (tessera-x-elfeed--request-context request))
       (signal (car err) (cdr err)))
      (error (tessera-x-elfeed--complete
              fetch nil (error-message-string err))))))

(defun tessera-x-elfeed--dispatch (request)
  "Start bounded transfers from REQUEST, or publish when done."
  (let ((context (tessera-x-elfeed--request-context request)))
    (when (and (tessera-x-context-pending-p context)
               (not (tessera-x-elfeed--request-dispatching request)))
      (setf (tessera-x-elfeed--request-dispatching request) t)
      (unwind-protect
          (while (and (tessera-x-elfeed--request-queue request)
                      (< (length
                          (tessera-x-elfeed--request-active request))
                         (tessera-x-elfeed--request-limit request)))
            (tessera-x-elfeed--start-fetch
             request (pop (tessera-x-elfeed--request-queue request))))
        (setf (tessera-x-elfeed--request-dispatching request) nil))
      (unless (or (tessera-x-elfeed--request-active request)
                  (tessera-x-elfeed--request-queue request))
        (tessera-x--run-context
         context
         (lambda ()
           (tessera-x-context-finish context)))))))

;;;; Context construction

(defun tessera-x-elfeed--build-context (entries scope local-only)
  "Build a context from ENTRIES in SCOPE.
Suppress HTTP retrieval when LOCAL-ONLY is set."
  (let* ((items (tessera-x-elfeed--group-feeds
                 (mapcar #'tessera-x-elfeed--item entries)))
         (context (tessera-x-context-start 'elfeed scope items))
         (threshold tessera-x-elfeed-fetch-minimum-characters)
         (request
          (make-tessera-x-elfeed--request
           :context context
           :limit (max 1 tessera-x-elfeed-fetch-concurrency)
           :timeout tessera-x-elfeed-fetch-timeout
           :max-bytes tessera-x-elfeed-fetch-max-bytes
           :queue
           (unless (or local-only
                       (not tessera-x-elfeed-fetch-linked-content))
             (cl-remove-if-not
              (lambda (item)
                (and (tessera-x-elfeed--http-url-p
                      (tessera-x-item-data item))
                     (or (null threshold)
                         (< (length (tessera-x-item-body item))
                            threshold))))
              items)))))
    (push (apply-partially #'tessera-x-elfeed--cancel request)
          (tessera-x-context-cleanup context))
    (tessera-x-elfeed--dispatch request)
    context))

;;;; Context commands

;;;###autoload
(defun tessera-x-elfeed-prepare-context ()
  "Prepare marked entries, active region, or the entry at point.
Fetch linked HTTP content according to the Elfeed context options.
Return the request; its ready hook runs when fetching completes."
  (interactive)
  (require 'elfeed-search)
  (unless (derived-mode-p 'elfeed-search-mode)
    (user-error "Run this command in Elfeed Search"))
  (let ((entries (elfeed-search-selected)))
    (unless entries (user-error "No Elfeed entries selected"))
    (tessera-x-elfeed--build-context entries "Selected entries" nil)))

;;;###autoload
(defun tessera-x-elfeed-prepare-today-context ()
  "Prepare today's local entries in the current Search or Tree scope.
Never fetch linked pages.  In Tree, use the native filter at point."
  (interactive)
  (require 'elfeed-search)
  (let* ((scope
          (cond
           ((derived-mode-p 'elfeed-search-mode) elfeed-search-filter)
           ((derived-mode-p 'elfeed-tree-mode)
            (concat elfeed-tree-filter " "
                    (or (get-text-property
                         (line-beginning-position) 'elfeed-filter)
                        (user-error "No Elfeed filter at point"))))
           (t (user-error "Run in Elfeed Search or Tree"))))
         (filter (let ((lexical-binding t))
                   (byte-compile
                    (elfeed-search-compile-filter
                     (elfeed-search-parse-filter scope)))))
         (bounds (tessera-x-today-bounds))
         (start (float-time (car bounds)))
         (end (float-time (cdr bounds)))
         (now (float-time))
         (count 0)
         entries)
    (elfeed-db-ensure)
    ;; Visit newest first; native filters use this tag to stop early.
    (catch 'elfeed-db-done
      (avl-tree-mapc
       (lambda (id)
         (let* ((entry (elfeed-db-get-entry id))
                (date (elfeed-entry-date entry)))
           ;; Only finite numeric timestamps can belong to today.
           (when (and (numberp date) (< -1.0e+INF date 1.0e+INF))
             (when (< date start)
               (throw 'elfeed-db-done nil))
             (when (and (< date end)
                        (funcall
                         filter entry (elfeed-entry-feed entry)
                         count now))
               (cl-incf count)
               (push entry entries)))))
       elfeed-db-index))
    (tessera-x-elfeed--build-context
     entries (format "Today, local feed database; filter: %s" scope)
     t)))

(provide 'tessera-x-elfeed)
;;; tessera-x-elfeed.el ends here
