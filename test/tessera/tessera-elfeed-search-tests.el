;;; tessera-elfeed-search-tests.el --- Tessera Elfeed search tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bingshan Chang <chang@bingshan.org>

;; Author: Bingshan Chang <chang@bingshan.org>
;; Keywords: convenience, news, test

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Test the initial Tessera adapter for Elfeed search buffers.

;;; Code:

(require 'ert)
(require 'tessera-test-support)
(require 'tessera-elfeed)

(require 'elfeed-search)
(require 'face-remap)
(require 'tessera-elfeed-search)

(tessera-elfeed-search--register)

;;;; Fixtures

(defun tessera-elfeed-search-tests--entry
    (&optional tags enclosures id)
  "Return an Elfeed entry with TAGS, ENCLOSURES, and optional ID."
  (elfeed-entry--create
   :id (or id '("https://example.invalid/feed" . "entry"))
   :title "A useful Elfeed entry"
   :link "https://example.invalid/entry"
   :date 1755475200.0
   :enclosures enclosures
   :tags tags
   :feed-id "https://example.invalid/feed"))

(defun tessera-elfeed-search-tests--insert-entries
    (months &optional tags)
  "Insert native entries for MONTHS in an enabled search adapter.
Give each entry TAGS.
Return the entries, also recording them as native search results."
  (setq-local
   elfeed-search-entries
   (cl-loop for month in months
            for index from 0
            collect
            (let ((entry
                   (tessera-elfeed-search-tests--entry
                    tags nil (cons "feed" index))))
              (setf (elfeed-entry-date entry)
                    (float-time
                     (encode-time 0 0 12 1 month 2026)))
              entry)))
  (dolist (entry elfeed-search-entries)
    (elfeed-search--print-entry entry)
    (insert "\n"))
  (tessera-elfeed-search--apply-layout)
  elfeed-search-entries)

(defmacro tessera-elfeed-search-tests--with-buffer (&rest body)
  "Run BODY in an enabled Elfeed search buffer without redraw."
  (declare (indent 0) (debug t))
  `(let ((elfeed-db '(:version 4))
         (elfeed-db-feeds (make-hash-table :test #'equal))
         (elfeed-search--last-update elfeed-search--last-update)
         (elfeed-search-max-entries nil)
         (tessera--entry-backends
          (copy-hash-table tessera--entry-backends))
         (tessera-elfeed-search-glyphs nil)
         (tessera-month-glyphs nil))
     (tessera-elfeed-search--register)
     (with-temp-buffer
       (setq major-mode 'elfeed-search-mode)
       (use-local-map (copy-keymap elfeed-search-mode-map))
       (unwind-protect
           (progn
             (cl-letf (((symbol-function
                         'tessera-elfeed-search--refresh)
                        #'ignore))
               (tessera-elfeed-search--enable))
             ,@body)
         (cl-letf (((symbol-function 'tessera-elfeed-search--refresh)
                    #'ignore))
           (tessera-elfeed-search--disable))))))

(defmacro tessera-elfeed-search-tests--with-isolated-navigation
    (&rest body)
  "Run BODY with isolated Elfeed navigation users and advices."
  (declare (indent 0) (debug t))
  (let ((tracked (make-symbol "tracked")))
    `(let ((tessera-elfeed-search--navigation-users nil)
           (minor-mode-map-alist
            (copy-sequence minor-mode-map-alist))
           (,tracked
            (advice-member-p
             #'tessera-elfeed-search--redraw
             'elfeed-search--update-immediately)))
       (unwind-protect
           (progn ,@body)
         (tessera-elfeed-search--navigation ,tracked)))))

;;;; Entry rendering

(ert-deftest tessera-elfeed-search-undated-fields-remain-readable ()
  (dolist (date '(nil invalid 0))
    (dolist (enabled '(nil t))
      (let ((entry (tessera-elfeed-search-tests--entry))
            (tessera--month-enabled enabled)
            (tessera-entry-layout 'single-line)
            (tessera-glyph-style 'ascii))
        (setf (elfeed-entry-date entry) date)
        (let* ((text (tessera-entry-render 'elfeed-search entry))
               (context (get-text-property
                         0 'tessera-entry-context text))
               (field (tessera-elfeed-search--date context)))
          (should (eq (tessera-entry-context-month-undated context)
                      (and enabled (not (equal date 0)))))
          (if (equal date 0)
              (should (equal (get-text-property 0 'follow-link field)
                             [elfeed-date]))
            (should (equal (substring-no-properties field) "Unknown"))
            (should-not (get-text-property 0 'follow-link field)))
          (should (equal (elfeed-entry-date entry) date))))))
  (let* ((make-date
          (lambda (tags)
            (let ((entry (tessera-elfeed-search-tests--entry tags)))
              (setf (elfeed-entry-date entry) nil)
              (tessera-elfeed-search--date
               (tessera-elfeed-search--context entry nil nil)))))
         (unread (funcall make-date '(unread)))
         (read (funcall make-date nil)))
    (should (eq (get-text-property 0 'face unread)
                'tessera-elfeed-search-unread-date-face))
    (should (eq (get-text-property 0 'face read)
                'tessera-elfeed-search-date-face))
    (should-not (eq unread read)))
  (let* ((entry (tessera-elfeed-search-tests--entry))
         (raw (elfeed-entry-date entry))
         received)
    (cl-letf (((symbol-function 'elfeed-search-format-date)
               (lambda (date)
                 (setq received date)
                 "2025-08-18")))
      (tessera-elfeed-search--date
       (tessera-elfeed-search--context entry nil nil)))
    (should (floatp received))
    (should (eql received raw))))

(ert-deftest tessera-elfeed-search-renders-two-line-layout ()
  (let* ((entry
          (tessera-elfeed-search-tests--entry
           '(unread emacs)
           '(("https://example.invalid/notes.pdf"
              "application/pdf" 4096))))
         (elfeed-search-print-entry-function
          #'tessera-elfeed-search-print-entry)
         (elfeed-db '(:version 4))
         (elfeed-db-feeds (make-hash-table :test #'equal))
         (feed
          (elfeed-feed--create
           :id (elfeed-entry-feed-id entry)
           :title "Example Feed"))
         (tessera--entry-backends (make-hash-table :test #'eq))
         (tessera-elfeed-search-glyphs nil)
         (tessera-month-glyphs nil)
         (tessera-entry-layout 'two-line)
         (tessera-glyph-style 'ascii))
    (puthash (elfeed-entry-feed-id entry) feed elfeed-db-feeds)
    (tessera-elfeed-search--register)
    (with-temp-buffer
      (elfeed-search--print-entry entry)
      (should-not (string-match-p "\n" (buffer-string)))
      (let ((rendered (buffer-substring (point-min) (point-max))))
        (should
         (= (tessera-entry-point rendered)
            (string-match "A useful Elfeed entry" rendered)))
        (should
         (tessera-tests--property-position 'display "\n" rendered))
        (should (string-match-p "\\*" rendered))
        (should (string-match-p "Example Feed" rendered))
        (should (string-match-p
                 "https://example.invalid/entry" rendered))
        (should (string-match-p "@" rendered))
        (should (string-match-p "(emacs)" rendered))
        (should-not (string-match-p "unread" rendered))
        (should
         (tessera-tests--property-position
          'help-echo "Enclosure: application/pdf" rendered)))
      (goto-char (point-min))
      (search-forward "A useful Elfeed entry")
      (should (equal (get-text-property (match-beginning 0) 'face)
                     '(tessera-elfeed-search-unread-title-face
                       tessera-elfeed-search-title-face)))
      (should (equal (get-text-property
                      (match-beginning 0) 'mouse-face)
                     '(tessera-entry-hover-face)))
      (should (equal (get-text-property
                      (match-beginning 0) 'follow-link)
                     [elfeed-entry]))
      (search-forward "Example Feed")
      (should (eq (get-text-property (match-beginning 0) 'face)
                  'tessera-elfeed-search-unread-feed-face))
      (should (equal (get-text-property
                      (match-beginning 0) 'mouse-face)
                     '(tessera-entry-hover-face)))
      (search-forward "https://example.invalid/entry")
      (should (eq (get-text-property (match-beginning 0) 'face)
                  'tessera-elfeed-search-unread-url-face))
      (should (equal (get-text-property
                      (match-beginning 0) 'mouse-face)
                     '(tessera-entry-hover-face)))
      (should (eq (face-attribute
                   'tessera-elfeed-search-url-face
                   :slant nil 'default)
                  'italic))
      (search-forward "emacs")
      (should (eq (get-text-property (match-beginning 0) 'face)
                  'tessera-elfeed-search-tag-face))
      (should (equal (get-text-property
                      (match-beginning 0) 'mouse-face)
                     '(tessera-entry-hover-face)))
      (goto-char (point-max))
      (re-search-backward "[[:digit:]]")
      (should (eq (get-text-property (point) 'face)
                  'tessera-elfeed-search-unread-date-face))
      (should (equal (get-text-property (point) 'mouse-face)
                     '(tessera-entry-hover-face)))
      (should (eq (get-text-property (point-min) 'elfeed-entry)
                  entry)))
    (let* ((read (tessera-entry-render
                  'elfeed-search
                  (tessera-elfeed-search-tests--entry '(emacs))))
           (position (tessera-tests--property-position
                      'help-echo "Read" read)))
      (should position)
      (should (equal (substring read position (1+ position)) "o")))))

(ert-deftest tessera-elfeed-search-preserves-title-properties ()
  (dolist (source '(title custom-title link))
    (let* ((text (propertize "Entry title" 'language 'en))
           (original (copy-sequence text))
           (entry (tessera-elfeed-search-tests--entry '(unread)))
           (context (tessera-elfeed-search--context entry nil nil)))
      (pcase source
        ('title (setf (elfeed-entry-title entry) text))
        ('custom-title (setf (elfeed-meta entry :title) text))
        ('link
         (setf (elfeed-entry-title entry) ""
               (elfeed-entry-link entry) text)))
      (let ((rendered (tessera-elfeed-search--title context)))
        (should (equal-including-properties text original))
        (should (equal rendered text))
        (should (eq (get-text-property 0 'language rendered) 'en))
        (should (equal (get-text-property 0 'face rendered)
                       '(tessera-elfeed-search-unread-title-face
                         tessera-elfeed-search-title-face)))
        (should-not (get-text-property 0 'mouse-face rendered))
        (should (equal (get-text-property 0 'follow-link rendered)
                       [elfeed-entry]))))))

(ert-deftest tessera-elfeed-search-empty-metadata-omits-phantom-gaps
    ()
  (let* ((feed-id "https://example.invalid/empty-feed")
         (elfeed-db '(:version 4))
         (elfeed-db-feeds (make-hash-table :test #'equal))
         (feed (elfeed-feed--create :id feed-id :title ""))
         (empty-entry
          (elfeed-entry--create
           :id (cons feed-id "1")
           :feed-id feed-id
           :title "Title"
           :link ""
           :date 1755475200.0
           :tags '(emacs news)
           :enclosures '(("https://example.invalid/a" "" 10))))
         (nil-entry
          (elfeed-entry--create
           :id (cons feed-id "2")
           :feed-id feed-id
           :title "Title"
           :link nil
           :date 1755475200.0
           :tags '(emacs news)
           :enclosures '(("https://example.invalid/a" nil 10))))
         (tessera--entry-backends (make-hash-table :test #'eq))
         (tessera-elfeed-search-glyphs nil)
         (tessera-month-glyphs nil)
         (tessera-entry-layout 'two-line)
         (tessera-entry-ellipsis "…")
         (tessera-glyph-style 'ascii)
         (tessera-safe-gap 0)
         (tessera-entry-left-padding 0)
         (tessera-entry-right-padding 0)
         (tessera-entry-segment-gap 1)
         (tessera-flex-gap-min-width 2))
    (puthash feed-id feed elfeed-db-feeds)
    (tessera-elfeed-search--register)
    (let ((context
           (tessera-elfeed-search--context empty-entry nil nil)))
      (should-not (tessera-elfeed-search--feed context))
      (should-not (tessera-elfeed-search--url context))
      (should (equal (tessera-elfeed-search--enclosure-help
                      (elfeed-entry-enclosures empty-entry))
                     "Has enclosure")))
    (cl-letf (((symbol-function 'elfeed-search-format-date)
               (lambda (_) "2025-08-18"))
              ((symbol-function 'window-body-width)
               (lambda (&rest _) 29))
              ((symbol-function 'display-graphic-p) #'ignore))
      (let* ((empty-text (tessera-entry-render
                          'elfeed-search empty-entry
                          (selected-window)))
             (nil-text
              (progn
                (setf (elfeed-feed-title feed) nil)
                (tessera-entry-render
                 'elfeed-search nil-entry (selected-window))))
             (at (string-match "@" empty-text)))
        (should (equal empty-text nil-text))
        (should (equal (get-text-property
                        0 'tessera--entry-layout empty-text)
                       (get-text-property
                        0 'tessera--entry-layout nil-text)))
        (should (string-match-p "(emacs,news)" empty-text))
        (should-not (string-match-p "…" empty-text))
        (should at)
        (should (equal (get-text-property at 'help-echo empty-text)
                       "Has enclosure"))))
    (dolist (title '(nil ""))
      (let* ((blank (elfeed-entry--create
                     :id (cons feed-id "blank")
                     :feed-id feed-id
                     :title title
                     :link nil
                     :date 1755475200.0))
             (context (tessera-elfeed-search--context blank nil nil))
             (field (tessera-elfeed-search--title context))
             (rendered (tessera-entry-render 'elfeed-search blank)))
        (should (equal field ""))
        (should (stringp rendered))))))

(ert-deftest tessera-elfeed-search-fits-long-feed-names ()
  (let* ((entry (tessera-elfeed-search-tests--entry))
         (elfeed-db '(:version 4))
         (elfeed-db-feeds (make-hash-table :test #'equal))
         (feed (elfeed-feed--create :id (elfeed-entry-feed-id entry)))
         (tessera-entry-layout 'two-line)
         (tessera-entry-ellipsis "…")
         (tessera-glyph-style 'ascii)
         (tessera-safe-gap 1)
         (tessera-entry-left-padding 1)
         (tessera-entry-right-padding 1)
         (tessera-entry-segment-gap 1)
         (tessera-flex-gap-min-width 1))
    (puthash (elfeed-entry-feed-id entry) feed elfeed-db-feeds)
    (dolist (title (list "Short Feed" (make-string 60 ?F)
                         (make-string 120 ?F) (make-string 60 ?界)))
      (setf (elfeed-feed-title feed) title)
      (dolist (width '(30 60 80 160))
        (cl-letf (((symbol-function 'window-body-width)
                   (lambda (&rest _) width))
                  ((symbol-function 'display-graphic-p) #'ignore))
          (let ((text (tessera-entry-render
                       'elfeed-search entry (selected-window))))
            (when (> (string-width title) width)
              (should (string-match-p "…" text)))
            (when (= width 160)
              (should (string-match-p
                       (elfeed-entry-title entry) text))
              (should (string-match-p title text)))
            (when (and (= width 80) (= (string-width title) 60))
              (should (string-match-p title text))
              (should-not (string-match-p
                           (elfeed-entry-title entry) text))))))
      (when (display-graphic-p)
        (dolist (scale '(1.0 2.0))
          (let* ((face-remapping-alist
                  `((default (:height ,scale))))
                 (definition
                  (tessera--find-entry-backend 'elfeed-search))
                 (context (tessera--make-entry-context
                           definition entry (selected-window)))
                 (layout (tessera--find-entry-layout
                          definition context))
                 (text (tessera--render-entry-lines
                        layout definition context)))
            (should (<= (tessera-tests--pixel-width text)
                        (window-body-width nil t)))))))))

(ert-deftest tessera-elfeed-search-shrinks-second-line-in-order ()
  (let* ((entry
          (tessera-elfeed-search-tests--entry
           '(unread emacs development accessibility)
           '(("https://example.invalid/notes.pdf"
              "application/pdf" 4096))))
         (elfeed-db '(:version 4))
         (elfeed-db-feeds (make-hash-table :test #'equal))
         (feed
          (elfeed-feed--create
           :id (elfeed-entry-feed-id entry)
           :title "A Very Long Example Feed"))
         (tessera--entry-backends (make-hash-table :test #'eq))
         (tessera-elfeed-search-glyphs nil)
         (tessera-month-glyphs nil)
         (tessera-entry-layout 'two-line)
         (tessera-glyph-style 'ascii)
         (tessera-safe-gap 1)
         (tessera-entry-left-padding 1)
         (tessera-entry-right-padding 1)
         (tessera-entry-segment-gap 1)
         (tessera-flex-gap-min-width 1))
    (puthash (elfeed-entry-feed-id entry) feed elfeed-db-feeds)
    (tessera-elfeed-search--register)
    (cl-labels
        ((render-at
           (width)
           (cl-letf (((symbol-function 'window-body-width)
                      (lambda (&rest _) width))
                     ((symbol-function 'display-graphic-p) #'ignore))
             (substring-no-properties
              (tessera-entry-render
               'elfeed-search entry (selected-window))))))
      (let ((wide (render-at 80))
            (medium (render-at 60))
            (narrow (render-at 30)))
        (should-not (string-match-p
                     "https://example.invalid/entry" wide))
        (should (string-match-p
                 "(emacs,development,accessibility)" wide))
        (should (string-match-p "@" wide))
        (should-not (string-match-p
                     "(emacs,development,accessibility)" medium))
        (should (string-match-p "@" medium))
        (should-not (string-match-p "@" narrow))
        (should
         (string-match-p
          (regexp-quote
           (elfeed-search-format-date (elfeed-entry-date entry)))
          narrow))))))

;;;; Status and enclosure glyphs

(ert-deftest tessera-elfeed-search-glyphs-are-configurable ()
  (let ((original (default-value 'tessera-elfeed-search-glyphs))
        (tessera--entry-backends
         (copy-hash-table tessera--entry-backends))
        (tessera--glyph-change-functions
         '(tessera-elfeed--glyphs-changed))
        (tessera--header-line-buffers nil)
        (tessera--header-line-timer nil)
        (entry (tessera-elfeed-search-tests--entry '(unread)))
        (tessera-entry-layout 'single-line)
        (tessera-glyph-style 'ascii))
    (tessera-tests--with-mode-buffers
     nil
     (with-temp-buffer
       (unwind-protect
           (progn
             (tessera-elfeed-search--set-glyphs
              'tessera-elfeed-search-glyphs nil)
             (let* ((before
                     (tessera-entry-render 'elfeed-search entry))
                    (before-pos
                     (tessera-tests--property-position
                      'help-echo "Unread" before)))
               (should before-pos)
               (should
                (equal (substring-no-properties
                        before before-pos (1+ before-pos))
                       "*")))
             (tessera-elfeed-search--set-glyphs
              'tessera-elfeed-search-glyphs
              '((status-unread :ascii "U" :unicode "◉")))
             (let* ((rendered
                     (tessera-entry-render 'elfeed-search entry))
                    (pos (tessera-tests--property-position
                          'help-echo "Unread" rendered)))
               (should pos)
               (should (equal (substring-no-properties
                               rendered pos (1+ pos))
                              "U"))))
         (set-default 'tessera-elfeed-search-glyphs original))))))

(ert-deftest tessera-elfeed-search-enclosure-visibility ()
  (dolist (present '(nil t))
    (dolist (hidden '(nil t))
      (let* ((entry
              (tessera-elfeed-search-tests--entry
               nil (when present
                     '(("https://example.invalid/a"
                        "text/plain" 10)))))
             (context (tessera-elfeed-search--context entry nil nil))
             (tessera-elfeed-search-glyphs
              (list (list 'enclosure :hidden hidden)))
             (visible (and present (not hidden))))
        (should (eq (not (null
                          (tessera-elfeed-search--enclosure context)))
                    visible))
        (should (eq (not (null
                          (tessera--render-segment
                           '(enclosure :optional t)
                           (gethash 'elfeed-search
                                    tessera--entry-backends)
                           context)))
                    visible))))))

;;;; Month grouping and native separators

(ert-deftest tessera-elfeed-preserves-native-separator-faces ()
  (with-temp-buffer
    (insert "Entry\n")
    (let* ((overlay (make-overlay (point-min) (point-min)))
           (original
            (propertize "Month\n"
                        'face 'elfeed-search-separator-face)))
      (overlay-put overlay 'category 'elfeed-search-separator)
      (overlay-put overlay 'before-string original)
      (dotimes (_ 2)
        (tessera-elfeed-search--style-separators))
      (should (equal (get-text-property
                      0 'face (overlay-get overlay 'before-string))
                     '(elfeed-search-separator-face default)))
      (tessera-elfeed-search--restore-separators)
      (should (eq original (overlay-get overlay 'before-string)))
      (should-not (overlay-get
                   overlay 'tessera-elfeed-search-separator)))))

(ert-deftest tessera-elfeed-search-restores-date-separators ()
  (let* ((standard
          (get 'elfeed-search-separator-date-format
               'standard-value))
         (native (eval (car standard) t))
         (tessera-elfeed-search-month-grouping 'inherit))
    (cl-letf (((symbol-function 'tessera-elfeed-search--refresh)
               #'ignore))
      (dolist (tessera-month-grouping '(nil t))
        (pcase-dolist (`(,local ,format)
                       `((nil ,native)
                         (nil "custom separator")
                         (t nil)
                         (t "%Y-%m")))
          (let ((elfeed-search-separator-date-format format))
            (with-temp-buffer
              (setq major-mode 'elfeed-search-mode)
              (when local
                (setq-local elfeed-search-separator-date-format
                            format))
              (unwind-protect
                  (progn
                    (tessera-elfeed-search--enable)
                    (tessera-elfeed-search--enable)
                    (should
                     (equal elfeed-search-separator-date-format
                            (unless (and tessera-month-grouping
                                         (equal format native))
                              format))))
                (tessera-elfeed-search--disable))
              (should (eq local
                          (local-variable-p
                           'elfeed-search-separator-date-format)))
              (should (equal elfeed-search-separator-date-format
                             format)))))))))

(ert-deftest tessera-elfeed-search-prepare-syncs-month-and-display ()
  (let* ((standard (get 'elfeed-search-separator-date-format
                        'standard-value))
         (native (eval (car standard) t))
         (elfeed-search-separator-date-format native)
         (tessera-month-grouping t)
         (tessera-elfeed-search-month-grouping 'inherit)
         (tessera-glyph-style 'ascii))
    (dolist (local '(nil t))
      (setq tessera-elfeed-search-month-grouping 'inherit)
      (tessera-elfeed-search-tests--with-buffer
        (setq-local elfeed-search-filter "")
        (let ((entries
               (tessera-elfeed-search-tests--insert-entries '(9 8))))
          (cl-letf (((symbol-function 'elfeed-search-entries)
                     (lambda (&rest _) entries)))
            (should (= (length tessera--month-groups) 2))
            (should-not elfeed-search-separator-date-format)
            (if local
                (setq-local tessera-elfeed-search-month-grouping nil)
              (setq tessera-elfeed-search-month-grouping nil))
            (tessera-elfeed-search--prepare)
            (should-not tessera--month-groups)
            (should (equal elfeed-search-separator-date-format
                           native))
            (should (cl-some
                     (lambda (overlay)
                       (eq (overlay-get overlay 'category)
                           'elfeed-search-separator))
                     (overlays-in (point-min) (point-max))))
            (if local
                (setq-local tessera-elfeed-search-month-grouping t)
              (setq tessera-elfeed-search-month-grouping t))
            (tessera-elfeed-search--prepare)
            (should (= (length tessera--month-groups) 2))
            (should-not elfeed-search-separator-date-format)
            (should-not
             (cl-some
              (lambda (overlay)
                (eq (overlay-get overlay 'category)
                    'elfeed-search-separator))
              (overlays-in (point-min) (point-max))))
            (goto-char (point-min))
            (tessera--month-toggle '(2026 8))
            (should (gethash '(2026 8) tessera--month-folds))
            (let ((target (tessera--month-group-start
                           (cadr tessera--month-groups))))
              (goto-char target)
              (run-hook-with-args
               'pre-redisplay-functions (selected-window))
              (should-not (gethash '(2026 8) tessera--month-folds))
              (should-not (invisible-p (point)))
              (should tessera--current-entry)
              (should (= (car tessera--current-entry) target)))))))))

(ert-deftest tessera-elfeed-search-redraw-reconciles-month-option ()
  (let* ((standard (get 'elfeed-search-separator-date-format
                        'standard-value))
         (native (eval (car standard) t))
         (elfeed-search-separator-date-format native)
         (tessera-month-grouping t)
         (tessera-elfeed-search-month-grouping t)
         (tessera-glyph-style 'ascii))
    (dolist (local '(nil t))
      (setq tessera-elfeed-search-month-grouping t)
      (tessera-elfeed-search-tests--with-buffer
        (setq-local elfeed-search-filter "")
        (let* ((entries
                (tessera-elfeed-search-tests--insert-entries
                 '(9 8 8)))
               (undated (nth 2 entries)))
          (setf (elfeed-entry-title undated) "Undated entry"
                (elfeed-entry-date undated) nil)
          (cl-labels
              ((month-overlays-p ()
                 (cl-some (lambda (overlay)
                            (overlay-get overlay
                                         'tessera-month-overlay))
                          (overlays-in (point-min) (point-max))))
               (separator-overlays-p ()
                 (cl-some (lambda (overlay)
                            (eq (overlay-get overlay 'category)
                                'elfeed-search-separator))
                          (overlays-in (point-min) (point-max))))
               (undated-warning-p ()
                 (and (string-match-p "!Undated entry"
                                      (buffer-string))
                      (save-excursion
                        (goto-char (point-min))
                        (and (search-forward "Undated entry" nil t)
                             (tessera-tests--face-has-p
                              (get-text-property
                               (match-beginning 0) 'face)
                              'tessera-month-undated-face))))))
            (cl-letf (((symbol-function 'elfeed-search-entries)
                       (lambda (&rest _) entries)))
              (elfeed-search--update-immediately
               (current-buffer) :force)
              (should tessera--month-enabled)
              (should (= (length tessera--month-groups) 2))
              (should (month-overlays-p))
              (should (undated-warning-p))
              (should-not elfeed-search-separator-date-format)
              (should-not (separator-overlays-p))
              (if local
                  (setq-local
                   tessera-elfeed-search-month-grouping nil)
                (setq tessera-elfeed-search-month-grouping nil))
              (elfeed-search--update-immediately
               (current-buffer) :force)
              (should-not tessera--month-enabled)
              (should-not tessera--month-groups)
              (should-not (month-overlays-p))
              (should-not (undated-warning-p))
              (should-not (string-match-p
                           "!Undated entry" (buffer-string)))
              (should (equal elfeed-search-separator-date-format
                             native))
              (should (separator-overlays-p))
              (if local
                  (setq-local tessera-elfeed-search-month-grouping t)
                (setq tessera-elfeed-search-month-grouping t))
              (elfeed-search--update-immediately
               (current-buffer) :force)
              (should tessera--month-enabled)
              (should (= (length tessera--month-groups) 2))
              (should (month-overlays-p))
              (should (undated-warning-p))
              (should-not elfeed-search-separator-date-format)
              (should-not (separator-overlays-p)))))))))

(ert-deftest tessera-elfeed-search-prepare-guards-reentrant-redisplay
    ()
  (let ((tessera-month-grouping t)
        (tessera-elfeed-search-month-grouping 'inherit)
        (tessera-glyph-style 'ascii))
    (tessera-elfeed-search-tests--with-buffer
      (setq-local elfeed-search-filter "")
      (let ((entries
             (tessera-elfeed-search-tests--insert-entries '(9 8)))
            (refresh (symbol-function
                      'tessera-elfeed-search--refresh-active))
            (sync (symbol-function
                   'tessera-elfeed-search--sync-months))
            (configure (symbol-function 'tessera-month-configure))
            (hook-calls 0)
            (refresh-calls 0)
            (sync-calls 0)
            (configure-calls 0)
            observed)
        (add-hook
         'elfeed-search-update-hook
         (lambda ()
           (cl-incf hook-calls)
           (when (> hook-calls 1)
             (ert-fail "Recursed into refresh"))
           (should-not (tessera-entry-layout-applied-p (point-min)))
           (run-hook-with-args
            'pre-redisplay-functions (selected-window))
           (setq observed
                 (list refresh-calls sync-calls configure-calls)))
         nil t)
        (setq tessera-glyph-style 'unicode
              tessera-elfeed-search--months-dirty t)
        (cl-letf
            (((symbol-function 'elfeed-search-entries)
              (lambda (&rest _) entries))
             ((symbol-function 'tessera-elfeed-search--refresh-active)
              (lambda ()
                (cl-incf refresh-calls)
                (funcall refresh)))
             ((symbol-function 'tessera-elfeed-search--sync-months)
              (lambda ()
                (cl-incf sync-calls)
                (funcall sync)))
             ((symbol-function 'tessera-month-configure)
              (lambda (&rest args)
                (cl-incf configure-calls)
                (apply configure args))))
          (tessera-elfeed-search--prepare))
        (should (= hook-calls 1))
        (should (= refresh-calls 1))
        (should (equal observed '(1 0 0)))
        (should (= configure-calls 1))
        (should (= (length tessera--month-groups) 2))
        (should (tessera-entry-layout-applied-p (point-min)))
        (should (equal tessera-elfeed-search--appearance
                       (tessera-elfeed-search--appearance)))))))

(ert-deftest tessera-elfeed-search-navigation-skips-folded-months ()
  (let ((tessera-month-grouping t)
        (tessera-elfeed-search-month-grouping 'inherit))
    (tessera-elfeed-search-tests--with-buffer
      (tessera-elfeed-search-tests--insert-entries '(9 8 7))
      (goto-char (point-min))
      (tessera--month-toggle '(2026 8))
      (cl-letf (((symbol-function 'tessera--month-scan-entries)
                 (lambda () (ert-fail "Navigation rescanned"))))
        (call-interactively (key-binding (kbd "n")))
        (should (= (line-number-at-pos) 3))
        (should (= (point) (tessera-entry-point)))
        (call-interactively (key-binding (kbd "p")))
        (should (= (line-number-at-pos) 1))
        (let ((current-prefix-arg 2)
              (position (point)))
          (call-interactively (key-binding (kbd "n")))
          (should (= (point) position)))
        (goto-char (point-max))
        (call-interactively (key-binding (kbd "p")))
        (should (= (line-number-at-pos) 3))
        (goto-char (point-min))
        (tessera--month-toggle '(2026 7))
        (goto-char (point-max))
        (call-interactively (key-binding (kbd "p")))
        (should (= (line-number-at-pos) 1))
        (should (= (point) (tessera-entry-point)))))))

;;;; Native navigation

(ert-deftest tessera-elfeed-search-adapts-native-navigation ()
  (let ((tessera-elfeed-search-month-grouping 'inherit))
    (dolist (tessera-month-grouping '(nil t))
      (tessera-elfeed-search-tests--with-buffer
        (let ((entries
               (tessera-elfeed-search-tests--insert-entries
                '(9 8 7))))
          (should (eq (and tessera--month-groups t)
                      tessera-month-grouping))
          (goto-char (point-min))
          (forward-char 4)
          (should (eq (key-binding (kbd "n"))
                      #'tessera-elfeed-search--next))
          (should (eq (key-binding (kbd "p"))
                      #'tessera-elfeed-search--previous))
          (let ((position (point)))
            (call-interactively (key-binding (kbd "p")))
            (should (= position (point))))
          (call-interactively (key-binding (kbd "n")))
          (should (eq (cadr entries) (elfeed-search-selected t)))
          (should (= (point) (tessera-entry-point)))
          (call-interactively (key-binding (kbd "n")))
          (should (eq (nth 2 entries) (elfeed-search-selected t)))
          (let ((position (point)))
            (call-interactively (key-binding (kbd "n")))
            (should (= position (point))))
          (let ((current-prefix-arg 2))
            (call-interactively (key-binding (kbd "p"))))
          (should (eq (car entries) (elfeed-search-selected t)))
          (let ((position (point))
                (current-prefix-arg 3))
            (call-interactively (key-binding (kbd "n")))
            (should (= position (point))))
          (dolist (count '(0 1 2 3 4))
            (goto-char (point-max))
            (let ((current-prefix-arg count))
              (call-interactively (key-binding (kbd "p"))))
            (if (memq count '(0 4))
                (should (eobp))
              (should (eq (nth (- 3 count) entries)
                          (elfeed-search-selected t)))
              (should (= (point) (tessera-entry-point)))))
          (goto-char (point-min))
          (narrow-to-region (+ (tessera-entry-point) 3) (point-max))
          (forward-line 1)
          (call-interactively (key-binding (kbd "p")))
          (should (= (point) (point-min)))
          (should (eq (car entries) (elfeed-search-selected t)))
          (call-interactively (key-binding (kbd "n")))
          (should (eq (cadr entries) (elfeed-search-selected t))))
        (cl-letf (((symbol-function 'tessera-elfeed-search--refresh)
                   #'ignore))
          (tessera-elfeed-search--disable))
        (should (eq (key-binding (kbd "n"))
                    (lookup-key elfeed-search-mode-map (kbd "n"))))
        (should
         (eq (key-binding (kbd "p"))
             (lookup-key elfeed-search-mode-map (kbd "p"))))))))

(ert-deftest tessera-elfeed-search-navigation-skips-truncated-footer
    ()
  (let ((tessera-month-grouping nil)
        (tessera-elfeed-search-month-grouping 'inherit)
        (tessera-glyph-style 'ascii))
    (tessera-elfeed-search-tests--with-buffer
      (setq-local elfeed-search-filter ""
                  elfeed-search-max-entries 2)
      (let ((entries
             (tessera-elfeed-search-tests--insert-entries '(9 8 7))))
        (cl-letf (((symbol-function 'elfeed-search-entries)
                   (lambda (&rest _) entries)))
          (elfeed-search--update-immediately
           (current-buffer) :force))
        (should-not tessera--month-enabled)
        (should-not tessera--month-groups)
        (should (string-match-p "\\[Extend truncated list"
                                (buffer-string)))
        (should (text-property-not-all (point-min) (point-max)
                                       'elfeed-search--truncated nil))
        (goto-char (point-max))
        (call-interactively (key-binding (kbd "p")))
        (should (eq (elfeed-search-selected t) (nth 1 entries)))
        (should (= (point) (tessera-entry-point)))
        (let ((position (point)))
          (call-interactively (key-binding (kbd "n")))
          (should (= (point) position)))
        (goto-char (point-max))
        (let ((current-prefix-arg 2))
          (call-interactively (key-binding (kbd "p"))))
        (should (eq (elfeed-search-selected t) (car entries)))
        (should (= (point) (tessera-entry-point)))
        (goto-char (point-max))
        (let ((current-prefix-arg 3))
          (call-interactively (key-binding (kbd "p"))))
        (should (eobp))))))

(ert-deftest tessera-elfeed-search-truncated-footer-anchor ()
  (tessera-elfeed-search-tests--with-isolated-navigation
    (let ((elfeed-db '(:version 4))
          (elfeed-db-feeds (make-hash-table :test #'equal))
          (elfeed-search--last-update elfeed-search--last-update)
          (elfeed-search-max-entries 2)
          (tessera-month-grouping t)
          (tessera-elfeed-search-month-grouping 'inherit)
          (tessera-glyph-style 'ascii)
          (tessera--header-line-buffers nil)
          (tessera--header-line-timer nil))
      (unwind-protect
          (save-window-excursion
            (with-temp-buffer
              (setq major-mode 'elfeed-search-mode)
              (use-local-map (copy-keymap elfeed-search-mode-map))
              (setq-local elfeed-search-filter "")
              (let* ((buffer (current-buffer))
                     (window (selected-window))
                     (entries
                      (cl-loop
                       for month in '(9 8 7)
                       for index from 0
                       collect
                       (let ((entry
                              (tessera-elfeed-search-tests--entry
                               nil nil (cons "feed" index))))
                         (setf (elfeed-entry-date entry)
                               (float-time
                                (encode-time 0 0 12 1 month 2026)))
                         entry)))
                     native-text
                     native-footer)
                (set-window-buffer window buffer)
                (setq-local elfeed-search-entries entries)
                (cl-letf
                    (((symbol-function 'elfeed-search-entries)
                      (lambda (&rest _) entries))
                     ((symbol-function 'elfeed-search-update)
                      (lambda (&optional method)
                        (elfeed-search--update-immediately
                         buffer
                         (if (keywordp method) method :force)))))
                  (elfeed-search--update-immediately buffer :force)
                  (setq native-text (buffer-string)
                        native-footer
                        (save-excursion
                          (goto-char (1- (point-max)))
                          (buffer-substring (pos-bol) (point-max))))
                  (unwind-protect
                      (progn
                        (tessera-elfeed-search--enable)
                        (goto-char (1- (point-max)))
                        (let ((bol (pos-bol)))
                          (should (eq (char-after bol) ?\s))
                          (should
                           (equal (get-text-property bol 'display)
                                  '(space :width 0)))
                          (should
                           (eq (get-text-property bol 'face)
                               'default))
                          (should
                           (equal (get-text-property bol 'mouse-face)
                                  '(:inherit nil)))
                          (should
                           (eql (get-text-property
                                 bol 'elfeed-search--truncated)
                                2))
                          (goto-char bol)
                          (should (eq (key-binding (kbd "RET"))
                                      #'elfeed-search-extend))
                          (should-not
                           (eq (key-binding
                                [mouse-1] nil nil
                                (list window bol '(0 . 0) 0))
                               #'elfeed-search-extend))
                          (should (eq (char-after (1+ bol)) ?\[))
                          (should
                           (eq (get-text-property (1+ bol) 'face)
                               'button))
                          (should
                           (eq (get-text-property
                                (1+ bol) 'mouse-face)
                               'highlight))
                          (should
                           (eq (key-binding
                                [mouse-1] nil nil
                                (list window (1+ bol) '(0 . 0) 0))
                               #'elfeed-search-extend))
                          (goto-char (point-min))
                          (tessera--month-toggle '(2026 8))
                          (should (gethash '(2026 8)
                                           tessera--month-folds))
                          (let ((header
                                 (cl-find-if
                                  (lambda (overlay)
                                    (and
                                     (eq (overlay-get
                                          overlay
                                          'tessera-month-overlay)
                                         'header)
                                     (tessera-tests--property-position
                                      'tessera-month-key '(2026 8)
                                      (overlay-get
                                       overlay 'before-string))))
                                  (overlays-in
                                   (point-min) (point-max)))))
                            (should header)
                            (should (= (overlay-start header) bol)))
                          (tessera--month-toggle '(2026 8)))
                        (goto-char (point-min))
                        (elfeed-search-last-entry)
                        (should (eq (elfeed-search-selected t)
                                    (nth 1 entries)))
                        (let ((orig-refresh
                               (symbol-function
                                'tessera-elfeed-search--refresh))
                              pre-refresh-footer)
                          (cl-letf
                              (((symbol-function
                                 'tessera-elfeed-search--refresh)
                                (lambda ()
                                  (save-excursion
                                    (goto-char (1- (point-max)))
                                    (setq pre-refresh-footer
                                          (buffer-substring
                                           (pos-bol) (point-max))))
                                  (funcall orig-refresh))))
                            (tessera-elfeed-search--disable))
                          (should (equal-including-properties
                                   pre-refresh-footer native-footer))
                          (should-not
                           (text-property-not-all
                            (point-min) (point-max)
                            'tessera-elfeed-search--footer-anchor
                            nil))
                          (should (equal (buffer-string)
                                         native-text)))
                        (tessera-elfeed-search--enable)
                        (goto-char (1- (point-max)))
                        (goto-char (pos-bol))
                        (call-interactively (key-binding (kbd "RET")))
                        (should (= (length tessera--month-groups) 3))
                        (should-not
                         (text-property-not-all
                          (point-min) (point-max)
                          'elfeed-search--truncated nil))
                        (elfeed-search-last-entry)
                        (should (eq (elfeed-search-selected t)
                                    (nth 2 entries))))
                    (tessera-elfeed-search--disable))))))
        (when (timerp tessera--header-line-timer)
          (cancel-timer tessera--header-line-timer))))))

(ert-deftest tessera-elfeed-search-target-position-ignores-partial-end
    ()
  (let ((tessera-month-grouping nil)
        (tessera-elfeed-search-month-grouping 'inherit)
        (tessera-glyph-style 'ascii))
    (tessera-elfeed-search-tests--with-buffer
      (let ((entries
             (tessera-elfeed-search-tests--insert-entries '(9 8))))
        (should-not tessera--month-enabled)
        (goto-char (point-min))
        (forward-line 1)
        (let ((second-bol (point)))
          (narrow-to-region (point-min) (+ second-bol 5))
          (goto-char (point-min))
          (should (= (tessera-elfeed-search--target-position 1)
                     second-bol))
          (should-not (tessera-elfeed-search--target-position 2))
          (let ((start (point))
                (current-prefix-arg 2))
            (call-interactively (key-binding (kbd "n")))
            (should (= (point) start)))
          (call-interactively (key-binding (kbd "n")))
          (should (eq (elfeed-search-selected t) (cadr entries)))
          (should-not (tessera-elfeed-search--target-position 1))
          (let ((second-point (point)))
            (call-interactively (key-binding (kbd "n")))
            (should (= (point) second-point)))
          (should (= (tessera-elfeed-search--target-position -1)
                     (point-min)))
          (should-not
           (tessera-elfeed-search--target-position -2)))))))

(ert-deftest tessera-elfeed-search-navigation-keeps-other-window ()
  (save-window-excursion
    (delete-other-windows)
    (tessera-tests--with-buffers
     ((buffer " *tessera-elfeed-windows*"))
     (let* ((first-window (selected-window))
            (second-window (split-window-right))
            (elfeed-db '(:version 4))
            (elfeed-db-feeds (make-hash-table :test #'equal))
            first-position
            third-position)
       (cl-letf (((symbol-function 'tessera-elfeed-search--refresh)
                  #'ignore))
         (unwind-protect
             (progn
               (with-current-buffer buffer
                 (setq major-mode 'elfeed-search-mode)
                 (use-local-map
                  (copy-keymap elfeed-search-mode-map))
                 (tessera-elfeed-search--enable)
                 (tessera-elfeed-search-tests--insert-entries
                  '(9 8 7))
                 (goto-char (point-min))
                 (setq first-position (tessera-entry-point))
                 (forward-line 2)
                 (setq third-position (tessera-entry-point)))
               (set-window-buffer first-window buffer)
               (set-window-buffer second-window buffer)
               (set-window-point second-window third-position)
               (select-window first-window)
               (set-window-point first-window first-position)
               (with-current-buffer buffer
                 (goto-char first-position)
                 (call-interactively (key-binding (kbd "n"))))
               (should (= (window-point first-window)
                          (with-current-buffer buffer
                            (save-excursion
                              (goto-char (point-min))
                              (forward-line 1)
                              (tessera-entry-point)))))
               (should (= (window-point second-window)
                          third-position))
               (with-current-buffer buffer
                 (setf (elfeed-entry-title
                        (car elfeed-search-entries))
                       "A changed title shifts later entries")
                 (elfeed-search-update-entry
                  (car elfeed-search-entries)
                  (nth 2 elfeed-search-entries))
                 (run-hook-with-args
                  'pre-redisplay-functions first-window)
                 (should (= (point) (tessera-entry-point)))
                 (should
                  (eq (get-text-property (point) 'elfeed-entry)
                      (nth 1 elfeed-search-entries)))
                 (save-excursion
                   (goto-char (point-min))
                   (forward-line 2)
                   (should (= (window-point second-window)
                              (tessera-entry-point))))))
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (tessera-elfeed-search--disable)))))))))

(ert-deftest tessera-elfeed-search-shares-navigation-integration ()
  (tessera-elfeed-search-tests--with-isolated-navigation
    (tessera-tests--with-buffers
     ((first " *tessera-elfeed-first*")
      (second " *tessera-elfeed-second*"))
     (cl-letf (((symbol-function 'tessera-elfeed-search--refresh)
                #'ignore))
       (dolist (buffer (list first second))
         (with-current-buffer buffer
           (setq major-mode 'elfeed-search-mode)
           (tessera-elfeed-search--enable)))
       (should (= 2 (length
                     tessera-elfeed-search--navigation-users)))
       (with-current-buffer first
         (tessera-elfeed-search--disable))
       (should (equal (list second)
                      tessera-elfeed-search--navigation-users))
       (should
        (advice-member-p #'tessera-elfeed-search--update-entries
                         'elfeed-search-update-entry))
       (should
        (advice-member-p #'tessera-elfeed-search--redraw
                         'elfeed-search--update-immediately))
       (should (assq 'tessera-elfeed-search--active
                     minor-mode-map-alist))
       (kill-buffer second)
       (should-not tessera-elfeed-search--navigation-users)
       (should-not
        (advice-member-p #'tessera-elfeed-search--update-entries
                         'elfeed-search-update-entry))
       (should-not
        (advice-member-p #'tessera-elfeed-search--redraw
                         'elfeed-search--update-immediately))
       (should-not (assq 'tessera-elfeed-search--active
                         minor-mode-map-alist))))))

;;;; Content and appearance synchronization

(ert-deftest tessera-elfeed-refreshes-preserve-native-positions ()
  (let ((feed-id "https://example.invalid/feed")
        (tessera-glyph-style 'ascii)
        (tessera-glyph-color t)
        (tessera-elfeed-search-month-grouping nil)
        (tessera--entry-backends
         (copy-hash-table tessera--entry-backends)))
    (dolist (narrowed '(nil t))
      (setq tessera-glyph-color t)
      (tessera-elfeed-search-tests--with-buffer
        (puthash feed-id
                 (elfeed-feed--create :id feed-id :title "Feed")
                 elfeed-db-feeds)
        (setq-local elfeed-search-filter "")
        (let* ((entries
                (tessera-elfeed-search-tests--insert-entries
                 '(9 9 8 8)))
               (selected (nth 1 entries))
               (source (current-buffer))
               (redraws 0)
               (native (symbol-function
                        'elfeed-search--update-immediately)))
          (goto-char (point-min))
          (forward-line 1)
          (when narrowed
            (narrow-to-region
             (+ (point) 3) (+ (line-beginning-position 3) 7)))
          (goto-char (+ (point) 12))
          (set-mark (+ (line-beginning-position 2) 10))
          (setq mark-active t)
          (tessera-tests--with-mode-buffers
           (list source)
           (cl-letf (((symbol-function 'elfeed-search-entries)
                      (lambda (&rest _) entries))
                     ((symbol-function
                       'elfeed-search--update-immediately)
                      (lambda (&rest args)
                        (cl-incf redraws)
                        (apply native args))))
             ;; Native resize and asynchronous refresh enter
             ;; from other buffers as well as Search itself.
             (dolist (method '(:resize :force))
               (tessera-tests--check-redraw-positions
                'elfeed-entry
                (lambda ()
                  (let ((background (split-window-below)))
                    (unwind-protect
                        (with-temp-buffer
                          (set-window-buffer
                           background (current-buffer))
                          (with-selected-window background
                            (elfeed-search--update-immediately
                             source method)))
                      (delete-window background)))
                  (should (= (tessera--current-entry-start)
                             (save-restriction
                               (widen)
                               (line-beginning-position)))))))
             (setq redraws 0)
             (tessera-tests--check-redraw-positions
              'elfeed-entry
              (lambda ()
                (text-scale-set 2)
                (tessera-elfeed-search--prepare)
                (tessera-elfeed-search--prepare)
                (should (= redraws 1))
                (setf (cadr (assq 'default face-remapping-alist))
                      1.5)
                (tessera-elfeed-search--prepare)
                (tessera-elfeed-search--prepare)
                (should (= redraws 2))
                (setq tessera-glyph-color nil)
                (tessera-elfeed-search--glyphs-changed
                 'tessera-glyph-color)
                (tessera-elfeed-search--prepare)
                (should (= redraws 3))))))
          (should (eq (buffer-narrowed-p) narrowed))
          (should (= (count-lines (point-min) (point-max))
                     (if narrowed 3 4)))
          (should (equal elfeed-search-entries entries))
          (should (equal elfeed-search-filter ""))
          (when narrowed
            (should (eq (get-text-property (point-min) 'elfeed-entry)
                        selected))
            (save-restriction
              (let ((end (point-max)))
                (widen)
                (should (eq (get-text-property end 'elfeed-entry)
                            (nth 3 entries)))))))))))

(ert-deftest tessera-elfeed-truncated-redraws-preserve-positions ()
  (tessera-elfeed-search-tests--with-isolated-navigation
    (let ((feed-id "https://example.invalid/feed")
          (elfeed-db '(:version 4))
          (elfeed-db-feeds (make-hash-table :test #'equal))
          (elfeed-search--last-update elfeed-search--last-update)
          (tessera-month-grouping nil)
          (tessera-elfeed-search-month-grouping 'inherit)
          (tessera-glyph-style 'ascii)
          (tessera--header-line-buffers nil)
          (tessera--header-line-timer nil))
      (puthash feed-id
               (elfeed-feed--create :id feed-id :title "Feed")
               elfeed-db-feeds)
      (unwind-protect
          (dolist (bounds '(end-in-footer start-at-footer))
            (save-window-excursion
              (delete-other-windows)
              (with-temp-buffer
                (setq major-mode 'elfeed-search-mode)
                (setq-local elfeed-search-filter ""
                            elfeed-search-max-entries 2)
                (let* ((buffer (current-buffer))
                       (main (selected-window))
                       (other (split-window-below))
                       (position-id
                        #'tessera-elfeed-search--position-identity)
                       (entries
                        (cl-loop
                         for index below 5
                         collect
                         (tessera-elfeed-search-tests--entry
                          nil nil (cons "trunc" index)))))
                  (set-window-buffer main buffer)
                  (set-window-buffer other buffer)
                  (setq-local elfeed-search-entries entries)
                  (cl-labels
                      ((loc (pos)
                         (save-excursion
                           (save-restriction
                             (widen)
                             (goto-char pos)
                             (if (eobp)
                                 :eob
                               (let ((bol (pos-bol)))
                                 (list
                                  (line-number-at-pos pos t)
                                  (- pos bol)
                                  (funcall position-id bol)))))))
                       (snap ()
                         (let ((pmin (point-min))
                               (pmax (point-max)))
                           (list :pt (loc (point))
                                 :mk (loc (mark t))
                                 :active mark-active
                                 :ow (loc (window-point other))
                                 :min (loc pmin)
                                 :max (loc pmax))))
                       (shift-footer (item)
                         (if (and (consp item)
                                  (equal (nth 2 item)
                                         '(truncated . 2))
                                  (> (nth 1 item) 0))
                             (list (nth 0 item) (1- (nth 1 item))
                                   (nth 2 item))
                           item))
                       (replace-footer (item)
                         (if (and (consp item)
                                  (equal (nth 2 item)
                                         '(truncated . 2)))
                             (list (nth 0 item) (nth 1 item)
                                   (nth 2 entries))
                           item))
                       (transform (state fn)
                         (list
                          :pt (funcall fn (plist-get state :pt))
                          :mk (funcall fn (plist-get state :mk))
                          :active (plist-get state :active)
                          :ow (funcall fn (plist-get state :ow))
                          :min (funcall fn (plist-get state :min))
                          :max (funcall fn (plist-get state :max))))
                       (redisplay ()
                         (dolist (win (list other main))
                           (run-hook-with-args
                            'pre-redisplay-functions win))))
                    (cl-letf
                        (((symbol-function 'elfeed-search-entries)
                          (lambda (&rest _) entries)))
                      (elfeed-search--update-immediately
                       buffer :force)
                      (goto-char (point-min))
                      (forward-line 2)
                      (let ((footer-bol (point))
                            (first-bol (point-min))
                            (second-bol
                             (save-excursion
                               (goto-char (point-min))
                               (forward-line 1)
                               (point))))
                        (if (eq bounds 'end-in-footer)
                            (progn
                              (goto-char (+ first-bol 4))
                              (set-mark (+ second-bol 5))
                              (setq mark-active t)
                              (set-window-point
                               other (+ footer-bol 6))
                              (narrow-to-region (+ first-bol 2)
                                                (+ footer-bol 8)))
                          (goto-char (+ footer-bol 4))
                          (set-mark (+ footer-bol 2))
                          (setq mark-active t)
                          (set-window-point other (+ first-bol 3))
                          (narrow-to-region footer-bol (point-max))))
                      (unwind-protect
                          (let ((initial (snap)))
                            (tessera-elfeed-search--enable)
                            (redisplay)
                            (should (equal (snap) initial))
                            (dolist (method '(:resize :force))
                              (elfeed-search--update-immediately
                               buffer method)
                              (redisplay)
                              (should (equal (snap) initial)))
                            (tessera-elfeed-search--disable)
                            (redisplay)
                            (let ((disabled
                                   (transform
                                    initial #'shift-footer)))
                              (should (equal (snap) disabled))
                              (tessera-elfeed-search--enable)
                              (redisplay)
                              (should (equal (snap) disabled))
                              (setq-local elfeed-search-max-entries 4)
                              (elfeed-search--update-immediately
                               buffer :extend)
                              (redisplay)
                              (should
                               (= (save-restriction
                                    (widen)
                                    (count-lines (point-min)
                                                 (point-max)))
                                  5))
                              (let ((extended
                                     (transform disabled
                                                #'replace-footer)))
                                (should (equal (snap) extended))
                                (tessera-elfeed-search--disable)
                                (redisplay)
                                (should (equal (snap) extended)))))
                        (tessera-elfeed-search--disable))))))))
        (when (timerp tessera--header-line-timer)
          (cancel-timer tessera--header-line-timer))))))

(ert-deftest tessera-elfeed-empty-to-populated-redraw-lands-on-first
    ()
  (tessera-elfeed-search-tests--with-isolated-navigation
    (let ((feed-id "https://example.invalid/feed")
          (elfeed-db '(:version 4))
          (elfeed-db-feeds (make-hash-table :test #'equal))
          (elfeed-search--last-update elfeed-search--last-update)
          (tessera-month-grouping nil)
          (tessera-elfeed-search-month-grouping 'inherit)
          (tessera-glyph-style 'ascii)
          (tessera--header-line-buffers nil)
          (tessera--header-line-timer nil))
      (puthash feed-id
               (elfeed-feed--create :id feed-id :title "Feed")
               elfeed-db-feeds)
      (unwind-protect
          (save-window-excursion
            (delete-other-windows)
            (with-temp-buffer
              (setq major-mode 'elfeed-search-mode)
              (setq-local elfeed-search-filter ""
                          elfeed-search-entries nil)
              (let* ((buffer (current-buffer))
                     (main (selected-window))
                     (other (split-window-below))
                     (first (tessera-elfeed-search-tests--entry
                             '(unread) nil '("empty" . 0)))
                     (second (tessera-elfeed-search-tests--entry
                              nil nil '("empty" . 1)))
                     current)
                (set-window-buffer main buffer)
                (set-window-buffer other buffer)
                (cl-letf (((symbol-function 'elfeed-search-entries)
                           (lambda (&rest _) current)))
                  (unwind-protect
                      (progn
                        (tessera-elfeed-search--enable)
                        (should (zerop (buffer-size)))
                        (setq current (list first second))
                        (elfeed-search--update-immediately
                         buffer :force)
                        (dolist (win (list other main))
                          (run-hook-with-args
                           'pre-redisplay-functions win))
                        (should (= (point) (point-min)))
                        (should (= (line-number-at-pos (point) t) 1))
                        (should-not (eobp))
                        (should
                         (eq (get-text-property (point) 'elfeed-entry)
                             first))
                        (should (= (window-point other) (point-min)))
                        (should (= (tessera--current-entry-start)
                                   (point-min)))
                        (should
                         (memq 'tessera-entry-current-face
                               (ensure-list
                                (get-char-property (point) 'face)))))
                    (tessera-elfeed-search--disable))))))
        (when (timerp tessera--header-line-timer)
          (cancel-timer tessera--header-line-timer))))))

(ert-deftest tessera-elfeed-batch-update-keeps-position-fallback ()
  (dolist (selected '(49 180 219))
    (let ((elfeed-search-max-entries nil)
          (tessera-month-grouping nil)
          (tessera-elfeed-search-month-grouping 'inherit)
          (tessera-glyph-style 'ascii))
      (save-window-excursion
        (tessera-elfeed-search-tests--with-buffer
          (switch-to-buffer (current-buffer))
          (delete-other-windows)
          (let* ((buffer (current-buffer))
                 (get-buffer (symbol-function 'get-buffer))
                 (entries
                  (tessera-elfeed-search-tests--insert-entries
                   (make-list 220 9) '(unread)))
                 (changed (if (= selected 219)
                              (nthcdr 119 entries)
                            (seq-take entries 101)))
                 (other (split-window-below)))
            (goto-char (point-min))
            (forward-line 90)
            (forward-char 12)
            (set-mark (point))
            (setq mark-active t)
            (forward-line -10)
            (forward-char 14)
            (set-window-point other (point))
            (goto-char (point-min))
            (forward-line selected)
            (forward-char 10)
            (dolist (entry changed)
              (setf (elfeed-entry-tags entry) nil))
            ;; Keep native batch dispatch and full redraw.
            (cl-letf (((symbol-function 'get-buffer)
                       (lambda (name)
                         (if (equal name "*elfeed-search*")
                             buffer
                           (funcall get-buffer name))))
                      ((symbol-function 'elfeed-search-entries)
                       (lambda (&rest _)
                         (seq-filter
                          (lambda (entry)
                            (memq 'unread (elfeed-entry-tags entry)))
                          entries))))
              (apply #'elfeed-search-update-entry changed))
            (dolist (window (list other (selected-window)))
              (run-hook-with-args 'pre-redisplay-functions window))
            (should (= (length elfeed-search-entries) 119))
            (if (= selected 219)
                (should (eobp))
              (should
               (eq (get-text-property (point) 'elfeed-entry)
                   (nth (if (= selected 49) 150 180) entries)))
              (should (= (- (point) (line-beginning-position)) 10)))
            (save-excursion
              (goto-char (mark))
              (should (eq (get-text-property (point) 'elfeed-entry)
                          (nth (if (= selected 219) 90 191) entries)))
              (should (= (- (point) (line-beginning-position)) 12)))
            (save-excursion
              (goto-char (window-point other))
              (should (eq (get-text-property (point) 'elfeed-entry)
                          (nth (if (= selected 219) 80 181) entries)))
              (should (= (- (point) (line-beginning-position)) 14)))
            (should mark-active)))))))

(ert-deftest tessera-elfeed-rebuilds-layout-on-single-update ()
  (let ((tessera-month-grouping t)
        (tessera-elfeed-search-month-grouping 'inherit))
    (tessera-elfeed-search-tests--with-buffer
      (tessera-elfeed-search-tests--insert-entries '(9 8 7) '(unread))
      (goto-char (point-min))
      (forward-line 1)
      (tessera--month-toggle '(2026 9))
      (dolist (tags '(nil (unread long-user-label)))
        (setf (elfeed-entry-tags (car elfeed-search-entries)) tags)
        (apply #'elfeed-search-update-entry
               (seq-take elfeed-search-entries 2))
        (should tessera--current-entry)
        (should (= (car tessera--current-entry)
                   (line-beginning-position)))
        (should (gethash '(2026 9) tessera--month-folds))
        (should (= (tessera--month-group-unread
                    (car tessera--month-groups))
                   (if tags 1 0)))
        (should
         (equal (mapcar #'tessera--month-group-start
                        tessera--month-groups)
                (mapcar #'tessera--month-entry-start
                        (tessera--month-scan-entries))))
        (goto-char (point-max))
        (forward-line -1)
        (tessera-elfeed-search--previous 1)
        (should (= (line-number-at-pos) 2))
        (tessera-elfeed-search--previous 1)
        (should (= (line-number-at-pos) 2)))
      (tessera--month-toggle '(2026 9))
      (goto-char (point-min))
      (dotimes (_ 3)
        (should (tessera-entry-layout-applied-p (point)))
        (forward-line 1)))))

(ert-deftest tessera-elfeed-folded-month-redraw-preserves-overlays ()
  (let ((tessera-glyph-style 'ascii)
        (tessera-elfeed-search-month-grouping t))
    (tessera-elfeed-search-tests--with-buffer
      (cl-labels
          ((row-decorations (start end)
             (cl-loop
              for overlay in (overlays-in start end)
              when (overlay-get overlay 'tessera-entry-overlay)
              append (delq nil
                           (list (overlay-get overlay 'before-string)
                                 (overlay-get overlay
                                              'after-string))))))
        (let ((entries
               (tessera-elfeed-search-tests--insert-entries
                '(9 8) '(unread))))
          (cl-letf (((symbol-function 'elfeed-search-entries)
                     (lambda (&rest _) entries)))
            (dolist (trigger '(force update))
              (goto-char (point-min))
              (forward-line 1)
              (tessera--month-toggle '(2026 9))
              (should (gethash '(2026 9) tessera--month-folds))
              (when (eq trigger 'force)
                (elfeed-search--update-immediately
                 (current-buffer) :force)
                (should (gethash '(2026 9) tessera--month-folds))
                (should
                 (eq (elfeed-search-selected t) (cadr entries)))
                (should (row-decorations (line-beginning-position)
                                         (line-end-position))))
              (goto-char (point-min))
              (if (eq trigger 'force)
                  (elfeed-search--update-immediately
                   (current-buffer) :force)
                (setf (elfeed-entry-title (car entries))
                      "Updated folded entry")
                (elfeed-search-update-entry (car entries)))
              (should-not (gethash '(2026 9) tessera--month-folds))
              (should (eq (elfeed-search-selected t) (car entries)))
              (let* ((start (line-beginning-position))
                     (end (line-end-position))
                     (decorations (row-decorations start end)))
                (should decorations)
                (should
                 (cl-some
                  (lambda (text)
                    (let ((pos (tessera-tests--property-position
                                'tessera--layout-space t text)))
                      (and pos
                           (memq 'tessera-entry-current-face
                                 (ensure-list
                                  (get-text-property
                                   pos 'face text))))))
                  decorations))
                (tessera-entry-clear-current)
                (should (= (length (row-decorations start end))
                           (length decorations)))))))))))

(ert-deftest tessera-elfeed-read-state-reuses-month-groups ()
  (let ((tessera-month-grouping t)
        (tessera-elfeed-search-month-grouping 'inherit))
    (dolist (folded '(nil t))
      (tessera-elfeed-search-tests--with-buffer
        (tessera-elfeed-search-tests--insert-entries '(9 9 8))
        (goto-char (point-max))
        (forward-line -1)
        (when folded (tessera--month-toggle '(2026 9)))
        (let ((groups tessera--month-groups)
              (visible tessera--month-visible-entries)
              (redisplay (symbol-function 'tessera--month-redisplay))
              (calls 0))
          (dolist (entry (seq-take elfeed-search-entries 2))
            (setf (elfeed-entry-tags entry) '(unread)))
          (cl-letf (((symbol-function 'tessera-month-sync)
                     (lambda () (ert-fail "Rebuilt month data")))
                    ((symbol-function 'tessera--month-redisplay)
                     (lambda (&optional reuse-visible)
                       (cl-incf calls)
                       (funcall redisplay reuse-visible))))
            (apply #'elfeed-search-update-entry
                   (seq-take elfeed-search-entries 2)))
          (should (= calls 1))
          (should (eq groups tessera--month-groups))
          (should (eq visible tessera--month-visible-entries))
          (should (= (tessera--month-group-unread (car groups)) 2))
          (should
           (eq folded (gethash '(2026 9) tessera--month-folds)))
          (goto-char (point-min))
          (should (eq (not folded)
                      (tessera-month-entry-visible-p (point))))
          (when folded (tessera--month-toggle '(2026 9)))
          (goto-char (point-min))
          (dotimes (_ 3)
            (should (tessera-entry-layout-applied-p (point)))
            (forward-line 1))
          ;; A changed date needs a fresh grouping, even when
          ;; a prior entry in the same batch reused its group.
          (setf (elfeed-entry-date (nth 1 elfeed-search-entries))
                (elfeed-entry-date (nth 2 elfeed-search-entries)))
          (let ((sync (symbol-function 'tessera-month-sync))
                (syncs 0))
            (cl-letf (((symbol-function 'tessera-month-sync)
                       (lambda ()
                         (cl-incf syncs)
                         (funcall sync))))
              (apply #'elfeed-search-update-entry
                     (seq-take elfeed-search-entries 2)))
            (should (= syncs 1)))
          (should (equal (mapcar #'tessera--month-group-unread
                                 tessera--month-groups)
                         '(1 1))))))))

(ert-deftest tessera-elfeed-updates-native-rows-under-narrowing ()
  (tessera-elfeed-search-tests--with-buffer
    (tessera-elfeed-search-tests--insert-entries '(9 8 7 6))
    (goto-char (point-min))
    (forward-line 1)
    (let* ((start (point))
           (entry (nth 1 elfeed-search-entries))
           (neighbor (nth 2 elfeed-search-entries))
           (print (symbol-function 'elfeed-search--print-entry))
           redrawn)
      (forward-line 2)
      (narrow-to-region start (point))
      (goto-char (point-min))
      (tessera-elfeed-search--position-point)
      (set-mark (save-excursion (forward-line 1) (point)))
      (setq mark-active t)
      (setf (elfeed-entry-title entry) "Changed title")
      (cl-letf (((symbol-function 'elfeed-search--print-entry)
                 (lambda (item)
                   (push item redrawn)
                   (funcall print item))))
        (elfeed-search-update-entry entry))
      (should (equal redrawn (list entry)))
      (should (looking-at-p "Changed title"))
      (should (= (point) (tessera-entry-point)))
      (should (eq (get-text-property (mark) 'elfeed-entry) neighbor))
      (should mark-active)
      (should
       (eq (get-text-property (point-min) 'elfeed-entry) entry))
      (save-restriction
        (let ((end (point-max)))
          (widen)
          (should (eq (get-text-property end 'elfeed-entry)
                      (nth 3 elfeed-search-entries))))))))

(ert-deftest tessera-elfeed-update-preserves-mark-outside-narrowing ()
  (dolist (index '(0 3))
    (dolist (active '(nil t))
      (tessera-elfeed-search-tests--with-buffer
        (tessera-elfeed-search-tests--insert-entries '(9 8 7 6))
        (goto-char (point-min))
        (forward-line index)
        (move-to-column 10)
        (set-mark (point))
        (setq mark-active active)
        (goto-char (point-min))
        (forward-line 1)
        (let ((start (point))
              (marked (nth index elfeed-search-entries)))
          (forward-line 2)
          (narrow-to-region start (point))
          (goto-char (point-min))
          (tessera-elfeed-search--position-point)
          (setf (elfeed-entry-title marked)
                "A changed title outside narrowing")
          (elfeed-search-update-entry
           marked (nth 1 elfeed-search-entries))
          (should (= (point) (tessera-entry-point)))
          (should (eq mark-active active))
          (should (buffer-narrowed-p))
          (save-restriction
            (widen)
            (goto-char (mark t))
            (should (eq (get-text-property (point) 'elfeed-entry)
                        marked))
            (should (= (current-column) 10))))))))

(ert-deftest tessera-elfeed-navigation-reports-native-commands ()
  (tessera-elfeed-search-tests--with-buffer
    (tessera-elfeed-search-tests--insert-entries '(9 8))
    (goto-char (point-min))
    (pcase-dolist (`(,key ,native ,line)
                   '(("n" next-line 2) ("p" previous-line 1)))
      (let ((this-command (key-binding (kbd key))))
        (call-interactively this-command)
        (should (eq this-command native))
        (should (= (line-number-at-pos) line))))))

;;;; Buffer lifecycle

(ert-deftest tessera-elfeed-search-restores-setting-locality ()
  (dolist (local '(nil t))
    (let ((updates 0)
          (elfeed-search-print-entry-function #'ignore)
          (tessera-entry-layout 'single-line))
      (cl-letf (((symbol-function 'elfeed-search--update-immediately)
                 (lambda (&rest _)
                   (setq updates (1+ updates)))))
        (with-temp-buffer
          (setq major-mode 'elfeed-search-mode)
          (when local
            (setq-local elfeed-search-print-entry-function #'ignore)
            (setq-local tessera-entry-layout 'single-line))
          (unwind-protect
              (progn
                (tessera-elfeed-search--enable)
                (should (eq elfeed-search-print-entry-function
                            #'tessera-elfeed-search-print-entry))
                (should (eq tessera-entry-layout 'two-line))
                (should (memq
                         #'tessera-elfeed-search--apply-layout
                         elfeed-search-update-hook))
                (should (memq #'tessera-elfeed-search--prepare
                              post-command-hook))
                (should (memq #'tessera-elfeed-search--prepare
                              pre-redisplay-functions)))
            (tessera-elfeed-search--disable))
          (should-not (memq #'tessera-elfeed-search--prepare
                            post-command-hook))
          (should-not tessera--current-entry)
          (should-not (memq #'tessera-elfeed-search--prepare
                            pre-redisplay-functions))
          (should (eq (local-variable-p
                       'elfeed-search-print-entry-function) local))
          (should (eq elfeed-search-print-entry-function #'ignore))
          (should (eq (local-variable-p 'tessera-entry-layout) local))
          (should (eq tessera-entry-layout 'single-line))
          (should-not
           (memq #'tessera-elfeed-search--apply-layout
                 elfeed-search-update-hook))
          (should (= updates 2)))))))

(ert-deftest tessera-elfeed-search-lifecycle-is-idempotent ()
  (tessera-elfeed-search-tests--with-isolated-navigation
    (let ((elfeed-search-mode-hook nil)
          (elfeed-update-hook (copy-sequence elfeed-update-hook))
          (elfeed-update-init-hook
           (copy-sequence elfeed-update-init-hook))
          (tessera--entry-backends (make-hash-table :test #'eq))
          (tracked (advice-member-p
                    #'tessera-elfeed-search--observe-update
                    'elfeed--update-feed)))
      (cl-letf (((symbol-function 'elfeed-search-update) #'ignore)
                ((symbol-function 'tessera-elfeed-search--refresh)
                 #'ignore))
        (with-temp-buffer
          (elfeed-search-mode)
          (unwind-protect
              (progn
                (tessera-elfeed--enable-search)
                (tessera-elfeed--enable-search)
                (should tessera-elfeed-search--active)
                (should
                 (gethash 'elfeed-search tessera--entry-backends))
                (should (equal tessera-elfeed-search--navigation-users
                               (list (current-buffer)))))
            (unwind-protect
                (progn
                  (tessera-elfeed-search--disable)
                  (tessera-elfeed-search--disable))
              (unless tracked
                (tessera-elfeed-search--header-line-track nil))))
          (should-not tessera-elfeed-search--active)
          (should-not tessera-elfeed-search--navigation-users)
          (unless tracked
            (should-not (advice-member-p
                         #'tessera-elfeed-search--observe-update
                         'elfeed--update-feed))))))))

(ert-deftest tessera-elfeed-search-major-mode-change-cleans-layout ()
  (tessera-elfeed-search-tests--with-isolated-navigation
    (tessera-elfeed-search-tests--with-buffer
      (let ((inhibit-read-only t))
        (elfeed-search--print-entry
         (tessera-elfeed-search-tests--entry))
        (insert "\n"))
      (goto-char (point-min))
      (tessera-elfeed-search--apply-layout)
      (let ((overlays (overlays-in (point-min) (point-max)))
            (markers (seq-take tessera--current-entry 2))
            (forbid (lambda (&rest _)
                      (ert-fail "Redrew on major-mode change"))))
        (should overlays)
        (should markers)
        (advice-add 'elfeed-search--update-immediately :before forbid)
        (unwind-protect
            (fundamental-mode)
          (advice-remove 'elfeed-search--update-immediately forbid))
        (should-not tessera-elfeed-search--active)
        (should-not (memq (current-buffer)
                          tessera-elfeed-search--navigation-users))
        (should-not (advice-member-p
                     #'tessera-elfeed-search--redraw
                     'elfeed-search--update-immediately))
        (should-not (seq-some #'overlay-buffer overlays))
        (should-not (seq-some #'marker-buffer markers))))))

(ert-deftest tessera-elfeed-search-restore-clears-outside-narrowing ()
  (tessera-elfeed-search-tests--with-buffer
    (tessera-elfeed-search-tests--insert-entries '(9 8))
    (let* ((separator (make-overlay (point-min) (point-min)))
           (original
            (propertize "Sep\n" 'face 'elfeed-search-separator-face)))
      (overlay-put separator 'category 'elfeed-search-separator)
      (overlay-put separator 'before-string original)
      (tessera-elfeed-search--style-separators)
      (goto-char (point-min))
      (forward-line 1)
      (narrow-to-region (point) (point-max))
      (tessera-elfeed-search--restore-native-state)
      (should (buffer-narrowed-p))
      (widen)
      (should-not (cl-some (lambda (overlay)
                             (overlay-get overlay
                                          'tessera-entry-overlay))
                           (overlays-in (point-min) (point-max))))
      (should (eq original (overlay-get separator 'before-string)))
      (should-not (overlay-get separator
                               'tessera-elfeed-search-separator)))))

(ert-deftest tessera-elfeed-search-enable-failure-restores-state ()
  (tessera-elfeed-search-tests--with-isolated-navigation
    (let ((elfeed-search-print-entry-function #'ignore)
          (tessera-entry-layout 'single-line)
          (elfeed-search-separator-date-format "%Y")
          (tessera--header-line-buffers nil)
          (tessera--header-line-timer nil)
          (refresh-count 0))
      (unwind-protect
          (cl-letf
              (((symbol-function 'elfeed-search--update-immediately)
                (lambda (&rest _)
                  (let ((inhibit-read-only t))
                    (erase-buffer)
                    (if (= (cl-incf refresh-count) 1)
                        (progn
                          (insert "Partial Tessera row")
                          (error "Refresh failed"))
                      (insert "Native row"))))))
            (with-temp-buffer
              (setq major-mode 'elfeed-search-mode)
              (should
               (equal (should-error (tessera-elfeed-search--enable)
                                    :type 'error)
                      '(error "Refresh failed")))
              (should (= refresh-count 2))
              (should (equal (buffer-string) "Native row"))
              (should-not tessera-elfeed-search--active)
              (should-not tessera-elfeed-search--navigation-users)
              (should-not tessera--header-line-buffers)
              (should-not (assq 'tessera-elfeed-search--active
                                minor-mode-map-alist))
              (should-not (local-variable-p
                           'elfeed-search-print-entry-function))
              (should-not (local-variable-p 'tessera-entry-layout))
              (should-not
               (local-variable-p
                'elfeed-search-separator-date-format))
              (should-not tessera-elfeed-search--saved-settings)))
        (when (timerp tessera--header-line-timer)
          (cancel-timer tessera--header-line-timer))))))

(ert-deftest tessera-elfeed-search-disable-failure-restores-state ()
  (tessera-elfeed-search-tests--with-isolated-navigation
    (let ((elfeed-search-print-entry-function #'ignore)
          (tessera-entry-layout 'single-line)
          (elfeed-search-separator-date-format "%Y")
          (tessera--header-line-buffers nil)
          (tessera--header-line-timer nil)
          (refresh-count 0))
      (unwind-protect
          (cl-letf
              (((symbol-function 'elfeed-search--update-immediately)
                (lambda (&rest _)
                  (when (= (cl-incf refresh-count) 2)
                    (error "Refresh failed")))))
            (with-temp-buffer
              (setq major-mode 'elfeed-search-mode)
              (tessera-elfeed-search--enable)
              (should
               (equal (should-error (tessera-elfeed-search--disable)
                                    :type 'error)
                      '(error "Refresh failed")))
              (should (= refresh-count 2))
              (should-not tessera-elfeed-search--active)
              (should-not tessera-elfeed-search--navigation-users)
              (should-not tessera--header-line-buffers)
              (should-not (assq 'tessera-elfeed-search--active
                                minor-mode-map-alist))
              (should-not (local-variable-p
                           'elfeed-search-print-entry-function))
              (should-not (local-variable-p 'tessera-entry-layout))
              (should-not
               (local-variable-p
                'elfeed-search-separator-date-format))
              (should-not tessera-elfeed-search--saved-settings)))
        (when (timerp tessera--header-line-timer)
          (cancel-timer tessera--header-line-timer))))))

(ert-deftest tessera-elfeed-disable-and-rollback-preserve-positions
    ()
  (let ((feed-id "https://example.invalid/feed")
        (tessera-glyph-style 'ascii)
        (tessera-elfeed-search-month-grouping nil))
    (dolist (active '(nil t))
      (let ((global-minor-modes (copy-sequence global-minor-modes))
            (elfeed-db '(:version 4))
            (elfeed-db-feeds (make-hash-table :test #'equal))
            (elfeed-search--last-update elfeed-search--last-update)
            (elfeed-search-max-entries nil)
            (elfeed-search-mode-hook nil)
            (tessera-elfeed-search-glyphs nil)
            (tessera-month-glyphs nil)
            (tessera-elfeed-mode nil)
            (tessera-elfeed-mode-hook nil)
            (tessera-elfeed--installed nil)
            (tessera--glyph-change-functions nil)
            (tessera--month-change-functions nil)
            (tessera--header-line-buffers nil)
            (tessera--header-line-timer nil)
            (tessera--entry-backends (make-hash-table :test #'eq))
            (tessera-elfeed-search--navigation-users nil)
            (tessera-elfeed-search--requests nil)
            (tessera-elfeed-search--update-failed nil)
            (minor-mode-map-alist
             (copy-sequence minor-mode-map-alist))
            (header-tracked
             (advice-member-p
              #'tessera-elfeed-search--observe-update
              'elfeed--update-feed))
            (nav-tracked
             (advice-member-p
              #'tessera-elfeed-search--redraw
              'elfeed-search--update-immediately)))
        (puthash feed-id
                 (elfeed-feed--create :id feed-id :title "Feed")
                 elfeed-db-feeds)
        (with-temp-buffer
          (setq major-mode 'elfeed-search-mode)
          (setq-local elfeed-search-filter "")
          (let ((buffer (current-buffer))
                (entries
                 (cl-loop
                  for month in '(9 8 7 6)
                  for index from 0
                  collect
                  (let ((entry
                         (tessera-elfeed-search-tests--entry
                          nil nil (cons "feed" index))))
                    (setf (elfeed-entry-date entry)
                          (float-time
                           (encode-time 0 0 12 1 month 2026)))
                    entry))))
            (setq-local elfeed-search-entries entries)
            (tessera-tests--with-mode-buffers
             (list buffer)
             (unwind-protect
                 (cl-letf (((symbol-function 'elfeed-search-entries)
                            (lambda (&rest _) entries)))
                   (tessera-elfeed-mode 1)
                   (should
                    (text-property-not-all
                     (point-min) (point-max)
                     'tessera--entry-layout nil))
                   (goto-char (point-min))
                   (forward-char 6)
                   (set-mark (point))
                   (setq mark-active active
                         deactivate-mark nil)
                   (goto-char (point-min))
                   (forward-line 1)
                   (let ((start (+ (point) 3))
                         (end (+ (line-beginning-position 3) 14)))
                     (narrow-to-region start end)
                     (goto-char (+ start 3)))
                   (tessera-tests--check-redraw-positions
                    'elfeed-entry
                    (lambda ()
                      (tessera-elfeed-mode -1)))
                   (should-not tessera-elfeed-mode)
                   (should-not tessera-elfeed-search--active)
                   (should-not
                    (save-restriction
                      (widen)
                      (text-property-not-all
                       (point-min) (point-max)
                       'tessera--entry-layout nil)))
                   (cl-letf
                       (((symbol-function
                          'tessera-elfeed-search--header-line-enable)
                         (lambda () (error "Header failed"))))
                     (tessera-tests--check-redraw-positions
                      'elfeed-entry
                      (lambda ()
                        (should
                         (equal
                          (should-error (tessera-elfeed-mode 1)
                                        :type 'error)
                          '(error "Header failed"))))))
                   (should-not tessera-elfeed-mode)
                   (should-not tessera-elfeed-search--active)
                   (should-not
                    (save-restriction
                      (widen)
                      (text-property-not-all
                       (point-min) (point-max)
                       'tessera--entry-layout nil))))
               (tessera-elfeed-mode -1)
               (when (timerp tessera--header-line-timer)
                 (cancel-timer tessera--header-line-timer))
               (when header-tracked
                 (tessera-elfeed-search--header-line-track t))
               (when nav-tracked
                 (tessera-elfeed-search--navigation t))))))))))

(provide 'tessera-elfeed-search-tests)
;;; tessera-elfeed-search-tests.el ends here
