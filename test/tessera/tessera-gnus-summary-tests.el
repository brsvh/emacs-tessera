;;; tessera-gnus-summary-tests.el --- Gnus entry tests  -*- lexical-binding: t; -*-

;;; Commentary:

;; Regression tests for native mark identity and Tessera rendering.

;;; Code:

(require 'ert)
(require 'mm-decode)
(require 'tessera-gnus)
(require 'tessera-gnus-summary)
(require 'tessera-gnus-test-support)
(require 'tessera-test-support)

(defvar gnus-article-prepare-hook)
(defvar gnus-part-display-hook)
(defvar gnus-registry-db)

(tessera-gnus-summary--register)

;;;; Fixtures

(defun tessera-gnus-tests--header ()
  "Return a native article header for tests."
  (make-full-mail-header
   42 "A useful article" "Test Author <author@example.invalid>"
   "Tue, 8 Sep 2026 12:00:00 +0800" "<test@example.invalid>"))

(defun tessera-gnus-tests--metadata (&optional unread)
  "Return article metadata, optionally UNREAD."
  (list :marks
        (string (if unread gnus-unread-mark gnus-read-mark)
                gnus-no-mark gnus-no-mark gnus-no-mark)
        :author "Test Author"
        :group "nnmaildir+test:inbox"))

(defun tessera-gnus-tests--insert ()
  "Insert two test articles with native identifiers."
  (dotimes (index 2)
    (let ((start (point)))
      (insert (tessera-gnus-summary--render
               (tessera-gnus-tests--header)
               (tessera-gnus-tests--metadata)) "\n")
      (put-text-property start (point) 'gnus-number (+ 42 index))))
  (goto-char (point-min)))

(defun tessera-gnus-tests--prepare-dummy-summary (headers)
  "Populate the current buffer as a Gnus dummy-root summary.
HEADERS are native mail headers prepared with
`gnus-summary-prepare'."
  (let ((gnus-summary-mode-hook nil)
        (gnus-format-specs (copy-tree gnus-format-specs)))
    (gnus-summary-mode)
    (let ((inhibit-read-only t)
          (numbers (mapcar #'mail-header-number headers)))
      (setq-local gnus-newsgroup-name "test.dummy"
                  gnus-newsgroup-dependencies (gnus-make-hashtable 10)
                  gnus-newsgroup-headers headers
                  gnus-newsgroup-unreads (copy-sequence numbers)
                  gnus-newsgroup-limit (copy-sequence numbers)
                  gnus-summary-buffer (current-buffer))
      (dolist (header headers)
        (gnus-dependencies-add-header
         header gnus-newsgroup-dependencies nil))
      (gnus-update-format-specifications nil 'summary-dummy)
      (gnus-update-format-specifications nil 'summary)
      (gnus-update-summary-mark-positions)
      (gnus-summary-prepare))))

(defmacro tessera-gnus-tests--with-isolated-mode
    (buffers-form &rest body)
  "Run BODY with isolated global `tessera-gnus-mode' state.
BUFFERS-FORM evaluates to test buffers visible to
`tessera--map-mode-buffers'."
  (declare (indent 1) (debug (form body)))
  (let ((header-tracked (make-symbol "header-tracked"))
        (folds-tracked (make-symbol "folds-tracked"))
        (nav-tracked (make-symbol "nav-tracked"))
        (prepare-tracked (make-symbol "prepare-tracked"))
        (content-tracked (make-symbol "content-tracked")))
    `(let ((global-minor-modes
            (remq 'tessera-gnus-mode
                  (copy-sequence global-minor-modes)))
           (tessera-gnus-mode nil)
           (tessera-gnus-mode-hook nil)
           (tessera-gnus--installed nil)
           (gnus-summary-mode-hook nil)
           (gnus-format-specs (copy-tree gnus-format-specs))
           (gnus-article-prepare-hook nil)
           (gnus-part-display-hook nil)
           (tessera-gnus-summary--prepare-users nil)
           (tessera--glyph-change-functions nil)
           (tessera--month-change-functions nil)
           (tessera--header-line-buffers nil)
           (tessera--header-line-timer nil)
           (tessera--entry-backends (make-hash-table :test #'eq))
           (,header-tracked
            (advice-member-p
             #'tessera-gnus-summary--observe-rescan
             'gnus-summary-reselect-current-group))
           (,folds-tracked
            (advice-member-p
             #'tessera-gnus-summary--fold-changed
             'gnus-summary-hide-thread))
           (,nav-tracked
            (advice-member-p
             #'tessera-gnus-summary--horizontal-recenter
             'gnus-horizontal-recenter))
           (,prepare-tracked
            (advice-member-p
             #'tessera-gnus-summary--around-prepare
             'gnus-summary-prepare))
           (,content-tracked
            (advice-member-p
             #'tessera-gnus-article--remember-disposition
             'mm-dissect-multipart)))
       (tessera-tests--with-mode-buffers
        ,buffers-form
        (unwind-protect
            (progn ,@body)
          (tessera-gnus-mode -1)
          (when (timerp tessera--header-line-timer)
            (cancel-timer tessera--header-line-timer))
          (tessera-gnus-summary--header-line-track ,header-tracked)
          (tessera-gnus-summary--track-folds ,folds-tracked)
          (tessera-gnus-summary--navigation ,nav-tracked)
          (tessera-gnus-summary--track-prepare ,prepare-tracked)
          (tessera-gnus-article--track-content ,content-tracked))))))

;;;; Article metadata and content state

(defun tessera-gnus-tests--metadata-header (&optional extra)
  "Return a native header with EXTRA fields."
  (let ((header (make-full-mail-header
                 42 "Subject" "Author" "" "<metadata@test>")))
    (setf (mail-header-extra header) extra)
    header))

(ert-deftest tessera-gnus-summary-labels-merge-sources ()
  (let ((gnus-registry-db t))
    (cl-letf (((symbol-function 'gnus-registry-get-id-key)
               (lambda (_id _key) '(Work Later))))
      (should
       (equal
        (tessera-gnus-summary-label-data
         (tessera-gnus-tests--metadata-header
          '((X-GM-LABELS . "(\"Work\" \"Two words\")")
            (Keywords . "Work, release,\n multi line"))))
        '(("Work" "Keywords" "Gmail" "Registry")
          ("Later" "Registry") ("Two words" "Gmail")
          ("release" "Keywords") ("multi line" "Keywords")))))))

(ert-deftest tessera-gnus-summary-unknown-is-not-absent ()
  (let ((header (tessera-gnus-tests--metadata-header))
        (tessera-gnus-summary--content-cache nil))
    (should (eq (plist-get (tessera-gnus-summary--content-data header)
                           :attachment) 'unknown))
    (with-temp-buffer
      (let ((handle
             (mm-make-handle (current-buffer) '("text/plain"))))
        (should (tessera-gnus-summary--observe-content header handle))
        (should-not (tessera-gnus-summary--observe-content
                     header handle))
        (should-not (plist-get (tessera-gnus-summary--content-data
                                header)
                               :attachment))))))

(ert-deftest tessera-gnus-summary-header-hints-preserve-unknowns ()
  (let ((data (tessera-gnus-summary--content-data
               (tessera-gnus-tests--metadata-header
                '((Content-Type . "multipart/signed; boundary=x"))))))
    (should (eq (plist-get data :signature) 'present))
    (should (eq (plist-get data :attachment) 'unknown))
    (should (eq (plist-get data :encryption) 'unknown))))

(ert-deftest tessera-gnus-content-cache-prunes-removed-articles ()
  (with-temp-buffer
    (let* ((header (tessera-gnus-tests--header))
           (gnus-newsgroup-headers (list header))
           (tessera-gnus-summary--active t)
           (tessera-gnus-summary--content-cache
            (make-hash-table :test #'equal))
           (key (tessera-gnus-summary--content-key header)))
      (puthash key 'retained tessera-gnus-summary--content-cache)
      (puthash "<removed@test>" 'old
               tessera-gnus-summary--content-cache)
      (tessera-gnus-summary--prepare)
      (should (= (hash-table-count
                  tessera-gnus-summary--content-cache) 1))
      (should (eq (gethash key tessera-gnus-summary--content-cache)
                  'retained))
      (setq gnus-newsgroup-headers nil)
      (tessera-gnus-summary--prepare)
      (should (zerop (hash-table-count
                      tessera-gnus-summary--content-cache))))))

(ert-deftest tessera-gnus-content-slots-share-one-observation ()
  (let ((calls 0)
        (original
         (symbol-function 'tessera-gnus-summary--content-data)))
    (cl-letf (((symbol-function 'tessera-gnus-summary--content-data)
               (lambda (header)
                 (cl-incf calls)
                 (funcall original header))))
      (tessera-gnus-summary--render
       (tessera-gnus-tests--header) (tessera-gnus-tests--metadata)))
    (should (= 1 calls))))

;;;; Fields and native marks

(ert-deftest tessera-gnus-authors-use-names-with-address-fallback ()
  (with-temp-buffer
    (let ((gnus-summary-buffer (current-buffer))
          (gnus-summary-to-prefix "Recipient: ")
          (gnus-ignored-from-addresses "self@example.test"))
      (dolist (spec
               '(("Alex Jr. <alex@example.test>" nil "Alex Jr.")
                 ("<alex@example.test>" nil "alex@example.test")
                 ("Self <self@example.test>"
                  "=?UTF-8?B?5p2O5piO?= <li@example.test>" "Self")
                 ("Self <self@example.test>"
                  "<li@example.test>" "Self")
                 ("<self@example.test>"
                  "<li@example.test>" "self@example.test")
                 ("Self <self@example.test>" nil "Self")))
        (let* ((header (tessera-gnus-tests--header))
               (from (car spec)))
          (setf (mail-header-from header) from
                (mail-header-extra header)
                (append (when (cadr spec) `((To . ,(cadr spec))))
                        '((Newsgroups . "example.news"))))
          (let* ((metadata
                  (plist-put (tessera-gnus-tests--metadata t) :author
                             (tessera-gnus-summary--author-name
                              from)))
                 (rendered
                  (tessera-gnus-summary--render header metadata)))
            (should (equal (plist-get metadata :author) (nth 2 spec)))
            (should (string-match-p
                     (regexp-quote (nth 2 spec)) rendered))
            (when (cadr spec)
              (let ((help (tessera-tests--property-position
                           'help-echo
                           (concat "From: " from
                                   "\nTo: " (cadr spec)) rendered)))
                (should help))))))
      (should (equal gnus-summary-to-prefix "Recipient: "))
      (should (equal gnus-ignored-from-addresses
                     "self@example.test")))))

(ert-deftest tessera-gnus-prefix-preserves-native-marks ()
  (let* ((tessera-glyph-style 'ascii)
         (tessera-entry-layout 'two-line)
         (metadata (tessera-gnus-tests--metadata t))
         (marks (copy-sequence (plist-get metadata :marks)))
         (result (tessera-gnus-summary--render
                  (tessera-gnus-tests--header) metadata)))
    (should (equal-including-properties
             (plist-get metadata :marks) marks))
    (should (equal (substring-no-properties result 0 4)
                   (plist-get metadata :marks)))
    (should (equal (get-text-property 0 'display result)
                   '(space :width 0)))
    (should (equal (get-text-property 0 'mouse-face result)
                   '(:inherit nil)))
    (should-not (get-text-property 0 'composition result))
    (should-not (string-match-p "\n" result))
    (should (tessera-tests--property-position
             'display "\n" result 4))
    (dolist (placement
             (car (get-text-property
                   0 'tessera--entry-layout result)))
      (should (or (= (car placement) 0)
                  (>= (car placement) 4))))))

(ert-deftest tessera-gnus-custom-marks-register-all-native-slots ()
  (let* ((tessera-gnus-summary-glyphs nil)
         (variables
          (cons 'gnus-no-mark
                (cl-loop for spec in tessera-gnus-summary--states
                         append (mapcar #'cadr (cddr spec)))))
         (defaults
          (mapcar (lambda (symbol)
                    (eval (car (get symbol 'standard-value)) t))
                  variables)))
    (cl-progv variables defaults
      (dolist (spec tessera-gnus-summary--states)
        (dolist (entry (cddr spec))
          (dolist (character '(?~ ?•))
            (let* ((mark (cadr entry))
                   (tessera--entry-backends
                    (make-hash-table :test #'eq))
                   (marks
                    (apply
                     #'string
                     (cl-loop for index below 4
                              collect (if (eq index (cadr spec))
                                          character
                                        gnus-no-mark))))
                   (context (make-tessera-entry-context
                             :metadata (list :marks marks))))
              (cl-progv (list mark) (list character)
                (tessera-gnus-summary--register)
                (let* ((backend
                        (gethash 'gnus-summary
                                 tessera--entry-backends))
                       (slot (seq-find
                              (lambda (slot)
                                (eq (tessera-glyph-slot-name slot)
                                    (car spec)))
                              (tessera--entry-backend-glyph-slots
                               backend)))
                       (variant
                        (assq (car entry)
                              (tessera-glyph-slot-glyphs slot)))
                       (glyph (plist-get (cdr variant) :glyph))
                       (expected
                        (if (= character ?~) ?~
                          (eval (car (get mark 'standard-value)) t)))
                       (tessera-glyph-style 'ascii))
                  (should
                   (eq (funcall (tessera-glyph-slot-selector slot)
                                context)
                       (car entry)))
                  (should (equal (tessera-glyph-render glyph context)
                                 (char-to-string expected)))
                  (should (= (symbol-value mark) character)))))))))))

(ert-deftest tessera-gnus-custom-marks-preserve-rendering-and-state ()
  (let ((gnus-unread-mark ?•)
        (gnus-read-mark ?○)
        (gnus-process-mark ?◆)
        (gnus-downloaded-mark ?✓)
        (gnus-score-over-mark ?↑)
        (tessera-gnus-summary-glyphs nil)
        (tessera--entry-backends (make-hash-table :test #'eq)))
    (tessera-gnus-summary--register)
    (cl-letf (((symbol-function 'display-graphic-p)
               (lambda (&optional _display) t))
              ((symbol-function 'char-displayable-p)
               (lambda (_character) t))
              ((symbol-function 'tessera--string-pixel-width)
               (lambda (text &optional _buffer)
                 (* (frame-char-width) (string-width text))))
              ((symbol-function 'tessera--nerd-icons-available-p)
               (lambda () t))
              ((symbol-function 'nerd-icons-mdicon)
               (lambda (name)
                 (if (equal name "nf-md-email") "N" "I"))))
      (dolist (style '(ascii unicode nerd-icons))
        (let* ((tessera-glyph-style style)
               (metadata (tessera-gnus-tests--metadata t))
               (marks (string gnus-unread-mark gnus-process-mark
                              gnus-downloaded-mark
                              gnus-score-over-mark))
               (context (make-tessera-entry-context
                         :metadata (list :marks marks)))
               (expected (pcase style
                           ('ascii " ") ('unicode "●") (_ "N"))))
          (setq metadata (plist-put metadata :marks marks))
          (let* ((text (tessera-gnus-summary--render
                        (tessera-gnus-tests--header) metadata))
                 (position (tessera-tests--property-position
                            'help-echo "Unread" text 4)))
            (should position)
            (should (equal (substring text position (1+ position))
                           expected))
            (should (equal (substring-no-properties text 0 4)
                           marks)))
          (should (tessera-gnus-summary--unread-p context))
          (should (eq (tessera-gnus-summary--state 'secondary context)
                      'processable))
          (setf (tessera-entry-context-metadata context)
                (tessera-gnus-tests--metadata))
          (should-not (tessera-gnus-summary--unread-p context)))))))

(ert-deftest tessera-gnus-custom-mark-rejects-invalid-default ()
  (let ((gnus-unread-mark ?•)
        (tessera--entry-backends (make-hash-table :test #'eq)))
    (dolist (default '(nil (?•) ("x")))
      (cl-letf (((get 'gnus-unread-mark 'standard-value) default))
        (should-error (tessera-gnus-summary--register) :type 'error)
        (should-not (gethash 'gnus-summary tessera--entry-backends))
        (should (= gnus-unread-mark ?•))))))

;;;; Highlighting and native faces

(ert-deftest tessera-gnus-current-highlights-entry ()
  (let ((gnus-show-threads t)
        (gnus-newsgroup-headers nil)
        (tessera--entry-backends
         (copy-hash-table tessera--entry-backends))
        (tessera-entry-layout 'two-line)
        (tessera-glyph-style 'ascii))
    (with-temp-buffer
      (tessera-gnus-summary--register)
      (tessera-tests--gnus-rows)
      (unwind-protect
          (progn
            (tessera-gnus-summary--enable)
            (tessera-gnus-summary--prepare)
            (goto-char (tessera-entry-point))
            (run-hooks 'post-command-hook)
            (should (memq 'tessera-entry-current-face
                          (get-char-property (point) 'face)))
            (save-excursion
              (beginning-of-line)
              (search-forward "Subject 1")
              (should
               (eq
                'tessera-gnus-summary-thread-unread-subject-face
                (get-char-property (1- (point)) 'face)))
              (should (get-text-property
                       (point) 'tessera--thread-heading)))
            (forward-line 1)
            (goto-char (tessera-entry-point))
            (run-hooks 'post-command-hook)
            (should (memq 'tessera-entry-current-face
                          (get-char-property (point) 'face))))
        (tessera-gnus-summary--disable)))))

(ert-deftest tessera-gnus-restores-faces-after-native-highlighting ()
  (with-temp-buffer
    (let ((tessera-glyph-style 'ascii)
          (tessera-entry-layout 'two-line)
          (tessera-gnus-summary--active t))
      (tessera-gnus-tests--insert)
      (put-text-property (point-min) (line-end-position)
                         'face 'gnus-summary-normal-read)
      (tessera-gnus-summary--update-line)
      (let ((position
             (tessera-tests--property-position
              'help-echo "A useful article" nil
              (point-min) (line-end-position))))
        (should (memq 'tessera-gnus-summary-subject-face
                      (get-text-property position 'face)))))))

;;;; Month grouping

(ert-deftest tessera-gnus-month-search-skips-folded-results ()
  (with-temp-buffer
    (insert "abc")
    (let ((tessera-gnus-summary--active t)
          (tessera--month-enabled t)
          (tessera--month-navigation t)
          (fold (make-overlay 2 3)))
      (overlay-put fold 'tessera-month-overlay 'fold)
      (goto-char 1)
      (should
       (= 3
          (tessera-gnus-summary--search-forward
           (lambda ()
             (when (< (point) 3)
               (forward-char)
               (point))))))
      (goto-char 2)
      (should-not
       (tessera-gnus-summary--search-forward
        (lambda () (point))))
      (should (= (point) 2))
      ;; Checking the current line must advance past a folded unread
      ;; article instead of looping on it.
      (let ((gnus-summary-check-current t))
        (goto-char 2)
        (should
         (= 3
            (tessera-gnus-summary--search-forward
             (lambda ()
               (cond
                (gnus-summary-check-current (point))
                ((< (point) 3)
                 (forward-char)
                 (point)))))))
        (should gnus-summary-check-current)
        (goto-char 2)
        (should-not
         (tessera-gnus-summary--search-forward
          (lambda ()
            (when gnus-summary-check-current (point)))))
        (should (= (point) 2))
        (should gnus-summary-check-current))
      ;; Non-navigation callers such as `gnus-kill' still see
      ;; articles inside folded months.
      (let ((tessera--month-navigation nil))
        (goto-char 1)
        (should
         (= 2
            (tessera-gnus-summary--search-forward
             (lambda ()
               (when (< (point) 3)
                 (forward-char)
                 (point))))))
        (should (= (point) 2)))))
  (with-temp-buffer
    (let ((gnus-show-threads nil)
          (gnus-summary-check-current nil)
          (tessera-month-grouping t)
          (tessera-gnus-summary-month-grouping 'inherit)
          (tessera-glyph-style 'ascii))
      (setq major-mode 'gnus-summary-mode)
      (setq-local tessera-gnus-summary--active t
                  tessera--month-enabled t
                  tessera--month-thread-date 'latest)
      (tessera-tests--gnus-rows '(0 0 0))
      (cl-loop for data in gnus-newsgroup-data
               for date in '("Tue, 15 Sep 2026 12:00:00 +0000"
                             "Sat, 15 Aug 2026 12:00:00 +0000"
                             "Wed, 15 Jul 2026 12:00:00 +0000")
               do (setf (mail-header-date (gnus-data-header data))
                        date))
      (tessera-gnus-summary--sync-buffer t)
      (tessera-gnus-summary--prepare)
      (goto-char (point-min))
      (tessera--month-toggle '(2026 8))
      (tessera-gnus-tests--with-navigation
       (gnus-summary-goto-subject 1)
       (let ((tessera--month-navigation t))
         (should (= 3 (gnus-summary-search-forward))))
       (gnus-summary-goto-subject 1)
       (let ((tessera--month-navigation nil))
         (should (= 2 (gnus-summary-search-forward))))))))

(ert-deftest tessera-gnus-month-heading-keeps-primary-click ()
  (save-window-excursion
    (with-temp-buffer
      (use-local-map (copy-keymap gnus-summary-mode-map))
      (let* ((window (selected-window))
             (group
              (make-tessera--month-group
               :key '(2026 9)
               :time (encode-time 0 0 0 1 9 2026)
               :unread 0
               :total 1))
             (text
              (tessera--month-compose-header
               group nil 80 1 nil))
             (index
              (tessera-tests--property-position
               'tessera-month-key '(2026 9) text))
             (position
              (list window 1 '(0 . 0) 0
                    (cons text index))))
        (set-window-buffer window (current-buffer))
        (should
         (equal (mouse-on-link-p position) [mouse-1]))
        (should
         (eq (key-binding [mouse-1] nil t position)
             #'tessera--month-mouse-toggle))
        (should
         (eq (key-binding [mouse-2] nil t position)
             #'gnus-mouse-pick-article))))))

(ert-deftest tessera-gnus-month-goto-keeps-article-selection ()
  (with-temp-buffer
    (insert "summary row")
    (let ((context
           (make-tessera-entry-context
            :object (tessera-gnus-tests--header)))
          (gnus-newsgroup-data
           (list (gnus-data-make 42 nil 4 nil 0)))
          (gnus-newsgroup-data-reverse nil)
          (overlay-arrow-position (copy-marker 2))
          positioned)
      (cl-letf (((symbol-function 'gnus-summary-goto-subject)
                 (lambda (&rest _)
                   (ert-fail "Month move selected an article")))
                ((symbol-function 'gnus-summary-display-article)
                 (lambda (&rest _)
                   (ert-fail "Month move displayed an article")))
                ((symbol-function 'gnus-summary-position-point)
                 (lambda () (setq positioned (point)))))
        (tessera-gnus-summary--month-goto context)
        (should (= positioned 4))
        (should (= overlay-arrow-position 2))))))

(ert-deftest tessera-gnus-month-click-folds-and-expands ()
  (with-temp-buffer
    (let ((gnus-show-threads nil)
          (tessera-month-grouping t)
          (tessera-gnus-summary-month-grouping 'inherit)
          (tessera-gnus-summary--active t)
          (tessera--month-enabled t)
          (tessera--month-thread-date 'latest))
      (use-local-map (copy-keymap gnus-summary-mode-map))
      (tessera-tests--gnus-rows '(0 0))
      (setf (mail-header-date
             (gnus-data-header (cadr gnus-newsgroup-data)))
            "Sat, 15 Aug 2026 12:00:00 +0000")
      (tessera-gnus-summary--sync-buffer t)
      (tessera-gnus-summary--prepare)
      (save-window-excursion
        (set-window-buffer (selected-window) (current-buffer))
        (tessera--month-window-change (selected-window))
        (cl-letf (((symbol-function 'gnus-summary-select-article)
                   (lambda (&rest _) (ert-fail "Opened article"))))
          (tessera-tests--click-month '(2026 9))
          (should (gethash '(2026 9) tessera--month-folds))
          (should (= (get-text-property (point) 'gnus-number) 2))
          (tessera-tests--click-month '(2026 9))
          (should-not (gethash '(2026 9) tessera--month-folds))
          (should-not (invisible-p (point-min))))))))

(ert-deftest tessera-gnus-month-sorting-follows-date-policy ()
  (dolist (subthread '(gnus-thread-sort-functions (local-sort)))
    (let ((gnus-thread-sort-functions '(native-thread-sort))
          (gnus-subthread-sort-functions subthread)
          (gnus-article-sort-functions '(native-article-sort)))
      (with-temp-buffer
        (setq-local tessera--month-enabled t
                    tessera--month-thread-date 'latest)
        (should (tessera-gnus-summary--update-month-sorting))
        (should
         (equal gnus-thread-sort-functions
                tessera-gnus-summary--latest-month-sort-functions))
        (should
         (equal gnus-article-sort-functions
                tessera-gnus-summary--month-article-sort-functions))
        (should (equal gnus-subthread-sort-functions
                       (if (symbolp subthread)
                           '(native-thread-sort)
                         subthread)))
        (setq-local tessera--month-thread-date 'root)
        (should (tessera-gnus-summary--update-month-sorting))
        (should
         (equal gnus-thread-sort-functions
                tessera-gnus-summary--root-month-sort-functions))
        ;; Disabling grouping also restores sorting while the
        ;; display adapter remains active.
        (setq-local tessera--month-enabled nil)
        (should (tessera-gnus-summary--update-month-sorting))
        (should (equal gnus-thread-sort-functions
                       '(native-thread-sort)))
        (should (equal gnus-subthread-sort-functions subthread))
        (should (equal gnus-article-sort-functions
                       '(native-article-sort)))))))

(ert-deftest tessera-gnus-month-sorts-old-parents-on-regeneration ()
  (dolist (policy '(latest root))
    (let* ((gnus-show-threads t)
           (gnus-summary-generate-hook nil)
           (gnus-summary-prepare-hook nil)
           (gnus-summary-thread-gathering-function #'identity)
           (gnus-thread-sort-functions nil)
           (gnus-subthread-sort-functions nil)
           (gnus-newsgroup-dependencies (gnus-make-hashtable 10))
           (system-time-locale "C")
           (headers
            (cl-loop for (id month) in '((20 9) (30 8) (10 5) (5 6))
                     collect
                     (make-full-mail-header
                      id (format "Thread %d" id) "Author"
                      (format-time-string
                       "%a, %d %b %Y %T %z"
                       (encode-time 0 0 12 1 month 2026))
                      (format "<month-%d@test.invalid>" id)
                      (when (= id 20)
                        "<month-10@test.invalid>"))))
           (gnus-newsgroup-headers (seq-take headers 2))
           rendered)
      (with-temp-buffer
        (setq-local tessera--month-enabled t
                    tessera--month-thread-date policy)
        (tessera-gnus-summary--update-month-sorting)
        (dolist (header gnus-newsgroup-headers)
          (gnus-dependencies-add-header
           header gnus-newsgroup-dependencies nil))
        (cl-letf (((symbol-function 'gnus-summary-prepare-threads)
                   (lambda (sorted) (setq rendered sorted))))
          (gnus-summary-prepare)
          (should (equal (mapcar #'mail-header-number
                                 (mapcar #'car rendered))
                         '(20 30)))
          ;; Loading an older parent changes the root date, while
          ;; the September reply remains the newest thread member.
          (setq gnus-newsgroup-headers headers)
          (dolist (header (nthcdr 2 headers))
            (gnus-dependencies-add-header
             header gnus-newsgroup-dependencies nil))
          (gnus-summary-prepare)
          (let ((parent
                 (cl-find 10 rendered
                          :key (lambda (thread)
                                 (mail-header-number (car thread))))))
            (should (= (mail-header-number (caadr parent)) 20)))
          (should (equal (mapcar #'mail-header-number
                                 (mapcar #'car rendered))
                         (if (eq policy 'latest)
                             '(10 30 5)
                           '(30 5 10)))))))))

(ert-deftest tessera-gnus-month-coalesces-mark-refreshes ()
  (with-temp-buffer
    (setq-local tessera-gnus-summary--active t
                tessera--month-enabled t
                tessera-gnus-summary--appearance
                (tessera-gnus-summary--appearance))
    (let ((syncs 0))
      (cl-letf (((symbol-function 'tessera-gnus-summary--sync-buffer)
                 (lambda (&rest _) (cl-incf syncs)))
                ((symbol-function 'tessera-gnus-summary--sync-line)
                 (lambda (&rest _) (ert-fail "Partial refresh"))))
        (dotimes (_ 10) (tessera-gnus-summary--update-line))
        (should (zerop syncs))
        (tessera-gnus-summary--post-command)
        (should (= syncs 1))
        (should-not tessera-gnus-summary--dirty)))))

(ert-deftest tessera-gnus-redisplay-reveals-month-before-highlight ()
  (with-temp-buffer
    (let ((gnus-show-threads nil)
          (tessera-month-grouping t)
          (tessera-month-thread-date 'latest)
          (tessera-gnus-summary-month-grouping 'inherit)
          (tessera-gnus-summary-month-thread-date 'inherit)
          (tessera-glyph-style 'ascii)
          (reveal (symbol-function 'tessera-month-reveal-point))
          (highlight
           (symbol-function 'tessera-entry-highlight-current))
          order)
      (setq-local tessera-gnus-summary--active t
                  tessera--month-enabled t
                  tessera--month-thread-date 'latest)
      (tessera-tests--gnus-rows '(0 0))
      (setf (mail-header-date
             (gnus-data-header (cadr gnus-newsgroup-data)))
            "Sat, 15 Aug 2026 12:00:00 +0000")
      (tessera-gnus-summary--sync-buffer t)
      (tessera-gnus-summary--prepare)
      (goto-char (point-min))
      (tessera--month-toggle '(2026 8))
      (should (gethash '(2026 8) tessera--month-folds))
      (let ((target (tessera--month-group-start
                     (cadr tessera--month-groups))))
        (goto-char target)
        (should (invisible-p (point)))
        (cl-letf (((symbol-function 'tessera-month-reveal-point)
                   (lambda ()
                     (push 'reveal order)
                     (funcall reveal)))
                  ((symbol-function 'tessera-entry-highlight-current)
                   (lambda ()
                     (push 'highlight order)
                     (funcall highlight))))
          (tessera-gnus-summary--redisplay))
        (should (equal (nreverse order) '(reveal highlight)))
        (should-not (gethash '(2026 8) tessera--month-folds))
        (should-not (invisible-p (point)))
        (should tessera--current-entry)
        (should (= (tessera--current-entry-start) target))
        (should (memq 'tessera-entry-current-face
                      (ensure-list
                       (get-char-property (point) 'face))))
        ;; Re-enabling month grouping via `--refresh-view' when sort
        ;; functions already match runs `--sync-buffer' instead of
        ;; `--refresh' and still reveals point before highlighting.
        (goto-char (point-min))
        (tessera--month-toggle '(2026 8))
        (setq-local
         gnus-newsgroup-headers
         (mapcar #'gnus-data-header gnus-newsgroup-data)
         gnus-thread-sort-functions
         (copy-tree
          tessera-gnus-summary--latest-month-sort-functions)
         gnus-subthread-sort-functions nil
         gnus-article-sort-functions
         (copy-tree
          tessera-gnus-summary--month-article-sort-functions))
        (let ((tessera-month-grouping nil)
              (tessera-gnus-summary-month-grouping 'inherit)
              (tessera-gnus-summary-month-thread-date 'inherit)
              (tessera-month-thread-date 'latest)
              (sync (symbol-function
                     'tessera-gnus-summary--sync-buffer))
              (syncs 0)
              hidden-before-reveal)
          (tessera-gnus-summary--refresh-view)
          (should-not tessera--month-enabled)
          (should (gethash '(2026 8) tessera--month-folds))
          (goto-char target)
          (setq tessera-month-grouping t
                order nil)
          (cl-letf
              (((symbol-function 'tessera-gnus-summary--refresh)
                (lambda () (ert-fail "Unexpected full refresh")))
               ((symbol-function 'tessera-gnus-summary--sync-buffer)
                (lambda (&optional force)
                  (cl-incf syncs)
                  (funcall sync force)))
               ((symbol-function 'tessera-month-reveal-point)
                (lambda ()
                  (setq hidden-before-reveal (invisible-p (point)))
                  (push 'reveal order)
                  (funcall reveal)))
               ((symbol-function 'tessera-entry-highlight-current)
                (lambda ()
                  (push 'highlight order)
                  (funcall highlight))))
            (tessera-gnus-summary--refresh-view))
          (should (= syncs 1))
          (should hidden-before-reveal)
          (should (equal (nreverse order) '(reveal highlight)))
          (should-not (gethash '(2026 8) tessera--month-folds))
          (should-not (invisible-p (point)))
          (should tessera--current-entry)
          (should (= (tessera--current-entry-start) target))
          (should (memq 'tessera-entry-current-face
                        (ensure-list
                         (get-char-property (point) 'face)))))))))

(ert-deftest tessera-gnus-prepare-reconciles-setq-month-grouping ()
  (let ((tessera-month-grouping t)
        (tessera-month-thread-date 'latest)
        (tessera-month-glyphs nil)
        (tessera-gnus-summary-month-grouping t)
        (tessera-gnus-summary-month-thread-date 'latest)
        (tessera-glyph-style 'ascii)
        (gnus-show-threads nil)
        (gnus-format-specs (copy-tree gnus-format-specs)))
    (with-temp-buffer
      (setq major-mode 'gnus-summary-mode)
      (setq-local
       gnus-summary-line-format-spec
       (copy-tree gnus-summary-line-format-spec)
       gnus-summary-mark-positions
       (copy-tree gnus-summary-mark-positions)
       gnus-newsgroup-headers nil
       gnus-thread-sort-functions
       (copy-tree tessera-gnus-summary--latest-month-sort-functions)
       gnus-subthread-sort-functions nil
       gnus-article-sort-functions
       (copy-tree tessera-gnus-summary--month-article-sort-functions))
      (tessera-tests--gnus-rows '(0 0))
      (setf (mail-header-date
             (gnus-data-header (cadr gnus-newsgroup-data)))
            "")
      (cl-labels
          ((month-overlays-p ()
             (cl-some (lambda (overlay)
                        (overlay-get overlay 'tessera-month-overlay))
                      (overlays-in (point-min) (point-max))))
           (undated-warning-p ()
             (and (string-match-p "!Subject 2" (buffer-string))
                  (save-excursion
                    (goto-char (point-min))
                    (and (search-forward "Subject 2" nil t)
                         (tessera-tests--face-has-p
                          (get-text-property
                           (match-beginning 0) 'face)
                          'tessera-month-undated-face))))))
        (unwind-protect
            (progn
              (tessera-gnus-summary--enable)
              (setq-local
               gnus-newsgroup-headers
               (mapcar #'gnus-data-header gnus-newsgroup-data))
              (tessera-gnus-summary--sync-buffer t)
              (tessera-gnus-summary--prepare)
              (should tessera--month-enabled)
              (should (= (length tessera--month-groups) 1))
              (should (month-overlays-p))
              (should (undated-warning-p))
              (should tessera-gnus-summary--saved-month-sorting)
              (should-not tessera-gnus-summary--month-sorting-pending)
              (cl-letf (((symbol-function
                          'tessera-gnus-summary--refresh)
                         (lambda ()
                           (ert-fail "Unexpected full refresh"))))
                (setq tessera-gnus-summary-month-grouping nil)
                (tessera-gnus-summary--prepare)
                (should-not tessera--month-enabled)
                (should-not tessera--month-groups)
                (should-not (month-overlays-p))
                (should-not (undated-warning-p))
                (should-not (string-match-p
                             "!Subject 2" (buffer-string)))
                (should tessera-gnus-summary--month-sorting-pending)
                (tessera-gnus-summary--post-command)
                (should-not
                 tessera-gnus-summary--month-sorting-pending)
                (should-not
                 tessera-gnus-summary--saved-month-sorting)
                (should-not tessera--month-groups)
                (should-not (month-overlays-p))
                (should-not (undated-warning-p))
                (setq tessera-gnus-summary-month-grouping t)
                (tessera-gnus-summary--prepare)
                (should tessera--month-enabled)
                (should (= (length tessera--month-groups) 1))
                (should (month-overlays-p))
                (should (undated-warning-p))
                (should tessera-gnus-summary--month-sorting-pending)
                (tessera-gnus-summary--post-command)
                (should-not
                 tessera-gnus-summary--month-sorting-pending)
                (should tessera-gnus-summary--saved-month-sorting)
                (should (= (length tessera--month-groups) 1))
                (should (month-overlays-p))
                (should (undated-warning-p))))
          (cl-letf (((symbol-function 'tessera-gnus-summary--refresh)
                     #'ignore))
            (tessera-gnus-summary--disable)))))))

(ert-deftest
    tessera-gnus-generate-reconciles-month-sorting-before-prepare ()
  (let* ((gnus-show-threads t)
         (gnus-thread-hide-subtree nil)
         (gnus-visual t)
         (gnus-format-specs (copy-tree gnus-format-specs))
         (gnus-summary-display-while-building nil)
         (gnus-summary-thread-gathering-function #'identity)
         (gnus-thread-sort-functions '(gnus-thread-sort-by-number))
         (gnus-subthread-sort-functions nil)
         (gnus-article-sort-functions '(gnus-article-sort-by-number))
         (gnus-auto-center-summary nil)
         (tessera-month-grouping t)
         (tessera-month-thread-date 'root)
         (tessera-gnus-summary-month-grouping t)
         (tessera-gnus-summary-month-thread-date 'root)
         (tessera-glyph-style 'ascii)
         (system-time-locale "C")
         (headers
          (list
           (make-full-mail-header
            1 "Jan thread" "Charlie <charlie@test.invalid>"
            "Thu, 15 Jan 2026 12:00:00 +0000" "<gen-1@test.invalid>")
           (make-full-mail-header
            2 "Re: Jan thread" "Dave <dave@test.invalid>"
            "Tue, 10 Mar 2026 12:00:00 +0000" "<gen-2@test.invalid>"
            "<gen-1@test.invalid>")
           (make-full-mail-header
            3 "Feb solo" "Alice <alice@test.invalid>"
            "Sun, 15 Feb 2026 12:00:00 +0000" "<gen-3@test.invalid>")
           (make-full-mail-header
            4 "Mar solo" "Bob <bob@test.invalid>"
            "Fri, 20 Mar 2026 12:00:00 +0000"
            "<gen-4@test.invalid>"))))
    (with-temp-buffer
      (tessera-gnus-tests--prepare-dummy-summary headers)
      (tessera-gnus-tests--with-navigation
       (unwind-protect
           (let* ((refreshes 0)
                  (updates 0)
                  (original-message (symbol-function 'message))
                  (check-update
                   (lambda ()
                     (cl-incf updates)
                     (should-not (invisible-p (pos-bol)))
                     (should (tessera-month-entry-visible-p
                              (pos-bol)))))
                  warnings)
             (tessera-gnus-summary--enable)
             (should (equal (mapcar #'gnus-data-number
                                    gnus-newsgroup-data)
                            '(4 3 1 2)))
             (should (equal (mapcar #'tessera--month-group-key
                                    tessera--month-groups)
                            '((2026 3) (2026 2) (2026 1))))
             (goto-char (point-min))
             (tessera--month-toggle '(2026 2))
             (should (gethash '(2026 2) tessera--month-folds))
             (setq tessera-gnus-summary-month-thread-date 'latest)
             (cl-letf
                 (((symbol-function 'tessera-gnus-summary--refresh)
                   (lambda () (cl-incf refreshes)))
                  ((symbol-function 'message)
                   (lambda (fmt &rest args)
                     (let ((text (and fmt
                                      (apply #'format fmt args))))
                       (when (and text
                                  (string-match-p
                                   "not contiguous" text))
                         (push text warnings)))
                     (apply original-message fmt args))))
               (add-hook 'gnus-summary-update-hook
                         check-update nil t)
               (unwind-protect
                   (gnus-summary-prepare)
                 (remove-hook 'gnus-summary-update-hook
                              check-update t))
               (should (= updates 4))
               (should (zerop refreshes))
               (should-not warnings)
               (should-not tessera--month-order-warning)
               (should (eq tessera--month-thread-date 'latest))
               (should-not
                tessera-gnus-summary--month-sorting-pending)
               (should (equal (mapcar #'gnus-data-number
                                      gnus-newsgroup-data)
                              '(4 1 2 3)))
               (should (equal (mapcar #'tessera--month-group-key
                                      tessera--month-groups)
                              '((2026 3) (2026 2))))
               (should (gethash '(2026 2) tessera--month-folds))
               (tessera-gnus-summary--post-command)
               (should (zerop refreshes)))
             ;; Explicit sorts shadow `gnus-summary-prepare-hook' to
             ;; nil; `--generate' must clear stale fold state and
             ;; leave their sort order intact.
             (gnus-summary-goto-subject 4)
             (gnus-summary-sort-by-date)
             (should (= (gnus-summary-article-number) 4))
             (should (equal (mapcar #'gnus-data-number
                                    gnus-newsgroup-data)
                            '(1 2 3 4)))
             (should (gethash '(2026 2) tessera--month-folds))
             (should-not tessera--month-overlays)
             (gnus-summary-position-point)
             (should (gethash '(2026 2) tessera--month-folds))
             (gnus-summary-prepare)
             (should (gethash '(2026 2) tessera--month-folds))
             (gnus-summary-goto-subject 2)
             (setq tessera-gnus-summary-month-thread-date 'root)
             (gnus-summary-sort-by-author)
             (should (= (gnus-summary-article-number) 2))
             (should (equal (mapcar #'gnus-data-number
                                    gnus-newsgroup-data)
                            '(3 4 1 2)))
             (should (eq tessera--month-thread-date 'latest))
             (should (gethash '(2026 2) tessera--month-folds))
             (should-not tessera--month-overlays)
             (gnus-summary-position-point)
             (should (gethash '(2026 2) tessera--month-folds)))
         (cl-letf (((symbol-function 'tessera-gnus-summary--refresh)
                    #'ignore))
           (tessera-gnus-summary--disable)))))))

(ert-deftest tessera-gnus-generate-accepts-non-list-prepare-hook ()
  (let ((closure (let ((flag t)) (lambda () flag)))
        (tessera-month-grouping nil)
        (tessera-month-thread-date 'latest)
        (tessera-gnus-summary-month-grouping 'inherit)
        (tessera-gnus-summary-month-thread-date 'inherit))
    (pcase-dolist
        (`(,hook ,expected-updates)
         (list (list #'ignore 0)
               (list (lambda () nil) 0)
               (list closure 0)
               (list #'tessera-gnus-summary--prepare 1)))
      (with-temp-buffer
        (let ((gnus-summary-prepare-hook hook)
              (updates 0))
          (setq-local tessera-gnus-summary--active t
                      tessera--month-enabled nil
                      tessera--month-thread-date 'latest
                      tessera-gnus-summary--month-sorting-pending t)
          (cl-letf (((symbol-function
                      'tessera-gnus-summary--update-month-sorting)
                     (lambda () (cl-incf updates))))
            (tessera-gnus-summary--generate))
          (should (= updates expected-updates))
          (should (eq tessera-gnus-summary--month-sorting-pending
                      (zerop expected-updates))))))))

(ert-deftest tessera-gnus-prepare-avoids-double-sync-and-tracks-sort
    ()
  (let* ((tessera-month-grouping nil)
         (tessera-gnus-summary-month-grouping 'inherit)
         (tessera-glyph-style 'ascii)
         (tessera--header-line-buffers nil)
         (tessera--header-line-timer nil)
         (tessera-gnus-summary--prepare-users nil)
         (prepare-tracked
          (advice-member-p
           #'tessera-gnus-summary--around-prepare
           'gnus-summary-prepare))
         (gnus-show-threads nil)
         (gnus-visual t)
         (gnus-format-specs (copy-tree gnus-format-specs))
         (gnus-summary-display-while-building nil)
         (gnus-auto-center-summary nil)
         (system-time-locale "C")
         (headers
          (list
           (make-full-mail-header
            1 "First" "Charlie <c@test.invalid>"
            "Wed, 15 Jul 2026 12:00:00 +0000" "<p1@test.invalid>")
           (make-full-mail-header
            2 "Second" "Alice <a@test.invalid>"
            "Sat, 15 Aug 2026 12:00:00 +0000" "<p2@test.invalid>")
           (make-full-mail-header
            3 "Third" "Bob <b@test.invalid>"
            "Tue, 15 Sep 2026 12:00:00 +0000" "<p3@test.invalid>"))))
    (unwind-protect
        (tessera-tests--with-buffers
         ((first " *tessera-gnus-prepare-first*")
          (second " *tessera-gnus-prepare-second*"))
         (with-current-buffer first
           (tessera-gnus-tests--prepare-dummy-summary headers)
           (tessera-gnus-summary--enable)
           (should (equal tessera-gnus-summary--prepare-users
                          (list first)))
           (should (advice-member-p
                    #'tessera-gnus-summary--around-prepare
                    'gnus-summary-prepare))
           (let* ((orig-sync
                   (symbol-function
                    'tessera-gnus-summary--sync-line))
                  (syncs 0)
                  (updates 0)
                  (count-update (lambda () (cl-incf updates))))
             (cl-labels
                 ((all-applied-p ()
                    (save-excursion
                      (goto-char (point-min))
                      (let ((ok t))
                        (while (and ok (< (point) (point-max)))
                          (setq ok (tessera-entry-layout-applied-p
                                    (point)))
                          (forward-line 1))
                        ok))))
               (cl-letf
                   (((symbol-function
                      'tessera-gnus-summary--sync-line)
                     (lambda (&rest args)
                       (cl-incf syncs)
                       (apply orig-sync args))))
                 (add-hook 'gnus-summary-update-hook
                           count-update nil t)
                 (unwind-protect
                     (gnus-summary-prepare)
                   (remove-hook 'gnus-summary-update-hook
                                count-update t))
                 (should (= updates 3))
                 (should (= syncs 3))
                 (should-not tessera-gnus-summary--dirty)
                 (should (all-applied-p))
                 (setq syncs 0)
                 (gnus-summary-sort-by-date)
                 (should (zerop syncs))
                 (should tessera-gnus-summary--dirty)
                 (should-not
                  (tessera-entry-layout-applied-p (point-min)))
                 (tessera-gnus-summary--post-command)
                 (should (= syncs 3))
                 (should-not tessera-gnus-summary--dirty)
                 (should (all-applied-p))
                 (setq syncs 0)
                 (gnus-summary-sort-by-author)
                 (should (zerop syncs))
                 (should tessera-gnus-summary--dirty)
                 (should-not
                  (tessera-entry-layout-applied-p (point-min)))
                 (tessera-gnus-summary--redisplay)
                 (should (= syncs 3))
                 (should-not tessera-gnus-summary--dirty)
                 (should (all-applied-p))))))
         (with-current-buffer second
           (let ((gnus-summary-mode-hook nil))
             (gnus-summary-mode))
           (setq-local gnus-newsgroup-headers nil)
           (tessera-gnus-summary--enable))
         (should (memq first tessera-gnus-summary--prepare-users))
         (should (memq second tessera-gnus-summary--prepare-users))
         (kill-buffer second)
         (should (equal tessera-gnus-summary--prepare-users
                        (list first)))
         (should (advice-member-p
                  #'tessera-gnus-summary--around-prepare
                  'gnus-summary-prepare))
         (with-current-buffer first
           (tessera-gnus-summary--disable))
         (should-not tessera-gnus-summary--prepare-users)
         (should-not (advice-member-p
                      #'tessera-gnus-summary--around-prepare
                      'gnus-summary-prepare))
         (with-current-buffer first
           (tessera-gnus-summary--enable))
         (should (advice-member-p
                  #'tessera-gnus-summary--around-prepare
                  'gnus-summary-prepare))
         (kill-buffer first)
         (should-not tessera-gnus-summary--prepare-users)
         (should-not (advice-member-p
                      #'tessera-gnus-summary--around-prepare
                      'gnus-summary-prepare)))
      (when (timerp tessera--header-line-timer)
        (cancel-timer tessera--header-line-timer))
      (tessera-gnus-summary--track-prepare prepare-tracked))))

;;;; Content synchronization

(ert-deftest tessera-gnus-refreshes-preserve-native-positions ()
  (let ((gnus-format-specs (copy-tree gnus-format-specs)))
    (dolist (narrowed '(nil t))
      (dolist (active '(nil t))
        (with-temp-buffer
          (let ((gnus-summary-mode-hook nil))
            (gnus-summary-mode))
          (let ((buffer (current-buffer))
                (gnus-show-threads nil)
                (gnus-summary-display-while-building nil)
                (tessera-month-grouping nil)
                (tessera-glyph-style 'ascii)
                (sync (symbol-function
                       'tessera-gnus-summary--sync-buffer))
                (syncs 0))
            (let ((inhibit-read-only t))
              (tessera-tests--gnus-rows '(0 0 0)))
            (should buffer-read-only)
            (setq-local
             gnus-newsgroup-headers
             (mapcar #'gnus-data-header gnus-newsgroup-data)
             gnus-newsgroup-name "test"
             gnus-newsgroup-limit '(1 2 3)
             gnus-newsgroup-unreads '(1 2 3))
            (tessera-tests--with-mode-buffers
             (list buffer)
             (unwind-protect
                 (progn
                   (tessera-gnus-summary--enable)
                   (goto-char (point-min))
                   (forward-char 20)
                   (set-mark (point))
                   (setq mark-active active)
                   (forward-line 1)
                   (forward-char 10)
                   (when narrowed
                     (narrow-to-region
                      (+ (point-min) 10)
                      (save-excursion
                        (goto-char (point-max))
                        (forward-line -1)
                        (+ (point) 25))))
                   (tessera-tests--check-redraw-positions
                    'gnus-number
                    (lambda ()
                      (tessera-gnus-summary--refresh)
                      (setq tessera-month-grouping t)
                      (tessera-gnus-summary--months-changed
                       'tessera-month-grouping)))
                   (should
                    (= (tessera--current-entry-start)
                       (line-beginning-position)))
                   ;; Settle width after hiding helper windows.
                   (tessera-gnus-summary--post-command)
                   (cl-letf
                       (((symbol-function
                          'tessera-gnus-summary--sync-buffer)
                         (lambda (force)
                           (should force)
                           (cl-incf syncs)
                           (funcall sync force))))
                     (tessera-gnus-summary--post-command)
                     (should (zerop syncs))
                     (tessera-tests--check-redraw-positions
                      'gnus-number
                      (lambda ()
                        (setq-local face-remapping-alist
                                    (copy-tree
                                     '((default (:height 2.0)))))
                        (tessera-gnus-summary--post-command)
                        (should (= syncs 1))
                        (setf (plist-get
                               (cadar face-remapping-alist) :height)
                              1.5)
                        (tessera-gnus-summary--post-command)
                        (tessera-gnus-summary--post-command)))
                     (should (= syncs 2))))
               (tessera-gnus-summary--disable)))))))))

(ert-deftest tessera-gnus-mark-update-keeps-native-identity ()
  (with-temp-buffer
    (let ((tessera--entry-backends (make-hash-table :test #'eq))
          (tessera-gnus-summary-glyphs nil)
          (tessera-glyph-style 'ascii)
          (tessera-entry-layout 'two-line))
      (tessera-gnus-summary--register)
      (tessera-gnus-tests--insert)
      (tessera-gnus-summary--sync-buffer)
      ;; Simulate Gnus replacing one native mark in place.
      (tessera-gnus-tests--replace-mark gnus-ticked-mark)
      (tessera-gnus-summary--sync-line)
      (let* ((start (line-beginning-position))
             (entry
              (get-text-property start 'tessera-gnus-summary-entry)))
        (should (= (aref (plist-get (cdr entry) :marks) 0)
                   gnus-ticked-mark))
        (should (= (get-text-property (+ start 5) 'gnus-number) 42))
        (should (tessera-tests--property-position
                 'help-echo "Ticked" nil
                 start (line-end-position))))
      (forward-line 1)
      (should (= (get-text-property (point) 'gnus-number) 43)))))

(ert-deftest tessera-gnus-glyph-refresh-finishes-synchronization ()
  (with-temp-buffer
    (let ((gnus-show-threads nil)
          (tessera-glyph-style 'ascii)
          (tessera-glyph-color t)
          (tessera-gnus-summary--active t)
          (tessera--entry-backends (make-hash-table :test #'eq))
          (this-command nil)
          (sync (symbol-function
                 'tessera-gnus-summary--sync-buffer))
          calls)
      (setq major-mode 'gnus-summary-mode)
      (tessera-gnus-summary--register)
      (tessera-tests--gnus-rows '(0 0 0))
      (tessera-gnus-summary--prepare)
      (forward-char 15)
      (set-mark (point))
      (forward-line 1)
      (forward-char 10)
      (setq tessera-glyph-color nil
            tessera-gnus-summary--dirty t)
      (let ((buffer (current-buffer)))
        (tessera-tests--with-mode-buffers
         (list buffer)
         (cl-letf
             (((symbol-function 'tessera-gnus-summary--sync-buffer)
               (lambda (&optional force)
                 (push force calls)
                 (funcall sync force))))
           (tessera-tests--check-redraw-positions
            'gnus-number
            (lambda ()
              (tessera-gnus-summary--glyphs-changed
               'tessera-glyph-color)
              (should (equal calls '(t)))
              (tessera-gnus-summary--post-command)
              (should (equal calls '(t)))))))))))

(ert-deftest tessera-gnus-layout-update-is-idempotent ()
  (with-temp-buffer
    (let ((tessera-glyph-style 'ascii)
          (tessera-entry-layout 'two-line)
          (tessera-entry-top-padding 0.5)
          (tessera-entry-bottom-padding 0.2))
      (tessera-gnus-tests--insert)
      (tessera-gnus-summary--sync-buffer)
      (let ((count (length (overlays-in (point-min) (point-max)))))
        (dotimes (_ 3) (tessera-gnus-summary--sync-buffer t))
        (should (= count (length (overlays-in
                                  (point-min) (point-max)))))))))

(ert-deftest tessera-gnus-batch-reindexes-native-positions-once ()
  (with-temp-buffer
    (let ((gnus-show-threads nil)
          (tessera-glyph-style 'ascii)
          (tessera-entry-layout 'two-line))
      (tessera-tests--gnus-rows (make-list 100 0))
      (tessera-gnus-summary--sync-buffer t)
      (gnus-summary-goto-subject 50)
      (let ((tessera-entry-layout 'single-line))
        (cl-letf (((symbol-function 'gnus-data-update-list)
                   (lambda (&rest _)
                     (ert-fail "Batch updated a suffix"))))
          (tessera-gnus-summary--sync-buffer t)))
      (should (= 50 (gnus-summary-article-number)))
      (should (= (point) (tessera-entry-point)))
      (dolist (data gnus-newsgroup-data)
        (goto-char (1- (gnus-data-pos data)))
        (should (bolp))
        (should (= (gnus-data-number data)
                   (gnus-summary-article-number)))))))

(ert-deftest tessera-gnus-mark-keeps-unrelated-layout-overlays ()
  (with-temp-buffer
    (let ((gnus-show-threads nil)
          (tessera-glyph-style 'ascii)
          (tessera-gnus-summary--active t)
          (count 0)
          (apply-layout
           (symbol-function 'tessera-entry-apply-layout)))
      (tessera-tests--gnus-rows (make-list 100 0))
      (tessera-gnus-summary--prepare)
      (gnus-summary-goto-subject 2)
      (let ((overlay (get-text-property
                      (line-beginning-position)
                      'tessera--layout-overlay)))
        (goto-char (point-min))
        (tessera-gnus-tests--replace-mark gnus-read-mark)
        (cl-letf (((symbol-function 'tessera-entry-apply-layout)
                   (lambda (&rest arguments)
                     (cl-incf count)
                     (apply apply-layout arguments))))
          (tessera-gnus-summary--sync-buffer))
        (should (= 1 count))
        (should (overlay-buffer overlay))
        (gnus-summary-goto-subject 2)
        (should (eq overlay (get-text-property
                             (line-beginning-position)
                             'tessera--layout-overlay)))))))

;;;; Native folding

(ert-deftest tessera-gnus-folding-removes-hidden-layout ()
  (with-temp-buffer
    (let ((tessera-glyph-style 'ascii)
          (tessera-entry-layout 'two-line)
          (tessera-entry-top-padding 0.5)
          (tessera-entry-bottom-padding 0.2)
          (tessera-gnus-summary--active t))
      (tessera-gnus-tests--insert)
      (tessera-gnus-summary--prepare)
      (forward-line 1)
      (let ((start (point))
            (overlay (make-overlay (point) (point-max))))
        (overlay-put overlay 'invisible 'gnus-sum)
        (tessera-gnus-summary--fold-changed)
        (goto-char (point-min))
        (tessera-gnus-summary--post-command)
        (should-not
         (seq-some
          (lambda (item) (overlay-get item 'tessera-entry-overlay))
          (overlays-in start (point-max))))
        (delete-overlay overlay)
        (tessera-gnus-summary--fold-changed)
        (tessera-gnus-summary--post-command)
        (should
         (seq-some
          (lambda (item) (overlay-get item 'tessera-entry-overlay))
          (overlays-in start (point-max))))))))

(ert-deftest tessera-gnus-fold-events-invalidate-without-polling ()
  (with-temp-buffer
    (let ((gnus-show-threads t)
          (gnus-summary-buffer (current-buffer))
          (gnus-auto-center-summary nil)
          (tessera-gnus-summary--active t))
      (tessera-tests--gnus-rows)
      (add-to-invisibility-spec 'gnus-sum)
      (tessera-gnus-tests--with-fold-tracking
       (tessera-gnus-summary--prepare)
       (gnus-summary-hide-thread)
       (should tessera-gnus-summary--dirty)
       (tessera-gnus-summary--post-command)
       (gnus-summary-goto-subject 1)
       (should (tessera-thread-context-last
                (gethash 1 tessera-gnus-summary--threads)))
       (cl-letf (((symbol-function 'overlays-in)
                  (lambda (&rest _)
                    (ert-fail "Clean command scanned"))))
         (tessera-gnus-summary--post-command))
       (gnus-summary-show-all-threads)
       (should tessera-gnus-summary--dirty)
       (tessera-gnus-summary--post-command)
       (should-not (tessera-thread-context-last
                    (gethash 1 tessera-gnus-summary--threads)))))))

(ert-deftest tessera-gnus-sync-preserves-fold-overlay-end ()
  (cl-labels
      ((check-hidden (last-article next-article)
         (let ((fold
                (cl-find-if
                 (lambda (overlay)
                   (eq (overlay-get overlay 'invisible) 'gnus-sum))
                 (overlays-in (point-min) (point-max)))))
           (should fold)
           (save-excursion
             (goto-char (1- (gnus-data-pos
                             (gnus-data-find next-article))))
             (should-not (invisible-p (pos-bol)))
             (goto-char (1- (gnus-data-pos
                             (gnus-data-find last-article))))
             (let ((bol (pos-bol))
                   (eol (pos-eol)))
               (should (= (overlay-end fold) eol))
               (cl-loop for pos from bol below eol
                        do (should (invisible-p pos)))
               (- eol bol)))))
       (set-author (article name)
         (let* ((bol (1- (gnus-data-pos (gnus-data-find article))))
                (entry (get-text-property
                        bol 'tessera-gnus-summary-entry)))
           (plist-put (cdr entry) :author name))))
    ;; Normal folded thread across non-forced, forced, grow, shrink.
    (with-temp-buffer
      (let ((gnus-show-threads t)
            (gnus-summary-buffer (current-buffer))
            (gnus-auto-center-summary nil)
            (tessera-gnus-summary--active t)
            (tessera-entry-layout 'two-line)
            (tessera-glyph-style 'ascii))
        (tessera-tests--gnus-rows '(0 1 2 0))
        (add-to-invisibility-spec 'gnus-sum)
        (tessera-gnus-summary--sync-buffer t)
        (gnus-summary-goto-subject 1)
        (gnus-summary-hide-thread)
        (tessera-gnus-summary--sync-buffer)
        (let ((base (check-hidden 3 4)))
          (tessera-gnus-summary--sync-buffer t)
          (should (= (check-hidden 3 4) base))
          (set-author 3 "A much longer hidden sender")
          (tessera-gnus-summary--sync-buffer t)
          (let ((grown (check-hidden 3 4)))
            (should (> grown base))
            (set-author 3 "A")
            (tessera-gnus-summary--sync-buffer t)
            (should (< (check-hidden 3 4) grown))))))
    ;; Dummy-root folded thread across forced sync and length changes.
    (let ((gnus-show-threads t)
          (gnus-summary-make-false-root 'dummy)
          (gnus-summary-display-while-building nil)
          (gnus-thread-sort-functions '(gnus-thread-sort-by-number))
          (gnus-auto-center-summary nil)
          (gnus-format-specs (copy-tree gnus-format-specs))
          (tessera-month-grouping nil)
          (tessera-gnus-summary-month-grouping 'inherit)
          (tessera-glyph-style 'ascii)
          (headers
           (list
            (make-full-mail-header
             1 "Shared" "Author 1"
             "Tue, 15 Sep 2026 12:00:00 +0000"
             "<f1@test>" "<missing@test>")
            (make-full-mail-header
             2 "Shared" "Author 2"
             "Tue, 15 Sep 2026 12:01:00 +0000"
             "<f2@test>" "<missing@test>")
            (make-full-mail-header
             3 "Next" "Author 3"
             "Tue, 15 Sep 2026 12:02:00 +0000" "<f3@test>"))))
      (with-temp-buffer
        (tessera-gnus-tests--prepare-dummy-summary headers)
        (unwind-protect
            (progn
              (tessera-gnus-summary--enable)
              (goto-char (point-min))
              (should (get-text-property (point) 'gnus-intangible))
              (gnus-summary-hide-thread)
              (tessera-gnus-summary--sync-buffer t)
              (let ((base (check-hidden 2 3)))
                (set-author 2 "A much longer hidden dummy sender")
                (tessera-gnus-summary--sync-buffer t)
                (let ((grown (check-hidden 2 3)))
                  (should (> grown base))
                  (set-author 2 "B")
                  (tessera-gnus-summary--sync-buffer t)
                  (should (< (check-hidden 2 3) grown)))))
          (tessera-gnus-summary--disable))))))

;;;; Native navigation

(ert-deftest tessera-gnus-navigation-selects-subject-in-flat-layouts
    ()
  (dolist (tessera-entry-layout '(single-line two-line))
    (with-temp-buffer
      (let ((gnus-show-threads nil)
            (gnus-summary-buffer (current-buffer))
            (gnus-summary-check-current nil)
            (gnus-summary-goto-unread t)
            (gnus-auto-select-same nil)
            (gnus-auto-center-summary nil)
            (tessera-glyph-style 'ascii)
            opened)
        (tessera-tests--gnus-rows)
        (tessera-gnus-summary--sync-buffer t)
        (gnus-summary-goto-subject 1)
        (should (looking-at "Subject 1"))
        (cl-letf (((symbol-function 'gnus-summary-display-article)
                   (lambda (article &optional _all)
                     (push article opened) t)))
          (dolist (step '((gnus-summary-next-unread-article 3)
                          (gnus-summary-prev-unread-article 1)))
            (setq opened nil)
            (funcall (car step))
            (should (= (gnus-summary-article-number) (cadr step)))
            (should (looking-at (format "Subject %d" (cadr step))))
            (should (= (point) (tessera-entry-point)))
            (should (get-text-property (point) 'gnus-position))
            (should (equal opened (list (cadr step))))))
        (let ((tessera-entry-segment-gap 3))
          (tessera-gnus-summary--sync-buffer t)
          (should (looking-at "Subject 1"))
          (should (= (point) (tessera-entry-point))))))))

(ert-deftest tessera-gnus-navigation-keeps-native-partial-subject ()
  (save-window-excursion
    (with-temp-buffer
      (let ((gnus-show-threads nil)
            (gnus-summary-buffer (current-buffer))
            (gnus-summary-check-current nil)
            (gnus-auto-center-summary nil)
            (tessera-glyph-style 'ascii)
            (tessera-entry-layout 'two-line)
            (tessera-gnus-summary--active t))
        (setq major-mode 'gnus-summary-mode)
        (set-window-buffer (selected-window) (current-buffer))
        (tessera-tests--gnus-rows '(0 0 0))
        (tessera-gnus-summary--sync-buffer t)
        (tessera-gnus-tests--with-navigation
         (gnus-summary-goto-subject 1)
         (let ((this-command 'gnus-summary-next-subject))
           (should (= 3 (gnus-summary-next-subject 5))))
         (should (= 3 (gnus-summary-article-number)))
         (should (= (point) (tessera-entry-point)))
         (gnus-summary-goto-subject 3)
         (let ((point (point)))
           (let ((this-command 'gnus-summary-next-subject))
             (should (= 1 (gnus-summary-next-subject 1))))
           (should (= (point) point))
           (should (= 3 (gnus-summary-article-number))))
         ;; Interactive calls roll back without `this-command'.
         (forward-char 2)
         (let ((point (point))
               (this-command nil))
           (call-interactively #'gnus-summary-next-subject)
           (should (= (point) point))
           (should (= 3 (gnus-summary-article-number))))
         ;; Article-dispatched wrapper commands run atomically.
         (let ((this-command 'gnus-article-read-summary-keys))
           (call-interactively #'gnus-summary-prev-subject)
           (should (= 2 (gnus-summary-article-number)))
           (should (= (point) (tessera-entry-point))))
         (gnus-summary-goto-subject 1)
         (forward-char 2)
         (let ((point (point))
               (this-command 'gnus-article-read-summary-keys))
           (call-interactively #'gnus-summary-prev-subject)
           (should (= (point) point))
           (should (= 1 (gnus-summary-article-number))))
         (tessera-gnus-summary--navigation nil)
         (should-not
          (advice-member-p
           #'tessera-gnus-summary--navigate
           'gnus-summary-next-subject))
         (should-not
          (advice-member-p
           #'tessera-gnus-summary--navigate-wrapper
           'gnus-summary-prev-subject))
         (should-not
          (advice-member-p
           #'tessera-gnus-summary--navigate-next-article
           'gnus-summary-next-article)))))))

(ert-deftest tessera-gnus-navigation-stays-before-first-article ()
  (save-window-excursion
    (with-temp-buffer
      (let ((gnus-show-threads t)
            (gnus-newsgroup-name "test.group")
            (gnus-newsgroup-begin 1)
            (gnus-newsgroup-unfetched nil)
            (gnus-newsgroup-unreads '(1 3))
            (gnus-group-buffer (current-buffer))
            (gnus-summary-buffer (current-buffer))
            (gnus-summary-check-current nil)
            (gnus-auto-center-summary nil)
            (gnus-auto-extend-newsgroup t)
            (gnus-auto-select-next t)
            (tessera-gnus-summary-boundary-navigation nil)
            (tessera-gnus-summary--active t)
            extended)
        (setq major-mode 'gnus-summary-mode)
        (set-window-buffer (selected-window) (current-buffer))
        (tessera-tests--gnus-rows '(0 1 0))
        (gnus-summary-goto-subject 1)
        (let ((point (point)))
          (cl-letf (((symbol-function 'gnus-summary-goto-article)
                     (lambda (&rest _)
                       (setq extended t)
                       (gnus-summary-goto-subject 3)))
                    ((symbol-function 'gnus-summary-jump-to-group)
                     #'ignore)
                    ((symbol-function 'gnus-summary-search-group)
                     #'ignore)
                    ((symbol-function 'gnus-ephemeral-group-p)
                     (lambda (&rest _) t)))
            (tessera-gnus-tests--with-navigation
             (let ((this-command 'gnus-summary-prev-article))
               (gnus-summary-prev-article))
             (let ((this-command nil))
               (call-interactively #'gnus-summary-prev-article))
             (should-not extended)
             (should (= 1 (gnus-summary-article-number)))
             (should (= point (point))))))))))

(ert-deftest tessera-gnus-first-article-follows-native-unread-state ()
  (let ((gnus-newsgroup-data
         (mapcar (lambda (number)
                   (gnus-data-make number gnus-read-mark 1 nil 0))
                 '(9 3 7))))
    (dolist (spec '((nil nil nil)
                    ((99) nil nil)
                    ((3 7 9) nil 9)
                    ((3 7 9) (9 99) 3)
                    ((3 7 9) (9 3 7) nil)
                    ((7) nil 7)))
      (let* ((gnus-newsgroup-unreads (copy-sequence (car spec)))
             (gnus-newsgroup-unfetched (copy-sequence (cadr spec)))
             (before (copy-tree (list gnus-newsgroup-data
                                      gnus-newsgroup-unreads
                                      gnus-newsgroup-unfetched))))
        (should (eql (tessera-gnus-summary--first-article-number t)
                     (nth 2 spec)))
        (should (= (tessera-gnus-summary--first-article-number nil)
                   9))
        (should (equal before (list gnus-newsgroup-data
                                    gnus-newsgroup-unreads
                                    gnus-newsgroup-unfetched)))))))

(ert-deftest tessera-gnus-navigation-keeps-fold-at-first-article ()
  (with-temp-buffer
    (let ((gnus-show-threads t)
          (gnus-newsgroup-name "test.group")
          (gnus-newsgroup-unfetched nil)
          (gnus-newsgroup-unreads '(1 3 5))
          (gnus-summary-buffer (current-buffer))
          (gnus-auto-center-summary nil)
          (tessera-gnus-summary--active t)
          displayed)
      (setq major-mode 'gnus-summary-mode)
      (tessera-tests--gnus-rows)
      (tessera-gnus-summary--prepare)
      (gnus-summary-goto-subject 1)
      (add-to-invisibility-spec 'gnus-sum)
      (gnus-summary-hide-thread)
      (cl-letf (((symbol-function 'gnus-summary-display-article)
                 (lambda (&rest _)
                   (setq displayed t))))
        (tessera-gnus-tests--with-navigation
         (dolist (command
                  '(gnus-summary-first-unread-article
                    gnus-summary-first-article))
           (let ((this-command command))
             (should-not (funcall command)))
           (let ((this-command nil))
             (should-not (call-interactively command)))
           (should-not displayed)
           (should (= 1 (gnus-summary-article-number)))
           (should
            (invisible-p
             (gnus-data-pos (gnus-data-find 2))))))))))

(ert-deftest tessera-gnus-navigation-calls-first-in-empty-summary ()
  (with-temp-buffer
    (let ((gnus-newsgroup-data nil)
          (gnus-newsgroup-name "test.group")
          (gnus-summary-buffer (current-buffer))
          (tessera-gnus-summary--active t)
          (this-command 'gnus-summary-first-article)
          called)
      (setq major-mode 'gnus-summary-mode)
      (tessera-gnus-summary--navigate-first-article
       (lambda ()
         (setq called t)))
      (should called))))

(ert-deftest tessera-gnus-navigation-gates-native-boundary-options ()
  (save-window-excursion
    (with-temp-buffer
      (let ((gnus-newsgroup-name "test.group")
            (gnus-newsgroup-unfetched nil)
            (gnus-newsgroup-unreads '(1 3))
            (gnus-summary-buffer (current-buffer))
            (gnus-summary-check-current nil)
            (tessera-gnus-summary--active t)
            calls)
        (setq major-mode 'gnus-summary-mode)
        (set-window-buffer (selected-window) (current-buffer))
        (tessera-tests--gnus-rows '(0 1 0))
        (gnus-summary-goto-subject 1)
        (let ((this-command 'gnus-summary-prev-article)
              (native
               (lambda (&rest _)
                 (push (list gnus-auto-extend-newsgroup
                             gnus-auto-select-next)
                       calls))))
          (let ((gnus-auto-extend-newsgroup t)
                (gnus-auto-select-next 'quietly)
                (tessera-gnus-summary-boundary-navigation nil))
            (tessera-gnus-summary--navigate-next-article
             native nil nil t)
            (should (equal (pop calls) '(nil nil))))
          (let ((this-command 'gnus-summary-next-page)
                (gnus-auto-extend-newsgroup t)
                (gnus-auto-select-next 'quietly)
                (tessera-gnus-summary-boundary-navigation nil))
            (tessera-gnus-summary--navigate-next-article native)
            (should (equal (pop calls) '(nil nil))))
          (let ((gnus-auto-extend-newsgroup nil)
                (gnus-auto-select-next nil)
                (tessera-gnus-summary-boundary-navigation t))
            (tessera-gnus-summary--navigate-next-article
             native nil nil t)
            (should (equal (pop calls) '(nil nil))))
          (let ((gnus-auto-extend-newsgroup t)
                (gnus-auto-select-next nil)
                (tessera-gnus-summary-boundary-navigation t))
            (tessera-gnus-summary--navigate-next-article
             native nil nil t)
            (should (equal (pop calls) '(t nil))))
          (let ((gnus-auto-extend-newsgroup nil)
                (gnus-auto-select-next 'quietly)
                (tessera-gnus-summary-boundary-navigation t))
            (tessera-gnus-summary--navigate-next-article
             native nil nil t)
            (should (equal (pop calls) '(nil quietly)))))))))

(ert-deftest tessera-gnus-navigation-restores-related-group-point ()
  (tessera-tests--with-buffers
   ((group " *tessera-gnus-group*"))
   (with-temp-buffer
     (with-current-buffer group
       (insert "first\nsecond\n")
       (goto-char (point-min)))
     (let ((gnus-group-buffer group)
           (gnus-newsgroup-name "test.group")
           (gnus-summary-buffer (current-buffer))
           (gnus-auto-extend-newsgroup nil)
           (gnus-auto-select-next nil)
           (tessera-gnus-summary--active t)
           this-command
           tessera-gnus-summary-boundary-navigation)
       (setq major-mode 'gnus-summary-mode)
       (insert (propertize "first\n" 'gnus-number 1))
       (goto-char (point-min))
       (dolist (spec '((t gnus-summary-prev-article)
                       (nil gnus-summary-next-page)))
         (setq tessera-gnus-summary-boundary-navigation
               (nth 0 spec)
               this-command (nth 1 spec))
         (with-current-buffer group
           (goto-char (point-min)))
         (tessera-gnus-summary--navigate-next-article
          (lambda (&rest _arguments)
            (with-current-buffer group
              (goto-char (point-max)))
            nil))
         (with-current-buffer group
           (should (= (point) (point-min)))))))))

(ert-deftest tessera-gnus-navigation-respects-dead-summary-exit ()
  (save-window-excursion
    (tessera-tests--with-buffers
     ((group " *tessera-gnus-dead-group*")
      (summary " *tessera-gnus-dead-summary*"))
     (with-current-buffer group
       (insert "first\nsecond\n")
       (goto-char (point-min)))
     (with-current-buffer summary
       (let ((gnus-group-buffer group)
             (gnus-summary-buffer summary)
             (gnus-dead-summary nil)
             (gnus-kill-summary-on-exit nil)
             (gnus-newsgroup-name "test.group")
             (gnus-auto-extend-newsgroup nil)
             (gnus-auto-select-next 'quietly)
             (tessera-gnus-summary-boundary-navigation t)
             (tessera-gnus-summary--active t)
             (this-command 'gnus-summary-next-article))
         (setq major-mode 'gnus-summary-mode)
         (set-window-buffer (selected-window) summary)
         (insert (propertize "first\n" 'gnus-number 1))
         (goto-char (point-min))
         (let ((identity
                (tessera-gnus-summary--navigation-identity summary)))
           (should (eq (tessera-gnus-summary--navigation-buffer)
                       summary))
           (should-not
            (tessera-gnus-summary--navigation-changed-p
             summary identity))
           (tessera-gnus-summary--navigate-next-article
            (lambda (&rest _)
              (gnus-deaden-summary)
              (set-window-buffer (selected-window) group)
              (set-buffer group)
              (goto-char (point-max))
              nil)
            nil nil t)
           (should (buffer-live-p summary))
           (should (buffer-local-value
                    'gnus-dead-summary-mode summary))
           (should (eq (window-buffer (selected-window)) group))
           (should (eq (current-buffer) group))
           (should (= (with-current-buffer group (point))
                      (with-current-buffer group (point-max))))
           (should-not (tessera-gnus-summary--navigation-buffer))
           (with-current-buffer summary
             (should-not (tessera-gnus-summary--navigation-buffer)))
           (should (tessera-gnus-summary--navigation-changed-p
                    summary identity))))))))

(ert-deftest tessera-gnus-navigation-skips-nonnavigation-callers ()
  (with-temp-buffer
    (let ((tessera-gnus-summary--active t)
          (gnus-newsgroup-name "test.group")
          (this-command 'gnus-summary-kill-thread))
      (setq major-mode 'gnus-summary-mode)
      (insert (propertize "first" 'gnus-number 1) "\n")
      (goto-char (point-min))
      (tessera-gnus-summary--navigate
       (lambda ()
         (forward-char 1)
         nil))
      (should (= (point) (1+ (point-min)))))))

(ert-deftest tessera-gnus-navigation-wraps-custom-n-and-p-commands ()
  (save-window-excursion
    (with-temp-buffer
      (let ((gnus-show-threads nil)
            (gnus-summary-buffer (current-buffer))
            (gnus-summary-check-current nil)
            (gnus-auto-center-summary nil)
            (tessera-glyph-style 'ascii)
            (tessera-entry-layout 'two-line)
            (tessera-gnus-summary--active t))
        (setq major-mode 'gnus-summary-mode)
        (use-local-map (copy-keymap gnus-summary-mode-map))
        (set-window-buffer (selected-window) (current-buffer))
        (tessera-tests--gnus-rows '(0 0 0))
        (tessera-gnus-summary--sync-buffer t)
        (let ((next
               (lambda ()
                 (interactive)
                 (gnus-summary-next-subject 1)))
              (previous
               (lambda ()
                 (interactive)
                 (gnus-summary-prev-subject 1))))
          (local-set-key (kbd "n") next)
          (local-set-key (kbd "p") previous)
          (tessera-gnus-tests--with-navigation
           (gnus-summary-goto-subject 3)
           (forward-char 2)
           (let ((point (point))
                 (this-command next))
             (funcall next)
             (should (= (point) point))
             (should (= 3 (gnus-summary-article-number))))
           (gnus-summary-goto-subject 1)
           (forward-char 2)
           (let ((point (point))
                 (this-command previous))
             (funcall previous)
             (should (= (point) point))
             (should (= 1 (gnus-summary-article-number))))))))))

(ert-deftest tessera-gnus-navigation-ignores-unrelated-buffer-switch
    ()
  (tessera-tests--with-buffers
   ((summary " *tessera-gnus-summary*")
    (other " *tessera-gnus-other*"))
   (with-current-buffer summary
     (setq major-mode 'gnus-summary-mode)
     (setq-local gnus-newsgroup-name "test.group")
     (insert (propertize "first" 'gnus-number 1) "\n")
     (goto-char (point-min))
     (let ((identity
            (tessera-gnus-summary--navigation-identity summary)))
       (with-current-buffer other
         (let ((gnus-summary-buffer summary))
           (should-not
            (tessera-gnus-summary--navigation-changed-p
             summary identity))))))))

(ert-deftest
    tessera-gnus-navigation-related-buffers-use-summary-article ()
  (tessera-tests--with-buffers
   ((summary-a " *Summary A*")
    (article-a " *Article A*")
    (summary-b " *Summary B*")
    (article-b " *Article B*"))
   (let ((gnus-single-article-buffer nil)
         (gnus-group-buffer nil)
         (gnus-article-buffer (buffer-name article-b)))
     (with-current-buffer summary-a
       (setq major-mode 'gnus-summary-mode)
       (setq-local tessera-gnus-summary--active t
                   gnus-article-buffer (buffer-name article-a)))
     (with-current-buffer summary-b
       (setq major-mode 'gnus-summary-mode)
       (setq-local tessera-gnus-summary--active t
                   gnus-article-buffer (buffer-name article-b)))
     (with-current-buffer article-a
       (setq major-mode 'gnus-article-mode)
       (setq-local gnus-article-current-summary summary-a)
       (let* ((summary (tessera-gnus-summary--navigation-buffer))
              (related
               (tessera-gnus-summary--navigation-related-buffers
                summary)))
         (should (eq summary summary-a))
         (should (memq article-a related))
         (should-not (memq article-b related)))))))

(ert-deftest tessera-gnus-navigation-keeps-horizontal-position ()
  (save-window-excursion
    (with-temp-buffer
      (let ((summary (current-buffer))
            (gnus-show-threads t)
            (gnus-newsgroup-headers nil)
            (gnus-summary-buffer (current-buffer))
            (gnus-article-buffer " *tessera-absent-article*")
            (gnus-summary-check-current nil)
            (gnus-auto-center-summary 2)
            (tessera-glyph-style 'ascii)
            (tessera-safe-gap 1)
            (tessera-entry-left-padding 1)
            (tessera-entry-right-padding 1)
            (tessera-entry-segment-gap 1)
            (tessera-flex-gap-min-width 1))
        (setq major-mode 'gnus-summary-mode)
        (setq-local
         gnus-summary-line-format-spec
         (copy-tree gnus-summary-line-format-spec)
         gnus-summary-mark-positions
         (copy-tree gnus-summary-mark-positions))
        (set-window-buffer (selected-window) summary)
        (tessera-tests--gnus-rows '(0 1 0))
        (setf (mail-header-subject
               (gnus-data-header (gnus-data-find 3)))
              (make-string 200 ?x))
        (tessera-gnus-tests--with-isolated-mode (list summary)
          (cl-letf (((symbol-function 'window-end)
                     (lambda (&rest _) (point-max))))
            (tessera-gnus-mode 1)
            (tessera-gnus-summary--prepare)
            (gnus-summary-goto-subject 2)
            (set-window-hscroll (selected-window) 0)
            (gnus-summary-next-subject 1)
            (should (= 3 (gnus-summary-article-number)))
            (should (looking-at "Author"))
            (should (> (current-column) (/ (window-width) 2)))
            (should (= 0 (window-hscroll)))
            (should (= gnus-auto-center-summary 2))
            ;; Explicit horizontal scrolling remains available.
            (set-window-hscroll (selected-window) 3)
            (gnus-summary-recenter)
            (should (= 3 (window-hscroll)))
            ;; The same native call still works without Tessera.
            (let ((tessera-gnus-summary--active nil))
              (set-window-hscroll (selected-window) 0)
              (gnus-summary-recenter)
              (should (> (window-hscroll) 0)))
            (tessera-gnus-mode -1)
            (should-not
             (advice-member-p
              #'tessera-gnus-summary--horizontal-recenter
              'gnus-horizontal-recenter))))))))

(ert-deftest tessera-gnus-navigation-preserves-vertical-centering ()
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (let ((summary (current-buffer)))
        (with-temp-buffer
          (let ((gnus-article-buffer (current-buffer))
                (window (selected-window))
                (article-window (split-window-below)))
            (set-window-buffer article-window (current-buffer))
            (with-current-buffer summary
              (set-window-buffer window summary)
              (dotimes (_ 80)
                (let ((start (point)))
                  (insert (make-string 120 ?x) "\n")
                  (put-text-property (+ start 60) (+ start 61)
                                     'gnus-position t)))
              (let ((tessera-gnus-summary--active t))
                (tessera-gnus-tests--with-navigation
                 (dolist (setting '(2 t vertical nil))
                   (let ((gnus-auto-center-summary setting)
                         expected)
                     (goto-char (point-min))
                     (forward-line 20)
                     (forward-char 60)
                     (set-window-start window (point-min) t)
                     (set-window-hscroll window 0)
                     (setq expected
                           (if setting
                               (save-excursion
                                 (forward-line
                                  (- (if (numberp setting)
                                         setting
                                       (/ (1- (window-height))
                                          2))))
                                 (point))
                             (point-min)))
                     (gnus-summary-recenter)
                     (should (= (window-start window) expected))
                     (should (= (window-hscroll window) 0))
                     (should (eq gnus-auto-center-summary
                                 setting)))))))))))))

(ert-deftest tessera-gnus-sequential-navigation-skips-folded-months ()
  (save-window-excursion
    (tessera-tests--with-buffers
     ((summary " *tessera-gnus-seq-summary*")
      (article " *tessera-gnus-seq-article*"))
     (with-current-buffer summary
       (let ((gnus-show-threads t)
             (gnus-newsgroup-name "test.group")
             (gnus-newsgroup-unreads (list 1 2 3))
             (gnus-newsgroup-unseen (list 1 2 3))
             (gnus-newsgroup-unfetched nil)
             (gnus-summary-buffer summary)
             (gnus-article-buffer article)
             (gnus-summary-check-current nil)
             (gnus-auto-center-summary nil)
             (gnus-auto-select-same nil)
             (tessera-glyph-style 'ascii)
             (tessera-month-grouping t)
             (tessera-gnus-summary-month-grouping 'inherit)
             displayed)
         (setq major-mode 'gnus-summary-mode)
         (setq-local tessera-gnus-summary--active t
                     tessera--month-enabled t
                     tessera--month-thread-date 'latest)
         (set-window-buffer (selected-window) summary)
         (tessera-tests--gnus-rows '(0 0 0))
         (cl-loop for data in gnus-newsgroup-data
                  for date in '("Tue, 15 Sep 2026 12:00:00 +0000"
                                "Sat, 15 Aug 2026 12:00:00 +0000"
                                "Wed, 15 Jul 2026 12:00:00 +0000")
                  do (setf (mail-header-date (gnus-data-header data))
                           date))
         (tessera-gnus-summary--prepare)
         (goto-char (point-min))
         (tessera--month-toggle '(2026 8))
         (tessera-gnus-tests--with-navigation
          (cl-letf
              (((symbol-function 'gnus-summary-display-article)
                (lambda (number &optional _all)
                  (push number displayed)
                  t)))
            (dolist (pair
                     '((gnus-summary-next-subject
                        gnus-summary-prev-subject)
                       (gnus-summary-next-thread
                        gnus-summary-prev-thread)
                       (gnus-summary-next-unseen-article
                        gnus-summary-prev-unseen-article)))
              (let ((next (car pair))
                    (prev (cadr pair)))
                (gnus-summary-goto-subject 1)
                (setq displayed nil)
                (let ((this-command next))
                  (call-interactively next))
                (should (= 3 (gnus-summary-article-number)))
                (should (= (point) (tessera-entry-point)))
                (should (gethash '(2026 8) tessera--month-folds))
                (should-not (memq 2 displayed))
                (forward-char 2)
                (let ((point (point))
                      (this-command next))
                  (call-interactively next)
                  (should (= point (point)))
                  (should (= 3 (gnus-summary-article-number))))
                (let ((this-command prev))
                  (call-interactively prev))
                (should (= 1 (gnus-summary-article-number)))
                (should (= (point) (tessera-entry-point)))
                (should (gethash '(2026 8) tessera--month-folds))
                (should-not (memq 2 displayed))
                (forward-char 2)
                (let ((point (point))
                      (this-command prev))
                  (call-interactively prev)
                  (should (= point (point)))
                  (should (= 1 (gnus-summary-article-number))))))
            (gnus-summary-goto-subject 1)
            (tessera--month-toggle '(2026 7))
            (dolist (command '(gnus-summary-next-subject
                               gnus-summary-next-thread
                               gnus-summary-next-unseen-article))
              (gnus-summary-goto-subject 1)
              (forward-char 2)
              (setq displayed nil)
              (let ((point (point))
                    (this-command command))
                (call-interactively command)
                (should (= point (point)))
                (should (= 1 (gnus-summary-article-number)))
                (should-not displayed)
                (should
                 (gethash '(2026 8) tessera--month-folds))
                (should
                 (gethash '(2026 7) tessera--month-folds))))
            (gnus-summary-goto-subject 1)
            (let ((this-command nil))
              (should (= 2 (gnus-summary-find-next)))))))))))

(ert-deftest tessera-gnus-navigation-handles-eobp-empty-and-dummy-root
    ()
  (save-window-excursion
    ;; Empty summary: no stack overflow on any sequential move.
    (with-temp-buffer
      (let ((gnus-auto-center-summary nil)
            (gnus-summary-check-current nil))
        (setq major-mode 'gnus-summary-mode)
        (setq-local gnus-newsgroup-name "test.empty"
                    gnus-newsgroup-data nil
                    gnus-newsgroup-data-reverse nil
                    gnus-summary-buffer (current-buffer)
                    tessera-gnus-summary--active t
                    tessera--month-enabled t)
        (set-window-buffer (selected-window) (current-buffer))
        (tessera-gnus-tests--with-navigation
         (dolist (command '(gnus-summary-next-subject
                            gnus-summary-prev-subject
                            gnus-summary-next-thread
                            gnus-summary-prev-thread))
           (let ((this-command command))
             (call-interactively command))
           (should (eobp))))))
    ;; Non-empty summary at `eobp' with folded last month.
    (with-temp-buffer
      (let ((gnus-show-threads nil)
            (gnus-auto-center-summary nil)
            (gnus-summary-check-current nil)
            (tessera-month-grouping t)
            (tessera-gnus-summary-month-grouping 'inherit)
            (tessera-glyph-style 'ascii))
        (setq major-mode 'gnus-summary-mode)
        (setq-local gnus-newsgroup-name "test.eobp"
                    gnus-summary-buffer (current-buffer)
                    tessera-gnus-summary--active t
                    tessera--month-enabled t
                    tessera--month-thread-date 'latest)
        (set-window-buffer (selected-window) (current-buffer))
        (tessera-tests--gnus-rows '(0 0 0))
        (cl-loop for data in gnus-newsgroup-data
                 for date in '("Tue, 15 Sep 2026 12:00:00 +0000"
                               "Sat, 15 Aug 2026 12:00:00 +0000"
                               "Wed, 15 Jul 2026 12:00:00 +0000")
                 do (setf (mail-header-date (gnus-data-header data))
                          date))
        (tessera-gnus-summary--sync-buffer t)
        (tessera-gnus-summary--prepare)
        (goto-char (point-min))
        (tessera--month-toggle '(2026 7))
        (tessera-gnus-tests--with-navigation
         (dolist (command '(gnus-summary-next-subject
                            gnus-summary-next-thread))
           (goto-char (point-max))
           (let ((this-command command))
             (call-interactively command))
           (should (eobp))
           (should (gethash '(2026 7) tessera--month-folds)))
         (dolist (command '(gnus-summary-prev-subject
                            gnus-summary-prev-thread))
           (goto-char (point-max))
           (let ((this-command command))
             (call-interactively command))
           (should (= 2 (gnus-summary-article-number)))
           (should (= (point) (tessera-entry-point)))
           (should (gethash '(2026 7) tessera--month-folds))))))
    ;; Starting on a `'dummy' false root preserves native moves.
    (let ((gnus-show-threads t)
          (gnus-summary-make-false-root 'dummy)
          (gnus-summary-display-while-building nil)
          (gnus-thread-sort-functions '(gnus-thread-sort-by-number))
          (gnus-auto-center-summary nil)
          (gnus-summary-check-current nil)
          (gnus-format-specs (copy-tree gnus-format-specs))
          (tessera-month-grouping nil)
          (tessera-gnus-summary-month-grouping 'inherit)
          (tessera-glyph-style 'ascii)
          (headers
           (list
            (make-full-mail-header
             1 "Shared" "Author 1"
             "Tue, 15 Sep 2026 12:00:00 +0000"
             "<d1@test>" "<missing@test>")
            (make-full-mail-header
             2 "Shared" "Author 2"
             "Tue, 15 Sep 2026 12:01:00 +0000"
             "<d2@test>" "<missing@test>")
            (make-full-mail-header
             3 "Next" "Author 3"
             "Tue, 15 Sep 2026 12:02:00 +0000" "<d3@test>"))))
      (with-temp-buffer
        (tessera-gnus-tests--prepare-dummy-summary headers)
        (set-window-buffer (selected-window) (current-buffer))
        (unwind-protect
            (progn
              (tessera-gnus-summary--enable)
              (tessera-gnus-tests--with-navigation
               (goto-char (point-min))
               (should (get-text-property (point) 'gnus-intangible))
               (should (= 1 (get-text-property
                             (point) 'gnus-number)))
               (let ((this-command 'gnus-summary-next-subject))
                 (call-interactively #'gnus-summary-next-subject))
               (should-not
                (get-text-property (point) 'gnus-intangible))
               (should (= 1 (gnus-summary-article-number)))
               (should (= (point) (tessera-entry-point)))
               (goto-char (point-min))
               (should (get-text-property (point) 'gnus-intangible))
               (let ((this-command 'gnus-summary-next-thread))
                 (call-interactively #'gnus-summary-next-thread))
               (should-not
                (get-text-property (point) 'gnus-intangible))
               (should (= 3 (gnus-summary-article-number)))
               (should (= (point) (tessera-entry-point)))))
          (tessera-gnus-summary--disable))))))

(ert-deftest tessera-gnus-thread-navigation-skips-folded-dummy-month
    ()
  (save-window-excursion
    (let ((gnus-show-threads t)
          (gnus-summary-make-false-root 'dummy)
          (gnus-summary-display-while-building nil)
          (gnus-auto-center-summary nil)
          (gnus-summary-check-current nil)
          (gnus-format-specs (copy-tree gnus-format-specs))
          (tessera-month-grouping t)
          (tessera-gnus-summary-month-grouping 'inherit)
          (tessera-glyph-style 'ascii)
          (headers
           (list
            (make-full-mail-header
             1 "Sep root" "Author 1"
             "Tue, 15 Sep 2026 12:00:00 +0000" "<sep@test>")
            (make-full-mail-header
             2 "Aug dummy" "Author 2"
             "Sat, 15 Aug 2026 12:00:00 +0000"
             "<aug1@test>" "<missing-aug@test>")
            (make-full-mail-header
             3 "Aug dummy" "Author 3"
             "Sat, 15 Aug 2026 12:01:00 +0000"
             "<aug2@test>" "<missing-aug@test>")
            (make-full-mail-header
             4 "Jul root" "Author 4"
             "Wed, 15 Jul 2026 12:00:00 +0000" "<jul@test>"))))
      (with-temp-buffer
        (tessera-gnus-tests--prepare-dummy-summary headers)
        (set-window-buffer (selected-window) (current-buffer))
        (unwind-protect
            (progn
              (tessera-gnus-summary--enable)
              (tessera-gnus-tests--with-navigation
               ;; Verify August starts with a dummy false root line.
               (gnus-summary-goto-subject 2)
               (forward-line -1)
               (should (get-text-property (point) 'gnus-intangible))
               (should (= 2 (get-text-property
                             (point) 'gnus-number)))
               (let* ((dummy-pos (pos-bol))
                      (august (nth 1 tessera--month-groups))
                      (header
                       (cl-find-if
                        (lambda (overlay)
                          (and (eq (overlay-get
                                    overlay 'tessera-month-overlay)
                                   'header)
                               (tessera-tests--property-position
                                'tessera-month-key '(2026 8)
                                (overlay-get overlay
                                             'before-string))))
                        (overlays-in (point-min) (point-max)))))
                 (should (equal (tessera--month-group-key august)
                                '(2026 8)))
                 (should (= (tessera--month-group-start august)
                            dummy-pos))
                 (should header)
                 (should (= (overlay-start header) dummy-pos))
                 ;; Collapsing August from its dummy line hides the
                 ;; dummy line and moves point to a neighbor month.
                 (goto-char dummy-pos)
                 (tessera--month-toggle '(2026 8))
                 (should (gethash '(2026 8) tessera--month-folds))
                 (should (invisible-p dummy-pos))
                 (should (= 4 (gnus-summary-article-number)))
                 (should-not (invisible-p (point)))
                 (should-not
                  (get-text-property (point) 'gnus-intangible)))
               (gnus-summary-goto-subject 1)
               (let ((this-command 'gnus-summary-next-thread))
                 (call-interactively #'gnus-summary-next-thread))
               (should (= 4 (gnus-summary-article-number)))
               (should (= (point) (tessera-entry-point)))
               (should (gethash '(2026 8) tessera--month-folds))
               (forward-char 2)
               (let ((point (point))
                     (this-command 'gnus-summary-next-thread))
                 (call-interactively #'gnus-summary-next-thread)
                 (should (= point (point)))
                 (should (= 4 (gnus-summary-article-number))))
               (let ((this-command 'gnus-summary-prev-thread))
                 (call-interactively #'gnus-summary-prev-thread))
               (should (= 1 (gnus-summary-article-number)))
               (should (= (point) (tessera-entry-point)))
               (should (gethash '(2026 8) tessera--month-folds))
               (forward-char 2)
               (let ((point (point))
                     (this-command 'gnus-summary-prev-thread))
                 (call-interactively #'gnus-summary-prev-thread)
                 (should (= point (point)))
                 (should (= 1 (gnus-summary-article-number))))
               ;; Boundaries into folded dummy-root months stay put.
               (tessera--month-toggle '(2026 7))
               (let ((point (point))
                     (this-command 'gnus-summary-next-thread))
                 (call-interactively #'gnus-summary-next-thread)
                 (should (= point (point)))
                 (should (= 1 (gnus-summary-article-number)))
                 (should (gethash '(2026 8) tessera--month-folds))
                 (should (gethash '(2026 7) tessera--month-folds)))
               (tessera--month-toggle '(2026 7))
               (gnus-summary-goto-subject 4)
               (tessera--month-toggle '(2026 9))
               (forward-char 2)
               (let ((point (point))
                     (this-command 'gnus-summary-prev-thread))
                 (call-interactively #'gnus-summary-prev-thread)
                 (should (= point (point)))
                 (should (= 4 (gnus-summary-article-number)))
                 (should (gethash '(2026 9) tessera--month-folds))
                 (should (gethash '(2026 8) tessera--month-folds)))))
          (tessera-gnus-summary--disable))))))

(ert-deftest tessera-gnus-auto-select-same-skips-folded-month-wrap ()
  (save-window-excursion
    (with-temp-buffer
      (let ((gnus-show-threads nil)
            (gnus-newsgroup-name "test.wrap")
            (gnus-newsgroup-unreads (list 1 3))
            (gnus-newsgroup-unfetched nil)
            (gnus-group-buffer (current-buffer))
            (gnus-summary-buffer (current-buffer))
            (gnus-summary-check-current nil)
            (gnus-auto-center-summary nil)
            (gnus-auto-select-same t)
            (gnus-auto-select-next nil)
            (gnus-auto-extend-newsgroup nil)
            (tessera-gnus-summary-boundary-navigation nil)
            (tessera-glyph-style 'ascii)
            (tessera-month-grouping t)
            (tessera-gnus-summary-month-grouping 'inherit)
            displayed)
        (setq major-mode 'gnus-summary-mode)
        (setq-local tessera-gnus-summary--active t
                    tessera--month-enabled t
                    tessera--month-thread-date 'latest)
        (set-window-buffer (selected-window) (current-buffer))
        (tessera-tests--gnus-rows '(0 0 0))
        (cl-loop for data in gnus-newsgroup-data
                 for date in '("Tue, 15 Sep 2026 12:00:00 +0000"
                               "Sat, 15 Aug 2026 12:00:00 +0000"
                               "Wed, 15 Jul 2026 12:00:00 +0000")
                 do (setf (mail-header-date (gnus-data-header data))
                          date))
        (tessera-gnus-summary--sync-buffer t)
        (tessera-gnus-summary--prepare)
        (gnus-summary-goto-subject 2)
        (tessera--month-toggle '(2026 9))
        (tessera-gnus-tests--with-navigation
         (cl-letf
             (((symbol-function 'gnus-summary-display-article)
               (lambda (number &optional _all)
                 (push number displayed)
                 (setq gnus-newsgroup-unreads
                       (delq number gnus-newsgroup-unreads))
                 (setf (gnus-data-mark (gnus-data-find number))
                       gnus-read-mark)
                 t))
              ((symbol-function 'gnus-summary-jump-to-group)
               #'ignore)
              ((symbol-function 'gnus-summary-search-group)
               #'ignore)
              ((symbol-function 'gnus-ephemeral-group-p)
               (lambda (&rest _) t)))
           ;; Finds later visible unread without wrapping to folded
           ;; September.
           (let ((this-command 'gnus-summary-next-unread-article))
             (call-interactively
              #'gnus-summary-next-unread-article))
           (should (= 3 (gnus-summary-article-number)))
           (should (= (point) (tessera-entry-point)))
           (should (equal displayed '(3)))
           (should (memq 1 gnus-newsgroup-unreads))
           (should (= (gnus-data-mark (gnus-data-find 1))
                      gnus-unread-mark))
           (should (gethash '(2026 9) tessera--month-folds))
           ;; With no visible unread left, stays put cleanly.
           (gnus-summary-goto-subject 2)
           (forward-char 2)
           (setq displayed nil)
           (let ((point (point))
                 (this-command 'gnus-summary-next-unread-article))
             (call-interactively
              #'gnus-summary-next-unread-article)
             (should (= point (point)))
             (should (= 2 (gnus-summary-article-number)))
             (should-not displayed)
             (should (memq 1 gnus-newsgroup-unreads))
             (should (= (gnus-data-mark (gnus-data-find 1))
                        gnus-unread-mark))
             (should (gethash '(2026 9) tessera--month-folds)))
           ;; Explicit first-unread still expands the folded month.
           (let ((this-command 'gnus-summary-first-unread-article))
             (call-interactively
              #'gnus-summary-first-unread-article))
           (should (= 1 (gnus-summary-article-number)))
           (should (= (point) (tessera-entry-point)))
           (should (equal displayed '(1)))
           (should-not (gethash '(2026 9) tessera--month-folds))
           (should-not (invisible-p (point)))))))))

(ert-deftest tessera-gnus-navigation-keeps-split-window-on-display ()
  (save-window-excursion
    (tessera-tests--with-buffers
     ((summary " *tessera-gnus-disp-summary*")
      (article " *tessera-gnus-disp-article*"))
     (with-current-buffer summary
       (let ((gnus-show-threads nil)
             (gnus-newsgroup-name "test.display")
             (gnus-newsgroup-unreads (list 1))
             (gnus-newsgroup-unseen (list 1))
             (gnus-newsgroup-unfetched nil)
             (gnus-group-buffer summary)
             (gnus-summary-buffer summary)
             (gnus-article-buffer article)
             (gnus-auto-center-summary nil)
             (gnus-auto-select-next nil)
             (gnus-auto-extend-newsgroup nil)
             (tessera-gnus-summary-boundary-navigation nil)
             (tessera-glyph-style 'ascii)
             (tessera-month-grouping nil)
             (gnus-summary-check-current t)
             (gnus-auto-select-same nil)
             (display-ok t)
             displayed)
         (setq major-mode 'gnus-summary-mode)
         (setq-local tessera-gnus-summary--active t)
         (tessera-tests--gnus-rows '(0 0))
         (setf (gnus-data-mark (gnus-data-find 2)) gnus-read-mark)
         (tessera-gnus-summary--prepare)
         (tessera-gnus-tests--with-navigation
          (cl-letf
              (((symbol-function 'gnus-summary-display-article)
                (lambda (number &optional _all)
                  (push number displayed)
                  (unless (get-buffer-window article)
                    (set-window-buffer (split-window-below)
                                       article))
                  display-ok))
               ((symbol-function 'gnus-summary-jump-to-group)
                #'ignore)
               ((symbol-function 'gnus-summary-search-group)
                #'ignore)
               ((symbol-function 'gnus-ephemeral-group-p)
                (lambda (&rest _) t)))
            (pcase-dolist
                (`(,command ,check-current ,auto-same)
                 '((gnus-summary-next-unread-article t nil)
                   (gnus-summary-next-unseen-article t nil)
                   (gnus-summary-next-unread-article nil t)))
              (delete-other-windows)
              (set-window-buffer (selected-window) summary)
              (gnus-summary-goto-subject 1)
              (setq displayed nil
                    display-ok t
                    gnus-summary-check-current check-current
                    gnus-auto-select-same auto-same)
              (let ((this-command command))
                (call-interactively command))
              (should (= (length (window-list)) 2))
              (should (get-buffer-window article))
              (should (= 1 (gnus-summary-article-number)))
              (should (= (point) (tessera-entry-point)))
              (should (equal displayed '(1))))
            ;; Failed display and no-display moves roll back to
            ;; the single-window layout and original point.
            (pcase-dolist
                (`(,command ,check-current ,auto-same ,expected)
                 '((gnus-summary-next-unread-article nil nil nil)
                   (gnus-summary-next-unseen-article nil nil nil)
                   (gnus-summary-next-unread-article nil t (1))
                   (gnus-summary-next-unread-article t nil (1))))
              (delete-other-windows)
              (set-window-buffer (selected-window) summary)
              (gnus-summary-goto-subject 1)
              (forward-char 2)
              (let ((point (point))
                    (this-command command))
                (setq displayed nil
                      display-ok nil
                      gnus-summary-check-current check-current
                      gnus-auto-select-same auto-same)
                (call-interactively command)
                (should (= (length (window-list)) 1))
                (should-not (get-buffer-window article))
                (should (= (point) point))
                (should (= 1 (gnus-summary-article-number)))
                (should (equal displayed expected)))))))))))

;;;; Buffer lifecycle

(ert-deftest tessera-gnus-custom-marks-restore-existing-and-new
    ()
  (dolist (character '(?~ ?•))
    (let ((gnus-unread-mark character)
          (gnus-summary-line-format "Native format\n")
          buffers saved native-local)
      (unwind-protect
          (tessera-gnus-tests--with-isolated-mode buffers
            (dotimes (index 2)
              (let ((buffer (generate-new-buffer " *Gnus existing*")))
                (push buffer buffers)
                (with-current-buffer buffer
                  (gnus-summary-mode)
                  (when (= index 0)
                    (setq native-local
                          (local-variable-p
                           'gnus-summary-line-format)))
                  (when (= index 1)
                    (setq-local gnus-summary-line-format "Local\n"))
                  (push (list buffer gnus-summary-line-format
                              (local-variable-p
                               'gnus-summary-line-format))
                        saved))))
            (dotimes (cycle 2)
              (tessera-gnus-mode 1)
              ;; Exercise an explicit repeated enable once; the next
              ;; cycle exercises activation after full restoration.
              (when (zerop cycle)
                (tessera-gnus-mode 1))
              (let ((buffer (generate-new-buffer " *Gnus future*")))
                (push buffer buffers)
                (with-current-buffer buffer (gnus-summary-mode)))
              (dolist (buffer buffers)
                (with-current-buffer buffer
                  (should tessera-gnus-summary--active)
                  (should (equal gnus-summary-line-format
                                 "%u&tessera;\n"))))
              (tessera-gnus-mode -1)
              (when (zerop cycle)
                (tessera-gnus-mode -1))
              (dolist (buffer buffers)
                (with-current-buffer buffer
                  (should-not tessera-gnus-summary--active)
                  (should-not tessera-gnus-summary--saved-settings)
                  (unless (assq buffer saved)
                    (should (equal gnus-summary-line-format
                                   "Native format\n"))
                    (should
                     (eq (local-variable-p 'gnus-summary-line-format)
                         native-local)))))
              (dolist (item saved)
                (with-current-buffer (car item)
                  (should (equal gnus-summary-line-format
                                 (nth 1 item)))
                  (should (eq (local-variable-p
                               'gnus-summary-line-format)
                              (nth 2 item)))))
              (should (= gnus-unread-mark character))))
        (mapc #'kill-buffer buffers)))))

(ert-deftest tessera-gnus-deactivate-releases-stale-prepare-users ()
  (tessera-gnus-tests--with-isolated-mode nil
    (tessera-tests--with-buffers
     ((orphan " *tessera-gnus-orphan*")
      (dead " *tessera-gnus-dead*"))
     (kill-buffer dead)
     (tessera-gnus-mode 1)
     (tessera-gnus-summary--update-prepare orphan t)
     (push dead tessera-gnus-summary--prepare-users)
     (should (memq orphan tessera-gnus-summary--prepare-users))
     (should (memq dead tessera-gnus-summary--prepare-users))
     (should (advice-member-p
              #'tessera-gnus-summary--around-prepare
              'gnus-summary-prepare))
     (tessera-gnus-mode -1)
     (should-not tessera-gnus-summary--prepare-users)
     (should-not (advice-member-p
                  #'tessera-gnus-summary--around-prepare
                  'gnus-summary-prepare)))))

(ert-deftest tessera-gnus-major-mode-change-cleans-layout ()
  (let ((gnus-format-specs (copy-tree gnus-format-specs))
        (tessera--entry-backends
         (copy-hash-table tessera--entry-backends))
        (tessera-gnus-summary--prepare-users nil)
        (prepare-tracked
         (advice-member-p
          #'tessera-gnus-summary--around-prepare
          'gnus-summary-prepare)))
    (unwind-protect
        (dolist (narrowed '(nil t))
          (let ((gnus-show-threads t)
                (gnus-newsgroup-headers nil)
                (tessera-glyph-style 'ascii))
            (with-temp-buffer
              (setq-local
               major-mode 'gnus-summary-mode
               gnus-summary-line-format-spec
               (copy-tree gnus-summary-line-format-spec)
               gnus-summary-mark-positions
               (copy-tree gnus-summary-mark-positions))
              (tessera-gnus-summary--register)
              (tessera-tests--gnus-rows)
              (unwind-protect
                  (progn
                    (tessera-gnus-summary--enable)
                    (tessera-gnus-summary--prepare)
                    (let ((stale (make-overlay (point-min)
                                               (1+ (point-min)))))
                      (overlay-put stale 'tessera-entry-overlay t)
                      (when narrowed
                        (goto-char (point-min))
                        (forward-line 1)
                        (narrow-to-region (point) (point-max)))
                      (tessera-gnus-summary--prepare)
                      (should (eq (buffer-narrowed-p) narrowed))
                      (should-not (overlay-buffer stale)))
                    (let ((overlays
                           (save-restriction
                             (widen)
                             (overlays-in (point-min) (point-max))))
                          (markers
                           (seq-take tessera--current-entry 2))
                          (gnus-newsgroup-headers
                           (mapcar #'gnus-data-header
                                   gnus-newsgroup-data))
                          (forbid
                           (lambda (&rest _)
                             (ert-fail
                              "Redrew on major-mode change"))))
                      (should overlays)
                      (should markers)
                      (advice-add
                       'gnus-summary-prepare :before forbid)
                      (unwind-protect
                          (fundamental-mode)
                        (advice-remove
                         'gnus-summary-prepare forbid))
                      (should-not tessera-gnus-summary--active)
                      (should-not
                       (memq (current-buffer)
                             tessera-gnus-summary--prepare-users))
                      (should-not
                       (advice-member-p
                        #'tessera-gnus-summary--around-prepare
                        'gnus-summary-prepare))
                      (should-not
                       (seq-some #'overlay-buffer overlays))
                      (should-not (seq-some #'marker-buffer markers))
                      (widen)
                      (should-not
                       (cl-some
                        (lambda (overlay)
                          (overlay-get overlay
                                       'tessera-entry-overlay))
                        (overlays-in (point-min) (point-max))))))
                (tessera-gnus-summary--disable)))))
      (tessera-gnus-summary--track-prepare prepare-tracked))))

(ert-deftest tessera-gnus-dummy-false-root-keeps-threads-and-content
    ()
  (let ((gnus-show-threads t)
        (gnus-summary-make-false-root 'dummy)
        (tessera--entry-backends
         (copy-hash-table tessera--entry-backends))
        (tessera-glyph-style 'ascii)
        (tessera-entry-layout 'two-line))
    (with-temp-buffer
      (tessera-gnus-summary--register)
      (setq-local tessera-gnus-summary--active t)
      (tessera-tests--gnus-rows '(0 1))
      (goto-char (point-min))
      (forward-line 1)
      (let ((dummy-start (point))
            (dummy-data (gnus-data-make 99 gnus-read-mark 777 nil 0)))
        (insert (propertize "   [dummy root]\n" 'gnus-number 2)
                (propertize "   [orphan dummy]\n" 'gnus-number 99))
        (push dummy-data gnus-newsgroup-data)
        (tessera-gnus-summary--sync-buffer t)
        (let ((first (gethash 1 tessera-gnus-summary--threads))
              (second (gethash 2 tessera-gnus-summary--threads)))
          (should (= (tessera-thread-context-total first) 1))
          (should (tessera-thread-context-first second))
          (should-not (tessera-thread-context-parent second))
          (should (= (tessera-thread-context-total second) 1)))
        (let ((second-pos (gnus-data-pos (gnus-data-find 2))))
          (should (> second-pos dummy-start))
          (should (get-text-property (1- second-pos)
                                     'tessera-gnus-summary-entry))
          (should (= (gnus-data-pos dummy-data) 777)))
        (let* ((header (gnus-data-header (gnus-data-find 2)))
               (handle (mm-make-handle
                        (current-buffer) '("application/pdf")
                        nil nil '("attachment"))))
          (should (tessera-gnus-summary--observe-content
                   header handle))
          (tessera-gnus-summary--refresh-content 2)
          (let* ((start (1- (gnus-data-pos (gnus-data-find 2))))
                 (entry (get-text-property
                         start 'tessera-gnus-summary-entry)))
            (should (eq (plist-get (plist-get (cdr entry) :content)
                                   :attachment)
                        'present))))))))

(ert-deftest tessera-gnus-build-threads-respects-newsgroup-threads ()
  (let ((gnus-show-threads t))
    ;; A gathered level-1 thread without a dummy line stays separate
    ;; from a preceding level-0 thread.
    (with-temp-buffer
      (tessera-tests--gnus-rows '(0 1 1))
      (let* ((headers
              (mapcar #'gnus-data-header gnus-newsgroup-data))
             (gnus-newsgroup-threads
              (list (list (nth 0 headers) (list (nth 1 headers)))
                    (list "Gathered" (list (nth 2 headers))))))
        (tessera-gnus-summary--build-threads)
        (let ((first (gethash 1 tessera-gnus-summary--threads))
              (second (gethash 2 tessera-gnus-summary--threads))
              (third (gethash 3 tessera-gnus-summary--threads)))
          (should (= (tessera-thread-context-root first) 1))
          (should (= (tessera-thread-context-total first) 2))
          (should (= (tessera-thread-context-parent second) 1))
          (should (= (tessera-thread-context-root third) 3))
          (should-not (tessera-thread-context-parent third))
          (should (= (tessera-thread-context-total third) 1)))))
    ;; Two level-1 siblings in a leading dummy-less gathered thread
    ;; share one thread.
    (with-temp-buffer
      (tessera-tests--gnus-rows '(1 1))
      (let* ((headers
              (mapcar #'gnus-data-header gnus-newsgroup-data))
             (gnus-newsgroup-threads
              (list (list "Gathered"
                          (list (nth 0 headers))
                          (list (nth 1 headers))))))
        (tessera-gnus-summary--build-threads)
        (let ((first (gethash 1 tessera-gnus-summary--threads))
              (second (gethash 2 tessera-gnus-summary--threads)))
          (should (= (tessera-thread-context-root first) 1))
          (should-not (tessera-thread-context-parent first))
          (should (= (tessera-thread-context-total first) 2))
          (should (= (tessera-thread-context-root second) 1))
          (should (= (tessera-thread-context-parent second) 1))
          (should (= (tessera-thread-context-total second) 2)))))
    ;; A prepended rebuilt thread ahead of a stale child entry keeps
    ;; parent and child together while keeping later threads separate.
    (with-temp-buffer
      (tessera-tests--gnus-rows '(0 1 0))
      (let* ((headers
              (mapcar #'gnus-data-header gnus-newsgroup-data))
             (h1 (nth 0 headers))
             (h2 (nth 1 headers))
             (h3 (nth 2 headers))
             (gnus-newsgroup-threads
              (list (list h1 (list h2)) (list h2) (list h3))))
        (tessera-gnus-summary--build-threads)
        (let ((first (gethash 1 tessera-gnus-summary--threads))
              (second (gethash 2 tessera-gnus-summary--threads))
              (third (gethash 3 tessera-gnus-summary--threads)))
          (should (= (tessera-thread-context-root first) 1))
          (should (= (tessera-thread-context-total first) 2))
          (should (= (tessera-thread-context-root second) 1))
          (should (= (tessera-thread-context-parent second) 1))
          (should (= (tessera-thread-context-total second) 2))
          (should (= (tessera-thread-context-root third) 3))
          (should-not (tessera-thread-context-parent third))
          (should (= (tessera-thread-context-total third) 1)))))))

(ert-deftest tessera-gnus-dummy-false-root-refresh-preserves-positions
    ()
  (dolist (spec '((line1 1 1) (line2 2 2)))
    (let* ((case (nth 0 spec))
           (dummy-line (nth 1 spec))
           (target (nth 2 spec))
           (gnus-show-threads t)
           (gnus-summary-make-false-root 'dummy)
           (gnus-summary-display-while-building nil)
           (gnus-thread-sort-functions '(gnus-thread-sort-by-number))
           (gnus-format-specs (copy-tree gnus-format-specs))
           (tessera-month-grouping nil)
           (tessera-glyph-style 'ascii)
           (headers
            (list
             (make-full-mail-header
              1 (if (eq case 'line1) "Shared" "Root 1") "Author 1"
              "Tue, 8 Sep 2026 12:00:00 +0800" "<m1@test>"
              (when (eq case 'line1) "<missing@test>"))
             (make-full-mail-header
              2 "Shared" "Author 2"
              "Tue, 8 Sep 2026 12:01:00 +0800"
              "<m2@test>" "<missing@test>")
             (make-full-mail-header
              3 "Shared" "Author 3"
              "Tue, 8 Sep 2026 12:02:00 +0800"
              "<m3@test>" "<missing@test>"))))
      (with-temp-buffer
        (tessera-gnus-tests--prepare-dummy-summary headers)
        (should buffer-read-only)
        (goto-char (point-min))
        (forward-line (1- dummy-line))
        (should (= (get-text-property (point) 'gnus-number) target))
        (should (get-text-property (point) 'gnus-intangible))
        (forward-line 1)
        (should (= (get-text-property (point) 'gnus-number) target))
        (should-not (get-text-property (point) 'gnus-intangible))
        (let ((real-bol (point))
              (third-bol
               (save-excursion
                 (goto-char (point-max))
                 (forward-line -1)
                 (point))))
          (goto-char (+ real-bol 4))
          (set-mark (point))
          (setq mark-active t
                deactivate-mark nil)
          (goto-char (+ real-bol 6))
          (narrow-to-region (+ real-bol 2) (+ third-bol 5)))
        (cl-labels
            ((check-state ()
               (should (buffer-narrowed-p))
               (should mark-active)
               (should-not deactivate-mark)
               (let ((pt (point))
                     (start (point-min))
                     (end (point-max)))
                 (save-excursion
                   (save-restriction
                     (widen)
                     (goto-char pt)
                     (should (= (gnus-summary-article-number) target))
                     (should-not (get-text-property
                                  (pos-bol) 'gnus-intangible))
                     (should (= pt (+ (pos-bol) 6)))
                     (should (= start (+ (pos-bol) 2)))
                     (goto-char (mark t))
                     (should (= (get-text-property
                                 (pos-bol) 'gnus-number)
                                target))
                     (should-not (get-text-property
                                  (pos-bol) 'gnus-intangible))
                     (should (= (mark t) (+ (pos-bol) 4)))
                     (goto-char end)
                     (should (= (get-text-property
                                 (pos-bol) 'gnus-number)
                                3))
                     (should-not (get-text-property
                                  (pos-bol) 'gnus-intangible))
                     (should (= end (+ (pos-bol) 5))))))))
          (unwind-protect
              (progn
                (tessera-gnus-summary--enable)
                (check-state)
                (tessera-gnus-summary--refresh)
                (check-state))
            (tessera-gnus-summary--disable))
          (check-state))))))

(ert-deftest tessera-gnus-dummy-false-root-groups-siblings-and-months
    ()
  (let ((gnus-show-threads t)
        (gnus-summary-make-false-root 'dummy)
        (gnus-summary-display-while-building nil)
        (gnus-format-specs (copy-tree gnus-format-specs))
        (tessera-month-grouping t)
        (tessera-gnus-summary-month-grouping 'inherit)
        (tessera-month-thread-date 'latest)
        (tessera-gnus-summary-month-thread-date 'inherit)
        (tessera-glyph-style 'ascii)
        (tessera-gnus-summary--prepare-users nil)
        (prepare-tracked
         (advice-member-p
          #'tessera-gnus-summary--around-prepare
          'gnus-summary-prepare))
        (system-time-locale "C")
        (headers
         (list
          (make-full-mail-header
           1 "Sep Root" "Author 1"
           "Tue, 15 Sep 2026 12:00:00 +0000" "<sep@t>")
          (make-full-mail-header
           2 "Shared" "Author 2"
           "Thu, 30 Jul 2026 12:00:00 +0000"
           "<jul-child@t>" "<missing@t>")
          (make-full-mail-header
           3 "Shared" "Author 3"
           "Sun, 02 Aug 2026 12:00:00 +0000"
           "<aug-child@t>" "<missing@t>")
          (make-full-mail-header
           4 "Jul Root" "Author 4"
           "Wed, 15 Jul 2026 12:00:00 +0000" "<jul@t>"))))
    (unwind-protect
        (with-temp-buffer
          (tessera-gnus-tests--prepare-dummy-summary headers)
          (unwind-protect
              (progn
                (tessera-gnus-summary--enable)
                (let ((first
                       (gethash 2 tessera-gnus-summary--threads))
                      (second
                       (gethash 3 tessera-gnus-summary--threads)))
                  (should (text-property-not-all
                           (point-min) (point-max)
                           'gnus-intangible nil))
                  (should (= (tessera-thread-context-total first) 2))
                  (should (= (tessera-thread-context-total second) 2))
                  (should (eql (tessera-thread-context-root first)
                               (tessera-thread-context-root second)))
                  (should (eql (tessera-thread-context-parent second)
                               (tessera-thread-context-root first)))
                  (should (tessera-thread-context-first first))
                  (should (tessera-thread-context-last second))
                  (should-not tessera--month-order-warning)
                  (should
                   (equal
                    (mapcar
                     (lambda (group)
                       (list (tessera--month-group-key group)
                             (tessera--month-group-total group)))
                     tessera--month-groups)
                    '(((2026 9) 1) ((2026 8) 2) ((2026 7) 1))))))
            (tessera-gnus-summary--disable)))
      (tessera-gnus-summary--track-prepare prepare-tracked))))

(ert-deftest tessera-gnus-enable-restores-setting-locality ()
  (dolist (local '(nil t))
    (let ((gnus-newsgroup-headers nil)
          (gnus-summary-line-format "Native format\n")
          (gnus-thread-sort-functions '(native-thread-sort))
          (gnus-subthread-sort-functions
           'gnus-thread-sort-functions)
          (gnus-article-sort-functions '(native-article-sort))
          (tessera-month-grouping t)
          (tessera-month-thread-date 'latest)
          (tessera-gnus-summary-month-grouping 'inherit)
          (tessera-gnus-summary-month-thread-date 'inherit))
      (with-temp-buffer
        (when local
          (setq-local gnus-summary-line-format "Local format\n")
          (setq-local gnus-thread-sort-functions
                      '(local-thread-sort))
          (setq-local gnus-subthread-sort-functions
                      '(local-subthread-sort))
          (setq-local gnus-article-sort-functions
                      '(local-article-sort)))
        (let ((original gnus-summary-line-format)
              (original-thread gnus-thread-sort-functions)
              (original-subthread gnus-subthread-sort-functions)
              (original-article gnus-article-sort-functions))
          (unwind-protect
              (progn
                (tessera-gnus-summary--enable)
                (tessera-gnus-summary--enable)
                (should (equal gnus-summary-line-format
                               "%u&tessera;\n"))
                (should
                 (equal
                  gnus-thread-sort-functions
                  tessera-gnus-summary--latest-month-sort-functions)))
            (tessera-gnus-summary--disable))
          (should (equal gnus-summary-line-format original))
          (should (equal gnus-thread-sort-functions
                         original-thread))
          (should (equal gnus-subthread-sort-functions
                         original-subthread))
          (should (equal gnus-article-sort-functions
                         original-article))
          (should (eq (local-variable-p 'gnus-summary-line-format)
                      local))
          (should
           (eq (local-variable-p 'gnus-thread-sort-functions)
               local))
          (should
           (eq (local-variable-p 'gnus-subthread-sort-functions)
               local))
          (should
           (eq (local-variable-p 'gnus-article-sort-functions)
               local))
          (should-not
           tessera-gnus-summary--saved-month-sorting)
          (should-not (memq #'tessera-gnus-summary--post-command
                            post-command-hook)))))))

(ert-deftest tessera-gnus-empty-summary-refresh-updates-format-spec ()
  (let ((gnus-summary-mode-hook nil)
        (gnus-summary-line-format "%U%R%z%s\n")
        (gnus-format-specs (copy-tree gnus-format-specs))
        (tessera-gnus-summary--prepare-users nil)
        (tessera--header-line-buffers nil)
        (tessera--header-line-timer nil)
        (prepare-tracked
         (advice-member-p
          #'tessera-gnus-summary--around-prepare
          'gnus-summary-prepare)))
    (unwind-protect
        (with-temp-buffer
          (gnus-summary-mode)
          (setq-local gnus-newsgroup-headers nil)
          (gnus-update-format-specifications nil 'summary)
          (gnus-update-summary-mark-positions)
          (let ((native-spec
                 (copy-tree gnus-summary-line-format-spec))
                (native-marks
                 (copy-tree gnus-summary-mark-positions)))
            (should-not (alist-get 'download native-marks))
            (cl-letf (((symbol-function 'gnus-summary-prepare)
                       (lambda (&rest _)
                         (ert-fail "Prepared empty summary"))))
              (unwind-protect
                  (progn
                    (tessera-gnus-summary--enable)
                    (should (equal gnus-summary-line-format
                                   "%u&tessera;\n"))
                    (should (memq 'gnus-user-format-function-tessera
                                  (flatten-tree
                                   gnus-summary-line-format-spec)))
                    (should
                     (eql (alist-get 'download
                                     gnus-summary-mark-positions)
                          2))
                    (should
                     (eql (alist-get 'score
                                     gnus-summary-mark-positions)
                          3))
                    (setq-local gnus-summary-line-format-spec nil
                                gnus-summary-mark-positions nil)
                    (tessera-gnus-summary--refresh)
                    (should (memq 'gnus-user-format-function-tessera
                                  (flatten-tree
                                   gnus-summary-line-format-spec)))
                    (should
                     (eql (alist-get 'download
                                     gnus-summary-mark-positions)
                          2)))
                (tessera-gnus-summary--disable)))
            (should (equal gnus-summary-line-format "%U%R%z%s\n"))
            (should (equal gnus-summary-line-format-spec native-spec))
            (should (equal gnus-summary-mark-positions
                           native-marks))))
      (when (timerp tessera--header-line-timer)
        (cancel-timer tessera--header-line-timer))
      (tessera-gnus-summary--track-prepare prepare-tracked))))

(ert-deftest tessera-gnus-enable-failure-restores-state ()
  (let ((gnus-summary-line-format "Native format\n")
        (tessera-entry-layout 'single-line)
        (tessera-gnus-summary--prepare-users nil)
        (tessera--header-line-buffers nil)
        (tessera--header-line-timer nil)
        (prepare-tracked
         (advice-member-p
          #'tessera-gnus-summary--around-prepare
          'gnus-summary-prepare))
        (refresh-count 0)
        restored)
    (unwind-protect
        (cl-letf (((symbol-function 'tessera-gnus-summary--refresh)
                   (lambda ()
                     (if (= (cl-incf refresh-count) 1)
                         (error "Refresh failed")
                       (setq restored
                             (equal gnus-summary-line-format
                                    "Native format\n"))))))
          (with-temp-buffer
            (setq major-mode 'gnus-summary-mode)
            (should (equal (should-error
                            (tessera-gnus-summary--enable)
                            :type 'error)
                           '(error "Refresh failed")))
            (should (= refresh-count 2))
            (should restored)
            (should-not tessera-gnus-summary--active)
            (should-not tessera-gnus-summary--saved-settings)
            (should-not tessera-gnus-summary--prepare-users)
            (should-not
             (advice-member-p
              #'tessera-gnus-summary--around-prepare
              'gnus-summary-prepare))
            (should-not (local-variable-p 'gnus-summary-line-format))
            (should-not (local-variable-p 'tessera-entry-layout))
            (should-not (memq #'tessera-gnus-summary--post-command
                              post-command-hook))))
      (when (timerp tessera--header-line-timer)
        (cancel-timer tessera--header-line-timer))
      (tessera-gnus-summary--track-prepare prepare-tracked))))

(ert-deftest tessera-gnus-disable-failure-restores-state ()
  (let ((gnus-summary-line-format "Native format\n")
        (tessera-entry-layout 'single-line)
        (tessera-gnus-summary--prepare-users nil)
        (tessera--header-line-buffers nil)
        (tessera--header-line-timer nil)
        (prepare-tracked
         (advice-member-p
          #'tessera-gnus-summary--around-prepare
          'gnus-summary-prepare))
        (refresh-count 0))
    (unwind-protect
        (cl-letf (((symbol-function 'tessera-gnus-summary--refresh)
                   (lambda ()
                     (when (= (cl-incf refresh-count) 2)
                       (error "Refresh failed")))))
          (with-temp-buffer
            (setq major-mode 'gnus-summary-mode)
            (tessera-gnus-summary--enable)
            (should (equal (should-error
                            (tessera-gnus-summary--disable)
                            :type 'error)
                           '(error "Refresh failed")))
            (should (= refresh-count 2))
            (should-not tessera-gnus-summary--active)
            (should-not tessera-gnus-summary--saved-settings)
            (should-not tessera-gnus-summary--prepare-users)
            (should-not
             (advice-member-p
              #'tessera-gnus-summary--around-prepare
              'gnus-summary-prepare))
            (should-not (local-variable-p 'gnus-summary-line-format))
            (should-not (local-variable-p 'tessera-entry-layout))
            (should-not (memq #'tessera-gnus-summary--post-command
                              post-command-hook))))
      (when (timerp tessera--header-line-timer)
        (cancel-timer tessera--header-line-timer))
      (tessera-gnus-summary--track-prepare prepare-tracked))))

(provide 'tessera-gnus-summary-tests)
;;; tessera-gnus-summary-tests.el ends here
