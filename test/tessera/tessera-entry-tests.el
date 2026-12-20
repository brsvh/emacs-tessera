;;; tessera-entry-tests.el --- Tessera entry tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bingshan Chang <chang@bingshan.org>

;; Author: Bingshan Chang <chang@bingshan.org>
;; Keywords: convenience, mail, news, test

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Test the backend-neutral Tessera entry model and registration
;; protocol.

;;; Code:

(require 'ert)
(require 'tessera-test-support)
(require 'tessera)

;;;; Fixtures and inspection helpers

(define-derived-mode tessera-entry-tests-mode fundamental-mode
  "Tessera-Test"
  "Major mode used to test buffer traversal.")

(defun tessera-entry-tests--context (object buffer window)
  "Build a test context for OBJECT in BUFFER and WINDOW."
  (make-tessera-entry-context
   :backend 'tessera-entry-tests
   :object object
   :buffer buffer
   :window window
   :metadata '(:fixture t)))

(defun tessera-entry-tests--segment (context)
  "Return title content from CONTEXT."
  (let ((title
         (plist-get (tessera-entry-context-object context)
                    :title)))
    (if (and title
             (plist-get (tessera-entry-context-object context)
                        :local-hover))
        (propertize title 'mouse-face 'link)
      title)))

(defun tessera-entry-tests--date (context)
  "Return date content from CONTEXT."
  (plist-get (tessera-entry-context-object context) :date))

(defun tessera-entry-tests--author (context)
  "Return author content from CONTEXT."
  (plist-get (tessera-entry-context-object context) :author))

(defun tessera-entry-tests--count (context)
  "Return message-count content from CONTEXT."
  (plist-get (tessera-entry-context-object context) :count))

(defun tessera-entry-tests--low (_context)
  "Return low-priority optional test content."
  "LOW")

(defun tessera-entry-tests--high (_context)
  "Return high-priority optional test content."
  "HIGH")

(defun tessera-entry-tests--other-segment (_context)
  "Return alternate content for a test entry."
  "Other")

(defun tessera-entry-tests--invalid-segment (_context)
  "Return invalid test segment content."
  42)

(defun tessera-entry-tests--select (context)
  "Select a glyph variant from CONTEXT."
  (plist-get (tessera-entry-context-object context) :status))

(defun tessera-entry-tests--glyph ()
  "Return a valid test glyph."
  (make-tessera-glyph
   :ascii "*"
   :unicode "●"
   :nerd-icons '( :function nerd-icons-mdicon
                  :name "nf-md-circle")
   :face 'tessera-glyph-accent-face))

(defun tessera-entry-tests--slot ()
  "Return a valid test glyph slot."
  (make-tessera-glyph-slot
   :name 'status
   :selector #'tessera-entry-tests--select
   :width 3
   :align 'center
   :glyphs
   `((unread :glyph ,(tessera-entry-tests--glyph)
             :help-echo "Unread"))))

(defun tessera-entry-tests--layout ()
  "Return a valid test entry layout."
  (make-tessera-entry-layout
   :main-glyph-slots '(status)
   :main-left-segments '((title :grow t
                                :min-width 8
                                :truncate tail))
   :main-right-segments '(date)))

(defun tessera-entry-tests--two-line-layout ()
  "Return a valid two-line test entry layout."
  (make-tessera-entry-layout
   :main-glyph-slots '(status)
   :main-left-segments '((title :grow t
                                :min-width 8
                                :truncate tail))
   :main-right-segments '(date)
   :extra-glyph-slots '((status :reserve t))
   :extra-left-segments '((author :grow t
                                  :min-width 5
                                  :truncate middle))
   :extra-right-segments '(count)))

(defun tessera-entry-tests--register (backend)
  "Register a complete test BACKEND."
  (tessera-entry-register
   backend
   :context #'tessera-entry-tests--context
   :segments
   '((title . tessera-entry-tests--segment)
     (date . tessera-entry-tests--date))
   :glyph-slots (list (tessera-entry-tests--slot))
   :layouts `((single-line . ,(tessera-entry-tests--layout)))))

(defun tessera-entry-tests--register-two-line (backend)
  "Register a complete two-line test BACKEND."
  (tessera-entry-register
   backend
   :context #'tessera-entry-tests--context
   :segments
   '((title . tessera-entry-tests--segment)
     (date . tessera-entry-tests--date)
     (author . tessera-entry-tests--author)
     (count . tessera-entry-tests--count))
   :glyph-slots (list (tessera-entry-tests--slot))
   :layouts `((two-line . ,(tessera-entry-tests--two-line-layout)))))

(defun tessera-entry-tests--property-count (property value string)
  "Count positions where PROPERTY equals VALUE in STRING."
  (cl-loop for position below (length string)
           count (equal (get-text-property position property string)
                        value)))

(defun tessera-entry-tests--overlay-property-p
    (property value rendered)
  "Check installed overlay strings for PROPERTY VALUE in RENDERED."
  (with-temp-buffer
    (insert rendered "\n")
    (tessera-entry-apply-layout (point-min) (1- (point-max)))
    (cl-some
     (lambda (overlay)
       (cl-some
        (lambda (name)
          (when-let* ((string (overlay-get overlay name)))
            (tessera-tests--property-position property value string)))
        '(before-string after-string)))
     (overlays-in (point-min) (point-max)))))

;;;; Backend registration

(ert-deftest tessera-entry-register-replaces-atomically ()
  (let ((backend (make-symbol "tessera-test-backend"))
        (tessera--entry-backends (make-hash-table :test #'eq)))
    (tessera-entry-tests--register backend)
    (let ((original (gethash backend tessera--entry-backends)))
      (should-error
       (tessera-entry-register
        backend
        :context #'tessera-entry-tests--context
        :segments
        '((title . tessera-entry-tests--other-segment))
        :glyph-slots (list (tessera-entry-tests--slot))
        :layouts
        `((single-line . ,(tessera-entry-tests--layout)))))
      (should (eq (gethash backend tessera--entry-backends)
                  original)))
    (should (eq (tessera-entry-tests--register backend)
                backend))))

(ert-deftest tessera-entry-register-rejects-duplicate-ids ()
  (let ((backend (make-symbol "tessera-test-backend")))
    (should-error
     (tessera-entry-register
      backend
      :context #'tessera-entry-tests--context
      :segments
      '((title . tessera-entry-tests--segment)
        (title . tessera-entry-tests--other-segment))
      :glyph-slots nil
      :layouts
      `((single-line
         . ,(make-tessera-entry-layout
             :main-left-segments '(title))))))))

(ert-deftest tessera-entry-register-rejects-invalid-policies ()
  (let ((backend (make-symbol "tessera-test-backend"))
        (tessera--entry-backends (make-hash-table :test #'eq)))
    (tessera-entry-tests--register backend)
    (let ((original (gethash backend tessera--entry-backends)))
      (dolist (options
               '((:main-left-segments (missing))
                 (:main-left-segments ((title :grow yes)))
                 (:main-left-segments ((title :min-width -1)))
                 (:main-left-segments ((title :max-width -1)))
                 (:main-left-segments
                  ((title :min-width 2 :max-width 1)))
                 (:main-left-segments ((title :truncate side)))
                 (:main-left-segments ((title :priority high)))
                 (:main-left-segments ((title :optional yes)))
                 (:main-glyph-slots ((status :reserve yes)))
                 (:main-glyph-slots ((status :unknown t)))
                 (:main-glyph-slots ((status :optional sometimes)))
                 (:main-glyph-slots (status)
                                    :main-leading-segments (title))
                 (:leading-width -1)
                 (:glyph-slots-align middle)
                 (:main-left-segments ((:slots)))
                 (:main-left-segments ((:slots missing)))
                 (:main-left-segments ((:slots (status :grow t))))))
        (ert-info ((format "Layout options: %S" options))
          (should-error
           (tessera-entry-register
            backend :context #'tessera-entry-tests--context
            :segments '((title . tessera-entry-tests--segment)
                        (date . tessera-entry-tests--date))
            :glyph-slots (list (tessera-entry-tests--slot))
            :layouts
            `((single-line
               . ,(apply #'make-tessera-entry-layout options)))))
          (should (eq original
                      (gethash backend tessera--entry-backends))))))))

(ert-deftest tessera-entry-registers-inline-slots-in-all-regions ()
  (let ((backend (make-symbol "tessera-test-backend"))
        (tessera--entry-backends (make-hash-table :test #'eq)))
    (dolist (region '(:main-left-segments
                      :main-right-segments
                      :extra-left-segments
                      :extra-right-segments))
      (should
       (eq backend
           (tessera-entry-register
            backend :context #'tessera-entry-tests--context
            :segments nil
            :glyph-slots (list (tessera-entry-tests--slot))
            :layouts
            `((single-line
               . ,(apply #'make-tessera-entry-layout
                         (list
                          region
                          '((:slots (status :optional t)))))))))))))

(ert-deftest tessera-entry-register-rejects-invalid-glyphs ()
  (let* ((backend (make-symbol "tessera-test-backend"))
         (slot (tessera-entry-tests--slot))
         (glyph (plist-get
                 (cdr (car (tessera-glyph-slot-glyphs slot)))
                 :glyph)))
    (setf (tessera-glyph-face glyph) 'unknown)
    (should-error
     (tessera-entry-register
      backend
      :context #'tessera-entry-tests--context
      :segments
      '((title . tessera-entry-tests--segment))
      :glyph-slots (list slot)
      :layouts
      `((single-line
         . ,(make-tessera-entry-layout
             :main-glyph-slots '(status)
             :main-left-segments '(title))))))))

(ert-deftest tessera-entry-validates-glyphs-at-registration ()
  (let ((backend 'tessera-entry-tests)
        (tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'single-line)
        (tessera-glyph-style 'ascii))
    (tessera-entry-tests--register backend)
    (cl-letf (((symbol-function 'tessera--validate-glyph)
               (lambda (&rest _)
                 (ert-fail "Glyph was revalidated"))))
      (should (string-match-p
               "Title" (tessera-entry-render
                        backend '( :title "Title"
                                   :status unread)))))))

;;;; Measurement and truncation

(ert-deftest tessera-entry-pixel-truncation-keeps-requested-end ()
  (let ((tessera-entry-ellipsis "…"))
    (pcase-dolist (`(,method ,expected)
                   '((head "…DE") (middle "A…E") (tail "AB…")))
      (should (equal (tessera--truncate-string-pixels
                      "ABCDE" 3 #'string-width nil method)
                     expected))
      (should (equal (tessera--truncate-string-pixels
                      "ABCDE" 1 #'string-width nil method)
                     "…"))
      (should (equal (tessera--truncate-string-pixels
                      "ABCDE" 0 #'string-width nil method)
                     "")))
    (let* ((warning (propertize "!" 'face 'warning
                                'help-echo "Undated" 'display "WARN"))
           (body (propertize "ABCDE" 'tessera--month-original t
                             'face 'bold 'help-echo "Full"
                             'display "BODY"))
           (plain (propertize "ABCDE" 'face 'italic
                              'help-echo "Full" 'display "PLAIN")))
      (pcase-dolist (`(,input ,width ,expected ,face)
                     `((,(concat warning body) 4 "!AB…" bold)
                       (,plain 3 "AB…" italic)))
        (let* ((result (tessera--truncate-string-pixels
                        input width #'string-width nil 'tail))
               (pos (1- (length result))))
          (should (equal (substring-no-properties result) expected))
          (should (eq (get-text-property pos 'face result) face))
          (should-not (get-text-property pos 'help-echo result))
          (should-not (get-text-property pos 'display result)))))
    (dolist (width '(0 -1))
      (let ((calls 0))
        (should (equal (tessera--truncate-string-pixels
                        "ABCDE" width
                        (lambda (_) (cl-incf calls) 10))
                       ""))
        (should (zerop calls))))
    (pcase-dolist
        (`(,method ,ending ,expected)
         '((tail "" "ABCD")
           (tail nil "ABCD…")
           (head nil "…BCDE")
           (middle nil "AB…DE")
           (tail "…" "ABCD…")))
      (let* ((suffix (or ending tessera-entry-ellipsis))
             (overflow (+ (length "ABCDE") (length suffix)))
             measured)
        (should
         (equal (tessera--truncate-string-pixels
                 "ABCDE" 5
                 (lambda (candidate)
                   (push candidate measured)
                   (length candidate))
                 ending method 6)
                expected))
        (should-not (cl-some (lambda (candidate)
                               (= (length candidate) overflow))
                             measured))))))

(ert-deftest tessera-entry-pixel-truncation-ellipsis-fallback ()
  (let ((tessera-entry-ellipsis "中"))
    (dolist (method '(head middle tail))
      (should (equal (tessera--truncate-string-pixels
                      "ABCDE" 1 #'string-width nil method)
                     ".")))
    (let* ((warning (propertize "!" 'face 'warning))
           (body (propertize "ABCDE" 'tessera--month-original t
                             'face 'bold 'help-echo "Full"
                             'display "BODY"))
           (plain (propertize "ABCDE" 'face 'italic
                              'help-echo "Full" 'display "PLAIN")))
      (pcase-dolist (`(,input ,face)
                     `((,(concat warning body) bold)
                       (,plain italic)))
        (let ((result (tessera--truncate-string-pixels
                       input 1 #'string-width nil 'tail)))
          (should (equal (substring-no-properties result) "."))
          (should (eq (get-text-property 0 'face result) face))
          (should-not (get-text-property 0 'help-echo result))
          (should-not (get-text-property 0 'display result))))))
  (let ((tessera-entry-ellipsis "…")
        (measure
         (lambda (text)
           (cl-loop for char across text
                    sum (pcase char
                          (?… 21)
                          (?. 11)
                          (_ 9))))))
    (dolist (method '(head middle tail))
      (should (equal (tessera--truncate-string-pixels
                      "12345" 10 measure nil method)
                     "")))
    (should (equal (tessera--truncate-string-pixels
                    "12345" 10 measure "" 'tail)
                   "1"))
    (let ((result (tessera--truncate-string-pixels
                   (propertize "12345" 'face 'italic)
                   20 measure nil 'tail)))
      (should (equal (substring-no-properties result) "1."))
      (should (eq (get-text-property 1 'face result) 'italic))))
  (let ((measure
         (lambda (text)
           (if (string-match-p "\u0301" text)
               15
             (* 8 (length text))))))
    (dolist (tessera-entry-ellipsis '("a\u0301" "a\u0301b"))
      (should (equal (tessera--truncate-string-pixels
                      "Hello" 10 measure nil 'tail)
                     ".")))))

(ert-deftest tessera-entry-tty-truncation-preserves-faces-and-cjk ()
  (let ((tessera-entry-ellipsis "…"))
    (let ((result (tessera--truncate-string
                   (propertize "Hello World" 'face 'shadow) 6 'tail)))
      (should (equal (substring-no-properties result) "Hello…"))
      (should (eq (get-text-property 5 'face result) 'shadow)))
    (should (equal (tessera--truncate-string "中文" 3 'middle)
                   "中…"))
    (should (equal (tessera--truncate-string "a中文" 4 'middle)
                   "a…文"))
    (pcase-dolist
        (`(,input ,width ,method ,expected)
         '(("abcde\u0301" 3 head "…de\u0301")
           ("abc\u0301de\u0301" 3 head "…de\u0301")
           ("e\u0301e\u0301e\u0301" 2 head "…e\u0301")
           ("e\u0301e\u0301e\u0301" 2 middle "e\u0301…")
           ("ab\u0301cd\u0301" 3 middle "a…d\u0301")
           ("ae\u0301b" 2 tail "a…")
           ("e\u0301e\u0301e\u0301" 2 tail "e\u0301…")))
      (should (equal (tessera--truncate-string input width method)
                     expected)))
    (should (equal (tessera--truncate-string-pixels
                    "e\u0301bc" 1 #'string-width "…" 'tail)
                   ""))
    (should (equal (tessera--truncate-string-pixels
                    "e\u0301bc" 2 #'string-width "…" 'tail)
                   "e\u0301…"))
    (should (equal (tessera--truncate-string "Hello" 3 nil)
                   "Hello")))
  (let ((thread (propertize "Hello" 'tessera--overflow-help "Full"
                            'tessera-entry-point t)))
    (pcase-dolist (`(,ellipsis ,width ,expected)
                   '(("e\u0301" 1 "e\u0301")
                     ("e\u0301" 3 "Hee\u0301")
                     ("a\u0301b" 1 "a\u0301")
                     ("a\u0301b" 3 "Ha\u0301b")))
      (let ((tessera-entry-ellipsis ellipsis))
        (should (equal (tessera--truncate-string "Hello" width 'tail)
                       expected))
        (let ((clipped (tessera--clip-thread-content thread width)))
          (should (equal (substring-no-properties clipped) expected))
          (should (equal (get-text-property
                          (1- (length clipped)) 'help-echo clipped)
                         "Full"))
          (should (tessera-entry-point clipped)))))))

(ert-deftest tessera-entry-reuses-natural-pixel-width ()
  (with-temp-buffer
    (let* ((text "abcdefghij")
           (context (make-tessera-entry-context
                     :buffer (current-buffer)
                     :window (selected-window)))
           (definition (tessera--make-entry-backend
                        :segments (list (cons 'title
                                              (lambda (_) text))))))
      (dolist (width '(4 20))
        (let ((measurements 0))
          (cl-letf (((symbol-function 'display-graphic-p)
                     (lambda (&rest _) t))
                    ((symbol-function 'frame-char-width)
                     (lambda (&rest _) 10))
                    ((symbol-function 'tessera--entry-pixel-width)
                     (lambda (value _context)
                       (when (equal value text)
                         (cl-incf measurements))
                       (* 10 (string-width value)))))
            (let* ((segment
                    (tessera--render-segment
                     `(title :max-width ,width :truncate tail)
                     definition context))
                   (rendered (tessera--render-segment-group
                              (list segment) context)))
              (should (<= (string-width rendered) width))
              (should (= measurements 1)))))))))

(ert-deftest tessera-entry-graphical-layout-fits-remapped-text ()
  (skip-unless (display-graphic-p))
  (let ((backend 'tessera-entry-tests)
        (tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'single-line)
        (tessera-glyph-style 'ascii))
    (with-temp-buffer
      (save-window-excursion
        (set-window-buffer (selected-window) (current-buffer))
        (tessera-entry-tests--register backend)
        (dolist (scale '(1.0 2.0))
          (let ((face-remapping-alist
                 `((default (:height ,scale)))))
            (dolist (method '(head middle tail))
              (let* ((definition
                      (tessera--find-entry-backend backend))
                     (context (tessera--make-entry-context
                               definition
                               (list :title (make-string 800 ?x)
                                     :date "DATE" :status 'unread)
                               (selected-window)))
                     (layout (tessera--find-entry-layout
                              definition context)))
                (setf (tessera-entry-layout-main-left-segments
                       layout)
                      `((title :grow t :truncate ,method
                               :point t)))
                (let ((text (tessera--render-entry-lines
                             layout definition context)))
                  (should (string-match-p "x" text))
                  (should (string-match-p "DATE" text))
                  (should (tessera-entry-point text))
                  (should
                   (<= (tessera-tests--pixel-width text)
                       (window-body-width nil t))))))))))))

(ert-deftest tessera-entry-graphical-thread-clipping-keeps-anchor ()
  (skip-unless (display-graphic-p))
  (with-temp-buffer
    (let* ((face-remapping-alist '((default (:height 2.0))))
           (context (make-tessera-entry-context
                     :buffer (current-buffer)
                     :window (selected-window)))
           (text (concat
                  (propertize "│     │     └─"
                              'tessera--overflow-help "Full message")
                  (propertize "Author" 'tessera-entry-point t))))
      (dolist (width '(1 4 8 12 16))
        (let ((clipped (tessera--clip-thread-content
                        text width context)))
          (should (tessera-entry-point clipped))
          (should (<= (tessera-tests--pixel-width clipped)
                      (* width (frame-char-width)))))))))

(ert-deftest tessera-entry-pixel-measurement-uses-source-properties ()
  (with-temp-buffer
    (setq-local face-remapping-alist '((default (:height 2.0))))
    (setq-local char-property-alias-alist '((face font-lock-face)))
    (setq-local default-text-properties '(help-echo "Source"))
    (let ((source (current-buffer))
          work-buffer
          observed)
      (with-temp-buffer
        (setq-local face-remapping-alist nil)
        (setq-local char-property-alias-alist nil)
        (setq-local default-text-properties nil)
        (cl-letf (((symbol-function 'buffer-text-pixel-size)
                   (lambda (&rest _)
                     (setq work-buffer (current-buffer))
                     (push (list face-remapping-alist
                                 char-property-alias-alist
                                 default-text-properties
                                 (buffer-string))
                           observed)
                     '(123 . 20))))
          (should (= 123 (tessera--string-pixel-width "X" source)))
          (should (= 123 (tessera--string-pixel-width "Y")))
          (should (= 0 (tessera--string-pixel-width "")))))
      (should (= (length observed) 2))
      (should (equal (car observed) '(nil nil nil "Y")))
      (should (equal (cadr observed)
                     '(((default (:height 2.0)))
                       ((face font-lock-face))
                       (help-echo "Source") "X")))
      (with-current-buffer work-buffer
        (should (zerop (buffer-size))))
      (cl-letf (((symbol-function 'buffer-text-pixel-size)
                 (lambda (&rest _) (error "Measurement failed"))))
        (should-error (tessera--string-pixel-width "Error")))
      (with-current-buffer work-buffer
        (should (zerop (buffer-size))))
      (should (zerop (buffer-size))))))

(ert-deftest tessera-entry-aligns-mixed-font-text-by-pixels ()
  (let ((tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-safe-gap 1)
        (tessera-entry-right-padding 1))
    (dolist (tessera-entry-layout '(single-line two-line))
      (if (eq tessera-entry-layout 'single-line)
          (tessera-entry-tests--register 'tessera-entry-tests)
        (tessera-entry-tests--register-two-line 'tessera-entry-tests))
      (cl-letf (((symbol-function 'display-graphic-p)
                 (lambda (&optional _) t))
                ((symbol-function 'frame-char-width)
                 (lambda (&optional _) 10))
                ((symbol-function 'tessera--string-pixel-width)
                 (lambda (text &optional _buffer)
                   (if (equal text "日本語,café") 73
                     (* 10 (string-width text))))))
        (let ((rendered
               (tessera-entry-render
                'tessera-entry-tests
                '( :title "Subject"
                   :date "日本語,café"
                   :author "Author"
                   :count "12")
                (selected-window))))
          (should (tessera-entry-tests--overlay-property-p
                   'display '(space :align-to (- right (93)))
                   rendered))
          (when (eq tessera-entry-layout 'two-line)
            (should (tessera-entry-tests--overlay-property-p
                     'display '(space :align-to (- right (40)))
                     rendered))))))))

(ert-deftest tessera-entry-reserves-glyph-slot-pixel-width ()
  (let ((backend 'tessera-entry-tests)
        (tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'two-line)
        (tessera-glyph-style 'ascii)
        measured)
    (tessera-entry-tests--register-two-line backend)
    (cl-letf (((symbol-function 'display-graphic-p)
               (lambda (&optional _) t))
              ((symbol-function 'frame-char-width)
               (lambda (&optional _) 10))
              ((symbol-function 'tessera--string-pixel-width)
               (lambda (string &optional _buffer)
                 (push string measured)
                 (cond ((equal string "*") 17)
                       ((string-match-p "\\*" string) 30)
                       (t 41)))))
      (let ((display
             (tessera-entry-render
              backend
              '( :title "Subject"
                 :date "2026"
                 :author "Author"
                 :count "12"
                 :status unread))))
        (should (seq-some
                 (lambda (text) (string-match-p "\\*" text))
                 measured))
        (should
         (tessera-entry-tests--overlay-property-p
          'display '(space :width (30)) display))))))

;;;; Entry layouts

(ert-deftest tessera-entry-render-builds-one-logical-line ()
  (let ((tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'single-line)
        (tessera-glyph-style 'ascii)
        (tessera-safe-gap 1)
        (tessera-entry-left-padding 2)
        (tessera-entry-right-padding 1)
        (tessera-entry-top-padding 0)
        (tessera-entry-bottom-padding 0))
    (tessera-entry-tests--register 'tessera-entry-tests)
    (let ((rendered
           (tessera-entry-render
            'tessera-entry-tests
            '(:title "Subject" :date "2026" :status unread))))
      (should (equal (substring-no-properties rendered)
                     " *Subject2026"))
      (should (equal (get-text-property 2 'mouse-face rendered)
                     '(tessera-entry-hover-face)))
      (should (tessera-entry-tests--overlay-property-p
               'display '(space :width 2) rendered))
      (should (tessera-entry-tests--overlay-property-p
               'display '(space :align-to (- right 6)) rendered)))))

(ert-deftest tessera-entry-render-fits-a-narrow-window ()
  (let ((backend 'tessera-entry-tests)
        (tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'single-line)
        (tessera-entry-ellipsis "…")
        (tessera-glyph-style 'ascii)
        (tessera-safe-gap 1)
        (tessera-entry-left-padding 1)
        (tessera-entry-right-padding 1)
        (tessera-entry-segment-gap 1)
        (tessera-flex-gap-min-width 1))
    (tessera-entry-tests--register backend)
    (cl-letf (((symbol-function 'window-body-width)
               (lambda (&rest _arguments) 21))
              ((symbol-function 'display-graphic-p) #'ignore))
      (let ((display
             (tessera-entry-render
              backend
              '( :title "A very long subject"
                 :date "2026"
                 :status unread)
              (selected-window))))
        (should (string-match-p "A very …" display))
        (should-not (string-match-p "long subject" display))
        (should
         (tessera-entry-tests--overlay-property-p
          'display '(space :align-to (- right 6)) display))))))

(ert-deftest tessera-entry-render-honors-segment-maximum-width ()
  (let ((backend 'tessera-entry-tests)
        (tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'single-line)
        (tessera-entry-ellipsis "…"))
    (pcase-dolist (`(,method ,expected)
                   '((head "…efgh") (middle "ab…gh") (tail "abcd…")))
      (tessera-entry-register
       backend
       :context #'tessera-entry-tests--context
       :segments '((title . tessera-entry-tests--segment))
       :glyph-slots nil
       :layouts
       `((single-line
          . ,(make-tessera-entry-layout
              :main-left-segments
              `((title :max-width 5 :truncate ,method))))))
      (cl-letf (((symbol-function 'window-body-width)
                 (lambda (&rest _arguments) 80))
                ((symbol-function 'display-graphic-p) #'ignore))
        (let ((display (tessera-entry-render
                        backend '(:title "abcdefgh")
                        (selected-window))))
          (should (string-match-p (regexp-quote expected) display))
          (should-not (string-match-p "abcdefgh" display)))))))

(ert-deftest tessera-entry-tty-right-alignment-uses-truncated-width ()
  (let ((backend 'tessera-entry-tests)
        (tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'single-line)
        (tessera-entry-ellipsis "…")
        (tessera-safe-gap 1)
        (tessera-entry-right-padding 1))
    (pcase-dolist
        (`(,date ,method ,expected ,offset)
         '(("中文测试" tail "中…" 5)
           ("中文测试" middle "中…" 5)))
      (tessera-entry-register
       backend
       :context #'tessera-entry-tests--context
       :segments '((title . tessera-entry-tests--segment)
                   (date . tessera-entry-tests--date))
       :glyph-slots nil
       :layouts
       `((single-line
          . ,(make-tessera-entry-layout
              :main-left-segments '(title)
              :main-right-segments
              `((date :max-width 4 :truncate ,method))))))
      (cl-letf (((symbol-function 'display-graphic-p) #'ignore)
                ((symbol-function 'window-body-width)
                 (lambda (&rest _) 40)))
        (let ((rendered
               (tessera-entry-render
                backend (list :title "Subject" :date date)
                (selected-window))))
          (should (string-match-p (regexp-quote expected) rendered))
          (should (= (string-width expected) (- offset 2)))
          (should (tessera-entry-tests--overlay-property-p
                   'display `(space :align-to (- right ,offset))
                   rendered)))))))

(ert-deftest tessera-entry-empty-segments-omit-gaps-and-align-tty ()
  (let ((backend 'tessera-entry-tests)
        (tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'single-line)
        (tessera-safe-gap 1)
        (tessera-entry-left-padding 1)
        (tessera-entry-right-padding 1)
        (tessera-entry-segment-gap 2)
        (tessera-flex-gap-min-width 1))
    (cl-letf (((symbol-function 'display-graphic-p) #'ignore))
      (let* ((a (tessera--make-rendered-segment
                 :string "A" :width 1 :target-width 1 :visible t))
             (empty (tessera--make-rendered-segment
                     :string "" :width 0 :target-width 0 :visible t))
             (shrunk (tessera--make-rendered-segment
                      :string "LONG" :width 4 :target-width 0
                      :truncate 'tail :visible t))
             (b (tessera--make-rendered-segment
                 :string "B" :width 1 :target-width 1 :visible t))
             (group (list empty a shrunk b))
             (rendered (tessera--render-segment-group group)))
        (should (equal (substring-no-properties rendered) "A B"))
        (should (= (tessera--display-string-width rendered) 4))
        (should (= (tessera--segments-width group) 4))
        (should-not (tessera--rendered-segment-visible empty))
        (should-not (tessera--rendered-segment-visible shrunk))))
    (tessera-entry-register
     backend
     :context #'tessera-entry-tests--context
     :segments '((title . tessera-entry-tests--segment)
                 (date . tessera-entry-tests--date)
                 (author . tessera-entry-tests--author)
                 (count . tessera-entry-tests--count))
     :glyph-slots nil
     :layouts
     `((single-line
        . ,(make-tessera-entry-layout
            :main-left-segments '((title :min-width 10 :priority 100))
            :main-right-segments
            '((date :priority 100)
              (author :min-width 0 :truncate tail :priority 1)
              (count :priority 100))))))
    (cl-letf (((symbol-function 'display-graphic-p) #'ignore)
              ((symbol-function 'window-body-width)
               (lambda (&rest _) 15)))
      (pcase-dolist
          (`(,date ,author ,count ,expected-text ,offset ,gap-count)
           '(("LOW" "MIDDLE" "HIGH" "0123456789LOWHIGH" 11 1)
             ("LOW" "" "HIGH" "0123456789LOWHIGH" 11 1)
             ("" "" "HIGH" "0123456789HIGH" 6 0)
             ("LOW" "MIDDLE" "" "0123456789LOW" 5 0)
             ("" "MIDDLE" "" "0123456789" 2 0)))
        (let* ((rendered
                (tessera-entry-render
                 backend
                 (list :title "0123456789"
                       :date date
                       :author author
                       :count count)
                 (selected-window)))
               (placements
                (car (get-text-property
                      0 'tessera--entry-layout rendered)))
               (segment-gaps
                (cl-loop
                 for (_offset _prop text) in placements
                 sum
                 (cl-loop for index below (length text)
                          count (equal (get-text-property
                                        index 'display text)
                                       '(space :width 2))))))
          (should (equal (substring-no-properties rendered)
                         (concat " " expected-text)))
          (should (= segment-gaps gap-count))
          (should (tessera-entry-tests--overlay-property-p
                   'display `(space :align-to (- right ,offset))
                   rendered)))))))

(ert-deftest tessera-entry-empty-segments-omit-allocation-gaps ()
  (let ((backend 'tessera-entry-tests)
        (tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'single-line)
        (tessera-glyph-style 'ascii)
        (tessera-safe-gap 1)
        (tessera-entry-left-padding 1)
        (tessera-entry-right-padding 1)
        (tessera-entry-segment-gap 2)
        (tessera-flex-gap-min-width 1))
    (tessera-entry-register
     backend
     :context #'tessera-entry-tests--context
     :segments '((title . tessera-entry-tests--segment)
                 (author . tessera-entry-tests--author)
                 (date . tessera-entry-tests--date)
                 (count . tessera-entry-tests--count))
     :glyph-slots (list (tessera-entry-tests--slot))
     :layouts
     `((single-line
        . ,(make-tessera-entry-layout
            :main-left-segments
            '((title :grow t :min-width 4 :truncate tail
                     :priority 100)
              (author :optional t :priority 1)
              (date :priority 10)
              (count :max-width 0 :truncate tail :priority 10))))))
    (cl-letf (((symbol-function 'display-graphic-p) #'ignore)
              ((symbol-function 'window-body-width)
               (lambda (&rest _) 18)))
      ;; Overhead 5 + title 7 + gap 2 + author 4 = 18.
      (let ((baseline
             (tessera-entry-render
              backend '(:title "Subject" :author "Auth" :date nil)
              (selected-window)))
            (empty
             (tessera-entry-render
              backend
              '(:title "Subject" :author "Auth" :date "" :count "99")
              (selected-window))))
        (should (string-match-p "Subject" empty))
        (should (string-match-p "Auth" empty))
        (should-not (string-match-p "99" empty))
        (should (equal (substring-no-properties empty)
                       (substring-no-properties baseline)))))
    ;; Empty or zero-max-width left segments do not charge slot-gap.
    (tessera-entry-register
     backend
     :context #'tessera-entry-tests--context
     :segments '((title . tessera-entry-tests--segment)
                 (date . tessera-entry-tests--date)
                 (count . tessera-entry-tests--count))
     :glyph-slots (list (tessera-entry-tests--slot))
     :layouts
     `((single-line
        . ,(make-tessera-entry-layout
            :main-glyph-slots '(status)
            :main-left-segments
            '((date) (count :max-width 0 :truncate tail))
            :main-right-segments
            '((title :grow t :min-width 4 :truncate tail))))))
    (cl-letf (((symbol-function 'display-graphic-p) #'ignore)
              ((symbol-function 'window-body-width)
               (lambda (&rest _) 18)))
      ;; Overhead 5 + slot 3 + title 10 = 18 (slot-gap would add 2).
      (let ((rendered
             (tessera-entry-render
              backend
              '( :title "0123456789"
                 :date ""
                 :count "99"
                 :status unread)
              (selected-window))))
        (should (string-match-p "0123456789" rendered))
        (should-not (string-match-p "99" rendered))))))

(ert-deftest tessera-entry-phase3-reclaims-shrunk-segment-gap ()
  (let ((backend 'tessera-entry-tests)
        (tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'single-line)
        (tessera-entry-ellipsis "…")
        (tessera-safe-gap 1)
        (tessera-entry-left-padding 1)
        (tessera-entry-right-padding 1)
        (tessera-entry-segment-gap 2)
        (tessera-flex-gap-min-width 1))
    (dolist (grow '(nil t))
      (tessera-entry-register
       backend
       :context #'tessera-entry-tests--context
       :segments '((title . tessera-entry-tests--segment)
                   (author . tessera-entry-tests--author)
                   (date . tessera-entry-tests--date)
                   (count . tessera-entry-tests--count))
       :glyph-slots nil
       :layouts
       `((single-line
          . ,(make-tessera-entry-layout
              :main-left-segments '((title :min-width 10
                                           :priority 100))
              :main-right-segments
              `((author :grow ,grow :min-width 0 :truncate tail
                        :priority 1)
                (date :min-width 0 :truncate tail :priority 10)
                (count :optional t :priority 0))))))
      (cl-letf (((symbol-function 'display-graphic-p) #'ignore)
                ((symbol-function 'window-body-width)
                 (lambda (&rest _) 21)))
        ;; Overhead 5 + title 10 + date 6 = 21 once author + gap drop.
        (let ((rendered
               (tessera-entry-render
                backend
                '(:title "0123456789" :author "ABCD" :date "WXYZ12")
                (selected-window))))
          (should (equal (substring-no-properties rendered)
                         " 0123456789WXYZ12"))
          (should (tessera-entry-tests--overlay-property-p
                   'display '(space :align-to (- right 8))
                   rendered))))
      ;; Phase 1 keeps zero-width grow segments so Phase 2.5 regrows.
      (when grow
        (cl-letf (((symbol-function 'display-graphic-p) #'ignore)
                  ((symbol-function 'window-body-width)
                   (lambda (&rest _) 27)))
          (let ((rendered
                 (tessera-entry-render
                  backend
                  '( :title "0123456789"
                     :author "ABCD"
                     :date "WXYZ12"
                     :count "OPT")
                  (selected-window))))
            (should (string-match-p "ABCD" rendered))
            (should (string-match-p "WXYZ12" rendered))
            (should-not (string-match-p "OPT" rendered))))))
    ;; Reclaimed gaps regrow surviving `:grow t' segments after both
    ;; Phase 1 (`overflow = 0') and Phase 3 (`overflow > 0').
    (pcase-dolist (`(,grow ,width ,expected)
                   '((t 16 " 0123456789")
                     (nil 13 " 0123456…")
                     (t 12 " 012345…")))
      (tessera-entry-register
       backend
       :context #'tessera-entry-tests--context
       :segments '((author . tessera-entry-tests--author)
                   (title . tessera-entry-tests--segment))
       :glyph-slots nil
       :layouts
       `((single-line
          . ,(make-tessera-entry-layout
              :main-left-segments
              `((author :grow ,grow :min-width 0 :truncate tail
                        :priority 1)
                (title :grow t :min-width 6 :truncate tail
                       :priority 10))))))
      (cl-letf (((symbol-function 'display-graphic-p) #'ignore)
                ((symbol-function 'window-body-width)
                 (lambda (&rest _) width)))
        (let ((rendered
               (tessera-entry-render
                backend
                '(:author "ABCD" :title "0123456789")
                (selected-window))))
          (should (equal (substring-no-properties rendered)
                         expected)))))))

(ert-deftest
    tessera-entry-render-hides-low-priority-optional-segment ()
  (let* ((backend 'tessera-entry-tests)
         (tessera--entry-backends (make-hash-table :test #'eq))
         (layout
          (make-tessera-entry-layout
           :main-left-segments
           '((title :grow t
                    :min-width 4
                    :truncate tail
                    :priority 100)
             (low :optional t :priority 1)
             (high :optional t :priority 10))))
         (tessera-entry-layout 'single-line)
         (tessera-entry-ellipsis "…")
         (tessera-safe-gap 1)
         (tessera-entry-left-padding 1)
         (tessera-entry-right-padding 1)
         (tessera-entry-segment-gap 1)
         (tessera-flex-gap-min-width 1))
    (tessera-entry-register
     backend
     :context #'tessera-entry-tests--context
     :segments
     '((title . tessera-entry-tests--segment)
       (low . tessera-entry-tests--low)
       (high . tessera-entry-tests--high))
     :glyph-slots nil
     :layouts `((single-line . ,layout)))
    (cl-letf (((symbol-function 'window-body-width)
               (lambda (&rest _arguments) 16))
              ((symbol-function 'display-graphic-p) #'ignore))
      (let ((display
             (tessera-entry-render
              backend
              '(:title "Subject")
              (selected-window))))
        (should (string-match-p "Subje…" display))
        (should-not (string-match-p "LOW" display))
        (should (string-match-p "HIGH" display))))))

(ert-deftest tessera-entry-render-keeps-an-empty-slot ()
  (let ((backend 'tessera-entry-tests)
        (tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'single-line)
        (tessera-safe-gap 1)
        (tessera-entry-right-padding 1))
    (tessera-entry-tests--register backend)
    (let ((display
           (tessera-entry-render
            backend
            '(:title "Subject" :date nil))))
      (should-not (string-match-p "●" display))
      (should (tessera-entry-tests--overlay-property-p
               'display '(space :width 3) display))
      (should (tessera-entry-tests--overlay-property-p
               'display '(space :align-to (- right 2))
               display)))))

(ert-deftest tessera-entry-render-rejects-invalid-segment-output ()
  (let ((backend 'tessera-entry-tests)
        (tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'single-line))
    (tessera-entry-register
     backend
     :context #'tessera-entry-tests--context
     :segments
     '((title . tessera-entry-tests--invalid-segment))
     :glyph-slots nil
     :layouts
     `((single-line
        . ,(make-tessera-entry-layout
            :main-left-segments '(title)))))
    (should-error
     (tessera-entry-render backend '(:title "Subject")))))

(ert-deftest tessera-entry-render-builds-two-visual-lines ()
  (let ((backend 'tessera-entry-tests)
        (tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'two-line)
        (tessera-entry-ellipsis "…")
        (tessera-glyph-style 'ascii)
        (tessera-safe-gap 1)
        (tessera-entry-left-padding 1)
        (tessera-entry-right-padding 1)
        (tessera-entry-segment-gap 1)
        (tessera-flex-gap-min-width 1)
        (tessera-entry-top-padding 0)
        (tessera-entry-bottom-padding 0))
    (tessera-entry-tests--register-two-line backend)
    (cl-letf (((symbol-function 'window-body-width)
               (lambda (&rest _arguments) 21))
              ((symbol-function 'display-graphic-p) #'ignore))
      (let* ((display
              (tessera-entry-render
               backend
               '( :title "A very long subject"
                  :date "2026"
                  :author "Alexandria Example"
                  :count "12"
                  :status unread)
               (selected-window)))
             (break
              (tessera-tests--property-position
               'display "\n" display))
             (title-position (string-match "A very …" display))
             (author-position
              (string-match "Alexa…mple" display)))
        (should-not (string-match-p "[\n\r]" display))
        (should break)
        (should (= (tessera-entry-tests--property-count
                    'display "\n" display)
                   1))
        (should title-position)
        (should author-position)
        (should (< title-position break author-position))
        (should (equal (get-text-property
                        title-position 'mouse-face display)
                       '(tessera-entry-hover-face)))
        (should (equal (get-text-property
                        author-position 'mouse-face display)
                       '(tessera-entry-hover-face)))
        (should (= (cl-count ?* display) 1))
        (should (tessera-entry-tests--overlay-property-p
                 'display '(space :align-to (- right 6))
                 display))
        (should (tessera-entry-tests--overlay-property-p
                 'display '(space :align-to (- right 4))
                 display))))))

(ert-deftest tessera-entry-leading-segments-stay-right-aligned ()
  (let* ((backend 'tessera-entry-tests)
         (tessera--entry-backends (make-hash-table :test #'eq))
         (tessera-entry-layout 'two-line)
         (tessera-glyph-style 'ascii)
         (tessera-safe-gap 0)
         (tessera-entry-left-padding 0)
         (tessera-entry-right-padding 0)
         (tessera-entry-segment-gap 1)
         (tessera-entry-top-padding 0)
         (tessera-entry-bottom-padding 0)
         (slot
          (make-tessera-glyph-slot
           :name 'status
           :selector #'tessera-entry-tests--select
           :width 2
           :align 'left
           :glyphs
           `((unread :glyph ,(tessera-entry-tests--glyph)))))
         (layout
          (make-tessera-entry-layout
           :glyph-slots-align 'left
           :leading-width 5
           :main-leading-segments '(count)
           :main-left-segments '(title)
           :extra-glyph-slots '(status)
           :extra-left-segments '(author))))
    (tessera-entry-register
     backend
     :context #'tessera-entry-tests--context
     :segments '((title . tessera-entry-tests--segment)
                 (author . tessera-entry-tests--author)
                 (count . tessera-entry-tests--count))
     :glyph-slots (list slot)
     :layouts `((two-line . ,layout)))
    (cl-letf (((symbol-function 'display-graphic-p) #'ignore))
      (let* ((rendered
              (tessera-entry-render
               backend
               '( :title "Subject"
                  :author "Author"
                  :count "12"
                  :status unread)))
             (placements
              (car (get-text-property
                    0 'tessera--entry-layout rendered)))
             (spaces
              (lambda (position)
                (let ((text (nth 2 (assq position placements))))
                  (cl-loop for index below (length text)
                           for spec = (get-text-property
                                       index 'display text)
                           when (eq (car-safe spec) 'space)
                           sum (or (plist-get (cdr spec) :width)
                                   0)))))
             (count-pos (string-match "12" rendered))
             (title-pos (string-match "Subject" rendered))
             (glyph-pos (string-match "\\*" rendered))
             (author-pos (string-match "Author" rendered)))
        ;; Line 1 right-aligns leading segments within width 5.
        (should (= count-pos 1))
        (should (= (funcall spaces 0) 3))
        (should (= (funcall spaces title-pos) 1))
        ;; Line 2 left-aligns the 2-column glyph slot within width 5.
        (should (= (funcall spaces glyph-pos) 0))
        (should (= (funcall spaces author-pos) 5))))))

(ert-deftest tessera-entry-render-adds-vertical-padding ()
  (let ((tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'two-line)
        (tessera-entry-top-padding 0.2)
        (tessera-entry-bottom-padding 0.3))
    (tessera-entry-tests--register-two-line 'tessera-entry-tests)
    (let ((rendered
           (tessera-entry-render
            'tessera-entry-tests
            '(:title "Subject" :author "Author" :date "2026"))))
      (should-not (string-match-p "\n" rendered))
      (should (= 1 (tessera-entry-tests--property-count
                    'display "\n" rendered)))
      (should (tessera-entry-tests--overlay-property-p
               'face '((:height 0.2) default) rendered))
      (should (tessera-entry-tests--overlay-property-p
               'face '((:height 0.3) default) rendered))
      (with-temp-buffer
        (insert rendered "\n")
        (let ((original (buffer-string))
              (end (1- (point-max))))
          (tessera-entry-apply-layout (point-min) end)
          (let ((count
                 (length (overlays-in (point-min) (point-max)))))
            (tessera-entry-apply-layout (point-min) end)
            (should
             (= count
                (length (overlays-in (point-min) (point-max))))))
          (should-not (get-text-property end 'face))
          (should-not (get-text-property end 'line-height))
          (should (equal original (buffer-string)))
          (tessera-entry-clear-layout)
          (should-not (overlays-in (point-min) (point-max)))
          (should (equal original (buffer-string))))))))

(ert-deftest tessera-entry-render-budgets-fitted-glyph-width ()
  (let ((tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'single-line)
        (tessera-entry-ellipsis "…")
        (tessera-glyph-style 'ascii)
        (tessera-safe-gap 1)
        (tessera-entry-left-padding 1)
        (tessera-entry-right-padding 1)
        (tessera-entry-segment-gap 1)
        (tessera-flex-gap-min-width 1))
    (tessera-entry-tests--register 'tessera-entry-tests)
    (cl-letf (((symbol-function 'display-graphic-p)
               (lambda (&optional _) t))
              ((symbol-function 'frame-char-width)
               (lambda (&optional _) 1))
              ((symbol-function 'tessera--string-pixel-width)
               (lambda (text &optional _buffer)
                 (if (equal text "*")
                     (ceiling
                      (* 5 (or (plist-get
                                (car-safe
                                 (get-text-property 0 'face text))
                                :height)
                               1)))
                   (string-width text))))
              ((symbol-function 'window-body-width)
               (lambda (&rest _) 23)))
      (let ((rendered
             (tessera-entry-render
              'tessera-entry-tests
              '( :title "A very long subject"
                 :date "2026"
                 :status unread)
              (selected-window))))
        (should (equal (substring-no-properties rendered)
                       " *A very lo…2026"))))))

(ert-deftest tessera-entry-thread-clipping-keeps-columns-and-anchor ()
  (let ((tessera-entry-ellipsis "…"))
    (let* ((tree (propertize "│     │     └─"
                             'tessera--overflow-help "Full message"))
           (author (propertize "Author" 'tessera-entry-point t))
           (text (concat tree (tessera--space 1) author)))
      (dolist (width '(1 4 8 12 16))
        (let* ((clipped (tessera--clip-thread-content text width))
               (end (1- (length clipped))))
          (should (= width (string-width clipped)))
          (should (string= (substring clipped 0 end)
                           (substring text 0 end)))
          (should (eq (aref clipped end) ?…))
          (should (equal (get-text-property end 'help-echo clipped)
                         "Full message"))
          (should (get-text-property end 'mouse-face clipped))
          (should-not (get-text-property
                       end 'tessera--layout-space clipped))
          (should (tessera-entry-point clipped))))
      (should (eq text (tessera--clip-thread-content text 100)))
      (should (equal "Ordinary entry"
                     (tessera--clip-thread-content
                      "Ordinary entry" 4))))
    (let* ((text (concat (propertize "界" 'tessera--overflow-help
                                     "Full")
                         (propertize "名字" 'tessera-entry-point t)))
           (clipped (tessera--clip-thread-content text 2)))
      (should (= 2 (string-width clipped)))
      (should (get-text-property 0 'tessera--layout-space clipped))
      (should (= 1 (tessera-entry-point clipped))))
    (cl-letf (((symbol-function 'display-graphic-p)
               (lambda (&optional _frame) nil)))
      (let* ((context (make-tessera-entry-context
                       :buffer (current-buffer)
                       :window (selected-window)))
             (tree (propertize
                    "│   └─" 'tessera--overflow-help "Full message"))
             (author (propertize "Author" 'tessera-entry-point t))
             (text (concat tree (tessera--space 3) (tessera--space 2)
                           (tessera--space 3) author)))
        (should (= (tessera--display-string-width text) 20))
        (dolist (width '(8 10 11 12 15 16 19))
          (let* ((clipped (tessera--clip-thread-content
                           text width context))
                 (end (1- (length clipped)))
                 (anchor (tessera-entry-point clipped)))
            (should (= (tessera--display-string-width clipped) width))
            (should (eq (aref clipped end) ?…))
            (should anchor)
            (if (< width 16)
                (should (= anchor end))
              (should (eq (aref clipped anchor) ?A)))))
        (should (eq text (tessera--clip-thread-content
                          text 20 context)))))))

(ert-deftest tessera-entry-thread-clipping-pixel-ellipsis-fallback ()
  (let ((tessera-entry-ellipsis "…")
        (measure
         (lambda (text _context)
           (cl-loop for char across text
                    sum (pcase char
                          (?… 21)
                          (?. 11)
                          (_ 9))))))
    (with-temp-buffer
      (let* ((context (make-tessera-entry-context
                       :buffer (current-buffer)
                       :window (selected-window)))
             (text (concat
                    (propertize "1234"
                                'tessera--overflow-help "Full")
                    (propertize "5" 'tessera-entry-point t)))
             (plain (propertize "12345"
                                'tessera--overflow-help "Full")))
        (cl-letf (((symbol-function 'display-graphic-p)
                   (lambda (&rest _) t))
                  ((symbol-function 'frame-char-width)
                   (lambda (&rest _) 10))
                  ((symbol-function 'tessera--entry-pixel-width)
                   measure))
          (let ((clipped (tessera--clip-thread-content
                          text 2 context)))
            (should (equal (substring-no-properties clipped) "1."))
            (should (equal (get-text-property 1 'help-echo clipped)
                           "Full"))
            (should (eq (get-text-property 1 'face clipped)
                        'tessera-glyph-muted-face))
            (should (get-text-property 1 'mouse-face clipped))
            (should (= (tessera-entry-point clipped) 1)))
          (let ((clipped (tessera--clip-thread-content
                          text 1 context))
                (clipped-plain (tessera--clip-thread-content
                                plain 1 context)))
            (should (equal (substring-no-properties clipped) "  "))
            (should (equal (get-text-property 0 'display clipped)
                           '(space :width (10))))
            (should (get-text-property
                     0 'tessera--layout-space clipped))
            (should (equal (get-text-property 1 'display clipped)
                           '(space :width 0)))
            (should (= (tessera-entry-point clipped) 1))
            (should (equal (substring-no-properties clipped-plain)
                           " "))
            (should (equal (get-text-property
                            0 'display clipped-plain)
                           '(space :width (10))))
            (should (get-text-property
                     0 'tessera--layout-space clipped-plain))))
        (cl-letf (((symbol-function 'display-graphic-p)
                   (lambda (&rest _) t))
                  ((symbol-function 'frame-char-width)
                   (lambda (&rest _) 10))
                  ((symbol-function 'tessera--entry-pixel-width)
                   (lambda (value _ctx)
                     (if (string-match-p "\u0301" value)
                         15
                       (* 8 (length value))))))
          (dolist (tessera-entry-ellipsis '("a\u0301" "a\u0301b"))
            (let ((clipped (tessera--clip-thread-content
                            text 1 context)))
              (should (equal (substring-no-properties clipped) " ."))
              (should (equal (get-text-property 0 'display clipped)
                             '(space :width (2))))
              (should (= (tessera-entry-point clipped) 1)))))))))

;;;; Glyphs and pointer interaction

(ert-deftest tessera-entry-render-selects-available-glyph-style ()
  (let ((backend 'tessera-entry-tests)
        (tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'single-line))
    (tessera-entry-tests--register backend)
    (pcase-dolist
        (`(,style ,displayable ,icon-error ,expected)
         '((unicode t nil "●")
           (unicode nil nil "*")
           (nerd-icons t nil "N")
           (nerd-icons t t "●")))
      (ert-info ((format "%S, displayable=%S, icon-error=%S"
                         style displayable icon-error))
        (let ((tessera-glyph-style style))
          (cl-letf
              (((symbol-function 'display-graphic-p)
                (lambda (&optional _display) t))
               ((symbol-function 'char-displayable-p)
                (lambda (_character) displayable))
               ((symbol-function 'tessera--string-pixel-width)
                (lambda (text &optional _buffer)
                  (* (frame-char-width) (string-width text))))
               ((symbol-function
                 'tessera--nerd-icons-available-p)
                (lambda () t))
               ((symbol-function 'nerd-icons-mdicon)
                (lambda (_name)
                  (if icon-error
                      (error "Missing Nerd Font")
                    "N"))))
            (should
             (string-match-p
              (regexp-quote expected)
              (tessera-entry-render
               backend
               '( :title "Subject"
                  :date "2026"
                  :status unread))))))))))

(ert-deftest tessera-entry-render-preserves-glyph-face-and-hover ()
  (let ((backend 'tessera-entry-tests)
        (tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'single-line)
        (tessera-glyph-style 'ascii)
        (tessera-glyph-color t))
    (tessera-entry-tests--register backend)
    (let* ((display
            (tessera-entry-render
             backend '( :title "Subject"
                        :date "2026"
                        :status unread)))
           (position (string-match (regexp-quote "*") display)))
      (should position)
      (should (eq (get-text-property position 'face display)
                  'tessera-glyph-accent-face))
      (should (get-text-property position 'tessera-glyph display))
      (let ((hover (get-text-property position 'mouse-face display)))
        (should (eq (cadr hover) 'tessera-entry-hover-face))
        (should
         (equal (plist-get (car hover) :foreground)
                (face-attribute 'tessera-glyph-accent-face
                                :foreground nil 'default)))))))

(ert-deftest tessera-entry-render-applies-glyph-interaction ()
  (let* ((backend 'tessera-entry-tests)
         (tessera--entry-backends (make-hash-table :test #'eq))
         (tessera-entry-layout 'single-line)
         (tessera-glyph-style 'ascii)
         (tessera-glyph-color t)
         (slot (tessera-entry-tests--slot))
         (variant (car (tessera-glyph-slot-glyphs slot))))
    (setcdr variant
            (append (cdr variant)
                    '( :mouse-face mode-line-highlight
                       :pointer hand
                       :follow-link t)))
    (tessera-entry-register
     backend
     :context #'tessera-entry-tests--context
     :segments
     '((title . tessera-entry-tests--segment)
       (date . tessera-entry-tests--date))
     :glyph-slots (list slot)
     :layouts
     `((single-line . ,(tessera-entry-tests--layout))))
    (let* ((display
            (tessera-entry-render
             backend
             '( :title "Subject"
                :date "2026"
                :status unread)))
           (position (string-match (regexp-quote "*") display)))
      (should (equal (get-text-property position 'mouse-face display)
                     '(mode-line-highlight
                       tessera-glyph-accent-face)))
      (should (eq (get-text-property position 'pointer display)
                  'hand))
      (should (eq (get-text-property position 'follow-link display)
                  t))
      (should (equal (get-text-property position 'help-echo display)
                     "Unread")))))

(ert-deftest tessera-entry-render-preserves-local-hover ()
  (let ((backend 'tessera-entry-tests)
        (tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'single-line))
    (tessera-entry-tests--register backend)
    (let* ((display
            (tessera-entry-render
             backend
             '( :title "Subject"
                :date "2026"
                :status unread
                :local-hover t)))
           (title-position (string-match "Subject" display)))
      (should (equal (get-text-property title-position
                                        'mouse-face display)
                     '(link))))))

(ert-deftest tessera-entry-padding-anchor-excludes-content-hover ()
  (dolist (prefix (list nil "" "ABCD"
                        (propertize "ABCD" 'display "")))
    (dolist (padding '(0 0.05 0.5))
      (let* ((tessera-entry-top-padding padding)
             (saved-prefix (and prefix (copy-sequence prefix)))
             (hover (list 'highlight))
             (input (propertize "Title" 'mouse-face hover
                                'help-echo "Subject"))
             (text (tessera--entry-content input prefix))
             (start (max 1 (length prefix))))
        (should (equal (substring-no-properties text start)
                       "Title"))
        (should (equal (substring-no-properties text 0 start)
                       (if (> (length prefix) 0) prefix " ")))
        (when prefix
          (should (equal-including-properties prefix saved-prefix))
          (should-not (get-text-property
                       0 'tessera--entry-layout prefix)))
        (dotimes (position start)
          (should (equal (get-text-property position 'display text)
                         '(space :width 0)))
          (should (equal (get-text-property position 'mouse-face text)
                         '(:inherit nil))))
        (should (eq (get-text-property start 'mouse-face text)
                    hover))
        (should (= (previous-single-property-change
                    (1+ start) 'mouse-face text) start))
        (should (equal (get-text-property start 'help-echo text)
                       "Subject"))
        (when (> padding 0)
          (should (= 0 (caaar (get-text-property
                               0 'tessera--entry-layout text)))))
        (should (equal-including-properties
                 input (substring text start)))))))

(ert-deftest tessera-entry-empty-content-places-top-padding-before ()
  (let ((tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'single-line)
        (tessera-entry-top-padding 0.5)
        (tessera-entry-bottom-padding 0))
    (tessera-entry-register
     'tessera-entry-tests
     :context #'tessera-entry-tests--context
     :segments '((title . tessera-entry-tests--segment))
     :glyph-slots nil
     :layouts
     `((single-line
        . ,(make-tessera-entry-layout
            :main-left-segments '(title)))))
    (dolist (content
             (list (tessera--entry-content "")
                   (tessera--entry-content (tessera--space 2))
                   (tessera-entry-render
                    'tessera-entry-tests '(:title nil))))
      (let ((placements
             (car (get-text-property
                   0 'tessera--entry-layout content))))
        (should (= (length placements) 1))
        (pcase-let ((`(,offset ,property ,text) (car placements)))
          (should (= offset 0))
          (should (eq property 'before-string))
          (should (string-prefix-p " \n" text))))
      (with-temp-buffer
        (insert content "\n")
        (tessera-entry-apply-layout (point-min) (1- (point-max)))
        (let ((overlays (overlays-in (point-min) (point-max))))
          (should
           (cl-some
            (lambda (overlay)
              (when-let* ((before
                           (overlay-get overlay 'before-string)))
                (and (= (overlay-start overlay) (point-min))
                     (string-prefix-p " \n" before))))
            overlays))
          (should-not
           (cl-some
            (lambda (overlay) (overlay-get overlay 'after-string))
            overlays)))))))

(ert-deftest tessera-entry-layout-spaces-never-change-on-hover ()
  (let ((tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'two-line)
        (tessera-entry-top-padding 0.2)
        (tessera-entry-bottom-padding 0.3)
        (tessera-safe-gap 1)
        (tessera-entry-left-padding 1)
        (tessera-entry-segment-gap 1)
        (tessera-flex-gap-min-width 1)
        (tessera-glyph-style 'ascii))
    (with-temp-buffer
      (tessera-entry-tests--insert-current-fixture)
      (let ((start (point)))
        (insert (tessera-entry-render
                 'tessera-entry-tests
                 '( :title "Spaced title"
                    :author "Plain author"
                    :date "2026"
                    :count "12")))
        (let ((end (point)))
          (insert "\n")
          (tessera-entry-apply-layout start end)))
      (goto-char (point-min))
      (dolist (selected '(nil t nil))
        (if selected (tessera-entry-highlight-current)
          (tessera-entry-clear-current))
        (let (aligned padded)
          (dolist (overlay (overlays-in (point-min) (point-max)))
            (when (overlay-get overlay 'tessera-entry-overlay)
              (dolist (property '(before-string after-string))
                (when-let* ((text (overlay-get overlay property)))
                  (dotimes (index (length text))
                    (let* ((face (get-text-property index 'face text))
                           (hover
                            (get-text-property
                             index 'mouse-face text))
                           (end (next-single-property-change
                                 index 'mouse-face text
                                 (length text))))
                      ;; Non-nil blocks hover from the anchor text;
                      ;; no attributes override the space's face.
                      (should (equal hover '(:inherit nil)))
                      (should
                       (cl-loop for position from index below end
                                always
                                (equal face
                                       (get-text-property
                                        position 'face text))))
                      (when (get-text-property
                             index 'line-height text)
                        (setq padded t))
                      (when (plist-member
                             (cdr-safe
                              (get-text-property index 'display text))
                             :align-to)
                        (setq aligned t))))))))
          (should aligned)
          (should padded))
        (search-forward "First")
        (should (get-text-property (1- (point)) 'mouse-face))
        (should-not
         (equal (get-text-property (1- (point)) 'mouse-face)
                '(:inherit nil)))
        (search-forward "Spaced title")
        (let ((hover (get-text-property (1- (point)) 'mouse-face)))
          (should hover)
          (should-not (equal hover '(:inherit nil)))
          (should (eq hover (get-text-property
                             (- (point) 6) 'mouse-face))))
        (goto-char (point-min))))))

;;;; Navigation state

(ert-deftest tessera-navigation-restores-buffer-and-windows ()
  (save-window-excursion
    (delete-other-windows)
    (tessera-tests--with-buffers
     ((buffer " *tessera-navigation*")
      (replacement " *tessera-navigation-other*"))
     (let ((first (selected-window))
           (second (split-window-right)))
       (with-current-buffer buffer
         (dotimes (index 80)
           (insert (format "row %d contents\n" index))))
       (set-window-buffer first buffer)
       (set-window-buffer second buffer)
       (with-current-buffer buffer
         (goto-char (point-min))
         (forward-line 20)
         (set-window-point first (point))
         (set-window-start first (line-beginning-position) t)
         (goto-char (point-min))
         (forward-line 40)
         (set-window-point second (point))
         (set-window-start second (line-beginning-position) t))
       (set-window-hscroll first 2)
       (set-window-hscroll second 4)
       (set-window-dedicated-p first t)
       (select-window first)
       (with-current-buffer buffer
         (set-mark (point-min))
         (setq mark-ring
               (list (copy-marker (line-end-position))))
         (setq mark-active t
               deactivate-mark nil))
       (let* ((point (window-point first))
              (first-start (window-start first))
              (second-point (window-point second))
              (second-start (window-start second))
              (ring
               (with-current-buffer buffer
                 (mapcar #'marker-position mark-ring)))
              (snapshot (tessera--navigation-save buffer)))
         (select-window second)
         (with-current-buffer buffer (goto-char (point-max)))
         (set-window-dedicated-p first nil)
         (set-window-buffer first replacement)
         (set-window-hscroll first 0)
         (set-window-point second (point-min))
         (set-window-start second (point-min) t)
         (set-window-hscroll second 0)
         (with-current-buffer buffer
           (push-mark (point-max) t)
           (set-mark (point-max))
           (setq mark-active nil
                 deactivate-mark t))
         (tessera--navigation-restore snapshot)
         (should (eq (selected-window) first))
         (should (eq (window-buffer first) buffer))
         (should (window-dedicated-p first))
         (should (= (with-current-buffer buffer (point)) point))
         (should (= (window-point first) point))
         (should (= (window-start first) first-start))
         (should (= (window-hscroll first) 2))
         (should (= (window-point second) second-point))
         (should (= (window-start second) second-start))
         (should (= (window-hscroll second) 4))
         (with-current-buffer buffer
           (should (= (mark) (point-min)))
           (should mark-active)
           (should-not deactivate-mark)
           (should
            (equal ring
                   (mapcar #'marker-position mark-ring))))
         (tessera--navigation-release snapshot))))))

(ert-deftest tessera-navigation-restores-window-topology ()
  (save-window-excursion
    (delete-other-windows)
    (let ((buffer (current-buffer)))
      (should-not
       (tessera--navigation-call
        buffer
        (lambda ()
          (split-window-right)
          nil)
        nil #'identity))
      (should (= 1 (length (window-list)))))))

(ert-deftest tessera-navigation-restores-after-nonlocal-exit ()
  (let ((restore (symbol-function 'tessera--navigation-restore))
        (release (symbol-function 'tessera--navigation-release)))
    (dolist (phase '(function target commit))
      (dolist (exit '(error quit throw))
        (dolist (restore-condition '(nil error quit))
          (ert-info ((format "Phase: %s, exit: %s, restore: %s"
                             phase exit restore-condition))
            (save-window-excursion
              (with-temp-buffer
                (switch-to-buffer (current-buffer))
                (insert "first\nsecond\n")
                (goto-char (point-min))
                (let* ((point (point))
                       (start (window-start))
                       (releases 0)
                       (original
                        (list exit "Native navigation failed"))
                       (leave
                        (lambda ()
                          (if (eq exit 'throw)
                              (throw 'tessera-navigation-exit
                                     original)
                            (signal (car original) (cdr original))))))
                  (cl-letf
                      (((symbol-function 'tessera--navigation-restore)
                        (lambda (snapshot)
                          (funcall restore snapshot)
                          (when restore-condition
                            (signal restore-condition
                                    '("Restore failed")))))
                       ((symbol-function 'tessera--navigation-release)
                        (lambda (snapshot)
                          (cl-incf releases)
                          (funcall release snapshot))))
                    (should
                     (equal
                      (condition-case err
                          (catch 'tessera-navigation-exit
                            (tessera--navigation-call
                             (current-buffer)
                             (lambda ()
                               (goto-char (point-max))
                               (set-window-start
                                (selected-window) (point-max) t)
                               (when (eq phase 'function)
                                 (funcall leave))
                               t)
                             nil
                             (lambda (result)
                               (when (eq phase 'target)
                                 (funcall leave))
                               result)
                             (lambda (_result)
                               (when (eq phase 'commit)
                                 (funcall leave)))))
                        ((error quit) err))
                      original)))
                  (should (= releases 1))
                  (should (= (point) point))
                  (should (= (window-start) start)))))))))))

(ert-deftest tessera-navigation-restores-buffer-restrictions ()
  (tessera-tests--with-buffers
   ((buffer " *tessera-navigation-main*")
    (related " *tessera-navigation-related*"))
   (let (buffer-state related-point)
     (with-current-buffer buffer
       (insert "first\nsecond\n")
       (goto-char (+ (point-min) 2))
       (narrow-to-region (line-beginning-position)
                         (line-end-position))
       (setq buffer-state (list (point) (point-min) (point-max))))
     (with-current-buffer related
       (insert "first\nsecond\n")
       (goto-char (+ (point-min) 3))
       (setq related-point (point)))
     (should-not
      (tessera--navigation-call
       buffer
       (lambda ()
         (with-current-buffer buffer
           (widen)
           (goto-char (point-max)))
         (with-current-buffer related
           (goto-char (point-min))
           (forward-line 1)
           (narrow-to-region (point) (point-max))
           (goto-char (point-max)))
         nil)
       nil #'identity nil (list related)))
     (with-current-buffer buffer
       (should (buffer-narrowed-p))
       (should
        (equal buffer-state
               (list (point) (point-min) (point-max)))))
     (with-current-buffer related
       (should-not (buffer-narrowed-p))
       (should (= related-point (point)))))))

(ert-deftest tessera-navigation-keeps-related-state-on-success ()
  (tessera-tests--with-buffers
   ((buffer " *tessera-navigation-main*")
    (related " *tessera-navigation-related*"))
   (let (second-line)
     (with-current-buffer related
       (insert "first\nsecond\n")
       (goto-char (point-min))
       (forward-line 1)
       (setq second-line (point))
       (goto-char (point-min)))
     (should
      (tessera--navigation-call
       buffer
       (lambda ()
         (with-current-buffer related
           (goto-char second-line)
           (narrow-to-region
            (line-beginning-position)
            (line-end-position)))
         t)
       nil #'identity nil (list related)))
     (with-current-buffer related
       (should (buffer-narrowed-p))
       (should (= (point) second-line))
       (should (= (point-min) second-line))))))

(ert-deftest tessera-navigation-releases-snapshot-markers ()
  (tessera-tests--with-buffers
   ((buffer " *tessera-navigation-main*")
    (related " *tessera-navigation-related*"))
   (let (markers snapshot)
     (with-current-buffer buffer
       (insert "first\nsecond\n")
       (goto-char (+ (point-min) 2))
       (set-mark (point))
       (setq mark-ring (list (copy-marker (line-end-position))))
       (narrow-to-region
        (line-beginning-position) (line-end-position)))
     (with-current-buffer related
       (insert "first\nsecond\n")
       (goto-char (+ (point-min) 2))
       (narrow-to-region
        (line-beginning-position) (line-end-position)))
     (let ((copy (symbol-function 'copy-marker)))
       (cl-letf (((symbol-function 'copy-marker)
                  (lambda (&rest args)
                    (let ((marker (apply copy args)))
                      (push marker markers)
                      marker))))
         (setq snapshot
               (tessera--navigation-save buffer (list related)))))
     (should markers)
     (tessera--navigation-release snapshot)
     (should
      (seq-every-p
       (lambda (marker) (not (marker-buffer marker)))
       markers)))))

(ert-deftest tessera-navigation-restores-unrelated-window ()
  (save-window-excursion
    (delete-other-windows)
    (tessera-tests--with-buffers
     ((buffer " *tessera-navigation-list*")
      (other " *tessera-navigation-view*")
      (replacement " *tessera-navigation-replace*"))
     (let ((list-window (selected-window))
           (view-window (split-window-right)))
       (with-current-buffer buffer
         (insert "first\nsecond\n"))
       (with-current-buffer other
         (insert "view first\nview second\n")
         (forward-line -1))
       (set-window-buffer list-window buffer)
       (set-window-buffer view-window other)
       (set-window-point view-window
                         (with-current-buffer other (point)))
       (select-window view-window)
       (let ((point (window-point view-window))
             (start (window-start view-window))
             (previous (window-prev-buffers view-window))
             (next (window-next-buffers view-window)))
         (should-not
          (tessera--navigation-call
           buffer
           (lambda ()
             (set-window-buffer view-window replacement)
             (select-window list-window)
             nil)
           nil #'identity))
         (should (eq (selected-window) view-window))
         (should (eq (window-buffer view-window) other))
         (should (= (window-point view-window) point))
         (should (= (window-start view-window) start))
         (should
          (equal (window-prev-buffers view-window) previous))
         (should
          (equal (window-next-buffers view-window) next)))))))

(ert-deftest tessera-navigation-restore-keeps-caller-buffer ()
  (save-window-excursion
    (delete-other-windows)
    (tessera-tests--with-buffers
     ((target " *tessera-nav-target*")
      (caller " *tessera-nav-caller*"))
     (with-current-buffer target
       (insert "first\nsecond\n")
       (goto-char (point-min)))
     (with-current-buffer caller
       (insert "view first\nview second\n")
       (goto-char (+ (point-min) 3)))
     (set-window-buffer (selected-window) target)
     (with-current-buffer caller
       (let ((snapshot (tessera--navigation-save target)))
         (unwind-protect
             (progn
               (set-buffer target)
               (goto-char (point-max))
               (tessera--navigation-restore snapshot)
               (should (eq (current-buffer) caller))
               (should (= (with-current-buffer target (point))
                          (with-current-buffer target (point-min)))))
           (tessera--navigation-release snapshot))))
     (let ((view-window (selected-window))
           (list-window (split-window-right))
           (caller-point (with-current-buffer caller (point))))
       (set-window-buffer view-window caller)
       (set-window-point view-window caller-point)
       (set-window-buffer list-window target)
       (select-window view-window)
       (with-current-buffer caller
         (dolist (switch '(nil t))
           (should-not
            (tessera--navigation-call
             target
             (lambda ()
               (goto-char (point-max))
               (when switch
                 (set-buffer target)
                 (goto-char (point-max)))
               nil)
             nil #'identity))
           (should (eq (current-buffer) caller))
           (should (eq (selected-window) view-window))
           (should (= (point) caller-point))
           (should (= (window-point view-window) caller-point))
           (should (= (with-current-buffer target (point))
                      (with-current-buffer target (point-min)))))))
     (let* ((frame-a (make-symbol "frame-a"))
            (frame-b (make-symbol "frame-b"))
            (win-a (make-symbol "win-a"))
            (win-b (make-symbol "win-b"))
            (current frame-a)
            calls)
       (with-current-buffer caller
         (let ((snapshot
                (cl-letf
                    (((symbol-function 'selected-frame)
                      (lambda () current))
                     ((symbol-function 'get-buffer-window-list)
                      (lambda (buf &rest _)
                        (cond ((eq buf target) (list win-a win-b))
                              ((eq buf caller) (list win-b win-a)))))
                     ((symbol-function 'window-frame)
                      (lambda (window)
                        (if (eq window win-a) frame-a frame-b)))
                     ((symbol-function
                       'current-window-configuration)
                      (lambda (frame) (list 'config frame))))
                  (should
                   (equal (tessera--navigation-frames
                           target (list caller))
                          (list frame-b frame-a)))
                  (tessera--navigation-save target))))
           (unwind-protect
               (cl-letf
                   (((symbol-function 'frame-live-p)
                     (lambda (frame)
                       (memq frame (list frame-a frame-b))))
                    ((symbol-function 'select-frame)
                     (lambda (frame &optional norecord)
                       (setq current frame)
                       (push (list 'select frame norecord) calls)))
                    ((symbol-function 'set-window-configuration)
                     (lambda (config &optional dont-set-miniwindow)
                       (push (list 'config config
                                   dont-set-miniwindow current
                                   (current-buffer))
                             calls))))
                 (with-current-buffer target
                   (goto-char (point-max)))
                 (setq current frame-b)
                 (tessera--navigation-restore snapshot)
                 (should (eq (current-buffer) caller))
                 (should (eq current frame-a))
                 (should (= (with-current-buffer target (point))
                            (with-current-buffer target
                              (point-min))))
                 (should
                  (equal
                   (nreverse calls)
                   (list (list 'select frame-a 'norecord)
                         (list 'config (list 'config frame-b)
                               t frame-a caller)
                         (list 'config (list 'config frame-a)
                               t frame-a caller)))))
             (tessera--navigation-release snapshot))))))))

(ert-deftest tessera-entry-positions-restore-with-function-identity ()
  (cl-labels
      ((insert-row (id dummy prefix anchor)
         (let ((start (point)))
           (insert prefix)
           (when anchor
             (insert (propertize anchor 'tessera-entry-point t)))
           (insert " tail\n")
           (add-text-properties
            start (point)
            (list 'test-id id 'test-dummy dummy))))
       (read-id (pos)
         (should (< pos (point-max)))
         (cons (get-text-property pos 'test-id)
               (and (get-text-property pos 'test-dummy) t)))
       (find-id (saved)
         (save-excursion
           (goto-char (point-min))
           (let (found)
             (while (and (< (point) (point-max)) (not found))
               (if (equal (read-id (point)) saved)
                   (setq found (point))
                 (forward-line 1)))
             found))))
    (save-window-excursion
      (delete-other-windows)
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (let ((other (split-window-below)))
          (set-window-buffer other (current-buffer))
          (insert-row 1 nil "r1" nil)
          (insert-row 2 t "d2" nil)
          (insert-row 2 nil "r2 " "anchor")
          (insert-row 3 nil "r3" nil)
          (insert-row 4 nil "r4" nil)
          (goto-char (+ (find-id '(1 . nil)) 4))
          (set-mark (point))
          (setq mark-active t
                deactivate-mark nil)
          (set-window-point other (+ (find-id '(4 . nil)) 3))
          (let ((row2 (find-id '(2 . nil)))
                (row3 (find-id '(3 . nil))))
            (goto-char row2)
            (goto-char (tessera-entry-point))
            (narrow-to-region (+ row2 2) (+ row3 5)))
          (let ((snapshot (tessera-entry-save-positions #'read-id)))
            (widen)
            (erase-buffer)
            (insert "header\n")
            (insert-row 4 nil "new-r4" nil)
            (insert-row 2 t "new-d2" nil)
            (insert-row 2 nil "shifted r2 " "anchor")
            (insert-row 3 nil "new-r3" nil)
            (insert-row 1 nil "new-r1" nil)
            (tessera-entry-restore-positions snapshot #'find-id))
          (should (buffer-narrowed-p))
          (should (= (point) (tessera-entry-point)))
          (let ((pt (point))
                (start (point-min))
                (end (point-max)))
            (widen)
            (should (equal (read-id (pos-bol)) '(2 . nil)))
            (should (= pt (tessera-entry-point)))
            (should (= start (+ (find-id '(2 . nil)) 2)))
            (should (= end (+ (find-id '(3 . nil)) 5)))
            (should (= (mark t) (+ (find-id '(1 . nil)) 4)))
            (should mark-active)
            (should-not deactivate-mark)
            (should (= (window-point other)
                       (+ (find-id '(4 . nil)) 3)))))))
    (with-temp-buffer
      (let ((snapshot
             (tessera-entry-save-positions
              (lambda (_) (ert-fail "Called in empty buffer")))))
        (tessera-entry-restore-positions
         snapshot (lambda (_) (ert-fail "Located in empty buffer")))
        (should (= (point) (point-max)))))
    (with-temp-buffer
      (insert-row 1 nil "first" nil)
      (goto-char (point-max))
      (set-mark (point-max))
      (let ((snapshot (tessera-entry-save-positions #'read-id)))
        (erase-buffer)
        (insert-row 1 nil "longer first" nil)
        (insert-row 2 nil "second" nil)
        (tessera-entry-restore-positions snapshot #'find-id)
        (should (= (point) (point-max)))
        (should (= (mark t) (point-max)))))))

(ert-deftest tessera-entry-positions-empty-to-populated-stays-at-bob
    ()
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((other (split-window-below)))
        (set-window-buffer other (current-buffer))
        (let ((snapshot
               (tessera-entry-save-positions
                (lambda (_) (ert-fail "Called in empty buffer")))))
          (insert "first row\nsecond row\n")
          (tessera-entry-restore-positions
           snapshot (lambda (_) (ert-fail "Located empty buffer"))))
        (should (= (point) (point-min)))
        (should (= (line-number-at-pos (point) t) 1))
        (should (< (point) (point-max)))
        (should (= (window-point other) (point-min)))
        ;; Non-empty end positions still follow the new `point-max'.
        (let ((old-max (point-max)))
          (goto-char old-max)
          (set-mark old-max)
          (set-window-point other old-max)
          (let ((snapshot (tessera-entry-save-positions)))
            (erase-buffer)
            (insert "row 1\nrow 2\nrow 3\nlonger tail\n")
            (tessera-entry-restore-positions snapshot))
          (should (> (point-max) old-max))
          (should (= (point) (point-max)))
          (should (= (mark t) (point-max)))
          (should (= (window-point other) (point-max))))))))

(ert-deftest tessera-entry-positions-track-unterminated-last-row ()
  (cl-labels ((insert-row (id text &optional newline)
                (insert (propertize text 'test-id id))
                (when newline (insert "\n"))))
    (with-temp-buffer
      (insert-row 1 "row1" t)
      (let ((row2 (point)))
        (insert-row 2 "row2")
        (goto-char (point-max))
        (narrow-to-region row2 (point-max))
        (let ((snapshot (tessera-entry-save-positions 'test-id)))
          (widen)
          (goto-char (point-max))
          (insert "\n")
          (insert-row 3 "row3")
          (tessera-entry-restore-positions snapshot))
        (should (buffer-narrowed-p))
        (should (equal (buffer-substring-no-properties
                        (point-min) (point-max))
                       "row2"))
        (should (= (point) (point-max)))
        (widen)
        (should (= (point) (+ row2 4)))
        (should (< (point) (point-max)))))
    (with-temp-buffer
      (insert-row 1 "row1" t)
      (let ((sep (1- (point))))
        (insert-row 2 "row2")
        (goto-char (point-max))
        (let ((snapshot (tessera-entry-save-positions 'test-id)))
          (delete-region sep (point-max))
          (goto-char (point-min))
          (insert-row 2 "row2" t)
          (tessera-entry-restore-positions snapshot))
        (should (= (line-number-at-pos (point) t) 1))
        (should (equal (buffer-substring-no-properties
                        (pos-bol) (point))
                       "row2"))
        (should (= (point) (pos-eol)))))))

(ert-deftest tessera-entry-positions-restore-unselected-saved-window
    ()
  (cl-labels
      ((insert-row (id prefix anchor)
         (let ((start (point)))
           (insert prefix)
           (when anchor
             (insert (propertize anchor 'tessera-entry-point t)))
           (insert " tail\n")
           (add-text-properties start (point) (list 'test-id id)))))
    (save-window-excursion
      (delete-other-windows)
      (tessera-tests--with-buffers
       ((list-buf " *tessera-pos-list*")
        (other-buf " *tessera-pos-other*"))
       (let ((list-win (selected-window))
             (other-win (split-window-right)))
         (set-window-buffer list-win list-buf)
         (set-window-buffer other-win other-buf)
         (with-current-buffer other-buf
           (insert "other line 1\nother line 2\n")
           (goto-char (+ (point-min) 4)))
         (set-window-point other-win
                           (with-current-buffer other-buf (point)))
         (with-current-buffer list-buf
           (insert-row 1 "r1" nil)
           (insert-row 2 "r2 " "anchor")
           (insert-row 3 "r3" nil)
           (goto-char (text-property-any
                       (point-min) (point-max) 'test-id 2))
           (goto-char (tessera-entry-point)))
         (select-window list-win)
         (let ((snapshot
                (with-current-buffer list-buf
                  (tessera-entry-save-positions 'test-id))))
           (select-window other-win)
           (with-current-buffer list-buf
             (erase-buffer)
             (insert-row 3 "new-r3" nil)
             (insert-row 1 "new-r1" nil)
             (insert-row 2 "shifted r2 " "anchor")
             (tessera-entry-restore-positions snapshot)
             (should (eq (selected-window) other-win))
             (should (eq (get-text-property (pos-bol) 'test-id) 2))
             (should (= (point) (tessera-entry-point)))
             (should (= (window-point list-win) (point)))))
         ;; Do not touch a saved window now showing another buffer.
         (select-window list-win)
         (let ((snapshot
                (with-current-buffer list-buf
                  (tessera-entry-save-positions 'test-id)))
               (other-pt (with-current-buffer other-buf (point))))
           (set-window-buffer list-win other-buf)
           (set-window-point list-win other-pt)
           (select-window other-win)
           (with-current-buffer list-buf
             (tessera-entry-restore-positions snapshot))
           (should (= (window-point list-win) other-pt)))
         ;; Unselected window becomes selected before restore: keep
         ;; both the previously selected window and the newly
         ;; selected window/point.
         (set-window-buffer list-win list-buf)
         (set-window-buffer other-win list-buf)
         (select-window list-win)
         (with-current-buffer list-buf
           (erase-buffer)
           (insert-row 1 "r1" nil)
           (insert-row 2 "r2 " "anchor2")
           (insert-row 3 "r3" nil)
           (insert-row 4 "r4 " "anchor4")
           (goto-char (text-property-any
                       (point-min) (point-max) 'test-id 4))
           (set-window-point other-win (tessera-entry-point))
           (goto-char (text-property-any
                       (point-min) (point-max) 'test-id 2))
           (goto-char (tessera-entry-point)))
         (let ((snapshot
                (with-current-buffer list-buf
                  (tessera-entry-save-positions 'test-id))))
           (select-window other-win)
           (with-current-buffer list-buf
             (erase-buffer)
             (insert-row 3 "new-r3" nil)
             (insert-row 1 "new-r1" nil)
             (insert-row 4 "shifted r4 " "anchor4")
             (insert-row 2 "shifted r2 " "anchor2")
             (tessera-entry-restore-positions snapshot)
             (should (eq (selected-window) other-win))
             (should (eq (get-text-property (pos-bol) 'test-id) 4))
             (should (= (point) (tessera-entry-point)))
             (should (= (window-point other-win) (point)))
             (should
              (= (window-point list-win)
                 (save-excursion
                   (goto-char (text-property-any
                               (point-min) (point-max) 'test-id 2))
                   (tessera-entry-point))))))
         ;; Background buffer at save; its unselected window becomes
         ;; selected before restore.
         (let ((other-pt (with-current-buffer other-buf (point))))
           (set-window-buffer list-win other-buf)
           (set-window-point list-win other-pt)
           (set-window-buffer other-win list-buf)
           (select-window list-win)
           (with-current-buffer list-buf
             (erase-buffer)
             (insert-row 1 "r1" nil)
             (insert-row 2 "r2 " "anchor2")
             (insert-row 3 "r3" nil)
             (insert-row 4 "r4 " "anchor4")
             (goto-char (text-property-any
                         (point-min) (point-max) 'test-id 4))
             (set-window-point other-win (tessera-entry-point))
             (goto-char (text-property-any
                         (point-min) (point-max) 'test-id 2))
             (goto-char (tessera-entry-point)))
           (let ((snapshot
                  (with-current-buffer list-buf
                    (tessera-entry-save-positions 'test-id))))
             (select-window other-win)
             (with-current-buffer list-buf
               (erase-buffer)
               (insert-row 1 "new-r1" nil)
               (insert-row 4 "shifted r4 " "anchor4")
               (insert-row 2 "shifted r2 " "anchor2")
               (insert-row 3 "new-r3" nil)
               (tessera-entry-restore-positions snapshot)
               (should (eq (selected-window) other-win))
               (should (eq (get-text-property (pos-bol) 'test-id) 4))
               (should (= (point) (tessera-entry-point)))
               (should (= (window-point other-win) (point)))))
           (should (= (window-point list-win) other-pt)))
         ;; Do not error when the saved window has been deleted.
         (set-window-buffer other-win other-buf)
         (set-window-buffer list-win list-buf)
         (select-window list-win)
         (with-current-buffer list-buf
           (goto-char (text-property-any
                       (point-min) (point-max) 'test-id 2))
           (goto-char (tessera-entry-point)))
         (let ((snapshot
                (with-current-buffer list-buf
                  (tessera-entry-save-positions 'test-id))))
           (select-window other-win)
           (delete-window list-win)
           (with-current-buffer list-buf
             (tessera-entry-restore-positions snapshot)
             (should (eq (get-text-property (pos-bol) 'test-id)
                         2)))))))))

;;;; Current entry highlighting

(defun tessera-entry-tests--insert-current-fixture ()
  "Insert two entries and install their overlay layouts."
  (tessera-entry-tests--register-two-line 'tessera-entry-tests)
  (dolist (title '("First" "Second"))
    (let ((start (point)))
      (insert (tessera-entry-render
               'tessera-entry-tests
               (list :title title
                     :author "Author"
                     :date "2026"
                     :count "12"
                     :status 'unread)))
      (let ((end (point)))
        (insert "\n")
        (tessera-entry-apply-layout start end)))))

(ert-deftest tessera-entry-current-restores-native-properties ()
  (let ((tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'two-line)
        (tessera-entry-top-padding 0.5)
        (tessera-entry-bottom-padding 0.2))
    (with-temp-buffer
      (tessera-entry-tests--insert-current-fixture)
      (let ((original (buffer-string))
            (count (length (overlays-in (point-min) (point-max)))))
        (set-buffer-modified-p nil)
        (goto-char (point-min))
        (tessera-entry-highlight-current)
        (should-not (buffer-modified-p))
        (cl-loop for position from (point-min)
                 to (line-end-position)
                 do (should
                     (memq 'tessera-entry-current-face
                           (ensure-list
                            (get-text-property position 'face)))))
        (should (= count (length (overlays-in (point-min)
                                              (point-max)))))
        (should (memq 'tessera-entry-current-face
                      (get-text-property (point) 'face)))
        (should (equal (get-text-property (point) 'mouse-face)
                       (get-text-property 0 'mouse-face original)))
        (let ((state tessera--current-entry))
          (search-forward "Author")
          (tessera-entry-highlight-current)
          (should (eq state tessera--current-entry)))
        (dolist (overlay (overlays-at (point-min)))
          (when-let* ((string (overlay-get overlay 'before-string)))
            (should-not
             (memq 'tessera-entry-current-face
                   (get-text-property 0 'face string)))
            (should (memq 'tessera-entry-current-face
                          (get-text-property
                           (1- (length string)) 'face string)))))
        (forward-line 1)
        (tessera-entry-highlight-current)
        (should (equal (get-text-property (point-min) 'face)
                       (get-text-property 0 'face original)))
        (should (memq 'tessera-entry-current-face
                      (get-text-property (point) 'face)))
        (tessera-entry-clear-current)
        (should (equal-including-properties original (buffer-string)))
        (should-not (buffer-modified-p))))))

(ert-deftest tessera-entry-current-restores-outside-restriction ()
  "Moving the highlight after narrowing restores excluded entries."
  (let ((tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'two-line))
    (dolist (offset '(0 3))
      (with-temp-buffer
        (tessera-entry-tests--insert-current-fixture)
        (let ((original (buffer-string))
              (decorations
               (mapcar
                (lambda (overlay)
                  (list overlay (overlay-get overlay 'before-string)
                        (overlay-get overlay 'after-string)))
                (overlays-in (point-min) (point-max)))))
          (set-buffer-modified-p nil)
          (goto-char (point-min))
          (tessera-entry-highlight-current)
          (forward-line 1)
          (narrow-to-region (+ (point) offset) (- (point-max) 5))
          (let ((start (point-min)) (end (point-max)))
            (tessera-entry-highlight-current)
            (should (= (tessera--current-entry-start)
                       (- start offset)))
            (should (= (point) start))
            (should (= (point-min) start))
            (should (= (point-max) end))
            (should (memq 'tessera-entry-current-face
                          (ensure-list
                           (get-text-property (point) 'face)))))
          (tessera-entry-clear-current)
          (widen)
          (should (equal-including-properties
                   original (buffer-string)))
          (pcase-dolist (`(,overlay ,before ,after) decorations)
            (should (eq before (overlay-get overlay 'before-string)))
            (should (eq after (overlay-get overlay 'after-string))))
          (should-not (buffer-modified-p)))))))

(ert-deftest tessera-entry-current-excludes-thread-heading ()
  (with-temp-buffer
    (let* ((tessera-entry-top-padding 0.2)
           (tessera-entry-bottom-padding 0.2)
           (heading
            (propertize
             (concat (tessera--space 1) "1/2"
                     (tessera--space 1) "Subject"
                     (tessera--visual-line-break))
             'tessera--thread-heading t)))
      (insert (tessera--entry-content
               (concat heading (tessera--space 1) "Sender"
                       (tessera--space 1) "Date")))
      (let ((end (point)))
        (insert "\n")
        (tessera-entry-apply-layout (point-min) end))
      (let ((original (buffer-string))
            (decorations
             (mapcar
              (lambda (overlay)
                (list overlay (overlay-get overlay 'before-string)
                      (overlay-get overlay 'after-string)))
              (overlays-in (point-min) (point-max)))))
        (goto-char (point-min))
        (tessera-entry-highlight-current)
        (cl-loop
         for position from (point-min) below (point-max)
         do (if (get-text-property position 'tessera--thread-heading)
                (should (equal (get-text-property position 'face)
                               (get-text-property
                                (1- position) 'face original)))
              (should (memq 'tessera-entry-current-face
                            (ensure-list
                             (get-text-property position 'face))))))
        (dolist (decoration decorations)
          (dolist (property '(before-string after-string))
            (let ((string (overlay-get (car decoration) property)))
              (dotimes (position (length string))
                (should
                 (eq (and (get-text-property
                           position 'tessera--layout-space string)
                          (not (get-text-property
                                position 'tessera--thread-heading
                                string)))
                     (and (memq 'tessera-entry-current-face
                                (ensure-list
                                 (get-text-property
                                  position 'face string))) t)))))))
        (tessera-entry-clear-current)
        (should (equal-including-properties original (buffer-string)))
        (pcase-dolist (`(,overlay ,before ,after) decorations)
          (should (eq before (overlay-get overlay 'before-string)))
          (should (eq after (overlay-get overlay 'after-string))))))))

(ert-deftest tessera-entry-current-survives-entry-replacement ()
  (let ((tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'two-line))
    (with-temp-buffer
      (tessera-entry-tests--insert-current-fixture)
      (goto-char (point-min))
      (tessera-entry-highlight-current)
      ;; Elfeed retains the newline when replacing a single entry.
      (delete-region (point) (line-end-position))
      (tessera-entry-clear-layout (point) (1+ (point)))
      (insert (tessera-entry-render
               'tessera-entry-tests
               '( :title "Updated"
                  :author "Author"
                  :date "2026"
                  :count "12"
                  :status unread)))
      (tessera-entry-apply-layout (point-min) (point))
      (goto-char (point-min))
      (tessera-entry-highlight-current)
      (tessera-entry-clear-current)
      (should-not (get-text-property (line-end-position) 'face))
      (should-not (text-property-not-all
                   (point-min) (point-max)
                   'tessera--current-face nil)))))

(ert-deftest tessera-entry-current-clears-on-empty-line ()
  (let ((tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'two-line))
    (with-temp-buffer
      (tessera-entry-tests--insert-current-fixture)
      (goto-char (point-min))
      (tessera-entry-highlight-current)
      (goto-char (point-max))
      (tessera-entry-highlight-current)
      (should-not tessera--current-entry)
      (should-not (text-property-not-all
                   (point-min) (point-max)
                   'tessera--current-face nil)))))

;;;; Buffer lifecycle

(ert-deftest tessera-map-mode-buffers-finishes-after-condition ()
  (dolist (condition '(error quit))
    (tessera-tests--with-buffers
     ((first " *tessera-map-first*")
      (second " *tessera-map-second*"))
     (let (visited condition-data)
       (dolist (buffer (list first second))
         (with-current-buffer buffer
           (tessera-entry-tests-mode)))
       (condition-case caught
           (tessera--map-mode-buffers
            'tessera-entry-tests-mode
            (lambda ()
              (push (current-buffer) visited)
              (when (eq (current-buffer) first)
                (signal condition '("Traversal failed")))))
         ((error quit) (setq condition-data caught)))
       (should
        (equal condition-data
               (list condition "Traversal failed")))
       (should (= (length visited) 2))
       (should (memq first visited))
       (should (memq second visited))))))

(ert-deftest tessera-shared-resource-update-clears-dead-users ()
  (let ((users (make-symbol "tessera-test-users"))
        (dead (generate-new-buffer " *tessera-dead-user*"))
        calls)
    (kill-buffer dead)
    (cl-labels ((toggle (enable) (push enable calls)))
      (set users (list dead))
      (tessera--shared-resource-update users nil nil #'toggle)
      (tessera--shared-resource-update users nil nil #'toggle)
      (should-not (symbol-value users))
      (should (equal calls '(nil)))
      (setq calls nil)
      (set users (list dead))
      (tessera--shared-resource-update users dead nil #'toggle)
      (should-not (symbol-value users))
      (should (equal calls '(nil)))
      (setq calls nil)
      (set users (list dead))
      (with-temp-buffer
        (tessera--shared-resource-update
         users (current-buffer) t #'toggle)
        (should (equal (symbol-value users) (list (current-buffer))))
        (should-not calls)))))

(ert-deftest tessera-entry-appearance-copies-enabled-themes ()
  (let* ((custom-enabled-themes (list 'theme-a 'theme-b))
         (snapshot (tessera--entry-appearance nil nil t)))
    (should (equal snapshot (tessera--entry-appearance)))
    (setq custom-enabled-themes
          (delq 'theme-b custom-enabled-themes))
    (should-not (equal snapshot (tessera--entry-appearance)))))

(provide 'tessera-entry-tests)
;;; tessera-entry-tests.el ends here
