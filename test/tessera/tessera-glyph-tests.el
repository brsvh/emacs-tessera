;;; tessera-glyph-tests.el --- Glyph options -*- lexical-binding: t; -*-

;;; Commentary:

;; Exercise configuration merging, validation, and adapter lifecycle.

;;; Code:

(require 'ert)
(require 'gnus-sum)
(require 'tessera)
(require 'tessera-test-support)
(require 'tessera-gnus)
(require 'tessera-gnus-summary)
(require 'tessera-mu4e)
(require 'tessera-mu4e-headers)
(require 'tessera-elfeed)
(require 'tessera-elfeed-search)

(defvar gnus-article-prepare-hook)
(defvar gnus-part-display-hook)
(defvar mu4e-headers-mode-hook)
(defvar mu4e-update-pre-hook)
(defvar mu4e-index-updated-hook)
(defvar mu4e-context-changed-hook)
(defvar mu4e-message-changed-hook)
(defvar mu4e-headers-found-hook)
(defvar elfeed-search-mode-hook)

(declare-function tessera-gnus-article--track-content
                  "tessera-gnus-article")

(defmacro tessera-glyph-tests--with-isolated-adapters
    (buffers-form &rest body)
  "Run BODY with isolated global state for all Tessera modes.
BUFFERS-FORM evaluates to buffers visible to
`tessera--map-mode-buffers'."
  (declare (indent 1) (debug (form body)))
  (let ((gnus-header (make-symbol "gnus-header"))
        (gnus-folds (make-symbol "gnus-folds"))
        (gnus-nav (make-symbol "gnus-nav"))
        (gnus-prepare (make-symbol "gnus-prepare"))
        (gnus-content (make-symbol "gnus-content"))
        (mu4e-nav (make-symbol "mu4e-nav"))
        (elfeed-header (make-symbol "elfeed-header"))
        (elfeed-nav (make-symbol "elfeed-nav")))
    `(let ((global-minor-modes
            (remq 'tessera-elfeed-mode
                  (remq 'tessera-mu4e-mode
                        (remq 'tessera-gnus-mode
                              (copy-sequence global-minor-modes)))))
           (tessera--glyph-change-functions nil)
           (tessera--month-change-functions nil)
           (tessera--entry-backends (make-hash-table :test #'eq))
           (tessera-gnus-mode nil)
           (tessera-gnus-mode-hook nil)
           (tessera-gnus--installed nil)
           (tessera-mu4e-mode nil)
           (tessera-mu4e-mode-hook nil)
           (tessera-mu4e--installed nil)
           (tessera-elfeed-mode nil)
           (tessera-elfeed-mode-hook nil)
           (tessera-elfeed--installed nil)
           (gnus-summary-mode-hook nil)
           (gnus-article-prepare-hook nil)
           (gnus-part-display-hook nil)
           (mu4e-headers-mode-hook nil)
           (mu4e-update-pre-hook nil)
           (mu4e-index-updated-hook nil)
           (mu4e-context-changed-hook nil)
           (mu4e-message-changed-hook nil)
           (mu4e-headers-found-hook nil)
           (elfeed-search-mode-hook nil)
           (tessera-gnus-summary--prepare-users nil)
           (tessera-mu4e-headers--navigation-users nil)
           (tessera-elfeed-search--navigation-users nil)
           (tessera-elfeed-search--requests nil)
           (tessera-elfeed-search--update-failed nil)
           (minor-mode-map-alist
            (copy-sequence minor-mode-map-alist))
           (,gnus-header
            (advice-member-p
             #'tessera-gnus-summary--observe-rescan
             'gnus-summary-reselect-current-group))
           (,gnus-folds
            (advice-member-p
             #'tessera-gnus-summary--fold-changed
             'gnus-summary-hide-thread))
           (,gnus-nav
            (advice-member-p
             #'tessera-gnus-summary--horizontal-recenter
             'gnus-horizontal-recenter))
           (,gnus-prepare
            (advice-member-p
             #'tessera-gnus-summary--around-prepare
             'gnus-summary-prepare))
           (,gnus-content
            (advice-member-p
             #'tessera-gnus-article--remember-disposition
             'mm-dissect-multipart))
           (,mu4e-nav
            (advice-member-p
             #'tessera-mu4e-headers--move
             'mu4e~headers-move))
           (,elfeed-header
            (advice-member-p
             #'tessera-elfeed-search--observe-update
             'elfeed--update-feed))
           (,elfeed-nav
            (advice-member-p
             #'tessera-elfeed-search--redraw
             'elfeed-search--update-immediately)))
       (tessera-tests--with-mode-buffers
        ,buffers-form
        (unwind-protect
            (progn ,@body)
          (tessera-gnus-summary--header-line-track ,gnus-header)
          (tessera-gnus-summary--track-folds ,gnus-folds)
          (tessera-gnus-summary--navigation ,gnus-nav)
          (tessera-gnus-summary--track-prepare ,gnus-prepare)
          (when (featurep 'tessera-gnus-article)
            (tessera-gnus-article--track-content ,gnus-content))
          (tessera-mu4e-headers--navigation ,mu4e-nav)
          (tessera-elfeed-search--header-line-track ,elfeed-header)
          (tessera-elfeed-search--navigation ,elfeed-nav))))))

;;;; Options and validation

(ert-deftest tessera-glyph-overrides-keep-defaults-immutable ()
  (let* ((defaults (copy-tree tessera-mu4e-headers--glyph-defaults))
         (original (copy-tree defaults))
         (glyph
          (tessera-glyph-resolve
           'status-unread defaults
           '((status-unread :unicode "◉"
                            :face nil
                            :nerd-icons (:name "nf-md-star"))))))
    (should (equal (tessera-glyph-ascii glyph) "u"))
    (should (equal (tessera-glyph-unicode glyph) "◉"))
    (should-not (tessera-glyph-face glyph))
    (should (equal (tessera-glyph-nerd-icons glyph)
                   '(:function nerd-icons-mdicon :name "nf-md-star")))
    (should (equal defaults original))
    (let ((plain
           (tessera-glyph-resolve
            'status-unread defaults
            '((status-unread :unicode nil :nerd-icons nil)))))
      (should-not (tessera-glyph-unicode plain))
      (should-not (tessera-glyph-nerd-icons plain))
      (should (eq (tessera-glyph-face plain)
                  'tessera-glyph-accent-face)))))

(ert-deftest tessera-glyph-overrides-reject-invalid-fields ()
  (dolist (value '(((unknown :ascii "?"))
                   ((status-unread :asci "?"))
                   ((status-unread :ascii "x" :ascii "y"))
                   ((status-unread) (status-unread :ascii "x"))
                   ((status-unread :ascii nil))
                   ((status-unread :ascii "●"))
                   ((status-unread :ascii "abc"))
                   ((status-unread :unicode "abc"))
                   ((status-unread :unicode ""))
                   ((status-unread :unicode "\n"))
                   ((status-unread :hidden yes))
                   ((status-unread :face not-a-face))
                   ((status-unread :nerd-icons (:function nil)))
                   ((status-unread :nerd-icons (:name 1)))
                   ((status-unread :nerd-icons (:font "Font")))
                   ((status-unread :nerd-icons
                                   (:name "x" :name "y")))))
    (should-error
     (tessera--validate-glyph-overrides
      tessera-mu4e-headers--glyph-defaults value 2))))

(ert-deftest tessera-glyph-setter-rejects-before-changing-state ()
  (let* ((tessera-mu4e-headers-glyphs nil)
         (tessera--entry-backends (make-hash-table :test #'eq))
         (calls 0)
         (tessera--glyph-change-functions
          (list (lambda (_option) (cl-incf calls))
                #'tessera-mu4e-headers--glyphs-changed)))
    (tessera-tests--with-mode-buffers
     nil
     (tessera-mu4e-headers--register)
     (let ((definition
            (gethash 'mu4e-headers tessera--entry-backends)))
       (should definition)
       (should-error
        (tessera-mu4e-headers--set-glyphs
         'tessera-mu4e-headers-glyphs
         '((status-unread :face invalid))))
       (should-not tessera-mu4e-headers-glyphs)
       (should (eq definition
                   (gethash 'mu4e-headers tessera--entry-backends)))
       (should (= calls 0))
       (tessera-mu4e-headers--set-glyphs
        'tessera-mu4e-headers-glyphs '((status-unread :face nil)))
       (should (= calls 1))
       (should (equal tessera-mu4e-headers-glyphs
                      '((status-unread :face nil))))
       (should-not
        (eq definition
            (gethash 'mu4e-headers tessera--entry-backends)))))))

(ert-deftest tessera-glyph-customize-accepts-partial-descriptors ()
  (let ((widget (widget-convert
                 (get 'tessera-mu4e-headers-glyphs 'custom-type))))
    (dolist (value '(nil ((status-unread :unicode "◉"))
                         ((status-unread :face nil :hidden t))
                         ((status-unread :nerd-icons nil))
                         ((status-unread
                           :nerd-icons (:name "test")))))
      (should (widget-apply widget :match value)))
    (should-not
     (widget-apply widget :match '((missing :ascii "?"))))))

;;;; Appearance and rendering

(ert-deftest tessera-glyph-render-validates-arguments ()
  (let ((glyph (make-tessera-glyph :ascii "x"))
        (context (make-tessera-entry-context)))
    (should-error (tessera-glyph-render nil context) :type 'error)
    (should-error (tessera-glyph-render glyph nil) :type 'error)
    (should-error
     (tessera-glyph-render glyph context '(:unsupported t))
     :type 'error)))

(ert-deftest tessera-glyph-role-face-respects-color-preferences ()
  (let ((glyph (make-tessera-glyph
                :ascii "!"
                :unicode "!"
                :face 'warning
                :nerd-icons '(:function ignore :name "test")))
        (context (make-tessera-entry-context))
        (tessera-glyph-style 'ascii))
    (dolist (tessera-glyph-color '(t nil "blue"))
      (let* ((text (tessera-glyph-render glyph context))
             (face (get-text-property 0 'face text)))
        (pcase tessera-glyph-color
          ('t (should (memq 'warning (ensure-list face))))
          ('nil (should-not face))
          (_ (should (equal face '(:foreground "blue")))))))
    (setf (tessera-glyph-face glyph) 'missing-face)
    (should-error (tessera-glyph-render glyph context))))

(ert-deftest tessera-glyph-optional-forms-fall-back-to-ascii ()
  (let ((glyph (make-tessera-glyph :ascii "x"))
        (context (make-tessera-entry-context)))
    (cl-letf (((symbol-function 'display-graphic-p)
               (lambda (&optional _frame) t))
              ((symbol-function 'tessera--nerd-icons-available-p)
               (lambda () (ert-fail "Unneeded Nerd Icons lookup"))))
      (dolist (tessera-glyph-style '(ascii unicode nerd-icons))
        (should (equal (tessera-glyph-render glyph context) "x"))))))

(ert-deftest tessera-glyph-refresh-retries-optional-library ()
  (let* ((tessera--nerd-icons-availability nil)
         (original (symbol-function 'require))
         (installed nil)
         (attempts 0)
         (refreshed nil)
         (tessera--glyph-change-functions
          (list (lambda (_option)
                  (setq refreshed
                        (tessera--nerd-icons-available-p))))))
    (cl-letf (((symbol-value 'features) (remq 'nerd-icons features))
              ((symbol-function 'require)
               (lambda (feature &rest args)
                 (if (eq feature 'nerd-icons)
                     (progn
                       (cl-incf attempts)
                       (when installed
                         (push feature features)
                         feature))
                   (apply original feature args)))))
      (should-not (tessera--nerd-icons-available-p))
      (setq installed t)
      (should-not (tessera--nerd-icons-available-p))
      (should (= attempts 1))
      (tessera-refresh-glyphs)
      (should refreshed)
      (should (tessera--nerd-icons-available-p))
      (should (= attempts 2)))))

(ert-deftest tessera-glyph-hidden-slots-respect-space-policy ()
  (let* ((glyph (make-tessera-glyph :ascii "x" :hidden t))
         (slot (make-tessera-glyph-slot
                :name 'test
                :width 2
                :align 'center
                :selector (lambda (_context) 'present)
                :glyphs `((present :glyph ,glyph))))
         (context (make-tessera-entry-context))
         (tessera-glyph-style 'ascii))
    (should (equal (tessera-glyph-render glyph context) ""))
    (should-not (tessera--render-glyph-slot slot context t))
    (should (equal
             (get-text-property
              0 'display (tessera--render-glyph-slot slot context))
             '(space :width 2)))
    (setf (tessera-glyph-hidden glyph) nil)
    (let ((text (tessera--render-glyph-slot slot context t)))
      (should (text-property-not-all
               0 (length text) 'tessera-glyph nil text))
      (should-not (text-property-not-all
                   0 (length text) 'face nil text)))))

(ert-deftest tessera-glyph-render-supports-segment-glyphs ()
  (let* ((context
          (make-tessera-entry-context :buffer (current-buffer)))
         (tessera-glyph-style 'ascii)
         (glyph (make-tessera-glyph :ascii "*"))
         (text
          (tessera-glyph-render
           glyph context '(:help-echo "Indicator"))))
    (should (equal text "*"))
    (should (equal (get-text-property 0 'help-echo text)
                   "Indicator"))
    (should (eq (get-text-property 0 'tessera-glyph text)
                t))))

;;;; Slots and thread geometry

(ert-deftest tessera-glyph-options-do-not-change-native-priority ()
  (let* ((tessera-mu4e-headers-glyphs
          '((status-unread
             :ascii "!"
             :face tessera-glyph-warning-face)
            (status-new :ascii "+")))
         (context
          (make-tessera-entry-context :object '(:flags (unread new))))
         (slot (tessera-mu4e-headers--slot 'status))
         (tessera-glyph-style 'ascii)
         (tessera-glyph-color t))
    (should (eq (tessera-mu4e-headers--state 'status context) 'new))
    (should (string-match-p
             (regexp-quote "+")
             (tessera--render-glyph-slot slot context)))
    (setf (tessera-entry-context-object context) '(:flags (unread)))
    (let* ((text (tessera--render-glyph-slot slot context))
           (position (string-match "!" text)))
      (should position)
      (should (eq (get-text-property position 'face text)
                  'tessera-glyph-warning-face)))))

(ert-deftest tessera-glyph-gnus-preserves-native-ascii-default ()
  (let* ((gnus-unread-mark ?U)
         (tessera-gnus-summary-glyphs nil)
         (spec (assq 'status tessera-gnus-summary--states)))
    (dolist (ascii '(nil "!"))
      (setq tessera-gnus-summary-glyphs
            (when ascii `((status-unread :ascii ,ascii))))
      (let* ((slot (tessera-gnus-summary--slot spec))
             (glyph (plist-get
                     (cdr (assq 'unread
                                (tessera-glyph-slot-glyphs slot)))
                     :glyph)))
        (should (equal (tessera-glyph-ascii glyph)
                       (or ascii "U")))))))

(ert-deftest tessera-glyph-thread-face-survives-adapter-hover ()
  (let* ((context
          (make-tessera-entry-context
           :thread (make-tessera-thread-context :path '(nil))))
         (tessera-thread-glyphs
          '((last :face tessera-glyph-negative-face)))
         (tessera-glyph-color t)
         (tessera-glyph-style 'ascii)
         (text (tessera-mu4e-headers--field 'thread-tree context))
         (hover (get-text-property 0 'mouse-face text)))
    (should (eq (get-text-property 0 'face text)
                'tessera-glyph-negative-face))
    (should (equal
             (plist-get (car hover) :foreground)
             (face-attribute 'tessera-glyph-negative-face
                             :foreground nil 'default)))))

(ert-deftest tessera-glyph-thread-overrides-preserve-geometry ()
  (tessera--validate-thread-glyphs
   '((branch :ascii "->") (last :ascii "\\-" :unicode nil)))
  (let ((char-width-table (copy-sequence char-width-table)))
    (dolist (char '(?├ ?└ ?─ ?│))
      (set-char-table-range char-width-table char 2))
    (should (= (string-width "├─") 4))
    (tessera--validate-thread-glyphs nil)
    (tessera--validate-thread-glyphs '((branch :face warning)))
    (should-error
     (tessera--validate-thread-glyphs '((branch :unicode "├─")))))
  (dolist (value '(((branch :ascii ">"))
                   ((last :unicode "..."))
                   ((vertical :unicode "||"))
                   ((branch :hidden t))
                   ((branch :nerd-icons
                            (:function ignore :name "x")))))
    (should-error (tessera--validate-thread-glyphs value))))

(ert-deftest tessera-glyph-ellipsis-preserves-clipped-anchor ()
  (let* ((tessera-entry-ellipsis "..")
         (text
          (propertize "Long thread" 'tessera--overflow-help "Help")))
    (put-text-property 10 11 'tessera-entry-point t text)
    (should (equal (tessera--truncate-string text 5 'head) "..ead"))
    (should (equal (tessera--truncate-string text 5 'tail) "Lon.."))
    (let ((clipped (tessera--clip-thread-content text 4)))
      (should (equal clipped "Lo.."))
      (should (= (tessera-entry-point clipped) 2))
      (should (equal (get-text-property 2 'help-echo clipped)
                     "Help"))))
  (let* ((tessera-entry-ellipsis "中")
         (text (propertize "long" 'tessera--overflow-help "Help"
                           'tessera-entry-point t))
         (clipped (tessera--clip-thread-content text 1)))
    (should (equal clipped "."))
    (should (= (tessera-entry-point clipped) 0)))
  (with-temp-buffer
    (let ((context (make-tessera-entry-context
                    :buffer (current-buffer)
                    :window (selected-window)))
          (text (propertize "long thread"
                            'tessera--overflow-help "Help"
                            'tessera-entry-point t)))
      (cl-letf (((symbol-function 'display-graphic-p)
                 (lambda (&optional _) t))
                ((symbol-function 'frame-char-width)
                 (lambda (&optional _) 10)))
        ;; Column width caps multi-column ellipsis before pixel fit.
        (let ((tessera-entry-ellipsis "..."))
          (cl-letf (((symbol-function 'tessera--entry-pixel-width)
                     (lambda (value _ctx) (* 6 (length value)))))
            (let ((clipped (tessera--clip-thread-content
                            text 2 context)))
              (should
               (equal (substring-no-properties clipped) "l .."))
              (should (equal (get-text-property 1 'display clipped)
                             '(space :width (2)))))))
        ;; Pixel budget trims an oversized ellipsis and keeps anchor.
        (pcase-dolist (`(,ellipsis ,width ,expected ,pad)
                       '((".." 2 " ." 5) ("中" 1 "  " 10)))
          (let ((tessera-entry-ellipsis ellipsis))
            (cl-letf (((symbol-function 'tessera--entry-pixel-width)
                       (lambda (value _ctx)
                         (if (equal (get-text-property
                                     0 'display value)
                                    '(space :width 0))
                             0
                           (* 15 (length value))))))
              (let ((clipped (tessera--clip-thread-content
                              text width context)))
                (should (equal (substring-no-properties clipped)
                               expected))
                (should (equal (get-text-property 0 'display clipped)
                               `(space :width (,pad))))
                (should (= (tessera-entry-point clipped) 1))))))))))

;;;; Change callbacks and adapter lifecycle

(ert-deftest tessera-glyph-callbacks-follow-mode-lifecycle ()
  (tessera-glyph-tests--with-isolated-adapters nil
    (dolist (spec
             '((tessera-gnus-mode
                tessera-gnus--glyphs-changed
                tessera-gnus--installed)
               (tessera-mu4e-mode
                tessera-mu4e--glyphs-changed
                tessera-mu4e--installed)
               (tessera-elfeed-mode
                tessera-elfeed--glyphs-changed
                tessera-elfeed--installed)))
      (unwind-protect
          (progn
            (funcall (nth 0 spec) 1)
            (cl-letf (((symbol-function 'tessera--map-mode-buffers)
                       (lambda (&rest _arguments)
                         (error "Repeated setup"))))
              (funcall (nth 0 spec) 1))
            (should (symbol-value (nth 0 spec)))
            (should (symbol-value (nth 2 spec)))
            (should (= (cl-count (nth 1 spec)
                                 tessera--glyph-change-functions)
                       1)))
        (funcall (nth 0 spec) -1))
      (should-not
       (memq (nth 1 spec) tessera--glyph-change-functions)))))

(ert-deftest tessera-adapter-modes-roll-back-all-buffers ()
  (pcase-dolist
      (`(,backend ,mode ,installed ,major ,hook ,active
                  ,enable ,disable ,glyphs-cb ,months-cb)
       '((gnus tessera-gnus-mode tessera-gnus--installed
               gnus-summary-mode gnus-summary-mode-hook
               tessera-gnus-summary--active
               tessera-gnus--enable-summary
               tessera-gnus-summary--disable
               tessera-gnus--glyphs-changed
               tessera-gnus--months-changed)
         (mu4e tessera-mu4e-mode tessera-mu4e--installed
               mu4e-headers-mode mu4e-headers-mode-hook
               tessera-mu4e-headers--active
               tessera-mu4e--enable-headers
               tessera-mu4e-headers--disable
               tessera-mu4e--glyphs-changed
               tessera-mu4e--months-changed)
         (elfeed tessera-elfeed-mode tessera-elfeed--installed
                 elfeed-search-mode elfeed-search-mode-hook
                 tessera-elfeed-search--active
                 tessera-elfeed--enable-search
                 tessera-elfeed-search--disable
                 tessera-elfeed--glyphs-changed
                 tessera-elfeed--months-changed)))
    (ert-info ((format "Backend: %s" backend))
      (tessera-tests--with-buffers
       ((first " *tessera-mode-1*")
        (second " *tessera-mode-2*"))
       (tessera-glyph-tests--with-isolated-adapters
           (list first second)
         (let (enabled disabled)
           (dolist (buffer (list first second))
             (with-current-buffer buffer
               (setq major-mode major)))
           (cl-letf (((symbol-function enable)
                      (lambda ()
                        (should (default-value mode))
                        (should (memq mode global-minor-modes))
                        (set (make-local-variable active) t)
                        (push (current-buffer) enabled)
                        (when (eq (current-buffer) first)
                          (error "Enable failed"))))
                     ((symbol-function disable)
                      (lambda ()
                        (set (make-local-variable active) nil)
                        (push (current-buffer) disabled))))
             (should (equal (should-error (funcall mode 1)
                                          :type 'error)
                            '(error "Enable failed"))))
           (should-not (default-value mode))
           (should-not (symbol-value mode))
           (should-not (memq mode global-minor-modes))
           (should-not (symbol-value installed))
           (should (= (length enabled) 2))
           (should (= (length disabled) 2))
           (should-not (memq enable (symbol-value hook)))
           (should-not (memq glyphs-cb
                             tessera--glyph-change-functions))
           (should-not (memq months-cb
                             tessera--month-change-functions))
           (dolist (buffer (list first second))
             (with-current-buffer buffer
               (should-not (symbol-value active))))))))))

(ert-deftest tessera-change-callbacks-finish-after-condition ()
  (pcase-dolist
      (`(,hook ,runner)
       '((tessera--glyph-change-functions
          tessera--run-glyph-change-functions)
         (tessera--month-change-functions
          tessera--run-month-change-functions)))
    (dolist (condition '(error quit))
      (let ((visited nil)
            condition-data)
        (cl-letf
            (((symbol-value hook)
              (list
               (lambda (_option)
                 (push 'first visited)
                 (signal condition '("Callback failed")))
               (lambda (_option)
                 (push 'second visited)))))
          (condition-case caught
              (funcall runner nil)
            ((error quit) (setq condition-data caught))))
        (should (equal condition-data
                       (list condition "Callback failed")))
        (should (equal visited '(second first)))))))

(ert-deftest tessera-glyph-require-installs-no-runtime-behavior ()
  (with-temp-buffer
    (let* ((libraries
            '(tessera-gnus-summary tessera-mu4e-headers
                                   tessera-elfeed-search))
           (form
            `(progn
               (setq load-path ',load-path
                     load-prefer-newer ',load-prefer-newer
                     load-no-native t
                     native-comp-jit-compilation nil)
               (require 'cl-lib)
               (require 'tessera)
               (let ((original-hook (symbol-function 'add-hook))
                     (original-advice (symbol-function 'advice-add)))
                 (cl-letf
                     (((symbol-function 'add-hook)
                       (lambda (hook function &rest args)
                         (when
                             (or (string-prefix-p
                                  "tessera-" (symbol-name hook))
                                 (and (symbolp function)
                                      (string-prefix-p
                                       "tessera-"
                                       (symbol-name function))))
                           (error "Hook installed while loading"))
                         (apply original-hook hook function args)))
                      ((symbol-function 'advice-add)
                       (lambda (symbol where function &rest args)
                         (when (and (symbolp function)
                                    (string-prefix-p
                                     "tessera-"
                                     (symbol-name function)))
                           (error "Advice installed while loading"))
                         (apply original-advice
                                symbol where function args))))
                   (mapc #'require
                         '(tessera-gnus tessera-mu4e tessera-elfeed))
                   (dolist (option
                            '(tessera-gnus-summary-glyphs
                              tessera-mu4e-headers-glyphs
                              tessera-elfeed-search-glyphs
                              tessera-x-gnus-body-policy
                              tessera-x-mu4e-subthread-scope
                              tessera-x-elfeed-fetch-linked-content))
                     (when (boundp option)
                       (error "Entry point declared view option: %s"
                              option)))
                   (dolist (library ',libraries)
                     (require library)
                     (let ((option
                            (intern (concat (symbol-name library)
                                            "-glyphs"))))
                       (cl-assert (boundp option))
                       (cl-assert (get option 'standard-value))
                       (cl-assert
                        (assq option (get library 'custom-group)))))))
               (unless (and (null tessera--glyph-change-functions)
                            (= (hash-table-count
                                tessera--entry-backends) 0))
                 (error "Adapter activated while loading"))
               (cl-assert (not (featurep 'gnus-sum)))
               (tessera-gnus-mode 1)
               (cl-assert (not (featurep 'gnus-sum)))
               (tessera-gnus-mode -1)
               (cl-assert (not (featurep 'gnus-sum)))))
           (status
            (call-process
             (expand-file-name invocation-name invocation-directory)
             nil t nil "-Q" "--batch" "--eval"
             (let ((print-length nil)
                   (print-level nil))
               (prin1-to-string form)))))
      (ert-info ((buffer-string))
        (should (zerop status))))))

(provide 'tessera-glyph-tests)
;;; tessera-glyph-tests.el ends here
