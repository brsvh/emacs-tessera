;;; tessera-test-support.el --- Shared test helpers -*- lexical-binding: t; -*-

;;; Commentary:

;; Backend-independent assertions and string inspection helpers.

;;; Code:

(require 'cl-lib)
(require 'ert)

(defvar tessera-tests--font-face-attributes
  '(:family :foundry :width :height :weight :slant)
  "Face attributes that clear `:font' when set.")

(defun tessera-tests--save-face-state (face frame spec)
  "Capture restoration state for FACE on FRAME from attribute SPEC."
  (let* ((frame (or frame (selected-frame)))
         (font (face-attribute face :font frame))
         (attrs
          (cl-loop for tail on spec by #'cddr
                   for attribute = (car tail)
                   append
                   (list attribute
                         (face-attribute face attribute frame))))
         (has-font (plist-member spec :font))
         (has-font-attr
          (cl-loop for tail on spec by #'cddr
                   thereis
                   (memq (car tail)
                         tessera-tests--font-face-attributes))))
    (when (and (plist-member spec :family)
               (not (plist-member spec :foundry)))
      (setq attrs
            (append attrs
                    (list :foundry
                          (face-attribute face :foundry frame)))))
    (if (or has-font
            (eq (cadr (plist-member attrs :fontset)) 'unspecified)
            (and has-font-attr (not (eq font 'unspecified))))
        ;; Emacs cannot reset `:fontset' to `unspecified' or restore
        ;; cleared `:font' snapshots through `set-face-attribute'.
        (list 'reset
              font
              (face-attribute face :fontset frame)
              (cons (cons :distant-foreground
                          (face-attribute
                           face :distant-foreground frame))
                    (face-all-attributes face frame)))
      attrs)))

(defun tessera-tests--apply-face-attributes (face frame attributes)
  "Apply plist ATTRIBUTES to FACE on FRAME directly."
  (let ((target (or (get face 'face-alias) face))
        (frame (or frame (selected-frame))))
    (cl-loop for (attribute value) on attributes by #'cddr
             when (eq attribute :font)
             do (internal-set-lisp-face-attribute
                 target attribute value frame))
    (cl-loop for (attribute value) on attributes by #'cddr
             when (memq attribute '(:family :foundry))
             do (internal-set-lisp-face-attribute
                 target attribute value frame))
    (cl-loop for (attribute value) on attributes by #'cddr
             unless (memq attribute '(:font :family :foundry))
             do (internal-set-lisp-face-attribute
                 target attribute value frame))))

(defun tessera-tests--restore-face-state (face frame state)
  "Restore FACE on FRAME from saved STATE."
  (let ((target (or (get face 'face-alias) face))
        (frame (or frame (selected-frame))))
    (if (eq (car state) 'reset)
        (pcase-let ((`(reset ,font ,fontset ,attributes) state))
          (internal-make-lisp-face target frame)
          (unless (eq font 'unspecified)
            (internal-set-lisp-face-attribute
             target :font font frame))
          (unless (eq fontset 'unspecified)
            (internal-set-lisp-face-attribute
             target :fontset fontset frame))
          (when-let*
              ((restore
                (cl-loop
                 for (attribute . value) in attributes
                 unless (equal
                         (face-attribute target attribute frame)
                         value)
                 nconc (list attribute value))))
            (tessera-tests--apply-face-attributes
             target frame restore)))
      (tessera-tests--apply-face-attributes target frame state))))

(defun tessera-tests--call-with-face-attributes (specs function)
  "Call FUNCTION with temporary face attributes on the selected frame.
SPECS is a list of (FACE ATTRIBUTE VALUE ...) specifications.
Restore each modified attribute afterwards."
  (let* ((frame (selected-frame))
         (saved
          (mapcar
           (lambda (spec)
             (cons (car spec)
                   (tessera-tests--save-face-state
                    (car spec) frame (cdr spec))))
           specs)))
    (unwind-protect
        (progn
          (dolist (spec specs)
            (apply #'set-face-attribute (car spec) frame (cdr spec)))
          (funcall function))
      (dolist (entry (nreverse saved))
        (tessera-tests--restore-face-state
         (car entry) frame (cdr entry))))))

(defmacro tessera-tests--with-face-attributes (specs &rest body)
  "Run BODY with temporary face attributes on the selected frame.
SPECS is a list of (FACE ATTRIBUTE VALUE ...) specifications."
  (declare (indent 1) (debug (form body)))
  `(tessera-tests--call-with-face-attributes
    ,specs (lambda () ,@body)))

(defun tessera-tests--check-emphasis-fontsets (read unread)
  "Check READ and UNREAD faces against standard emphasis fontsets.
Use font families to check the same precedence on text terminals."
  (let* ((frame (selected-frame))
         (graphic (display-graphic-p frame))
         (attribute (if graphic :fontset :family))
         (specs
          (mapcar
           (lambda (spec)
             (let ((face (car spec))
                   (name (cdr spec)))
               (list face attribute
                     (if graphic
                         (let ((fontset (concat "fontset-" name)))
                           (or (query-fontset fontset)
                               (create-fontset-from-fontset-spec
                                (concat "-*-*-*-*-*-*-*-*-*-*-*-*-"
                                        fontset))))
                       name))))
           '((italic . "tesseratestitalic")
             (bold-italic . "tesseratestbolditalic")))))
    (tessera-tests--with-face-attributes specs
      (should-not
       (equal (face-attribute 'italic attribute frame t)
              (face-attribute 'bold-italic attribute frame t)))
      (dolist (entry (list (cons 'italic read)
                           (cons 'bold-italic unread)))
        (dolist (face (cdr entry))
          (should
           (equal (face-attribute face attribute frame t)
                  (face-attribute
                   (car entry) attribute frame t))))))))

(defun tessera-tests--pixel-width (text &optional face)
  "Measure TEXT with buffer font remapping and optional base FACE."
  (let ((remapping face-remapping-alist))
    (with-temp-buffer
      (setq-local face-remapping-alist remapping)
      (insert text)
      (when face
        (add-face-text-property (point-min) (point-max) face t))
      (car (buffer-text-pixel-size nil nil t)))))

(defun tessera-tests--face-has-p (face target)
  "Return non-nil when FACE specification includes TARGET."
  (memq target (flatten-tree face)))

(defmacro tessera-tests--with-mode-buffers (buffers-form &rest body)
  "Run BODY with `tessera--map-mode-buffers' scoped to BUFFERS-FORM."
  (declare (indent 1) (debug (form body)))
  (let ((map-buffers (make-symbol "map-buffers")))
    `(let ((,map-buffers
            (symbol-function 'tessera--map-mode-buffers)))
       (cl-letf (((symbol-function 'tessera--map-mode-buffers)
                  (lambda (mode function)
                    (cl-letf (((symbol-function 'buffer-list)
                               (lambda (&optional _frame)
                                 ,buffers-form)))
                      (funcall ,map-buffers mode function)))))
         ,@body))))

(defmacro tessera-tests--with-buffers (bindings &rest body)
  "Run BODY with buffers bound by BINDINGS, killing live ones after.
Each entry in BINDINGS is a symbol VAR or a pair (VAR NAME)."
  (declare (indent 1) (debug (sexp body)))
  (let ((specs
         (mapcar (lambda (binding)
                   (if (consp binding)
                       binding
                     (list binding
                           (format " *tessera-%s*" binding))))
                 bindings)))
    `(let ,(mapcar #'car specs)
       (unwind-protect
           (progn
             ,@(mapcar (lambda (spec)
                         `(setq ,(car spec)
                                (generate-new-buffer ,(cadr spec))))
                       specs)
             ,@body)
         ,@(mapcar (lambda (spec)
                     `(when (buffer-live-p ,(car spec))
                        (kill-buffer ,(car spec))))
                   specs)))))

(defun tessera-tests--property-position
    (property value &optional object start end)
  "Return first position where PROPERTY equals VALUE in OBJECT.
When OBJECT is nil, search the current buffer.  START and END bound
the search."
  (let ((from (or start (if object 0 (point-min))))
        (limit (or end (if object (length object) (point-max)))))
    (cl-loop for position from from below limit
             when (equal (get-text-property position property object)
                         value)
             return position)))

(defun tessera-tests--click-month (key &optional count window)
  "Dispatch a Mouse-1 click on the month heading for KEY.
COUNT, when non-nil, is the native repeated-click count.  WINDOW
defaults to the selected window."
  (let ((window (or window (selected-window)))
        position)
    (with-current-buffer (window-buffer window)
      (dolist (overlay (overlays-in (point-min) (point-max)))
        (when (and (eq (overlay-get overlay 'tessera-month-overlay)
                       'header)
                   (memq (overlay-get overlay 'window)
                         (list nil window)))
          (let* ((text (overlay-get overlay 'before-string))
                 (index (tessera-tests--property-position
                         'tessera-month-key key text)))
            (when index
              (setq position
                    (list window (overlay-start overlay) '(0 . 0) 0
                          (cons text index))))))))
    (unless position (error "Missing month heading: %S" key))
    (let* ((press (pcase count
                    (2 'double-down-mouse-1)
                    (3 'triple-down-mouse-1)
                    (_ 'down-mouse-1)))
           (release (pcase count
                      (2 'double-mouse-1)
                      (3 'triple-mouse-1)
                      (_ 'mouse-1)))
           (unread-command-events
            (list (cons t (list release position)))))
      ;; Emacs falls back to the single-press binding for repeats,
      ;; retaining the repeated event's original modifiers.
      (funcall (key-binding [down-mouse-1] nil t position)
               (list press position))
      (when unread-command-events
        (error "Month click did not consume its release")))))

(defun tessera-tests--check-redraw-positions (property function)
  "Check that FUNCTION preserves positions identified by PROPERTY.
Use current point and mark, with another window on the last row."
  (save-window-excursion
    (switch-to-buffer (current-buffer))
    (delete-other-windows)
    (let ((other (split-window-below))
          (active mark-active)
          (deactivate deactivate-mark))
      (set-window-buffer other (current-buffer))
      (set-window-point
       other (save-excursion
               (save-restriction
                 (widen)
                 (goto-char (point-max))
                 (forward-line -1)
                 (forward-char 10)
                 (point))))
      (cl-labels
          ((position (where)
             (when where
               (save-excursion
                 (save-restriction
                   (widen)
                   (goto-char where)
                   (list (get-text-property (point) property)
                         (- (point) (line-beginning-position)))))))
           (restriction ()
             (when (buffer-narrowed-p)
               (list (position (point-min))
                     (position (point-max))))))
        (let ((bounds (restriction))
              (point (position (point)))
              (mark (position (mark t)))
              (window (position (window-point other))))
          (funcall function)
          ;; Native redraws can install a delayed window-point reset.
          (dolist (win (list other (selected-window)))
            (run-hook-with-args 'pre-redisplay-functions win))
          (should (equal point (position (point))))
          (should (equal mark (position (mark t))))
          (should (eq active mark-active))
          (should (eq deactivate deactivate-mark))
          (should (equal bounds (restriction)))
          (should (equal window
                         (position (window-point other)))))))))

(provide 'tessera-test-support)
;;; tessera-test-support.el ends here
