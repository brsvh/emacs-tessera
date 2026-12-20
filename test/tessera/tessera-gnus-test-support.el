;;; tessera-gnus-test-support.el --- Gnus test setup -*- lexical-binding: t; -*-

;;; Commentary:

;; Native summary rows shared by rendering and face regressions.

;;; Code:

(require 'cl-lib)
(require 'gnus-sum)
(require 'tessera-gnus-summary)

(defun tessera-tests--gnus-rows (&optional levels)
  "Insert native article rows with optional LEVELS and mixed marks."
  (setq-local gnus-newsgroup-data nil
              gnus-newsgroup-data-reverse nil)
  (cl-loop
   for id from 1
   for level in (or levels '(0 1 2 1 0))
   for mark = (if (memq id '(1 3 5)) gnus-unread-mark gnus-read-mark)
   do
   (let* ((header (make-full-mail-header
                   id (format "Subject %d" id) "Author"
                   "Tue, 8 Sep 2026 12:00:00 +0800"
                   (format "<thread-%d@test.invalid>" id)))
          (start (point))
          (metadata (list :marks
                          (string mark gnus-no-mark
                                  gnus-no-mark gnus-no-mark)
                          :author "Author")))
     (insert (plist-get metadata :marks) "Author\n")
     (add-text-properties
      start (point) (list 'gnus-number id
                          'tessera-gnus-summary-entry
                          (cons header metadata)))
     (push (gnus-data-make id mark (1+ start) header level)
           gnus-newsgroup-data)))
  (setq gnus-newsgroup-data (nreverse gnus-newsgroup-data))
  (goto-char (point-min)))

(defun tessera-gnus-tests--replace-mark (character)
  "Replace the mark character at point with CHARACTER.
Preserve existing text properties and support multibyte marks."
  (save-excursion
    (let ((properties (text-properties-at (point))))
      (delete-char 1)
      (insert (apply #'propertize (char-to-string character)
                     properties)))))

(defmacro tessera-gnus-tests--with-fold-tracking (&rest body)
  "Run BODY with Gnus fold advice enabled, restoring prior state."
  (declare (indent 0) (debug t))
  (let ((tracked (make-symbol "tracked")))
    `(let ((,tracked
            (advice-member-p
             #'tessera-gnus-summary--fold-changed
             'gnus-summary-hide-thread)))
       (unwind-protect
           (progn
             (tessera-gnus-summary--track-folds t)
             ,@body)
         (tessera-gnus-summary--track-folds ,tracked)))))

(defmacro tessera-gnus-tests--with-navigation (&rest body)
  "Run BODY with Gnus navigation advice enabled, restoring state."
  (declare (indent 0) (debug t))
  (let ((tracked (make-symbol "tracked")))
    `(let ((,tracked
            (advice-member-p
             #'tessera-gnus-summary--horizontal-recenter
             'gnus-horizontal-recenter)))
       (unwind-protect
           (progn
             (tessera-gnus-summary--navigation t)
             ,@body)
         (tessera-gnus-summary--navigation ,tracked)))))

(provide 'tessera-gnus-test-support)
;;; tessera-gnus-test-support.el ends here
