;;; tessera-gnus-face-tests.el --- Gnus face composition -*- lexical-binding: t; -*-

;;; Commentary:

;; Verify native rules and role composition.

;;; Code:

(require 'ert)
(require 'tessera-gnus-summary)
(require 'tessera-gnus-test-support)
(require 'tessera-test-support)

(ert-deftest tessera-gnus-faces-inherit-emphasis-fontsets ()
  (tessera-tests--check-emphasis-fontsets
   '(tessera-gnus-summary-read-author-face)
   '(tessera-gnus-summary-unread-author-face
     tessera-gnus-summary-header-line-group-face)))

;;;; Native face selection

(ert-deftest tessera-gnus-faces-use-native-rules-and-thresholds ()
  (let ((header (make-full-mail-header 1))
        (marks (string gnus-unread-mark ?\s ?\s ?\s))
        (gnus-summary-highlight
         (eval (car (get 'gnus-summary-highlight 'standard-value))
               t))
        (gnus-summary-default-score 0)
        (gnus-summary-default-high-score 10)
        (gnus-summary-default-low-score -10)
        (gnus-summary-use-undownloaded-faces t)
        (gnus-newsgroup-undownloaded '(1))
        (gnus-newsgroup-cached nil)
        (gnus-newsgroup-scored '((1 . 20))))
    (should (eq (tessera-gnus-summary--native-face header marks)
                'gnus-summary-high-undownloaded))
    (setq gnus-newsgroup-cached '(1))
    (should (eq (tessera-gnus-summary--native-face header marks)
                'gnus-summary-high-unread))
    (setq gnus-newsgroup-scored '((1 . -20)))
    (should (eq (tessera-gnus-summary--native-face header marks)
                'gnus-summary-low-unread))
    (setq marks (string gnus-ticked-mark ?\s ?\s ?\s))
    (should (eq (tessera-gnus-summary--native-face header marks)
                'gnus-summary-low-ticked))
    (let ((gnus-summary-highlight '((t . warning))))
      (should (eq (tessera-gnus-summary--native-face header marks)
                  'warning)))))

(ert-deftest tessera-gnus-face-index-preserves-native-rules ()
  (let ((gnus-summary-highlight
         (eval (car (get 'gnus-summary-highlight 'standard-value))
               t))
        (gnus-summary-default-score 0)
        (gnus-summary-default-high-score 10)
        (gnus-summary-default-low-score -10)
        (gnus-newsgroup-scored '((1 . 20) (1 . -20) (2 . -20)
                                 (3) (3 . 20) (4 . 0)))
        (gnus-newsgroup-undownloaded '(1 2 3 2 4))
        (gnus-newsgroup-cached '(2 5)))
    (dolist (enabled '(nil t))
      (let* ((gnus-summary-use-undownloaded-faces enabled)
             (index (tessera-gnus-summary--face-index)))
        (dotimes (number 6)
          (dolist (mark (list gnus-unread-mark gnus-read-mark
                              gnus-ticked-mark))
            (let ((header (make-full-mail-header number))
                  (marks (string mark ?\s ?\s ?\s)))
              (should (equal
                       (tessera-gnus-summary--native-face
                        header marks)
                       (tessera-gnus-summary--native-face
                        header marks index))))))))))

;;;; Article and thread state

(ert-deftest tessera-gnus-faces-keep-state-on-thread-children ()
  (let* ((header (make-full-mail-header
                  1 "Subject" "Author" "Date" "<id@test>"))
         (context (make-tessera-entry-context
                   :object header
                   :thread (make-tessera-thread-context :first nil)
                   :metadata
                   (list :author "Author"
                         :marks (string gnus-unread-mark ?\s ?\s ?\s)
                         :native-face 'gnus-summary-low-ticked)))
         (text (tessera-gnus-summary--author context))
         (face (get-text-property 0 'face text)))
    (should (eq (car face) 'bold-italic))
    (should (member '(:extend nil) face))
    (should (memq 'gnus-summary-low-ticked face))
    (should (memq 'tessera-gnus-summary-author-face face))))

(ert-deftest tessera-gnus-faces-thread-subject-tracks-all-unread ()
  (let* ((header (make-full-mail-header 1 "Subject" "Author"))
         (node (make-tessera-thread-context :first t :unread 1))
         (context (make-tessera-entry-context
                   :object header
                   :thread node
                   :metadata
                   (list :author "Author"
                         :marks (string gnus-read-mark ?\s ?\s ?\s)
                         :native-face 'gnus-summary-high-read))))
    ;; A read root can represent a thread with unread replies.
    (let ((unread-subject (tessera-gnus-summary--subject context)))
      (should (eq (get-text-property 0 'face unread-subject)
                  'tessera-gnus-summary-thread-unread-subject-face))
      (should-not (get-text-property 0 'mouse-face unread-subject)))
    (should (memq 'gnus-summary-high-read
                  (get-text-property
                   0 'face (tessera-gnus-summary--author context))))
    (setf (tessera-thread-context-unread node) 0)
    (let ((read-subject (tessera-gnus-summary--subject context)))
      (should (eq (get-text-property 0 'face read-subject)
                  'tessera-gnus-summary-thread-subject-face))
      (should-not (get-text-property 0 'mouse-face read-subject)))
    (dolist (face '(tessera-gnus-summary-thread-subject-face
                    tessera-gnus-summary-thread-unread-subject-face))
      (should (eq (face-attribute face :weight nil t) 'bold)))))

(ert-deftest tessera-gnus-faces-thread-unread-count-keeps-bold ()
  (let ((face 'tessera-gnus-summary-thread-unread-count-face)
        (frame (selected-frame)))
    (should (equal (face-attribute face :inherit frame)
                   '(bold gnus-summary-normal-unread)))
    (tessera-tests--with-face-attributes
     '((bold :foreground unspecified :weight bold)
       (gnus-summary-normal-unread :weight normal
                                   :foreground "green"))
     (should (eq (face-attribute face :weight frame t) 'bold))
     (should (equal (face-attribute face :foreground frame t)
                    "green")))))

(ert-deftest tessera-gnus-faces-special-states-and-unread-authors ()
  (dolist (spec '((status-spam . tessera-glyph-negative-face)
                  (status-expirable . tessera-glyph-warning-face)))
    (should
     (eq (tessera-glyph-face
          (tessera-glyph-resolve
           (car spec) tessera-gnus-summary--glyph-defaults nil "?"))
         (cdr spec))))
  (let* ((header (make-full-mail-header 1 "Subject" "Author"))
         (context (make-tessera-entry-context :object header))
         marks)
    ;; Check every status using the same unread rule as thread counts.
    (dolist (spec (cddr (assq 'status tessera-gnus-summary--states)))
      (setq marks (string (symbol-value (cadr spec)) ?\s ?\s ?\s))
      (setf (tessera-entry-context-metadata context)
            (list :author "Author"
                  :marks marks
                  :native-face 'gnus-summary-normal-read))
      (dolist (node (list nil
                          (make-tessera-thread-context :first t)
                          (make-tessera-thread-context :first nil)))
        (setf (tessera-entry-context-thread context) node)
        (let* ((face (get-text-property
                      0 'face (tessera-gnus-summary--author context)))
               (special
                (pcase (car spec)
                  ('spam 'tessera-gnus-summary-spam-face)
                  ('expirable 'tessera-gnus-summary-expirable-face))))
          (when node
            (should (eq (car face)
                        (if (gnus-read-mark-p (aref marks 0))
                            'italic 'bold-italic))))
          (unless node
            (let* ((subject-text
                    (tessera-gnus-summary--subject context))
                   (subject (get-text-property 0 'face subject-text)))
              (should-not (get-text-property
                           0 'mouse-face subject-text))
              (should (eq (eq (car subject) 'bold)
                          (not (gnus-read-mark-p (aref marks 0)))))
              (let* ((read (gnus-read-mark-p (aref marks 0)))
                     (role
                      (if read
                          'tessera-gnus-summary-read-author-face
                        'tessera-gnus-summary-unread-author-face)))
                (should (equal face (list role)))
                (should (eq (face-attribute role :weight nil t)
                            (if read 'normal 'bold)))
                (should
                 (equal (face-attribute role :inherit)
                        (if read '(italic gnus-summary-normal-read)
                          '(bold-italic
                            gnus-summary-normal-unread)))))))
          (when special
            (if node (should (memq special face))
              (should-not (memq special face)))))))))

(ert-deftest tessera-gnus-faces-dates-follow-article-unread-state ()
  (dolist (read '(t nil))
    (let ((face (if read 'tessera-gnus-summary-date-face
                  'tessera-gnus-summary-unread-date-face)))
      (should (equal (face-attribute face :inherit)
                     (if read 'gnus-summary-normal-read
                       '(bold gnus-summary-normal-unread))))
      (should (eq (face-attribute face :weight nil t)
                  (if read 'normal 'bold)))))
  (let* ((header (make-full-mail-header
                  1 "Subject" "Author" "17 Feb 2025 00:00:00 +0000"))
         (context (make-tessera-entry-context :object header))
         marks)
    (dolist (spec (cddr (assq 'status tessera-gnus-summary--states)))
      (setq marks (string (symbol-value (cadr spec)) ?\s ?\s ?\s))
      (setf (tessera-entry-context-metadata context)
            (list :marks marks))
      (dolist (node (list nil
                          (make-tessera-thread-context
                           :first t
                           :unread 1)
                          (make-tessera-thread-context
                           :first nil
                           :unread 0)))
        (setf (tessera-entry-context-thread context) node)
        (let* ((read (gnus-read-mark-p (aref marks 0)))
               (face (get-text-property
                      0 'face (tessera-gnus-summary--date context))))
          (should (eq face
                      (if read 'tessera-gnus-summary-date-face
                        'tessera-gnus-summary-unread-date-face))))))))

;;;; Face synchronization

(ert-deftest tessera-gnus-batch-faces-follow-native-list-changes ()
  (let ((tessera--entry-backends
         (copy-hash-table tessera--entry-backends))
        (gnus-show-threads t)
        (tessera-entry-layout 'two-line)
        (tessera-glyph-style 'ascii)
        (gnus-summary-highlight
         (eval (car (get 'gnus-summary-highlight 'standard-value))
               t))
        (gnus-summary-default-score 0)
        (gnus-summary-default-high-score 10)
        (gnus-summary-default-low-score -10)
        (gnus-summary-use-undownloaded-faces t)
        (gnus-newsgroup-scored (list (cons 1 20)))
        (gnus-newsgroup-undownloaded '(1))
        (gnus-newsgroup-cached nil))
    (tessera-gnus-summary--register)
    (with-temp-buffer
      (tessera-tests--gnus-rows)
      (tessera-gnus-summary--sync-buffer t)
      (should (eq (plist-get
                   (cdr (get-text-property
                         (point-min) 'tessera-gnus-summary-entry))
                   :native-face)
                  'gnus-summary-high-undownloaded))
      (setcdr (car gnus-newsgroup-scored) -20)
      (setq gnus-newsgroup-cached '(1))
      (let ((native-face
             (symbol-function 'tessera-gnus-summary--native-face))
            (calls (make-hash-table))
            index-seen)
        (cl-letf (((symbol-function
                    'tessera-gnus-summary--native-face)
                   (lambda (header marks &optional index)
                     (should index)
                     (if index-seen
                         (should (eq index index-seen))
                       (setq index-seen index))
                     (cl-incf (gethash (mail-header-number header)
                                       calls 0))
                     (funcall native-face header marks index))))
          (tessera-gnus-summary--sync-buffer))
        ;; User highlight rules run once even when a row is redrawn.
        (dotimes (index 5)
          (should (= (gethash (1+ index) calls) 1))))
      (should (eq (plist-get
                   (cdr (get-text-property
                         (point-min) 'tessera-gnus-summary-entry))
                   :native-face)
                  'gnus-summary-low-unread))
      (setcdr (car gnus-newsgroup-scored) 20)
      (tessera-gnus-summary--sync-buffer)
      (should (eq (plist-get
                   (cdr (get-text-property
                         (point-min) 'tessera-gnus-summary-entry))
                   :native-face)
                  'gnus-summary-high-unread)))))

(provide 'tessera-gnus-face-tests)
;;; tessera-gnus-face-tests.el ends here
