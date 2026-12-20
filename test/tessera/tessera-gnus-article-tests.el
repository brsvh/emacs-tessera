;;; tessera-gnus-article-tests.el --- MIME observations -*- lexical-binding: t; -*-

;;; Commentary:

;; Inspect native MIME handles without fetching or security actions.

;;; Code:

(require 'ert)
(require 'gnus-art)
(require 'mm-archive)
(require 'mm-decode)
(require 'tessera-gnus-article)
(require 'tessera-gnus-test-support)
(require 'tessera-test-support)

(defmacro tessera-gnus-article-tests--with-tracking
    (buffers-form &rest body)
  "Run BODY with isolated article content tracking state.
BUFFERS-FORM evaluates to buffers visible to
`tessera--map-mode-buffers'."
  (declare (indent 1) (debug (form body)))
  (let ((tracked (make-symbol "tracked")))
    `(let ((,tracked
            (advice-member-p
             #'tessera-gnus-article--remember-disposition
             'mm-dissect-multipart))
           (gnus-article-prepare-hook nil)
           (gnus-part-display-hook nil))
       (tessera-tests--with-mode-buffers
        ,buffers-form
        (unwind-protect
            (progn ,@body)
          (tessera-gnus-article--track-content ,tracked))))))

(define-derived-mode tessera-gnus-article-tests--view-mode
  gnus-article-mode "View"
  "Derived mode simulating a non-Gnus viewer such as `mu4e-view'.")

(defun tessera-gnus-article-tests--notify-attachment (summary)
  "Simulate a prepared article with an attachment for SUMMARY."
  (with-temp-buffer
    (let ((gnus-article-mode-hook nil)
          (gnus-format-specs (copy-tree gnus-format-specs)))
      (gnus-article-mode))
    (setq-local gnus-article-current-summary summary)
    (setq-local gnus-article-mime-handles
                (mm-make-handle
                 (current-buffer) '("application/pdf")
                 nil nil '("attachment")))
    (tessera-gnus-article--updated)))

;;;; MIME observations

(ert-deftest
    tessera-gnus-article-opaque-content-retains-outer-signature ()
  (with-temp-buffer
    (let* ((payload (mm-make-handle
                     (current-buffer) '("application/octet-stream")
                     nil nil '("attachment" (filename . "data.gpg"))))
           (cipher (list "multipart/encrypted" payload))
           (signed (list "multipart/signed" cipher))
           (data (tessera-gnus-article--mime-content signed)))
      (should (eq (plist-get data :attachment) 'unknown))
      (should (eq (plist-get data :signature) 'present))
      (should (eq (plist-get data :encryption) 'present)))))

(ert-deftest tessera-gnus-article-all-content-properties-coexist ()
  (with-temp-buffer
    (let* ((attachment
            (mm-make-handle (current-buffer) '("application/pdf")
                            nil nil '("attachment")))
           (signed (list "multipart/signed" attachment))
           (cipher (list (propertize "multipart/encrypted"
                                     'gnus-info "OK") signed))
           (data (tessera-gnus-article--mime-content cipher)))
      (should (eq (plist-get data :attachment) 'present))
      (should (eq (plist-get data :signature) 'present))
      (should (eq (plist-get data :encryption) 'processed)))))

(ert-deftest
    tessera-gnus-article-does-not-infer-signature-trust-from-text ()
  (let* ((handle (list (propertize "multipart/signed"
                                   'gnus-info "BAD signature")))
         (data (tessera-gnus-article--mime-content handle)))
    (should (eq (plist-get data :signature) 'processed))
    (should (equal (plist-get data :signature-details)
                   '("BAD signature")))))

(ert-deftest tessera-gnus-article-native-error-takes-precedence ()
  (let ((handles
         (list "multipart/mixed"
               (list (propertize "multipart/signed" 'gnus-info "OK"))
               (list (propertize "multipart/signed"
                                 'sec-error t 'gnus-info "Failed")))))
    (should (eq (plist-get (tessera-gnus-article--mime-content
                            handles)
                           :signature) 'error))))

(ert-deftest tessera-gnus-article-reads-native-mime-handles ()
  (let ((mm-verify-option 'never)
        (mm-decrypt-option 'never)
        handles)
    (unwind-protect
        (with-temp-buffer
          (insert
           "MIME-Version: 1.0\n"
           "Content-Type: multipart/mixed; boundary=x\n\n"
           "--x\nContent-Type: text/plain\n\nBody\n"
           "--x\nContent-Type: application/pdf\n"
           "Content-Disposition: attachment; filename=report.pdf\n\n"
           "Fixture PDF bytes\n--x--\n")
          (setq handles (mm-dissect-buffer t))
          (let ((data (tessera-gnus-article--mime-content handles)))
            (should (eq (plist-get data :attachment) 'present))
            (should-not (plist-get data :signature))
            (should-not (plist-get data :encryption))))
      (when handles (mm-destroy-parts handles)))))

(ert-deftest tessera-gnus-article-observes-text-dispositions ()
  (let ((mm-verify-option 'never)
        (mm-decrypt-option 'never))
    (dolist (type '("plain" "html"))
      (pcase-dolist
          (`(,disposition ,expected)
           '((nil nil)
             ("inline" nil)
             ("inline; filename=body.txt" nil)
             ("attachment" present)
             ("x-review" present)
             ("X-Review; filename=body.txt" present)))
        (let (handles)
          (unwind-protect
              (with-temp-buffer
                (insert "Content-Type: text/" type "\n")
                (when disposition
                  (insert "Content-Disposition: " disposition "\n"))
                (insert "\nBody\n")
                (setq handles (mm-dissect-buffer t))
                (should
                 (eq (plist-get (tessera-gnus-article--mime-content
                                 handles)
                                :attachment)
                     expected)))
            (when handles (mm-destroy-parts handles))))))))

(ert-deftest tessera-gnus-article-keeps-multipart-attachments ()
  (let ((mm-verify-option 'never)
        (mm-decrypt-option 'never)
        (mm-archive-decoders nil)
        (mm-content-id-alist nil))
    (tessera-gnus-article-tests--with-tracking nil
      (tessera-gnus-article--track-content t)
      (dolist (type '("mixed" "alternative"))
        (dolist (nested '(nil t))
          (dolist (spec '(("attachment; filename=part.mime" present)
                          ("attachment" present)
                          ("x-review" present)
                          ("X-Review; filename=part.mime" present)
                          ("inline; filename=part.mime" nil t)
                          (nil present t)
                          (nil nil)))
            (let (handles)
              (unwind-protect
                  (with-temp-buffer
                    (insert "MIME-Version: 1.0\n")
                    (when nested
                      (insert
                       "Content-Type: multipart/mixed; boundary=o\n"
                       "\n--o\nContent-Type: text/plain\n\nBody\n"
                       "--o\n"))
                    (insert "Content-Type: multipart/" type
                            "; boundary=i")
                    (when (nth 2 spec) (insert "; name=part.mime"))
                    (insert "\n")
                    (when (car spec)
                      (insert "Content-Disposition: " (car spec)
                              "\n"))
                    (insert "\n--i\nContent-Type: text/plain\n\n"
                            "Container body\n--i--\n")
                    (when nested (insert "--o--\n"))
                    (setq handles (mm-dissect-buffer t))
                    (let* ((header (make-full-mail-header
                                    1 "Multipart" "Author"))
                           (context (make-tessera-entry-context
                                     :object header)))
                      (tessera-gnus-summary--observe-content
                       header handles)
                      (should
                       (eq (tessera-gnus-summary--content-state
                            :attachment context)
                           (cadr spec)))))
                (when handles (mm-destroy-parts handles))))))))))

(ert-deftest tessera-gnus-article-handles-opaque-signed-data ()
  (let ((mm-verify-option 'never)
        (mm-decrypt-option 'never)
        (message
         (concat
          "MIME-Version: 1.0\n"
          "Content-Type: application/pkcs7-mime;"
          " smime-type=signed-data; name=\"smime.p7m\"\n"
          "Content-Disposition: attachment;"
          " filename=\"smime.p7m\"\n"
          "Content-Transfer-Encoding: base64\n\n"
          "AAAA\n")))
    (pcase-dolist
        (`(,unpack ,attachment ,signature ,encryption)
         (list
          (list (lambda (_handle &optional _from) nil)
                'unknown 'present 'unknown)
          (list (lambda (_handle &optional _from)
                  (mm-sec-error 'gnus-info "Failed")
                  nil)
                'unknown 'error 'unknown)
          (list (lambda (_handle &optional _from)
                  (mm-sec-status 'gnus-info "OK")
                  (insert "Content-Type: text/plain\n\nBody\n")
                  t)
                nil 'processed nil)
          (list (lambda (_handle &optional _from)
                  (mm-sec-status 'gnus-info "OK")
                  (insert
                   "MIME-Version: 1.0\n"
                   "Content-Type: multipart/mixed; boundary=x\n\n"
                   "--x\nContent-Type: text/plain\n\nBody\n"
                   "--x\nContent-Type: application/pdf\n"
                   "Content-Disposition: attachment;"
                   " filename=report.pdf\n\n"
                   "PDF\n--x--\n")
                  t)
                'present 'processed nil)))
      (let (handles)
        (unwind-protect
            (cl-letf (((symbol-function 'mm-view-pkcs7) unpack))
              (with-temp-buffer
                (insert message)
                (setq handles (mm-dissect-buffer t))
                (let ((data (tessera-gnus-article--mime-content
                             handles)))
                  (should (eq (plist-get data :attachment)
                              attachment))
                  (should (eq (plist-get data :signature)
                              signature))
                  (should (eq (plist-get data :encryption)
                              encryption)))))
          (when handles (mm-destroy-parts handles)))))))

;;;; Observation lifecycle

(ert-deftest
    tessera-gnus-article-tracks-disposition-only-when-enabled ()
  (let ((function #'tessera-gnus-article--remember-disposition))
    (tessera-gnus-article-tests--with-tracking nil
      (tessera-gnus-article--track-content nil)
      (should-not (advice-member-p function 'mm-dissect-multipart))
      (tessera-gnus-article--track-content t)
      (should (advice-member-p function 'mm-dissect-multipart))
      (tessera-gnus-article--track-content nil)
      (should-not
       (advice-member-p function 'mm-dissect-multipart)))))

;;;; Summary synchronization

(ert-deftest tessera-gnus-article-update-preserves-summary-point ()
  (with-temp-buffer
    (let ((gnus-show-threads t)
          (tessera-gnus-summary--active t)
          (tessera-glyph-style 'ascii))
      (tessera-gnus-summary--register)
      (tessera-tests--gnus-rows)
      (tessera-gnus-summary--sync-buffer)
      (setq-local gnus-current-headers
                  (gnus-data-header (gnus-data-find 1)))
      (let ((summary (current-buffer)))
        (dolist (target '((1 nil) (3 nil) (1 10)))
          (setq tessera-gnus-summary--content-cache nil)
          (gnus-summary-goto-subject (car target))
          (when (cadr target)
            (goto-char (+ (line-beginning-position) (cadr target))))
          (tessera-gnus-article-tests--notify-attachment summary)
          (should (= (gnus-summary-article-number) (car target)))
          (if (cadr target)
              (should (= (- (point) (line-beginning-position))
                         (cadr target)))
            (should (= (point) (tessera-entry-point)))))))))

(ert-deftest tessera-gnus-article-updates-outside-summary-narrowing ()
  (with-temp-buffer
    (let ((gnus-show-threads t)
          (tessera-gnus-summary--active t)
          (tessera-glyph-style 'ascii))
      (tessera-gnus-summary--register)
      (tessera-tests--gnus-rows)
      (tessera-gnus-summary--sync-buffer)
      (setq-local gnus-current-headers
                  (gnus-data-header (gnus-data-find 1)))
      (forward-line 2)
      (narrow-to-region (line-beginning-position)
                        (line-beginning-position 2))
      (let ((summary (current-buffer))
            (visible (buffer-string)))
        (tessera-gnus-article-tests--notify-attachment summary)
        (should (buffer-narrowed-p))
        (should (equal (buffer-string) visible))
        (should (= (point) (point-min)))
        (should (= (gnus-summary-article-number) 3))
        (save-restriction
          (widen)
          (goto-char (point-min))
          (let* ((entry (get-text-property
                         (point) 'tessera-gnus-summary-entry))
                 (content (plist-get (cdr entry) :content)))
            (should (eq (plist-get content :attachment)
                        'present))))))))

(ert-deftest tessera-gnus-article-updates-folded-month-layout ()
  (with-temp-buffer
    (let ((gnus-show-threads nil)
          (tessera-gnus-summary--active t)
          (tessera--month-enabled t)
          (tessera-glyph-style 'ascii))
      (tessera-gnus-summary--register)
      (tessera-tests--gnus-rows '(0 0))
      (setf (mail-header-date
             (gnus-data-header (gnus-data-find 2)))
            "Sat, 8 Aug 2026 12:00:00 +0800")
      (tessera-gnus-summary--sync-buffer t)
      (setq-local gnus-current-headers
                  (gnus-data-header (gnus-data-find 1)))
      (gnus-summary-goto-subject 2)
      (tessera--month-toggle '(2026 9))
      (tessera-gnus-article-tests--notify-attachment (current-buffer))
      (should (= (gnus-summary-article-number) 2))
      (should (= (point) (tessera-entry-point)))
      (should (gethash '(2026 9) tessera--month-folds))
      (should
       (equal (mapcar #'tessera--month-group-start
                      tessera--month-groups)
              (mapcar #'tessera--month-entry-start
                      (tessera--month-scan-entries))))
      (tessera--month-toggle '(2026 9))
      (dolist (entry (tessera--month-scan-entries))
        (should
         (tessera-entry-layout-applied-p
          (tessera--month-entry-start entry)))))))

(ert-deftest tessera-gnus-article-coalesces-native-content-events ()
  (with-temp-buffer
    (let ((summary (current-buffer))
          (calls 0)
          (original
           (symbol-function 'tessera-gnus-article--mime-content)))
      (setq-local tessera-gnus-summary--active t)
      (setq-local gnus-current-headers
                  (make-full-mail-header 1 "Test" "Author"))
      (with-temp-buffer
        (let ((gnus-article-mode-hook nil)
              (gnus-format-specs (copy-tree gnus-format-specs)))
          (gnus-article-mode))
        (setq-local gnus-article-current-summary summary)
        (setq-local gnus-article-mime-handles
                    (list (copy-sequence "multipart/signed")))
        (let ((article (current-buffer)))
          (tessera-gnus-article-tests--with-tracking (list article)
            (tessera-gnus-article--track-content t)
            (cl-letf (((symbol-function
                        'tessera-gnus-article--mime-content)
                       (lambda (handles)
                         (cl-incf calls)
                         (funcall original handles))))
              (run-hooks 'gnus-article-prepare-hook)
              (should (= calls 1))
              (dotimes (_ 10) (run-hooks 'post-command-hook))
              (should (= calls 1))
              ;; Metadata changes retain the same native handle.
              (put-text-property 0 1 'gnus-info "Processed"
                                 (car gnus-article-mime-handles))
              (dotimes (_ 10) (run-hooks 'gnus-part-display-hook))
              (should (= calls 1))
              (run-hooks 'post-command-hook)
              (should (= calls 2))
              (should (eq 'processed
                          (with-current-buffer summary
                            (plist-get
                             (tessera-gnus-summary--content-data
                              gnus-current-headers) :signature))))
              (dotimes (_ 10) (run-hooks 'post-command-hook))
              (should (= calls 2))
              (run-hooks 'gnus-part-display-hook))
            (tessera-gnus-article--track-content nil)
            (should-not (memq #'tessera-gnus-article--updated
                              post-command-hook))))))))

(ert-deftest
    tessera-gnus-article-refreshes-from-summary-post-command ()
  (with-temp-buffer
    (let ((gnus-summary-mode-hook nil)
          (gnus-format-specs (copy-tree gnus-format-specs)))
      (gnus-summary-mode))
    (let ((summary (current-buffer))
          (header (make-full-mail-header 1 "Nested" "Author")))
      (setq-local tessera-gnus-summary--active t)
      (setq-local gnus-current-headers header)
      (with-temp-buffer
        (let ((gnus-article-mode-hook nil)
              (gnus-format-specs (copy-tree gnus-format-specs)))
          (gnus-article-mode))
        (let* ((article (current-buffer))
               (inline-part
                (mm-make-handle article '("message/rfc822")
                                nil nil '("inline")))
               (attachment
                (mm-make-handle
                 article '("application/pdf")
                 nil nil '("attachment"
                           (filename . "report.pdf")))))
          (setq-local gnus-article-current-summary summary)
          (setq-local gnus-article-mime-handles
                      (list "multipart/mixed" inline-part))
          (with-current-buffer summary
            (setq-local gnus-article-buffer article))
          (cl-flet
              ((queued-p (buffer)
                 (and (local-variable-p 'post-command-hook buffer)
                      (memq #'tessera-gnus-article--updated
                            (buffer-local-value
                             'post-command-hook buffer)))))
            (tessera-gnus-article-tests--with-tracking
                (list summary article)
              (tessera-gnus-article--track-content t)
              (with-current-buffer summary
                (run-hooks 'gnus-article-prepare-hook)
                (should-not
                 (plist-get
                  (tessera-gnus-summary--content-data header)
                  :attachment)))
              ;; Expanding an inline `message/rfc822' part from the
              ;; summary runs `post-command-hook' in `*Summary*'.
              (setq-local gnus-article-mime-handles
                          (list "multipart/mixed" inline-part
                                (list "multipart/mixed" attachment)))
              (run-hooks 'gnus-part-display-hook)
              (should (queued-p article))
              (should (queued-p summary))
              (with-current-buffer summary
                (should-not
                 (plist-get
                  (tessera-gnus-summary--content-data header)
                  :attachment))
                (run-hooks 'post-command-hook)
                (should
                 (eq 'present
                     (plist-get
                      (tessera-gnus-summary--content-data header)
                      :attachment))))
              (should-not (queued-p summary))
              (should-not (queued-p article))
              ;; An immediate article prepare clears both buffers.
              (run-hooks 'gnus-part-display-hook)
              (should (queued-p article))
              (should (queued-p summary))
              (run-hooks 'gnus-article-prepare-hook)
              (should-not (queued-p summary))
              (should-not (queued-p article))
              ;; Disabling while queued cleans up both buffers.
              (run-hooks 'gnus-part-display-hook)
              (should (queued-p article))
              (should (queued-p summary))
              (tessera-gnus-article--track-content nil)
              (should-not (queued-p summary))
              (should-not (queued-p article)))))))))

(ert-deftest tessera-gnus-article-ignores-foreign-derived-buffer ()
  (with-temp-buffer
    (let ((gnus-summary-buffer (current-buffer)))
      (setq-local tessera-gnus-summary--active t)
      (setq-local tessera-gnus-summary--content-cache nil)
      (setq-local gnus-current-headers
                  (make-full-mail-header 1 "Test" "Author"))
      (with-temp-buffer
        (let ((gnus-article-mode-hook nil)
              (gnus-format-specs (copy-tree gnus-format-specs)))
          (tessera-gnus-article-tests--view-mode))
        (setq-local gnus-article-current-summary nil)
        (setq-local gnus-article-mime-handles
                    (mm-make-handle
                     (current-buffer) '("application/pdf")
                     nil nil '("attachment")))
        (tessera-gnus-article--queue-update)
        (should-not (memq #'tessera-gnus-article--updated
                          post-command-hook))
        (tessera-gnus-article--updated))
      (should-not tessera-gnus-summary--content-cache)
      (should (eq (plist-get (tessera-gnus-summary--content-data
                              gnus-current-headers)
                             :attachment)
                  'unknown)))))

(ert-deftest tessera-gnus-article-nil-handles-preserve-state ()
  (with-temp-buffer
    (let* ((summary (current-buffer))
           (signed (make-full-mail-header
                    1 "Signed" "Author" "" "<signed@test>"))
           (encrypted (make-full-mail-header
                       2 "Encrypted" "Author" "" "<enc@test>"))
           (refreshes 0))
      (setf (mail-header-extra signed)
            '((Content-Type . "multipart/signed; boundary=x"))
            (mail-header-extra encrypted)
            '((Content-Type . "multipart/encrypted; boundary=x")))
      (setq-local tessera-gnus-summary--active t)
      (setq-local tessera-gnus-summary--content-cache nil)
      (with-temp-buffer
        (let ((gnus-article-mode-hook nil)
              (gnus-format-specs (copy-tree gnus-format-specs)))
          (gnus-article-mode))
        (setq-local gnus-article-current-summary summary)
        (setq-local gnus-article-mime-handles nil)
        (cl-letf (((symbol-function
                    'tessera-gnus-summary--refresh-content)
                   (lambda (_article) (cl-incf refreshes))))
          ;; Unobserved headers keep Content-Type hints uncached.
          (pcase-dolist (`(,header ,slot)
                         `((,signed :signature)
                           (,encrypted :encryption)))
            (with-current-buffer summary
              (setq-local gnus-current-headers header)
              (should-not
               (tessera-gnus-summary--observe-content header nil)))
            (tessera-gnus-article--updated)
            (with-current-buffer summary
              (should-not tessera-gnus-summary--content-cache)
              (should
               (eq (plist-get
                    (tessera-gnus-summary--content-data header) slot)
                   'present))))
          (should (zerop refreshes))
          ;; Real handles populate the cache; nil keeps it intact.
          (let ((attachment
                 (mm-make-handle
                  (current-buffer) '("application/pdf")
                  nil nil '("attachment"))))
            (setq-local gnus-article-mime-handles
                        (list (propertize "multipart/signed"
                                          'gnus-info "OK")
                              attachment))
            (with-current-buffer summary
              (setq-local gnus-current-headers signed))
            (tessera-gnus-article--updated)
            (should (= refreshes 1))
            (setq-local gnus-article-mime-handles nil)
            (with-current-buffer summary
              (should-not
               (tessera-gnus-summary--observe-content signed nil))
              (should-not
               (tessera-gnus-summary--observe-content encrypted nil)))
            (tessera-gnus-article--updated)
            (should (= refreshes 1))
            (with-current-buffer summary
              (let ((data
                     (tessera-gnus-summary--content-data signed)))
                (should (eq (plist-get data :attachment) 'present))
                (should (eq (plist-get data :signature) 'processed))
                (should (equal (plist-get data :signature-details)
                               '("OK"))))
              (should
               (eq (plist-get
                    (tessera-gnus-summary--content-data encrypted)
                    :encryption)
                   'present)))))))))

(provide 'tessera-gnus-article-tests)
;;; tessera-gnus-article-tests.el ends here
