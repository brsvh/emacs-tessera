;;; tessera-x-tests.el --- Experimental feature regressions -*- lexical-binding: t; -*-

;;; Commentary:

;; Context snapshot ownership, budgets, MIME decoding and scope.
;; Context snapshots are one feature of the experimental package.

;;; Code:

(require 'ert)
(require 'tessera-x)
(require 'tessera-x-elfeed)
(require 'tessera-x-mu4e)
(require 'tessera-x-gnus)
(require 'tessera-gnus-test-support)
(require 'tessera-test-support)
(require 'gnus-agent)
(require 'elfeed-search)
(require 'mu4e-headers)
(require 'mu4e-main)
(require 'tessera-mu4e-headers)
(require 'auth-source)
(require 'url-auth)
(require 'url-cache)
(require 'url-cookie)
(require 'url-history)

(defvar gnus-registry-db)

;;;; Context fixtures

(defun tessera-x-tests--item (id &optional references)
  "Create a context record with ID and REFERENCES."
  (make-tessera-x-item
   :id id
   :message-id id
   :references references
   :subject "Full subject"
   :date '(27000 0)
   :metadata '(("From" . "Full Name <full@example.invalid>"))
   :body (make-string 1000 ?x)))

(defmacro tessera-x-tests--with-snapshots (&rest body)
  "Run BODY and clean up every newly created context buffer.
Bind `tessera-x-context-ready-hook' to nil for isolation."
  (declare (indent 0) (debug t))
  `(let ((existing (buffer-list))
         (tessera-x-context-ready-hook nil))
     (unwind-protect (progn ,@body)
       (dolist (buffer (buffer-list))
         (when (and (not (memq buffer existing))
                    (buffer-local-value
                     'tessera-x-current-context buffer))
           (kill-buffer buffer))))))

(defun tessera-x-tests--wait-until (predicate &optional process)
  "Wait up to 5 seconds for PREDICATE to return non-nil.
Accept output from PROCESS, or any process when PROCESS is nil."
  (let ((deadline (+ (float-time) 5)))
    (while (and (not (funcall predicate))
                (< (float-time) deadline))
      (accept-process-output process 0.05))
    (funcall predicate)))

;;;; Loading and option ownership

(ert-deftest tessera-x-loads-without-native-clients ()
  (with-temp-buffer
    (let* ((test-file (symbol-file 'tessera-x-tests--item 'defun))
           (script
            (or (locate-library "run-x-tests")
                (and test-file
                     (expand-file-name
                      "../run-x-tests.el"
                      (file-name-directory test-file)))))
           (process-environment
            (cons (if load-prefer-newer
                      "TESSERA_TEST_PREFER_NEWER=1"
                    "TESSERA_TEST_PREFER_NEWER=0")
                  (cl-remove-if
                   (lambda (entry)
                     (or (string-prefix-p "EMACSLOADPATH=" entry)
                         (string-prefix-p
                          "TESSERA_TEST_PREFER_NEWER=" entry)))
                   process-environment))))
      (should (and script (file-readable-p script)))
      (let ((status
             (call-process
              (expand-file-name invocation-name invocation-directory)
              nil (current-buffer) nil "-Q" "--batch"
              "-l" script
              (file-name-directory
               (symbol-file 'tessera-x-context-start 'defun))
              (file-name-directory
               (symbol-file 'tessera-entry-render 'defun)))))
        (ert-info ((buffer-string))
          (should (equal status 0)))))))

;;;; Native dates

(ert-deftest tessera-x-native-dates-preserve-unknown-and-epoch ()
  (tessera-x-tests--with-snapshots
    (let ((elfeed-db '(:version 4))
          (elfeed-db-feeds (make-hash-table :test #'equal))
          (elfeed-ref-archive :empty))
      (puthash "test-feed"
               (elfeed-feed--create :id "test-feed" :title "Feed")
               elfeed-db-feeds)
      (dolist (backend '(mu4e elfeed))
        (dolist (date '(nil invalid 0 (0 0) (0 0 0) (27000 0)))
          (let* ((message (list :docid 1 :date date))
                 (entry (elfeed-entry--create
                         :id '("test-feed" . "entry")
                         :feed-id "test-feed"
                         :date date
                         :content "Stored body"))
                 (item (if (eq backend 'mu4e)
                           (tessera-x-mu4e--item message)
                         (tessera-x-elfeed--item entry)))
                 (unknown
                  (or (memq date '(nil invalid))
                      (and (eq backend 'mu4e)
                           (equal date '(0 0 0))))))
            (with-temp-buffer
              (let ((context (tessera-x-context-start
                              backend "Date test" (list item))))
                (tessera-x-context-finish context)
                (should (eq (tessera-x-context-state context) 'ready))
                (with-current-buffer
                    (tessera-x-context-buffer context)
                  (goto-char (point-min))
                  (should
                   (search-forward
                    (concat "\nDate: "
                            (if unknown "unknown"
                              (format-time-string "%FT%T%z" date))
                            "\n")
                    nil t)))))
            (should (equal (plist-get message :date) date))
            (should (equal (elfeed-entry-date entry) date))))))))

;;;; Context ownership and publication

(ert-deftest tessera-x-snapshots-isolate-sources-and-pending-work ()
  (tessera-x-tests--with-snapshots
    (tessera-tests--with-buffers
     ((other " *Other context source*"))
     (let ((calls nil) old first cancelled last)
       (with-temp-buffer
         (let ((source (current-buffer))
               (tessera-x-context-ready-hook
                (list (lambda (context)
                        (push (cons (current-buffer) context)
                              calls)))))
           (setq old (tessera-x-context-start 'test "old" nil))
           (push (lambda () (setq cancelled t))
                 (tessera-x-context-cleanup old))
           (setq first (tessera-x-context-start 'test "first" nil))
           (tessera-x-context-finish old)
           (should cancelled)
           (should-not calls)
           (tessera-x-context-finish first)
           (tessera-x-context-finish first)
           (should (= (length calls) 1))
           (should (eq (caar calls) source))
           (with-current-buffer other
             (setq last (tessera-x-context-start 'test "other" nil))
             (tessera-x-context-finish last))
           (should (eq tessera-x-current-context first))
           (should (buffer-live-p (tessera-x-context-buffer first)))
           (should-not (eq (tessera-x-context-buffer first)
                           (tessera-x-context-buffer last)))
           (let ((next (tessera-x-context-start 'test "new" nil)))
             (tessera-x-context-finish next)
             (should (buffer-live-p
                      (tessera-x-context-buffer first))))))))))

(ert-deftest tessera-x-startup-rechecks-request-ownership ()
  (tessera-x-tests--with-snapshots
    (dolist (action '(cancel replace replace-ready close mode))
      (ert-info ((format "Startup action: %s" action))
        (tessera-tests--with-buffers
         ((source " *Context source*"))
         (let ((old-cleanups 0)
               (new-cleanups 0)
               starting replacement timer)
           (unwind-protect
               (with-current-buffer source
                 (let* ((previous
                         (tessera-x-context-start 'test "Ready" nil))
                        (_ready (tessera-x-context-finish previous))
                        (old
                         (tessera-x-context-start 'test "Old" nil)))
                   (push
                    (lambda ()
                      (cl-incf old-cleanups)
                      (setq starting tessera-x--pending-context)
                      (pcase action
                        ('cancel (tessera-x-cancel-context))
                        ('close (kill-buffer source))
                        ('mode (fundamental-mode))
                        (_
                         (setq replacement
                               (tessera-x-context-start
                                'test "Replacement" nil)
                               timer (run-at-time 600 nil #'ignore))
                         (push (lambda ()
                                 (cl-incf new-cleanups)
                                 (cancel-timer timer))
                               (tessera-x-context-cleanup
                                replacement))
                         (when (eq action 'replace-ready)
                           (tessera-x-context-finish replacement)))))
                    (tessera-x-context-cleanup old))
                   (should-error
                    (tessera-x-context-start 'test "Next" nil)
                    :type 'user-error)
                   (should (= old-cleanups 1))
                   (should (eq (tessera-x-context-state old)
                               'cancelled))
                   (should (eq (tessera-x-context-state starting)
                               'cancelled))
                   (should-not (tessera-x-context-buffer starting))
                   (when (buffer-live-p source)
                     (should
                      (eq tessera-x--pending-context
                          (when (eq action 'replace) replacement)))
                     (unless (eq action 'mode)
                       (should
                        (eq tessera-x-current-context
                            (if (eq action 'replace-ready)
                                replacement previous)))))
                   (when (eq action 'replace)
                     (should
                      (tessera-x-context-pending-p replacement))
                     (should (memq timer timer-list))
                     (tessera-x-cancel-context))
                   (when replacement
                     (should (= new-cleanups 1))
                     (should-not (memq timer timer-list))
                     (should-not
                      (tessera-x-context-cleanup replacement)))))
             (when timer (cancel-timer timer)))))))))

(ert-deftest tessera-x-startup-keeps-source-buffer ()
  (tessera-tests--with-buffers
   ((other " *Other context source*"))
   (with-temp-buffer
     (let* ((source (current-buffer))
            (old (tessera-x-context-start 'test "Old" nil)))
       (push (lambda () (set-buffer other))
             (tessera-x-context-cleanup old))
       (let ((context (tessera-x-context-start 'test "Next" nil)))
         (should (eq (current-buffer) source))
         (should (eq (tessera-x-context-source context) source))
         (should (tessera-x-context-pending-p context))
         (should-not (buffer-local-value
                      'tessera-x--pending-context other)))))))

(ert-deftest tessera-x-cleanup-preserves-current-buffer ()
  (tessera-x-tests--with-snapshots
    (tessera-tests--with-buffers
     ((other " *Other context buffer*"))
     (with-temp-buffer
       (let* ((source (current-buffer))
              (finish (tessera-x-context-start 'test "Finish" nil)))
         (push (lambda () (set-buffer other))
               (tessera-x-context-cleanup finish))
         (tessera-x-context-finish finish)
         (should (eq (current-buffer) source))
         (should (eq (tessera-x-context-state finish) 'ready))
         (let ((cancel (tessera-x-context-start 'test "Cancel" nil)))
           (push (lambda () (set-buffer other))
                 (tessera-x-context-cleanup cancel))
           (tessera-x-cancel-context)
           (should (eq (current-buffer) source))
           (should (eq (tessera-x-context-state cancel) 'cancelled)))
         (let ((fail (tessera-x-context-start 'test "Fail" nil)))
           (push (lambda () (set-buffer other))
                 (tessera-x-context-cleanup fail))
           (tessera-x-context-fail fail "boom")
           (should (eq (current-buffer) source))
           (should (eq (tessera-x-context-state fail) 'failed)))
         (let ((mode-change
                (tessera-x-context-start 'test "Mode" nil)))
           (push (lambda () (set-buffer other))
                 (tessera-x-context-cleanup mode-change))
           (special-mode)
           (should (eq (current-buffer) source))
           (should (eq (tessera-x-context-state mode-change)
                       'cancelled))
           (should (derived-mode-p 'special-mode))
           (with-current-buffer other
             (should-not (derived-mode-p 'special-mode)))))))))

(ert-deftest tessera-x-completion-rechecks-request-ownership ()
  (tessera-x-tests--with-snapshots
    (dolist (phase '(mode cleanup))
      (dolist (action '(cancel replace replace-ready close))
        (ert-info ((format "Phase: %s, action: %s" phase action))
          (tessera-tests--with-buffers
           ((source " *Context source*"))
           (let (rendered replacement calls (cleanup-count 0))
             (with-current-buffer source
               (let* ((previous
                       (tessera-x-context-start 'test "Old" nil))
                      (_ready (tessera-x-context-finish previous))
                      (context
                       (tessera-x-context-start 'test "Next" nil))
                      (invalidate
                       (lambda ()
                         (with-current-buffer source
                           (pcase action
                             ('cancel (tessera-x-cancel-context))
                             ('close (kill-buffer source))
                             (_
                              (setq replacement
                                    (tessera-x-context-start
                                     'test "Replacement" nil))
                              (when (eq action 'replace-ready)
                                (tessera-x-context-finish
                                 replacement)))))))
                      (special-mode-hook
                       (list
                        (lambda ()
                          (unless rendered
                            (setq rendered (current-buffer))
                            (when (eq phase 'mode)
                              (funcall invalidate))))))
                      (tessera-x-context-ready-hook
                       (list (lambda (ready) (push ready calls)))))
                 (setf (tessera-x-context-cleanup context)
                       (append
                        (when (eq phase 'cleanup)
                          (list invalidate))
                        (list (lambda () (cl-incf cleanup-count)))))
                 (tessera-x-context-finish context)
                 (should (eq (tessera-x-context-state context)
                             'cancelled))
                 (should-not (tessera-x-context-buffer context))
                 (should-not (buffer-live-p rendered))
                 (should (= cleanup-count 1))
                 (should (equal calls
                                (when (eq action 'replace-ready)
                                  (list replacement))))
                 (when (buffer-live-p source)
                   (should
                    (eq tessera-x--pending-context
                        (when (eq action 'replace) replacement)))
                   (should
                    (eq tessera-x-current-context
                        (if (eq action 'replace-ready)
                            replacement previous))))
                 (when (eq action 'replace)
                   (should
                    (tessera-x-context-pending-p replacement))
                   (tessera-x-context-finish replacement)
                   (should (eq tessera-x-current-context
                               replacement))))))))))))

(ert-deftest tessera-x-completion-rejects-closed-result ()
  (tessera-x-tests--with-snapshots
    (dolist (phase '(mode cleanup))
      (ert-info ((format "Result closed during: %s" phase))
        (tessera-tests--with-buffers
         ((other " *Unrelated buffer*"))
         (with-temp-buffer
           (with-current-buffer other
             (setq-local tessera-x-current-context 'untouched)
             (insert "Unrelated modified text"))
           (let* ((previous
                   (tessera-x-context-start 'test "Old" nil))
                  (_ready (tessera-x-context-finish previous))
                  (context
                   (tessera-x-context-start
                    'test "Next"
                    (list (tessera-x-tests--item "result"))))
                  rendered calls
                  (cleanup-count 0)
                  (special-mode-hook
                   (list
                    (lambda ()
                      (setq rendered (current-buffer))
                      (when (eq phase 'mode)
                        (kill-buffer rendered)
                        (set-buffer other)))))
                  (tessera-x-context-ready-hook
                   (list (lambda (ready) (push ready calls)))))
             (push (lambda ()
                     (cl-incf cleanup-count)
                     (when (eq phase 'cleanup)
                       (kill-buffer rendered)))
                   (tessera-x-context-cleanup context))
             (should-error (tessera-x-context-finish context))
             (should (eq (tessera-x-context-state context) 'failed))
             (should (string-match-p
                      "result buffer"
                      (tessera-x-context-error context)))
             (should-not tessera-x--pending-context)
             (should-not (tessera-x-context-buffer context))
             (should-not (tessera-x-context-cleanup context))
             (should-not (buffer-live-p rendered))
             (should (eq tessera-x-current-context previous))
             (should (buffer-live-p
                      (tessera-x-context-buffer previous)))
             (with-current-buffer other
               (should (eq tessera-x-current-context 'untouched))
               (should (buffer-modified-p)))
             (should (eq (tessera-x-context-finish context) context))
             (should-not calls)
             (should (= cleanup-count 1)))))))))

(ert-deftest tessera-x-cleanup-conditions-do-not-abort-finalization ()
  (tessera-x-tests--with-snapshots
    (dolist (condition '(error quit))
      (dolist (state '(cancelled failed ready))
        (with-temp-buffer
          (let* ((previous (tessera-x-context-start 'test "Old" nil))
                 (calls 0)
                 (ready-calls 0))
            (tessera-x-context-finish previous)
            (let ((context (tessera-x-context-start 'test "Next" nil))
                  (tessera-x-context-ready-hook
                   (list (lambda (_) (cl-incf ready-calls)))))
              (setf (tessera-x-context-cleanup context)
                    (list (lambda () (signal condition nil))
                          (lambda () (cl-incf calls))))
              (pcase state
                ('cancelled (tessera-x-cancel-context))
                ('failed (tessera-x-context-fail context "Failed"))
                ('ready (tessera-x-context-finish context)))
              (should (eq (tessera-x-context-state context) state))
              (should (= calls 1))
              (should (= ready-calls (if (eq state 'ready) 1 0)))
              (should-not tessera-x--pending-context)
              (should-not (tessera-x-context-cleanup context))
              (should (eq tessera-x-current-context
                          (if (eq state 'ready) context previous)))
              (tessera-x--context-cleanup context)
              (should (= calls 1)))))))))

(ert-deftest tessera-x-ready-hook-preserves-source-region ()
  (tessera-x-tests--with-snapshots
    (dolist (condition '(nil error quit))
      (save-window-excursion
        (with-temp-buffer
          (insert "source text")
          (goto-char 4)
          (push-mark 8 t t)
          (let* ((context (tessera-x-context-start 'test "hook" nil))
                 (window (selected-window))
                 (tessera-x-context-ready-hook
                  (list
                   (lambda (ready)
                     (goto-char (point-max))
                     (set-mark (point-min))
                     (setq mark-active nil)
                     (set-window-buffer
                      window (tessera-x-context-buffer ready))
                     (when condition
                       (signal condition '("Consumer failed"))))))
                 caught)
            (condition-case err
                (tessera-x-context-finish context)
              (quit (setq caught (car err))))
            (should (eq caught (and (eq condition 'quit) 'quit)))
            (should (eq (tessera-x-context-state context) 'ready))
            (should (= (point) 4))
            (should (= (mark) 8))
            (should mark-active)
            (should (eq (window-buffer window)
                        (tessera-x-context-buffer context)))))))))

(ert-deftest tessera-x-interrupted-rendering-releases-resources ()
  (tessera-x-tests--with-snapshots
    (with-temp-buffer
      (let ((ready (tessera-x-context-start 'test "ready" nil))
            (cleanup-count 0)
            rendered)
        (tessera-x-context-finish ready)
        (dolist (condition '(quit error))
          (dolist (cleanup '(nil error quit refuse))
            (let ((pending (tessera-x-context-start 'test "next" nil))
                  (original (list condition "Rendering interrupted")))
              (push (lambda () (cl-incf cleanup-count))
                    (tessera-x-context-cleanup pending))
              (unwind-protect
                  (progn
                    (cl-letf
                        (((symbol-function 'tessera-x--context-render)
                          (lambda (_context)
                            (setq rendered (current-buffer))
                            (pcase cleanup
                              ('refuse
                               (setq-local kill-buffer-query-functions
                                           (list #'ignore)))
                              ((or 'error 'quit)
                               (add-hook
                                'kill-buffer-hook
                                (lambda () (signal cleanup nil))
                                nil t)))
                            (signal (car original) (cdr original)))))
                      (should
                       (equal
                        (condition-case err
                            (tessera-x-context-finish pending)
                          ((error quit) err))
                        original)))
                    (should (eq (buffer-live-p rendered)
                                (not (null cleanup))))
                    (should-not tessera-x--pending-context)
                    (should-not (tessera-x-context-cleanup pending))
                    (should-not (tessera-x-context-buffer pending))
                    (should
                     (eq (tessera-x-context-state pending)
                         (if (eq condition 'quit)
                             'cancelled
                           'failed)))
                    (tessera-x-context-finish pending)
                    (should (eq tessera-x-current-context ready)))
                (when (buffer-live-p rendered)
                  (with-current-buffer rendered
                    (setq-local kill-buffer-hook nil
                                kill-buffer-query-functions nil))
                  (kill-buffer rendered))))))
        (should (= cleanup-count 8))))))

(ert-deftest tessera-x-backend-failures-release-requests ()
  (tessera-x-tests--with-snapshots
    (dolist (condition '(quit error))
      (pcase-dolist (`(,backend ,function)
                     '((gnus tessera-x-gnus--download)
                       (gnus tessera-x-gnus--read-body)
                       (gnus tessera-x-group-threads)
                       (mu4e tessera-x-mu4e--read-body)
                       (mu4e tessera-x-group-threads)))
        (with-temp-buffer
          (let ((previous (tessera-x-context-start backend "Old" nil))
                (items (list (tessera-x-tests--item "one")))
                (gnus-agent t)
                (tessera-x-gnus-body-policy 'download)
                (cleanup-count 0)
                interrupted)
            (tessera-x-context-finish previous)
            (cl-letf (((symbol-function 'tessera-x-gnus--download)
                       #'ignore)
                      ((symbol-function 'tessera-x-gnus--read-body)
                       #'ignore)
                      ((symbol-function 'tessera-x-mu4e--read-body)
                       #'ignore))
              (cl-letf (((symbol-function function)
                         (lambda (&rest _)
                           (setq interrupted
                                 tessera-x--pending-context)
                           (push
                            (lambda () (cl-incf cleanup-count))
                            (tessera-x-context-cleanup interrupted))
                           (signal condition
                                   '("Preparation failed")))))
                (should
                 (eq (condition-case err
                         (progn
                           (if (eq backend 'gnus)
                               (tessera-x-gnus--build-context
                                items "Interrupted" nil)
                             (tessera-x-mu4e--finish-context
                              (tessera-x-context-start
                               backend "New" items)
                              items))
                           nil)
                       (quit (car err)))
                     (if (eq condition 'quit) 'quit nil)))))
            (should
             (eq (tessera-x-context-state interrupted)
                 (if (eq condition 'quit) 'cancelled 'failed)))
            (should-not tessera-x--pending-context)
            (should-not (tessera-x-context-cleanup interrupted))
            (should (= cleanup-count 1))
            (should (eq tessera-x-current-context previous))
            (should (buffer-live-p
                     (tessera-x-context-buffer previous)))))))))

(ert-deftest tessera-x-discard-respects-refused-buffer-deletion ()
  (tessera-x-tests--with-snapshots
    (with-temp-buffer
      (let ((context (tessera-x-context-start 'test "discard" nil)))
        (tessera-x-context-finish context)
        (let ((buffer (tessera-x-context-buffer context)))
          (unwind-protect
              (progn
                (with-current-buffer buffer
                  (setq-local kill-buffer-query-functions
                              (list (lambda () nil))))
                (tessera-x-discard-context)
                (should (buffer-live-p buffer))
                (should (eq tessera-x-current-context context))
                (save-window-excursion
                  (tessera-x-show-context)
                  (should (eq (window-buffer) buffer))))
            (when (buffer-live-p buffer)
              (with-current-buffer buffer
                (setq-local kill-buffer-query-functions nil))))
          (tessera-x-discard-context)
          (should-not (buffer-live-p buffer))
          (should-not tessera-x-current-context))))))

(ert-deftest tessera-x-closed-source-cancels-and-never-publishes ()
  (tessera-tests--with-buffers
   ((source " *Doomed source*"))
   (let (context cancelled)
     (with-current-buffer source
       (setq context (tessera-x-context-start 'test "closed" nil))
       (push (lambda () (setq cancelled t))
             (tessera-x-context-cleanup context)))
     (kill-buffer source)
     (tessera-x-context-finish context)
     (should cancelled)
     (should (eq (tessera-x-context-state context) 'cancelled))
     (should-not (tessera-x-context-buffer context)))))

(ert-deftest tessera-x-mode-change-cancels-pending-work ()
  (tessera-x-tests--with-snapshots
    (with-temp-buffer
      (let* ((ready (tessera-x-context-start 'test "ready" nil))
             (cleanup-count 0)
             pending)
        (tessera-x-context-finish ready)
        (setq pending (tessera-x-context-start 'test "pending" nil))
        (push (lambda () (cl-incf cleanup-count))
              (tessera-x-context-cleanup pending))
        (special-mode)
        (tessera-x-context-finish pending)
        (tessera-x-context-fail pending "Late failure")
        (tessera-x-cancel-context)
        (should (= cleanup-count 1))
        (should (eq (tessera-x-context-state pending) 'cancelled))
        (should-not (tessera-x-context-cleanup pending))
        (should-not (tessera-x-context-buffer pending))
        (should-not tessera-x--pending-context)
        (should (buffer-live-p (tessera-x-context-buffer ready)))
        (should (eq (tessera-x-context-state ready) 'ready))))))

(ert-deftest tessera-x-budget-keeps-metadata-and-is-snapshotted ()
  (tessera-x-tests--with-snapshots
    (with-temp-buffer
      (let* ((tessera-x-context-max-characters 700)
             (items (mapcar #'tessera-x-tests--item '("a" "b")))
             (context (tessera-x-context-start 'test "budget" items)))
        (setq tessera-x-context-max-characters 10000)
        (tessera-x-context-finish context)
        (with-current-buffer (tessera-x-context-buffer context)
          (should (<= (buffer-size) 700))
          (should (string-match-p "Message-ID: a" (buffer-string)))
          (should (string-match-p "Message-ID: b" (buffer-string)))
          (should (string-match-p "Body truncated" (buffer-string)))
          (should buffer-read-only)
          (should-not (text-properties-at (point-min))))))))

;;;; MIME decoding and attachments

(ert-deftest tessera-x-mime-preserves-unicode-quotes-and-attachments
    ()
  (let ((item (tessera-x-tests--item "mime")))
    (tessera-x-read-message
     item
     (lambda ()
       (insert
        "MIME-Version: 1.0\n"
        "Content-Type: multipart/mixed; boundary=mixed\n\n"
        "--mixed\n"
        "Content-Type: multipart/alternative; boundary=alt\n\n"
        "--alt\nContent-Type: text/plain; charset=utf-8\n"
        "Content-Transfer-Encoding: quoted-printable\n\n"
        "caf=C3=A9\n"
        "=E6=97=A5=E6=9C=AC=E8=AA=9E and =E4=B8=AD=E6=96=87\n"
        "> Keep the quoted context\n--=20\nJos=C3=A9\n"
        "--alt\nContent-Type: text/html; charset=utf-8\n\n"
        "<p>HTML alternative</p>\n--alt--\n"
        "--mixed\nContent-Type: application/pdf\n"
        "Content-Disposition: attachment; filename=review.pdf\n"
        "Content-Transfer-Encoding: base64\n\nJVBERi0xLjQK\n"
        "--mixed\nContent-Type: text/calendar; charset=utf-8\n"
        "Content-Disposition: attachment; filename=review.ics\n\n"
        "BEGIN:VCALENDAR\nEND:VCALENDAR\n--mixed--\n")))
    (let ((body (tessera-x-item-body item))
          (attachments (cdr (assoc "Attachments / MIME parts"
                                   (tessera-x-item-metadata item)))))
      (should (string-match-p "café" body))
      (should (string-match-p "日本語 and 中文" body))
      (should (string-match-p "> Keep the quoted context" body))
      (should (string-match-p "José" body))
      (should-not (string-match-p "HTML alternative" body))
      (should-not (string-match-p "VCALENDAR" body))
      (should (string-match-p "review.pdf" attachments))
      (should (string-match-p "review.ics" attachments)))))

(ert-deftest tessera-x-mime-disposition-controls-named-text ()
  (dolist (type '("plain" "html"))
    (pcase-dolist
        (`(,name ,disposition ,inline)
         `((nil "inline; filename=body.txt" t)
           (nil "inline; filename*=utf-8''body%20text.txt" t)
           ("body.txt" "inline" t)
           ;; Native dissection defaults plain text to inline.
           ("body.txt" nil ,(equal type "plain"))
           (nil "attachment; filename=body.txt" nil)
           (nil "attachment" nil)
           (nil "x-review" nil)
           (nil "X-Review; filename=body.txt" nil)))
      (ert-info ((format "%s: %S / %S" type name disposition))
        (let ((item (make-tessera-x-item :id "named-body")))
          (tessera-x-read-message
           item
           (lambda ()
             (insert "Content-Type: text/" type)
             (when name (insert "; name=" name))
             (insert "\n")
             (when disposition
               (insert "Content-Disposition: " disposition "\n"))
             (insert "\n" (if (equal type "html")
                              "<p>Inline body</p>"
                            "Inline body"))))
          (if inline
              (progn
                (should (equal (tessera-x-item-body item)
                               "Inline body"))
                (should-not (tessera-x-item-note item))
                (should-not (assoc "Attachments / MIME parts"
                                   (tessera-x-item-metadata item))))
            (should-not (tessera-x-item-body item))
            (should (equal (tessera-x-item-note item)
                           "No extractable text body"))
            (should (assoc "Attachments / MIME parts"
                           (tessera-x-item-metadata item)))))))))

(ert-deftest tessera-x-mime-inline-images-retain-filenames ()
  (let ((item (make-tessera-x-item :id "inline-image")))
    (tessera-x-read-message
     item
     (lambda ()
       (insert "Content-Type: multipart/related; boundary=parts\n\n"
               "--parts\nContent-Type: text/html\n\n"
               "<p>Inline body</p>\n"
               "--parts\nContent-Type: image/png\n"
               "Content-Disposition: inline; filename=logo.png\n\n"
               "Image payload\n--parts--\n")))
    (should (equal (tessera-x-item-body item) "Inline body"))
    (should-not (tessera-x-item-note item))
    (should (equal (cdr (assoc "Attachments / MIME parts"
                               (tessera-x-item-metadata item)))
                   "logo.png (image/png)"))))

(ert-deftest tessera-x-mime-alternatives-fall-back-to-readable-text ()
  (dolist (plain '("" " \t\n" "Readable plain text"))
    (let ((item (make-tessera-x-item :id "alternative"))
          (html-renderer (symbol-function 'tessera-x-html-text))
          (html-calls 0))
      (cl-letf (((symbol-function 'tessera-x-html-text)
                 (lambda (html)
                   (cl-incf html-calls)
                   (funcall html-renderer html))))
        (tessera-x-read-message
         item
         (lambda ()
           (insert
            "Content-Type: multipart/alternative; boundary=alt\n\n"
            "--alt\nContent-Type: text/html\n\n"
            "<p>Readable HTML text</p>\n"
            "--alt\nContent-Type: text/plain\n\n\n"
            "--alt\nContent-Type: text/plain\n\n"
            plain "\n--alt--\n"))))
      (if (string-blank-p plain)
          (progn
            (should (equal (tessera-x-item-body item)
                           "Readable HTML text"))
            (should (= html-calls 1)))
        (should (equal (tessera-x-item-body item) plain))
        (should (= html-calls 0)))
      (should-not (tessera-x-item-note item)))))

(ert-deftest tessera-x-mime-alternatives-try-nested-bodies ()
  (let ((item (make-tessera-x-item :id "nested")))
    (tessera-x-read-message
     item
     (lambda ()
       (insert
        "Content-Type: multipart/alternative; boundary=alt\n\n"
        "--alt\nContent-Type: multipart/mixed; boundary=empty\n\n"
        "--empty\nContent-Type: text/plain\n\n \n"
        "--empty\nContent-Type: text/plain\n\n \n--empty--\n"
        "--alt\nContent-Type: application/rtf\n\nRTF payload\n"
        "--alt\nContent-Type: multipart/related; boundary=rel\n\n"
        "--rel\nContent-Type: text/html\n\n"
        "<p>Nested HTML text</p>\n"
        "--rel\nContent-Type: image/png\n\nImage payload\n"
        "--rel--\n--alt--\n")))
    (should (equal (tessera-x-item-body item) "Nested HTML text"))
    (should-not (tessera-x-item-note item))
    (should (string-match-p
             "image/png"
             (cdr (assoc "Attachments / MIME parts"
                         (tessera-x-item-metadata item)))))))

(ert-deftest tessera-x-mime-alternatives-retain-attachment-metadata ()
  (dolist (html '("<p>Readable body</p>" "<p> </p>"))
    (let ((item (make-tessera-x-item :id "attachment")))
      (tessera-x-read-message
       item
       (lambda ()
         (insert
          "Content-Type: multipart/alternative; boundary=alt\n\n"
          "--alt\nContent-Type: text/plain\n"
          "Content-Disposition: attachment; filename=notes.txt\n\n"
          "Attachment text\n--alt\nContent-Type: text/html\n\n"
          html "\n--alt--\n")))
      (should (equal (cdr (assoc "Attachments / MIME parts"
                                 (tessera-x-item-metadata item)))
                     "notes.txt (text/plain)"))
      (if (string-match-p "Readable" html)
          (progn
            (should (equal (tessera-x-item-body item)
                           "Readable body"))
            (should-not (tessera-x-item-note item)))
        (should (string-empty-p (or (tessera-x-item-body item) "")))
        (should (equal (tessera-x-item-note item)
                       "No extractable text body"))))))

(ert-deftest tessera-x-mime-normalizes-wire-line-endings ()
  (dolist (multipart '(nil t))
    (dolist (ending '("\n" "\r\n"))
      (let* ((item (make-tessera-x-item :id "line-endings"))
             (body "First\rpart\ncafé")
             (part (concat "Content-Type: text/plain; charset=utf-8\n"
                           "Content-Transfer-Encoding: 8bit\n\n"
                           body "\n"))
             (raw
              (concat
               "From: Sender <sender@example.invalid>\n"
               "MIME-Version: 1.0\n"
               (if multipart
                   (concat
                    "Content-Type: multipart/mixed;"
                    " boundary=outer\n\n"
                    "--outer\n" part
                    "--outer\nContent-Type: application/pdf\n"
                    "Content-Disposition: attachment;\n"
                    " filename=review.pdf\n"
                    "Content-Transfer-Encoding: base64\n\n"
                    "JVBERi0xLjQK\n--outer--\n")
                 part)))
             (wire (encode-coding-string
                    (replace-regexp-in-string "\n" ending raw t t)
                    'utf-8)))
        (tessera-x-read-message item (lambda () (insert wire)))
        (should (equal (tessera-x-item-body item) body))
        (should-not (tessera-x-item-note item))
        (let ((metadata (tessera-x-item-metadata item)))
          (should (equal (cdr (assoc "From" metadata))
                         "Sender <sender@example.invalid>"))
          (should (equal (cdr (assoc "Attachments / MIME parts"
                                     metadata))
                         (and multipart
                              "review.pdf (application/pdf)"))))))))

(ert-deftest tessera-x-mime-decodes-utf8-and-encoded-headers ()
  (dolist (case
           '(("Sender" "Sender")
             ("作者" "作者")
             ("=?utf-8?B?5L2c6ICF?=" "作者")
             ("=?iso-8859-1?Q?Andr=E9?=" "André")
             ("作者 =?iso-8859-1?Q?Andr=E9?= 中文"
              "作者 André 中文")))
    (let* ((mail-parse-charset nil)
           (fields '("From" "To" "Cc" "Keywords" "X-GM-LABELS"))
           (metadata (mapcar (lambda (field)
                               (cons field (cadr case)))
                             fields))
           (item (make-tessera-x-item
                  :id "header-encoding"
                  :metadata (copy-tree metadata)))
           (headers (mapconcat (lambda (field)
                                 (concat field ": " (car case)))
                               fields "\n"))
           (wire (concat
                  (encode-coding-string
                   (concat headers "\nMIME-Version: 1.0\n"
                           "Content-Type: text/plain; "
                           "charset=iso-8859-1\n"
                           "Content-Transfer-Encoding: 8bit\n\n")
                   'utf-8)
                  (encode-coding-string "café\n" 'iso-8859-1))))
      (tessera-x-read-message item (lambda () (insert wire)))
      (should (equal (tessera-x-item-metadata item) metadata))
      (should (equal (tessera-x-item-body item) "café"))
      (should-not (tessera-x-item-note item)))))

(ert-deftest tessera-x-mime-decodes-utf8-and-encoded-filenames ()
  (let ((mail-parse-charset nil))
    (pcase-dolist
        (`(,name ,raw ,expected ,body)
         `(("disposition-utf8"
            ,(concat "MIME-Version: 1.0\n"
                     "Content-Type: application/pdf\n"
                     "Content-Disposition: attachment;"
                     " filename=\"résumé.pdf\"\n\nPDF\n")
            "résumé.pdf (application/pdf)" nil)
           ("content-type-utf8"
            ,(concat "MIME-Version: 1.0\n"
                     "Content-Type: application/pdf;"
                     " name=\"日本語.pdf\"\n\nPDF\n")
            "日本語.pdf (application/pdf)" nil)
           ("multipart-utf8"
            ,(concat "MIME-Version: 1.0\n"
                     "Content-Type: multipart/mixed;"
                     " boundary=outer\n\n"
                     "--outer\nContent-Type: text/plain\n\n"
                     "Main body\n"
                     "--outer\nContent-Type: multipart/mixed;"
                     " boundary=inner\n"
                     "Content-Disposition: attachment;"
                     " filename=\"résumé\"\n\n"
                     "--inner\nContent-Type: text/plain\n\n"
                     "Attachment body\n--inner--\n--outer--\n")
            "résumé (multipart/mixed)" "Main body")
           ("rfc2231"
            ,(concat "MIME-Version: 1.0\n"
                     "Content-Type: application/pdf\n"
                     "Content-Disposition: attachment;\n"
                     " filename*=iso-8859-1''caf%E9.pdf\n\nPDF\n")
            "café.pdf (application/pdf)" nil)
           ("rfc2047-latin1"
            ,(concat "MIME-Version: 1.0\n"
                     "Content-Type: application/pdf\n"
                     "Content-Disposition: attachment;\n"
                     " filename=\"=?iso-8859-1?Q?caf=E9.pdf?=\"\n\n"
                     "PDF\n")
            "café.pdf (application/pdf)" nil)
           ("rfc2047-utf8"
            ,(concat "MIME-Version: 1.0\n"
                     "Content-Type: application/pdf\n"
                     "Content-Disposition: attachment;\n"
                     " filename=\"=?utf-8?Q?r=C3=A9sum=C3=A9.pdf?=\""
                     "\n\nPDF\n")
            "résumé.pdf (application/pdf)" nil)))
      (ert-info ((format "Filename case: %s" name))
        (let ((item (make-tessera-x-item :id name))
              (wire (encode-coding-string raw 'utf-8)))
          (tessera-x-read-message item (lambda () (insert wire)))
          (let ((attachments
                 (cdr (assoc "Attachments / MIME parts"
                             (tessera-x-item-metadata item)))))
            (should (equal attachments expected))
            (should-not (cl-some (lambda (char) (>= char #x3fff80))
                                 attachments))
            (should (equal (tessera-x-item-body item) body))))))))

(ert-deftest tessera-x-mime-failures-release-partial-buffers ()
  (dolist (condition '(nil error quit))
    (dolist (cleanup '(nil error quit refuse))
      (let ((item (make-tessera-x-item :id "interrupted"))
            (copy (symbol-function 'mm-copy-to-buffer))
            (unrelated (generate-new-buffer " *mm*"))
            (calls 0)
            buffers)
        (unwind-protect
            (progn
              (cl-letf (((symbol-function 'mm-copy-to-buffer)
                         (lambda ()
                           (let ((buffer (funcall copy)))
                             (push buffer buffers)
                             (when (= (cl-incf calls) 3)
                               (with-current-buffer buffer
                                 (pcase cleanup
                                   ('refuse
                                    (setq-local
                                     kill-buffer-query-functions
                                     (list #'ignore)))
                                   ((or 'error 'quit)
                                    (add-hook
                                     'kill-buffer-hook
                                     (lambda () (signal cleanup nil))
                                     nil t))))
                               (when condition
                                 (signal condition
                                         '("MIME interrupted"))))
                             buffer))))
                (should
                 (eq (condition-case err
                         (progn
                           (tessera-x-read-message
                            item
                            (lambda ()
                              (insert
                               "From: Sender "
                               "<sender@example.invalid>\n"
                               "Content-Type: multipart/mixed;"
                               " boundary=outer\n\n"
                               "--outer\nContent-Type: text/plain\n\n"
                               "First body\n"
                               "--outer\nContent-Type: text/plain\n\n"
                               "Second body\n--outer--\n")))
                           nil)
                       (quit (car err)))
                     (and (eq condition 'quit) 'quit))))
              (should (= (length buffers) 3))
              (should (eq (buffer-live-p (car buffers))
                          (not (null cleanup))))
              (should-not (cl-some #'buffer-live-p (cdr buffers)))
              (should (buffer-live-p unrelated))
              (should
               (equal
                (cdr (assoc "From" (tessera-x-item-metadata item)))
                "Sender <sender@example.invalid>"))
              (when (eq condition 'error)
                (should (string-match-p "MIME interrupted"
                                        (tessera-x-item-note item))))
              (unless condition
                (should (equal (tessera-x-item-body item)
                               "First body\n\nSecond body"))))
          (dolist (buffer (cons unrelated buffers))
            (when (buffer-live-p buffer)
              (with-current-buffer buffer
                (setq-local kill-buffer-hook nil
                            kill-buffer-query-functions nil))
              (kill-buffer buffer))))))))

(ert-deftest tessera-x-multipart-attachments-stay-out-of-bodies ()
  (pcase-dolist
      (`(,type ,header)
       '(("mixed" "multipart/mixed")
         ("alternative" "multipart/alternative")
         ("mixed" "(note) multipart/mixed")
         ("alternative" "(note) multipart/alternative")
         ("mixed" "(note)\n Multipart/Mixed")))
    (let ((item (tessera-x-tests--item "multipart")))
      (tessera-x-read-message
       item
       (lambda ()
         (insert
          "MIME-Version: 1.0\n"
          "Content-Type: multipart/mixed; boundary=outer\n\n"
          "--outer\nContent-Type: text/plain\n\nMain body\n"
          "--outer\nContent-Type: " header
          "; boundary=inner\nContent-Disposition: attachment;\n"
          " filename*=utf-8''attached%20mail.mime\n\n"
          "--inner\nContent-Type: text/plain\n\nAttachment body\n"
          "--inner--\n--outer--\n")))
      (should (equal "Main body" (tessera-x-item-body item)))
      (let ((attachments
             (cdr (assoc "Attachments / MIME parts"
                         (tessera-x-item-metadata item)))))
        (should (equal attachments
                       (format "attached mail.mime (multipart/%s)"
                               type)))
        (should-not (text-properties-at 0 attachments))
        (should-not (next-property-change 0 attachments)))))
  (let ((item (tessera-x-tests--item "named-multipart")))
    (tessera-x-read-message
     item
     (lambda ()
       (insert
        "MIME-Version: 1.0\n"
        "Content-Type: multipart/mixed; boundary=outer\n\n"
        "--outer\nContent-Type: text/plain\n\nMain body\n"
        "--outer\nContent-Type: multipart/mixed; boundary=inner;"
        " name=attached.mime\n\n"
        "--inner\nContent-Type: text/plain\n\nAttachment body\n"
        "--inner--\n--outer--\n")))
    (should (equal "Main body" (tessera-x-item-body item)))
    (let ((attachments
           (cdr (assoc "Attachments / MIME parts"
                       (tessera-x-item-metadata item)))))
      (should (equal attachments "attached.mime (multipart/mixed)"))
      (should-not (text-properties-at 0 attachments))
      (should-not (next-property-change 0 attachments)))))

(ert-deftest tessera-x-multipart-ignores-spoofed-parameter ()
  (let ((item (make-tessera-x-item :id "spoofed-multipart")))
    (tessera-x-read-message
     item
     (lambda ()
       (insert
        "MIME-Version: 1.0\n"
        "Content-Type: multipart/mixed; boundary=x;"
        " tessera-x--attachment=\"SPOOFED\"\n\n"
        "--x\nContent-Type: text/plain\n\nReal body\n"
        "--x--\n")))
    (should (equal (tessera-x-item-body item) "Real body"))
    (should-not (tessera-x-item-note item))
    (should-not (assoc "Attachments / MIME parts"
                       (tessera-x-item-metadata item)))))

(ert-deftest tessera-x-multipart-dispositions-control-bodies ()
  (dolist (type '("mixed" "alternative"))
    (dolist (disposition '(nil "inline" "attachment" "x-review"))
      (let ((item (make-tessera-x-item :id "multipart")))
        (tessera-x-read-message
         item
         (lambda ()
           (insert "Content-Type: multipart/" type "; boundary=x\n")
           (when disposition
             (insert "Content-Disposition: " disposition "\n"))
           (insert "\n--x\nContent-Type: text/plain\n\n"
                   "Container body\n--x--\n")))
        (if (member disposition '(nil "inline"))
            (progn
              (should (equal (tessera-x-item-body item)
                             "Container body"))
              (should-not (assoc "Attachments / MIME parts"
                                 (tessera-x-item-metadata item))))
          (should-not (tessera-x-item-body item))
          (should
           (equal (cdr (assoc "Attachments / MIME parts"
                              (tessera-x-item-metadata item)))
                  (format "unnamed attachment (multipart/%s)"
                          type))))))))

(ert-deftest tessera-x-inline-multipart-filenames-preserve-bodies ()
  (dolist (type '("mixed" "alternative"))
    (let ((item (make-tessera-x-item :id "inline-multipart")))
      (tessera-x-read-message
       item
       (lambda ()
         (insert
          "Content-Type: multipart/" type "; boundary=inner\n"
          "Content-Disposition: inline; filename=body.mime\n\n"
          "--inner\nContent-Type: text/plain\n\nInline body\n"
          "--inner\nContent-Type: text/plain\n"
          "Content-Disposition: attachment; filename=notes.txt\n\n"
          "Attachment body\n--inner--\n")))
      (should (equal (tessera-x-item-body item) "Inline body"))
      (should-not (tessera-x-item-note item))
      (when (equal type "mixed")
        (should (equal (cdr (assoc "Attachments / MIME parts"
                                   (tessera-x-item-metadata item)))
                       "notes.txt (text/plain)"))))))

(ert-deftest tessera-x-mime-archives-remain-metadata ()
  (let* ((decoders '(("application/ms-tnef" t "tnef" "-f" "-" "-C")
                     ("application/zip" t "unzip" "-x" "%f" "-d")))
         (mm-archive-decoders (copy-tree decoders))
         (item (make-tessera-x-item :id "archives"))
         (calls 0))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (&rest _) "/available/decoder"))
              ((symbol-function 'mm-dissect-archive)
               (lambda (handle)
                 (cl-incf calls)
                 handle)))
      (tessera-x-read-message
       item
       (lambda ()
         (insert
          "Content-Type: multipart/mixed; boundary=outer\n\n"
          "--outer\nContent-Type: text/plain\n\nMain body\n"
          "--outer\nContent-Type: application/ms-tnef\n"
          "Content-Disposition: attachment; filename=winmail.dat\n\n"
          "TNEF payload\n"
          "--outer\nContent-Type: application/zip\n"
          "Content-Disposition: attachment; filename=archive.zip\n\n"
          "ZIP payload\n--outer--\n"))))
    (should (= calls 0))
    (should (equal mm-archive-decoders decoders))
    (should (equal (tessera-x-item-body item) "Main body"))
    (should-not (tessera-x-item-note item))
    (should
     (equal
      (cdr (assoc "Attachments / MIME parts"
                  (tessera-x-item-metadata item)))
      (concat "winmail.dat (application/ms-tnef), "
              "archive.zip (application/zip)")))))

(ert-deftest tessera-x-encrypted-body-never-runs-crypto ()
  (let ((item (tessera-x-tests--item "encrypted"))
        (smime (make-tessera-x-item :id "smime"))
        (mm-verify-option 'always)
        (mm-decrypt-option 'always))
    (cl-letf (((symbol-function 'mml2015-decrypt)
               (lambda (&rest _) (ert-fail "Unexpected decryption")))
              ((symbol-function 'mm-possibly-verify-or-decrypt)
               (lambda (&rest _)
                 (ert-fail "Unexpected crypto verification"))))
      (let ((copy (symbol-function 'mm-copy-to-buffer))
            (copies 0))
        (cl-letf (((symbol-function 'mm-copy-to-buffer)
                   (lambda ()
                     (cl-incf copies)
                     (funcall copy))))
          (tessera-x-read-message
           item
           (lambda ()
             (insert
              "MIME-Version: 1.0\n"
              "Content-Type: multipart/encrypted;"
              " boundary=encrypted;\n"
              " protocol=\"application/pgp-encrypted\"\n\n"
              "--encrypted\n"
              "Content-Type: application/pgp-encrypted\n\n"
              "Version: 1\n"
              "--encrypted\n"
              "Content-Type: application/octet-stream\n\n"
              "Opaque test payload\n--encrypted--\n"))))
        (should (= copies 1)))
      (tessera-x-read-message
       smime
       (lambda ()
         (insert
          "MIME-Version: 1.0\n"
          "Content-Type: application/pkcs7-mime;\n"
          " smime-type=signed-data; name=smime.p7m\n"
          "Content-Transfer-Encoding: base64\n\n"
          "T3BhcXVl\n"))))
    (should (string-match-p "not decrypted"
                            (tessera-x-item-body item)))
    (should-not (tessera-x-item-body smime))
    (should (equal (tessera-x-item-note smime)
                   "No extractable text body"))
    (should (equal (cdr (assoc "Attachments / MIME parts"
                               (tessera-x-item-metadata smime)))
                   "smime.p7m (application/pkcs7-mime)"))))

(ert-deftest tessera-x-mime-ignores-untrusted-transfer-encodings ()
  (let ((probe "(tessera-x-tests--cte-probe)"))
    (pcase-dolist
        (`(,name ,message ,expected)
         `(("plain"
            ,(concat "Content-Type: text/plain\n"
                     "Content-Transfer-Encoding: eval-region\n\n"
                     probe "\n")
            ,probe)
           ("html"
            ,(concat "Content-Type: text/html\n"
                     "Content-Transfer-Encoding:"
                     " (note) EVAL-REGION\n\n"
                     probe "<p>Body</p>\n")
            ,(concat probe "\n\nBody"))
           ("mixed"
            ,(concat "Content-Type: multipart/mixed;"
                     " boundary=outer\n\n"
                     "--outer\nContent-Type: text/plain\n"
                     "Content-Transfer-Encoding: eval-region\n\n"
                     probe "\n--outer--\n")
            ,probe)))
      (ert-info ((format "Transfer-Encoding case: %s" name))
        (let ((item (make-tessera-x-item :id name))
              evaluated)
          (cl-letf (((symbol-function 'tessera-x-tests--cte-probe)
                     (lambda () (setq evaluated t))))
            (tessera-x-read-message
             item (lambda () (insert message))))
          (should-not evaluated)
          (should (equal (tessera-x-item-body item) expected))
          (should-not (tessera-x-item-note item))))))
  (let ((item (make-tessera-x-item :id "uuencode"))
        (payload "begin 644 a.txt\n#0V%T\n`\nend")
        (orig-require (symbol-function 'require)))
    (cl-progv '(features) (list (remq 'mm-uu features))
      (cl-letf (((symbol-function 'require)
                 (lambda (feature &rest args)
                   (when (eq feature 'mm-uu)
                     (ert-fail "Unexpected mm-uu load"))
                   (apply orig-require feature args)))
                ((symbol-function 'call-process)
                 (lambda (&rest _)
                   (ert-fail "Unexpected call-process")))
                ((symbol-function 'call-process-region)
                 (lambda (&rest _)
                   (ert-fail "Unexpected call-process-region"))))
        (tessera-x-read-message
         item
         (lambda ()
           (insert "Content-Type: text/plain\n"
                   "Content-Transfer-Encoding: x-uuencode\n\n"
                   payload "\n")))
        (should-not (featurep 'mm-uu))
        (should (equal (tessera-x-item-body item) payload))
        (should-not (tessera-x-item-note item))))))

(ert-deftest tessera-x-mime-whitespace-multipart-reports-no-body ()
  (dolist (type '("mixed" "alternative"))
    (let ((item (make-tessera-x-item :id "blank-multipart")))
      (tessera-x-read-message
       item
       (lambda ()
         (insert
          "MIME-Version: 1.0\n"
          "Content-Type: multipart/" type "; boundary=blank\n\n"
          "--blank\nContent-Type: text/plain\n\n   \n"
          "--blank\nContent-Type: text/plain\n\n\t \n"
          "--blank--\n")))
      (should-not (tessera-x-item-body item))
      (should (equal (tessera-x-item-note item)
                     "No extractable text body")))))

(ert-deftest tessera-x-html-text-isolates-shr-renderers ()
  (let ((shr-use-xwidgets-for-media t)
        (shr-external-rendering-functions
         (list (cons 'p
                     (lambda (&rest _)
                       (ert-fail "Unexpected external renderer"))))))
    (cl-letf (((symbol-function 'make-xwidget)
               (lambda (&rest _)
                 (ert-fail "Unexpected xwidget"))))
      (should
       (string-match-p
        "Plain"
        (tessera-x-html-text
         (concat "<video src=\"https://example.invalid/v.mp4\">"
                 "</video><p>Plain</p>")))))))

;;;; Message identity and subthreads

(ert-deftest tessera-x-message-ids-preserve-reference-boundaries ()
  (let* ((root (tessera-x-tests--item "root@example"))
         (child (tessera-x-tests--item
                 "child@example"
                 (tessera-x-message-ids
                  "(parent) <root@example><missing@example>")))
         (other (tessera-x-tests--item
                 "other@example"
                 (tessera-x-message-ids
                  "(parent) <unrelated@example>"))))
    (should (equal (tessera-x-item-references child)
                   '("root@example" "missing@example")))
    (should (equal (tessera-x-subthread (list root child other) root)
                   (list root child)))
    (setf (tessera-x-item-subject other) "Unrelated")
    (tessera-x-group-threads (list root child other))
    (should (equal (tessera-x-item-group other) "Unrelated")))
  (should
   (equal (tessera-x-message-ids
           ["(comment <fake@example>) <one@example>\r\n <two@example>"
            "bare@example" nil "(comment only)"])
          '("one@example" "two@example" "bare@example"))))

(ert-deftest tessera-x-subthreads-handle-missing-parents-and-cycles ()
  (let* ((root (tessera-x-tests--item "root"))
         (child (tessera-x-tests--item "child" '("root" "missing")))
         (grand (tessera-x-tests--item "grand" '("child")))
         (sibling (tessera-x-tests--item "sibling" '("root")))
         (other (tessera-x-tests--item "other"))
         (items (list grand child other sibling root)))
    (should (equal (tessera-x-subthread items child)
                   (list grand child)))
    (setf (tessera-x-item-references root) '("grand"))
    (should (= (length (tessera-x-subthread items root)) 4))
    (should (= (length (tessera-x-group-threads items)) 5))
    (should (equal (tessera-x-item-group other) "Full subject"))))

;;;; Gnus metadata, selection, and Agent content

(ert-deftest tessera-x-gnus-labels-retain-native-metadata ()
  (let ((header (make-full-mail-header
                 1 "Subject" "Sender" "" "<id>" "" 0 0 nil
                 (copy-tree
                  '((x-gm-labels . "(shared \"Gmail\")")
                    (Keywords . "shared, News,  ")
                    (TO . "Recipient <to@example.invalid>")))))
        (gnus-registry-db t))
    (cl-letf (((symbol-function 'gnus-registry-get-id-key)
               (lambda (_id _key) '(shared " Registry\nlabel "))))
      (let ((metadata (tessera-x-item-metadata
                       (tessera-x-gnus--item header "group"))))
        (should (equal (cdr (assoc "Labels" metadata))
                       "shared,Registry label,Gmail,News"))
        (should (equal (cdr (assoc "To" metadata))
                       "Recipient <to@example.invalid>")))
      (dolist (value '("#1=(x . #1#)" "(x . y)" "((nested))"))
        (setcdr (assq 'x-gm-labels (mail-header-extra header)) value)
        (let ((metadata (tessera-x-item-metadata
                         (tessera-x-gnus--item header "group"))))
          (should (equal (cdr (assoc "Labels" metadata))
                         "shared,Registry label,News")))))))

(ert-deftest tessera-x-gnus-download-marks-respect-narrowing ()
  (dolist (adapter '(nil flat months))
    (tessera-x-tests--with-snapshots
      (with-temp-buffer
        (let ((gnus-summary-mode-hook nil))
          (gnus-summary-mode))
        (let ((gnus-agent t)
              (gnus-show-threads nil)
              (gnus-summary-default-score 0)
              (gnus-summary-display-arrow t)
              (tessera--entry-backends
               (copy-hash-table tessera--entry-backends))
              (tessera-glyph-style 'ascii)
              (tessera-month-grouping (eq adapter 'months))
              (tessera-x-gnus-body-policy 'download)
              downloaded)
          (let ((inhibit-read-only t))
            (tessera-tests--gnus-rows '(0 0 0)))
          (setq-local gnus-newsgroup-name "group"
                      gnus-newsgroup-undownloaded '(1 2 3)
                      gnus-newsgroup-agentized t
                      gnus-summary-mark-positions '((download . 2)))
          (dolist (number '(1 2 3))
            (gnus-summary-goto-subject number nil t)
            (gnus-summary-update-download-mark number))
          (when adapter
            (setq-local tessera-gnus-summary--active t
                        tessera--month-enabled
                        (eq adapter 'months))
            (tessera-gnus-summary--register)
            (tessera-gnus-summary--prepare)
            (add-hook 'gnus-summary-update-hook
                      #'tessera-gnus-summary--update-line t t))
          (gnus-summary-goto-subject 2 nil t)
          (should (markerp overlay-arrow-position))
          (should (equal (get-text-property
                          overlay-arrow-position 'gnus-number)
                         2))
          (goto-char (point-min))
          (forward-line 2)
          (forward-char 6)
          (set-mark (point))
          (setq mark-active t)
          (goto-char (+ (point-min) 7))
          (narrow-to-region
           (+ (point-min) 5)
           (save-excursion (forward-line 1) (+ (point) 8)))
          (cl-letf
              (((symbol-function 'tessera-x-gnus--available-p)
                (lambda (_item) downloaded))
               ((symbol-function 'gnus-find-method-for-group)
                (lambda (_) '(nnmaildir "fixture")))
               ((symbol-function 'gnus-agent-method-p)
                (lambda (_) t))
               ((symbol-function 'gnus-agent-fetch-articles)
                (lambda (_group numbers)
                  (should (equal numbers '(1 3)))
                  (setq downloaded t)))
               ((symbol-function 'tessera-x-gnus--read-body)
                (lambda (item)
                  (setf (tessera-x-item-body item) "Downloaded"))))
            (tessera-tests--check-redraw-positions
             'gnus-number
             (lambda ()
               (let* ((items
                       (mapcar
                        (lambda (number)
                          (make-tessera-x-item
                           :id (cons "group" number)))
                        '(1 3)))
                      (context (tessera-x-gnus--build-context
                                items "Selected" nil)))
                 (should (eq (tessera-x-context-state context)
                             'ready))))))
          (should (equal gnus-newsgroup-undownloaded '(2)))
          (save-restriction
            (widen)
            (should (markerp overlay-arrow-position))
            (should (equal (get-text-property
                            overlay-arrow-position 'gnus-number)
                           2))
            (dolist (number '(1 2 3))
              (gnus-summary-goto-subject number nil t)
              (should
               (eq (char-after (+ (line-beginning-position) 2))
                   (if (= number 2)
                       gnus-undownloaded-mark
                     gnus-downloaded-mark))))))))))

(ert-deftest tessera-x-gnus-build-context-handles-cancelled-download
    ()
  (tessera-x-tests--with-snapshots
    (dolist (action '(kill supersede))
      (ert-info ((format "Download cancellation: %s" action))
        (tessera-tests--with-buffers
         ((source " *Gnus doomed source*")
          (unrelated " *Unrelated narrowed*"))
         (let ((gnus-agent t)
               (tessera-x-gnus-body-policy 'download)
               (read-calls 0)
               (items
                (list (make-tessera-x-item
                       :id '("group" . 2)
                       :message-id "2"
                       :references '("1")
                       :subject "Reply")
                      (make-tessera-x-item
                       :id '("group" . 1)
                       :message-id "1"
                       :subject "Root")))
               context replacement)
           (with-current-buffer unrelated
             (insert "alpha\nbeta\ngamma\ndelta\n")
             (narrow-to-region 7 18)
             (goto-char 9)
             (set-mark 14)
             (setq mark-active t))
           (with-current-buffer source
             (insert "source line one\nsource line two\n")
             (narrow-to-region 3 20)
             (goto-char 5)
             (set-mark 12)
             (setq mark-active nil)
             (cl-letf
                 (((symbol-function 'tessera-x-gnus--download)
                   (lambda (_items)
                     (pcase action
                       ('kill
                        (set-buffer unrelated)
                        (kill-buffer source))
                       ('supersede
                        (widen)
                        (goto-char (point-max))
                        (setq replacement
                              (tessera-x-context-start
                               'gnus "Replacement" nil))))))
                  ((symbol-function 'tessera-x-gnus--read-body)
                   (lambda (_item) (cl-incf read-calls))))
               (setq context
                     (tessera-x-gnus--build-context
                      items "Selected" nil))))
           (should (eq (tessera-x-context-state context) 'cancelled))
           (should-not (tessera-x-context-buffer context))
           (should (zerop read-calls))
           (should (equal (tessera-x-context-items context) items))
           (should
            (cl-every
             (lambda (item)
               (and (null (tessera-x-item-body item))
                    (null (tessera-x-item-group item))))
             items))
           (with-current-buffer unrelated
             (should (buffer-narrowed-p))
             (should (= (point-min) 7))
             (should (= (point-max) 18))
             (should (= (point) 9))
             (should (= (mark t) 14))
             (should mark-active))
           (if (eq action 'kill)
               (should-not (buffer-live-p source))
             (with-current-buffer source
               (should (buffer-narrowed-p))
               (should (= (point-min) 3))
               (should (= (point-max) 20))
               (should (= (point) 5))
               (should (= (mark t) 12))
               (should-not mark-active)
               (should (eq tessera-x--pending-context replacement))
               (tessera-x-cancel-context)))))))))

(ert-deftest tessera-x-gnus-agent-policy-keeps-local-today-offline ()
  (tessera-x-tests--with-snapshots
    (let* ((directory (make-temp-file "tessera-agent-" t))
           (gnus-agent t)
           (tessera-x-gnus-body-policy 'download)
           (item (tessera-x-tests--item "agent"))
           (missing (tessera-x-tests--item "missing"))
           fetched refreshed)
      (setf (tessera-x-item-id item) '("group" . 1)
            (tessera-x-item-id missing) '("group" . 2))
      (unwind-protect
          (cl-letf
              (((symbol-function 'tessera-x-gnus--agent-file)
                (lambda (_group name)
                  (expand-file-name name directory)))
               ((symbol-function 'gnus-find-method-for-group)
                (lambda (_) '(nnmaildir "fixture")))
               ((symbol-function 'gnus-agent-method-p)
                (lambda (_) t))
               ((symbol-function 'gnus-agent-fetch-articles)
                (lambda (_group numbers)
                  (setq fetched numbers)
                  (with-temp-file (expand-file-name "1" directory)
                    (insert
                     "Content-Type: text/plain; charset=utf-8\n"
                     "Content-Transfer-Encoding: quoted-printable\n\n"
                     "caf=C3=A9\n"))
                  (error "Second article unavailable")))
               ((symbol-function 'gnus-summary-update-download-mark)
                (lambda (number) (push number refreshed)))
               ((symbol-function 'gnus-agent-request-article)
                (lambda (_number _group)
                  (insert-file-contents-literally
                   (expand-file-name "1" directory)) t)))
            (with-temp-buffer
              (let ((context (tessera-x-gnus--build-context
                              (list item) "Today" t)))
                (should-not fetched)
                (should (eq (tessera-x-context-state context) 'ready))
                (should (string-match-p
                         "absent" (tessera-x-item-note item))))
              (setq-local major-mode 'gnus-summary-mode)
              (setq-local gnus-summary-buffer (current-buffer))
              (setq-local gnus-newsgroup-name "group")
              (tessera-tests--gnus-rows '(0 1))
              (setq-local gnus-newsgroup-undownloaded '(1 2))
              (tessera-x-gnus--build-context
               (list item missing) "Selected" nil)
              (should (equal fetched '(1 2)))
              (should (equal refreshed '(1)))
              (should (equal gnus-newsgroup-undownloaded '(2)))
              (should (= (point) (point-min)))
              (should-not (tessera-x-item-note item))
              (should (string-match-p
                       "Second article unavailable"
                       (tessera-x-item-note missing)))
              (should (string-match-p "café"
                                      (tessera-x-item-body item)))))
        (delete-directory directory t)))))

(ert-deftest tessera-x-gnus-expanded-subthreads-preserve-order ()
  (with-temp-buffer
    (insert (propertize "row\n" 'gnus-number 1))
    (goto-char (point-min))
    (let* ((gnus-newsgroup-name "group")
           (items (cl-loop for id from 1 to 3
                           collect
                           (make-tessera-x-item
                            :id (cons "group" id)
                            :message-id (number-to-string id)
                            :references (and (> id 1) '("1"))
                            :subject (format "Subject %d" id)))))
      (dolist (loaded (list (list (car items))
                            (list (car items) (nth 2 items))))
        (cl-letf (((symbol-function 'tessera-x-gnus--items)
                   (lambda () (copy-sequence loaded)))
                  ((symbol-function 'tessera-x-gnus--overview)
                   (lambda (_groups)
                     (append items (list (cadr items)))))
                  ((symbol-function 'tessera-x-gnus--build-context)
                   (lambda (selected _scope _local-only)
                     (tessera-x-group-threads selected))))
          (let ((selected
                 (tessera-x-gnus-prepare-subthread-context t)))
            (should (equal (mapcar #'tessera-x-item-message-id
                                   selected)
                           (if (cdr loaded) '("1" "3" "2")
                             '("1" "2" "3"))))
            (dolist (item selected)
              (should (equal (tessera-x-item-group item)
                             "Subject 1")))))))))

(ert-deftest tessera-x-gnus-selection-uses-native-data-without-layout
    ()
  (with-temp-buffer
    (setq-local major-mode 'gnus-summary-mode)
    (setq-local gnus-summary-buffer (current-buffer))
    (setq-local gnus-newsgroup-name "example")
    (tessera-tests--gnus-rows '(0 1 0 1 2))
    (setq-local gnus-show-threads t)
    (setq-local gnus-newsgroup-processable '(1 4))
    (setq-local gnus-newsgroup-process-stack '((2 3)))
    (let ((all (tessera-x-gnus--items))
          (factory (symbol-function 'tessera-x-gnus--item))
          (count 0) items)
      (cl-letf (((symbol-function 'tessera-x-gnus--item)
                 (lambda (header group)
                   (cl-incf count)
                   (funcall factory header group))))
        (setq items (tessera-x-gnus--items t)))
      (should (= count 2))
      (should (equal gnus-newsgroup-process-stack '((2 3))))
      (should (equal gnus-newsgroup-processable '(1 4)))
      (should (equal (tessera-x-gnus--items t) items))
      (should (equal gnus-newsgroup-process-stack '((2 3))))
      (should (equal (mapcar (lambda (item)
                               (cdr (tessera-x-item-id item)))
                             items) '(1 4)))
      (should (equal items (list (car all) (nth 3 all))))
      (should (equal (tessera-x-item-parent (cadr items))
                     "thread-3@test.invalid"))
      (should-not (tessera-x-item-references (cadr items)))
      (should (equal (tessera-x-subthread all (nth 2 all))
                     (nthcdr 2 all))))
    (should (= (point) (point-min)))))

(ert-deftest tessera-x-gnus-dummy-root-resets-parent-stack ()
  (with-temp-buffer
    (let ((gnus-summary-mode-hook nil))
      (gnus-summary-mode))
    (setq-local gnus-summary-buffer (current-buffer)
                gnus-newsgroup-name "example"
                gnus-newsgroup-data nil
                gnus-newsgroup-limit '(1 2 3 4)
                gnus-summary-line-format-spec '(insert "   row\n")
                gnus-summary-dummy-line-format-spec
                '(insert "   dummy\n"))
    (let* ((gnus-show-threads t)
           (gnus-summary-make-false-root 'dummy)
           (gnus-summary-highlight nil)
           (inhibit-read-only t)
           (h1 (make-full-mail-header
                1 "First" "A" "" "<1@example>" ""))
           (h2 (make-full-mail-header
                2 "Orphan" "B" "" "<2@example>" ""))
           (h3 (make-full-mail-header
                3 "Orphan" "C" "" "<3@example>" ""))
           (h4 (make-full-mail-header
                4 "Orphan" "D" "" "<4@example>" "")))
      (gnus-summary-prepare-threads
       (list (list h1)
             (list "Orphan" (list h2 (list h3)) (list h4))))
      (setq gnus-newsgroup-data (nreverse gnus-newsgroup-data))
      (let ((items (tessera-x-gnus--items)))
        (should (equal (mapcar #'tessera-x-item-parent items)
                       '(nil nil "2@example" nil)))
        (should (equal (mapcar #'tessera-x-item-id
                               (tessera-x-subthread
                                items (nth 0 items)))
                       '(("example" . 1))))
        (should (equal (mapcar #'tessera-x-item-id
                               (tessera-x-subthread
                                items (nth 1 items)))
                       '(("example" . 2) ("example" . 3))))
        (should (equal (mapcar #'tessera-x-item-id
                               (tessera-x-subthread
                                items (nth 3 items)))
                       '(("example" . 4)))))
      (save-restriction
        (goto-char (point-min))
        (forward-line 2)
        (narrow-to-region (point) (point-max))
        (should (equal (mapcar #'tessera-x-item-parent
                               (tessera-x-gnus--items))
                       '(nil nil "2@example" nil)))))))

(ert-deftest tessera-x-gnus-sparse-headers-preserve-threads ()
  (tessera-x-tests--with-snapshots
    (with-temp-buffer
      (let ((gnus-summary-mode-hook nil))
        (gnus-summary-mode))
      (setq-local gnus-summary-buffer (current-buffer)
                  gnus-newsgroup-name "example"
                  gnus-newsgroup-data nil
                  gnus-show-threads t)
      (let ((inhibit-read-only t)
            (gnus-agent t)
            (tessera-x-gnus-body-policy 'download)
            (tessera-x-gnus-subthread-scope 'results))
        (pcase-dolist
            (`(,number ,level ,subject ,mid)
             '((1 0 "Thread A" "<1@example>")
               (-1 1 "Sparse mid" "<sparse-mid@example>")
               (2 2 "Reply across gap" "<2@example>")
               (0 0 "Zero placeholder" "")
               (-2 0 "Sparse root" "<sparse-root@example>")
               (3 1 "Sibling A" "<3@example>")
               (4 1 "Sibling B" "<4@example>")))
          (let ((start (point))
                (header (make-full-mail-header
                         number subject "Author" "" mid "")))
            (insert (propertize (format "   %s\n" subject)
                                'gnus-number number))
            (push (gnus-data-make
                   number gnus-unread-mark (1+ start) header level)
                  gnus-newsgroup-data)))
        (setq gnus-newsgroup-data (nreverse gnus-newsgroup-data))
        (let ((items (tessera-x-gnus--items)))
          (should (equal (mapcar #'tessera-x-item-id items)
                         '(("example" . 1) ("example" . 2)
                           ("example" . 3) ("example" . 4))))
          (should (equal (mapcar #'tessera-x-item-parent items)
                         '(nil "1@example"
                               "sparse-root@example"
                               "sparse-root@example")))
          (should (equal (mapcar #'tessera-x-item-id
                                 (tessera-x-subthread
                                  items (nth 0 items)))
                         '(("example" . 1) ("example" . 2))))
          (should (equal (mapcar #'tessera-x-item-id
                                 (tessera-x-subthread
                                  items (nth 2 items)))
                         '(("example" . 3))))
          (let ((grouped (tessera-x-group-threads items)))
            (should (equal (mapcar #'tessera-x-item-group grouped)
                           '("Thread A" "Thread A"
                             "Sibling A" "Sibling A")))))
        (let (fetched)
          (cl-letf
              (((symbol-function 'tessera-x-gnus--available-p)
                (lambda (_item) nil))
               ((symbol-function 'gnus-find-method-for-group)
                (lambda (_) '(nnmaildir "fixture")))
               ((symbol-function 'gnus-agent-method-p)
                (lambda (_) t))
               ((symbol-function 'gnus-agent-fetch-articles)
                (lambda (_group numbers)
                  (setq fetched numbers)))
               ((symbol-function 'tessera-x-gnus--read-body)
                (lambda (item)
                  (setf (tessera-x-item-body item) "Body"))))
            (setq-local gnus-newsgroup-processable '(-1 0 1 -2 3))
            (let ((context (tessera-x-gnus-prepare-context)))
              (should (eq (tessera-x-context-state context) 'ready))
              (should (equal fetched '(1 3)))
              (should (equal (mapcar #'tessera-x-item-id
                                     (tessera-x-context-items
                                      context))
                             '(("example" . 1) ("example" . 3)))))
            (setq fetched nil)
            (setq-local gnus-newsgroup-processable nil)
            (goto-char (point-min))
            (let ((context
                   (tessera-x-gnus-prepare-subthread-context)))
              (should (eq (tessera-x-context-state context) 'ready))
              (should (equal fetched '(1 2)))
              (should (equal (mapcar #'tessera-x-item-id
                                     (tessera-x-context-items
                                      context))
                             '(("example" . 1) ("example" . 2)))))
            (setq fetched nil)
            (goto-char (point-min))
            (forward-line 1)
            (should (= (gnus-summary-article-number) -1))
            (should-error (tessera-x-gnus-prepare-context)
                          :type 'user-error)
            (should-error (tessera-x-gnus-prepare-subthread-context)
                          :type 'user-error)
            (should-not fetched)))))))

(ert-deftest tessera-x-gnus-overview-filters-dates-and-keeps-headers
    ()
  (let* ((file (make-temp-file "tessera-overview-"))
         (bounds (tessera-x-today-bounds))
         (start (car bounds))
         (end (cdr bounds))
         (read-labels
          (symbol-function 'tessera-gnus-summary-label-data))
         (parse-date (symbol-function 'date-to-time))
         (label-count 0)
         (date-count 0)
         (gnus-agent t))
    (unwind-protect
        (progn
          (with-temp-file file
            (cl-loop
             for date in (list (time-subtract start 1) start end)
             for number from 1
             do
             (nnheader-insert-nov
              (make-full-mail-header
               number "日本語 review" "Full Name <full@test.invalid>"
               (let ((system-time-locale "C"))
                 (format-time-string "%a, %d %b %Y %T %z" date))
               (format "<%d@test.invalid>" number)
               "<root@test.invalid>" 100 5 nil
               '((Keywords . "design,review"))))))
          (cl-letf
              (((symbol-function 'tessera-x-gnus--agent-file)
                (lambda (&rest _) file))
               ((symbol-function 'gnus-find-method-for-group)
                (lambda (_) '(nnmaildir "fixture")))
               ((symbol-function 'gnus-agent-method-p)
                (lambda (_) t))
               ((symbol-function 'tessera-gnus-summary-label-data)
                (lambda (header)
                  (cl-incf label-count)
                  (funcall read-labels header)))
               ((symbol-function 'date-to-time)
                (lambda (date)
                  (cl-incf date-count)
                  (funcall parse-date date))))
            (let ((items
                   (tessera-x-gnus--overview '("group") bounds)))
              (should (= (length items) 1))
              (should (= label-count 1))
              (should (= date-count 3))
              (should (equal (tessera-x-item-id (car items))
                             '("group" . 2)))
              (should (equal (tessera-x-item-subject (car items))
                             "日本語 review"))
              (should (equal
                       (cdr
                        (assoc "Labels"
                               (tessera-x-item-metadata (car items))))
                       "design,review")))
            (setq label-count 0 date-count 0)
            (should (= (length (tessera-x-gnus--overview '("group")))
                       3))
            (should (= label-count 3))
            (should (= date-count 3))))
      (delete-file file))))

(ert-deftest tessera-x-gnus-overview-skips-blank-and-malformed ()
  (let ((file (make-temp-file "tessera-overview-"))
        (gnus-agent t))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert
             "\n"
             "1\tFirst\tA <a@test.invalid>\t"
             "Tue, 8 Sep 2026 12:00:00 +0800\t"
             "<1@test.invalid>\t\t10\t1\n"
             "2\tSecond\tB <b@test.invalid>\t"
             "Tue, 8 Sep 2026 12:01:00 +0800\t"
             "<2@test.invalid>\t<1@test.invalid>\t20\t2\n"
             "3\tThird\tC <c@test.invalid>\t"
             "Tue, 8 Sep 2026 12:02:00 +0800\t"
             "<3@test.invalid>\t<2@test.invalid>\t30\t3\n"
             "\n"
             "10\n"
             "corrupt\n"
             "0\tZero\tZ\t\t<0@test.invalid>\t\t0\t0\n"
             "4\tFourth\tD <d@test.invalid>\t"
             "Tue, 8 Sep 2026 12:03:00 +0800\t"
             "<4@test.invalid>\t\t40\t4\t"
             "Xref: news.invalid group:4\t"
             "Keywords: design,review\n"))
          (cl-letf (((symbol-function 'tessera-x-gnus--agent-file)
                     (lambda (&rest _) file))
                    ((symbol-function 'gnus-find-method-for-group)
                     (lambda (_) '(nnmaildir "fixture")))
                    ((symbol-function 'gnus-agent-method-p)
                     (lambda (_) t)))
            (let ((items (tessera-x-gnus--overview '("group"))))
              (should (equal (mapcar #'tessera-x-item-id items)
                             '(("group" . 1) ("group" . 2)
                               ("group" . 3) ("group" . 4))))
              (should (equal (mapcar #'tessera-x-item-subject items)
                             '("First" "Second" "Third" "Fourth")))
              (should (equal (mapcar #'tessera-x-item-message-id
                                     items)
                             '("1@test.invalid" "2@test.invalid"
                               "3@test.invalid" "4@test.invalid")))
              (should (equal (tessera-x-item-references (nth 1 items))
                             '("1@test.invalid")))
              (should (equal (tessera-x-item-references (nth 2 items))
                             '("2@test.invalid")))
              (should
               (equal (cdr (assoc "Labels"
                                  (tessera-x-item-metadata
                                   (nth 3 items))))
                      "design,review")))))
      (delete-file file))))

(ert-deftest tessera-x-gnus-omits-fake-message-ids ()
  (let ((file (make-temp-file "tessera-overview-"))
        (parse-nov (symbol-function 'nnheader-parse-nov))
        (before-fake nnheader-fake-message-id)
        (gnus-agent t)
        seen-group seen-raw)
    (unwind-protect
        (progn
          (with-temp-file file
            (insert
             "1\tNo ID\tA <a@test.invalid>\t"
             "Tue, 8 Sep 2026 12:00:00 +0800\t\t\t10\t1\n"))
          (with-temp-buffer
            (setq-local gnus-newsgroup-name "other-group")
            (cl-letf (((symbol-function 'tessera-x-gnus--agent-file)
                       (lambda (&rest _) file))
                      ((symbol-function 'gnus-find-method-for-group)
                       (lambda (_) '(nnmaildir "fixture")))
                      ((symbol-function 'gnus-agent-method-p)
                       (lambda (_) t))
                      ((symbol-function 'nnheader-parse-nov)
                       (lambda (&optional number)
                         (setq seen-group gnus-newsgroup-name
                               seen-raw (funcall parse-nov number)))))
              (let ((items (tessera-x-gnus--overview '("group"))))
                (should (equal seen-group "group"))
                (should (nnheader-fake-message-id-p
                         (mail-header-message-id seen-raw)))
                (should (= (length items) 1))
                (should (equal (tessera-x-item-id (car items))
                               '("group" . 1)))
                (should-not (tessera-x-item-message-id (car items)))
                (should (equal (tessera-x--identity (car items))
                               '("group" . 1))))))
          (should (equal nnheader-fake-message-id before-fake)))
      (delete-file file)))
  (with-temp-buffer
    (let ((gnus-summary-mode-hook nil))
      (gnus-summary-mode))
    (setq-local gnus-summary-buffer (current-buffer)
                gnus-newsgroup-name "example"
                gnus-newsgroup-data nil
                gnus-show-threads t)
    (let ((inhibit-read-only t))
      (pcase-dolist
          (`(,number ,level ,subject ,mid)
           '((1 0 "Nameless root" "fake+none+example+1")
             (2 1 "Reply" "<2@example>")))
        (let ((start (point))
              (header (make-full-mail-header
                       number subject "Author" "" mid "")))
          (insert (propertize (format "   %s\n" subject)
                              'gnus-number number))
          (push (gnus-data-make
                 number gnus-unread-mark (1+ start) header level)
                gnus-newsgroup-data)))
      (setq gnus-newsgroup-data (nreverse gnus-newsgroup-data))
      (let ((items (tessera-x-gnus--items)))
        (should-not (tessera-x-item-message-id (nth 0 items)))
        (should (equal (tessera-x--identity (nth 0 items))
                       '("example" . 1)))
        (should (equal (tessera-x-item-parent (nth 1 items))
                       '("example" . 1)))
        (should (equal (mapcar #'tessera-x-item-id
                               (tessera-x-subthread
                                items (nth 0 items)))
                       '(("example" . 1) ("example" . 2))))))))

(ert-deftest tessera-x-gnus-overview-preserves-tie-order ()
  (let ((file (make-temp-file "tessera-overview-"))
        (gnus-agent t))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert
             "1\tRelease 1.0\tA <a@test.invalid>\t"
             "Tue, 8 Sep 2026 12:00:00 +0800\t"
             "<1@test.invalid>\t\t10\t1\n"
             "2\tRe: Release 1.0\tB <b@test.invalid>\t"
             "Tue, 8 Sep 2026 12:00:00 +0800\t"
             "<2@test.invalid>\t<1@test.invalid>\t20\t2\n"
             "3\tDateless first\tC <c@test.invalid>\t\t"
             "<3@test.invalid>\t\t30\t3\n"
             "4\tDateless second\tD <d@test.invalid>\t"
             "invalid-date\t<4@test.invalid>\t\t40\t4\n"))
          (cl-letf (((symbol-function 'tessera-x-gnus--agent-file)
                     (lambda (&rest _) file))
                    ((symbol-function 'gnus-find-method-for-group)
                     (lambda (_) '(nnmaildir "fixture")))
                    ((symbol-function 'gnus-agent-method-p)
                     (lambda (_) t)))
            (let* ((items (tessera-x-gnus--overview '("group")))
                   (grouped (tessera-x-group-threads items)))
              (should-not (tessera-x-item-date (nth 0 items)))
              (should-not (tessera-x-item-date (nth 1 items)))
              (should (equal (mapcar #'tessera-x-item-id items)
                             '(("group" . 3) ("group" . 4)
                               ("group" . 1) ("group" . 2))))
              (should (equal (mapcar #'tessera-x-item-subject items)
                             '("Dateless first" "Dateless second"
                               "Release 1.0" "Re: Release 1.0")))
              (should (equal (mapcar #'tessera-x-item-group grouped)
                             '("Dateless first" "Dateless second"
                               "Release 1.0" "Release 1.0"))))))
      (delete-file file))))

(ert-deftest tessera-x-gnus-overview-uses-agent-coding-system ()
  (let ((file (make-temp-file "tessera-overview-"))
        (saved-priority (coding-system-priority-list))
        (gnus-agent t))
    (unwind-protect
        (cl-letf (((symbol-function 'tessera-x-gnus--agent-file)
                   (lambda (&rest _) file))
                  ((symbol-function 'gnus-find-method-for-group)
                   (lambda (_) '(nnmaildir "fixture")))
                  ((symbol-function 'gnus-agent-method-p)
                   (lambda (_) t)))
          (let ((coding-system-for-write 'no-conversion))
            (with-temp-file file
              (set-buffer-multibyte nil)
              (insert
               (encode-coding-string
                (concat "1\t日本語 review\t"
                        "José <jose@test.invalid>\t"
                        "Tue, 8 Sep 2026 12:00:00 +0800\t"
                        "<1@test.invalid>\t\t10\t1\n")
                'utf-8-emacs)
               "2\tRaw \xff byte\tB <b@test.invalid>\t"
               "Tue, 8 Sep 2026 12:01:00 +0800\t"
               "<2@test.invalid>\t\t10\t1\n")))
          (dolist (outer '(nil iso-latin-1))
            (let ((coding-system-for-read outer))
              (let* ((items (tessera-x-gnus--overview '("group")))
                     (first (car items)))
                (should (= (length items) 2))
                (should (equal (tessera-x-item-subject first)
                               "日本語 review"))
                (should (equal (cdr (assoc "From"
                                           (tessera-x-item-metadata
                                            first)))
                               "José <jose@test.invalid>")))))
          (let ((coding-system-for-write 'no-conversion))
            (with-temp-file file
              (set-buffer-multibyte nil)
              (insert
               (encode-coding-string
                (concat "1\tCafé review\t"
                        "José <jose@test.invalid>\t"
                        "Tue, 8 Sep 2026 12:00:00 +0800\t"
                        "<1@test.invalid>\t\t10\t1\n")
                'utf-8-emacs))))
          (set-coding-system-priority 'iso-latin-1)
          (let* ((items (tessera-x-gnus--overview '("group")))
                 (first (car items)))
            (should (= (length items) 1))
            (should (equal (tessera-x-item-subject first)
                           "Café review"))
            (should (equal (cdr (assoc "From"
                                       (tessera-x-item-metadata
                                        first)))
                           "José <jose@test.invalid>"))))
      (apply #'set-coding-system-priority saved-priority)
      (delete-file file))))

;;;; Mu4e metadata, selection, and query lifecycle

(ert-deftest tessera-x-mu4e-labels-share-native-normalization ()
  (let* ((message (list :labels (list "Work" "Later" "Work")
                        :tags (list "Later" "News")))
         (saved (copy-tree message))
         (labels (tessera-mu4e-headers-labels message))
         (metadata (tessera-x-item-metadata
                    (tessera-x-mu4e--item message))))
    (should (equal labels '("Work" "Later" "News")))
    (should (equal (cdr (assoc "Labels" metadata)) "Work,Later,News"))
    (setcar labels "Changed")
    (should (equal message saved))))

(ert-deftest tessera-x-mu4e-native-selection-includes-folded-rows ()
  (let ((mu4e-headers-mode-hook nil)
        (mu4e-index-updated-hook
         (copy-sequence mu4e-index-updated-hook))
        (mu4e-headers-fields '((:subject)))
        (mu4e-search-threads t)
        (mu4e-search-hide-enabled nil))
    (with-temp-buffer
      (mu4e-headers-mode)
      (let ((inhibit-read-only t)
            (source (current-buffer)))
        (cl-letf (((symbol-function 'mu4e-get-headers-buffer)
                   (lambda (&rest _) source)))
          (dotimes (index 5)
            (mu4e~headers-insert-header
             (list :docid (1+ index)
                   :subject "Full subject"
                   :message-id (unless (= index 2)
                                 (format "%d" (1+ index)))
                   :meta (list :level (nth index '(0 1 0 1 2))
                               :root (memq index '(0 2)))
                   :date '(27000 0)
                   :flags '(unread))
             (point-max))))
        (goto-char (point-min))
        (let ((overlay (make-overlay (point-min) (point-max))))
          (overlay-put overlay 'invisible t))
        (puthash 2 '(flag . nil) mu4e--mark-map)
        (puthash 4 '(flag . nil) mu4e--mark-map)
        (let ((all (tessera-x-mu4e--items))
              (factory (symbol-function 'tessera-x-mu4e--item))
              (count 0) items)
          (cl-letf (((symbol-function 'tessera-x-mu4e--item)
                     (lambda (message)
                       (cl-incf count)
                       (funcall factory message))))
            (setq items (tessera-x-mu4e--items t)))
          (should (= (length all) 5))
          (should (= count 2))
          (should (equal (mapcar #'tessera-x-item-id items) '(2 4)))
          (should (equal items (list (nth 1 all) (nth 3 all))))
          (should (equal (mapcar #'tessera-x-item-parent items)
                         '("1" 3)))
          (should-not (tessera-x-item-references (cadr items))))
        (should (equal (gethash 2 mu4e--mark-map) '(flag)))
        (should (= (point) (point-min)))
        (save-restriction
          (narrow-to-region (line-beginning-position 3)
                            (line-beginning-position 4))
          (let ((start (point-min))
                (end (point-max))
                (position (point))
                (items (tessera-x-mu4e--items t)))
            (should (= (length (tessera-x-mu4e--items)) 5))
            (should (equal (mapcar #'tessera-x-item-id items) '(2 4)))
            (should (equal (mapcar #'tessera-x-item-parent items)
                           '("1" 3)))
            (should (= (point-min) start))
            (should (= (point-max) end))
            (should (= (point) position))))
        (goto-char (point-min))
        (clrhash mu4e--mark-map)
        (should (equal (mapcar #'tessera-x-item-id
                               (tessera-x-mu4e--items t)) '(1)))
        (let ((transient-mark-mode t))
          (forward-line 2)
          (push-mark (line-end-position 2) t t)
          (let ((before (point)) (mark-before (mark)))
            (should (equal (mapcar #'tessera-x-item-id
                                   (tessera-x-mu4e--items t)) '(3 4)))
            (should (= (point) before))
            (should (= (mark) mark-before))))))))

(ert-deftest tessera-x-mu4e-orphan-siblings-stay-independent ()
  (let ((mu4e-headers-mode-hook nil)
        (mu4e-index-updated-hook
         (copy-sequence mu4e-index-updated-hook))
        (mu4e-headers-fields '((:subject)))
        (mu4e-search-threads t)
        (mu4e-search-hide-enabled nil))
    (with-temp-buffer
      (mu4e-headers-mode)
      (let ((inhibit-read-only t)
            (source (current-buffer)))
        (cl-letf (((symbol-function 'mu4e-get-headers-buffer)
                   (lambda (&rest _) source)))
          (pcase-dolist
              (`(,docid ,id ,meta)
               '((1 "root" (:level 0 :root t))
                 (2 "orphan-1" (:level 1 :orphan t :first-child t))
                 (3 "reply" (:level 2))
                 (4 "orphan-2" (:level 1 :orphan t :last-child t))))
            (mu4e~headers-insert-header
             (list :docid docid
                   :subject "Orphan branch"
                   :message-id id
                   :meta meta
                   :date '(27000 0)
                   :flags '(unread))
             (point-max))))
        (let ((items (tessera-x-mu4e--items)))
          (should (equal (mapcar #'tessera-x-item-parent items)
                         '(nil nil "orphan-1" nil)))
          (should (equal (mapcar #'tessera-x-item-id
                                 (tessera-x-subthread
                                  items (nth 0 items)))
                         '(1)))
          (should (equal (mapcar #'tessera-x-item-id
                                 (tessera-x-subthread
                                  items (nth 1 items)))
                         '(2 3)))
          (should (equal (mapcar #'tessera-x-item-id
                                 (tessera-x-subthread
                                  items (nth 3 items)))
                         '(4))))))))

(ert-deftest tessera-x-mu4e-subthread-validates-before-starting ()
  (tessera-x-tests--with-snapshots
    (let ((mu4e-headers-mode-hook nil)
          (mu4e-index-updated-hook
           (copy-sequence mu4e-index-updated-hook))
          (mu4e-headers-fields '((:subject)))
          (mu4e-search-threads nil)
          (mu4e-search-hide-enabled nil))
      (with-temp-buffer
        (mu4e-headers-mode)
        (let ((inhibit-read-only t)
              (source (current-buffer))
              cancelled)
          (cl-letf (((symbol-function 'mu4e-get-headers-buffer)
                     (lambda (&rest _) source)))
            (mu4e~headers-insert-header
             (list :docid 1
                   :subject "No Message-ID"
                   :date '(27000 0)
                   :flags '(unread))
             (point-max)))
          (let ((pending (tessera-x-context-start
                          'mu4e "Existing" nil)))
            (push (lambda () (setq cancelled t))
                  (tessera-x-context-cleanup pending))
            (cl-letf (((symbol-function 'tessera-x-context-start)
                       (lambda (&rest _)
                         (ert-fail "Unexpected context start"))))
              (goto-char (point-min))
              (let ((err
                     (should-error
                      (tessera-x-mu4e-prepare-subthread-context t)
                      :type 'user-error)))
                (should (equal (error-message-string err)
                               "Current message has no Message-ID")))
              (goto-char (point-max))
              (should-not (mu4e-message-at-point t))
              (let ((err
                     (should-error
                      (tessera-x-mu4e-prepare-subthread-context)
                      :type 'user-error)))
                (should (equal (error-message-string err)
                               "No current mu4e message"))))
            (should-not cancelled)
            (should (eq tessera-x--pending-context pending))
            (should (tessera-x-context-pending-p pending))
            (tessera-x-cancel-context)))))))

(ert-deftest tessera-x-mu-today-query-belongs-to-current-headers ()
  (let ((mu4e-headers-mode-hook nil)
        (mu4e-index-updated-hook
         (copy-sequence mu4e-index-updated-hook))
        (mu4e-search-hide-enabled nil)
        (mu4e-search-threads nil))
    (with-temp-buffer
      (mu4e-headers-mode)
      (setq-local list-buffers-directory "maildir:/account-a/Inbox")
      (cl-letf (((symbol-function 'mu4e-server-last-query)
                 (lambda () '(:query "maildir:/account-b/Inbox"))))
        (with-temp-buffer
          (mu4e-headers-mode)
          (setq-local list-buffers-directory
                      "maildir:/account-b/Inbox")
          (should (equal (tessera-x-mu4e--today-query)
                         "maildir:/account-b/Inbox")))
        (should (equal (tessera-x-mu4e--today-query)
                       "maildir:/account-a/Inbox"))
        (setq-local list-buffers-directory nil)
        (should-error (tessera-x-mu4e--today-query)
                      :type 'user-error)
        (setq-local list-buffers-directory "")
        (should (equal (tessera-x-mu4e--today-query) ""))))))

(ert-deftest tessera-x-mu-today-query-honors-main-effective-query ()
  (let ((mu4e-main-mode-hook nil))
    (with-temp-buffer
      (mu4e-main-mode)
      (let ((inhibit-read-only t))
        (insert
         "\t* [u] "
         (propertize "Unread" 'help-echo "flag:unread") "\n"
         "\t* [i] "
         (propertize "Inbox" 'help-echo "maildir:/Inbox") "\n"
         "\t* [x] "
         (propertize "Other" 'help-echo "not-a-query") "\n"))
      (cl-letf
          (((symbol-function 'mu4e-query-items)
            (lambda (&optional _category)
              '(( :name "Unread"
                  :query "flag:unread"
                  :effective-query
                  "flag:unread AND NOT flag:trashed")
                ( :name "Inbox"
                  :query "maildir:/Inbox")))))
        (goto-char (point-min))
        (should (equal (tessera-x-mu4e--today-query)
                       "flag:unread AND NOT flag:trashed"))
        (forward-line 1)
        (should (equal (tessera-x-mu4e--today-query)
                       "maildir:/Inbox"))
        (forward-line 1)
        (should-error (tessera-x-mu4e--today-query)
                      :type 'user-error)))))

(ert-deftest tessera-x-mu-query-cleanup-continues-after-buffer-hook ()
  (let ((sleep (executable-find "sleep")))
    (dolist (target '(output errors))
      (dolist (failure '(error quit refuse))
        (ert-info ((format "%s during %s kill" failure target))
          (let* ((before (process-list))
                 (output (generate-new-buffer " *mu output*"))
                 (errors (generate-new-buffer " *mu errors*"))
                 (sentinel-calls 0)
                 (process
                  (if sleep
                      (make-process
                       :name "tessera-cleanup"
                       :command (list sleep "5")
                       :buffer output
                       :stderr errors
                       :noquery t
                       :connection-type 'pipe
                       :sentinel (lambda (_proc _event)
                                   (cl-incf sentinel-calls)))
                    (make-pipe-process
                     :name "tessera-cleanup"
                     :buffer output
                     :noquery t
                     :sentinel (lambda (_proc _event)
                                 (cl-incf sentinel-calls)))))
                 (err-proc
                  (if sleep
                      (get-buffer-process errors)
                    (make-pipe-process
                     :name "tessera-cleanup-stderr"
                     :buffer errors
                     :noquery t)))
                 (blocked (if (eq target 'output) output errors))
                 (other (if (eq target 'output) errors output)))
            (unwind-protect
                (progn
                  (should (processp err-proc))
                  (should (process-live-p process))
                  (should (process-live-p err-proc))
                  (should-not
                   (eq (process-sentinel err-proc) #'ignore))
                  (with-current-buffer blocked
                    (pcase failure
                      ('refuse
                       (setq-local kill-buffer-query-functions
                                   (list #'ignore)))
                      (_
                       (add-hook 'kill-buffer-hook
                                 (lambda () (signal failure nil))
                                 nil t))))
                  (tessera-x-mu4e--cancel-query process output errors)
                  (should (zerop sentinel-calls))
                  (should-not (process-live-p process))
                  (should-not (process-live-p err-proc))
                  (should-not (memq process (process-list)))
                  (should-not (memq err-proc (process-list)))
                  (should-not
                   (cl-set-difference (process-list) before))
                  (should (eq (process-sentinel process) #'ignore))
                  (should (eq (process-filter process) #'ignore))
                  (should (eq (process-sentinel err-proc) #'ignore))
                  (should (eq (process-filter err-proc) #'ignore))
                  (should (buffer-live-p blocked))
                  (should-not (buffer-live-p other)))
              (dolist (buffer (list output errors))
                (when (buffer-live-p buffer)
                  (with-current-buffer buffer
                    (setq-local kill-buffer-hook nil
                                kill-buffer-query-functions nil))))
              (when (process-live-p err-proc)
                (set-process-sentinel err-proc #'ignore)
                (set-process-filter err-proc #'ignore)
                (delete-process err-proc))
              (tessera-x-mu4e--cancel-query
               process output errors))))))))

(ert-deftest tessera-x-mu-query-startup-releases-resources ()
  (skip-unless (executable-find "sleep"))
  (tessera-x-tests--with-snapshots
    (dolist (failure '(quit error))
      (dolist (stage '(output errors process register))
        (ert-info ((format "%s during %s" failure stage))
          (with-temp-buffer
            (let ((previous
                   (tessera-x-context-start 'mu4e "Previous" nil)))
              (tessera-x-context-finish previous)
              (let* ((context
                      (tessera-x-context-start 'mu4e "Query" nil))
                     (generate (symbol-function 'generate-new-buffer))
                     (make (symbol-function 'make-process))
                     (delete-proc (symbol-function 'delete-process))
                     (partial (symbol-function 'apply-partially))
                     (cancel #'tessera-x-mu4e--cancel-query)
                     (data (when (eq failure 'error)
                             '("Startup failed")))
                     (mu4e-mu-binary "mu")
                     (mu4e-mu-home nil)
                     buffers process live-before-fail deleted-process)
                (unwind-protect
                    (cl-letf
                        (((symbol-function 'generate-new-buffer)
                          (lambda (name &rest args)
                            (when (equal name
                                         (format " *Tessera mu %s*"
                                                 stage))
                              (signal failure data))
                            (let ((buffer (apply generate name args)))
                              (push buffer buffers)
                              buffer)))
                         ((symbol-function 'make-process)
                          (lambda (&rest args)
                            (when (eq stage 'process)
                              (signal failure data))
                            (setq process
                                  (apply make
                                         :command '("sleep" "5")
                                         args))))
                         ((symbol-function 'delete-process)
                          (lambda (proc)
                            (when (eq proc process)
                              (setq deleted-process proc))
                            (funcall delete-proc proc)))
                         ((symbol-function 'apply-partially)
                          (lambda (fn &rest args)
                            (when (and (eq stage 'register)
                                       (eq fn cancel))
                              (setq live-before-fail
                                    (process-live-p process))
                              (signal failure data))
                            (apply partial fn args))))
                      (if (eq failure 'quit)
                          (should
                           (eq (condition-case err
                                   (tessera-x-mu4e--query context "x")
                                 (quit (car err)))
                               'quit))
                        (tessera-x-mu4e--query context "x"))
                      (should
                       (eq (tessera-x-context-state context)
                           (if (eq failure 'quit)
                               'cancelled
                             'failed)))
                      (should
                       (equal (tessera-x-context-error context)
                              (car data)))
                      (should-not tessera-x--pending-context)
                      (should-not (tessera-x-context-cleanup context))
                      (should (eq tessera-x-current-context previous))
                      (should (= (length buffers)
                                 (pcase stage
                                   ('output 0)
                                   ('errors 1)
                                   (_ 2))))
                      (if (eq stage 'register)
                          (progn
                            (should (processp process))
                            (should live-before-fail)
                            (should (eq deleted-process process)))
                        (should-not process)
                        (should-not deleted-process))
                      (should-not (process-live-p process))
                      (should-not (memq process (process-list)))
                      (should-not (cl-some #'buffer-live-p buffers)))
                  (tessera-x-cancel-context)
                  (when (process-live-p process)
                    (set-process-sentinel process #'ignore)
                    (set-process-filter process #'ignore)
                    (delete-process process))
                  (dolist (buffer buffers)
                    (when (buffer-live-p buffer)
                      (kill-buffer buffer))))))))))))

(ert-deftest tessera-x-mu-query-completion-releases-resources ()
  (skip-unless (executable-find "sleep"))
  (tessera-x-tests--with-snapshots
    (pcase-dolist (`(,command ,status ,code ,state)
                   '(("exit 0" exit 0 ready)
                     ("exit 2" exit 2 ready)
                     (nil signal 2 failed)
                     ("exit 0" exit 0 cancelled)))
      (with-temp-buffer
        (let ((previous
               (tessera-x-context-start 'mu4e "Previous" nil)))
          (tessera-x-context-finish previous)
          (let* ((calls 0)
                 (tessera-x-context-ready-hook
                  (list (lambda (_context) (cl-incf calls))))
                 (context (tessera-x-context-start 'mu4e "Query" nil))
                 (output (generate-new-buffer " *mu query output*"))
                 (errors (generate-new-buffer " *mu query errors*"))
                 (process
                  (make-process
                   :name "tessera-query-exit-test"
                   :command (if command
                                (list shell-file-name
                                      shell-command-switch command)
                              '("sleep" "5"))
                   :buffer output
                   :stderr errors
                   :noquery t
                   :connection-type 'pipe
                   :sentinel #'ignore)))
            (unwind-protect
                (progn
                  (when-let* ((stderr (get-buffer-process errors)))
                    (set-process-sentinel stderr #'ignore))
                  (push (apply-partially
                         #'tessera-x-mu4e--cancel-query
                         process output errors)
                        (tessera-x-context-cleanup context))
                  (when (eq status 'signal)
                    (interrupt-process process))
                  (tessera-x-tests--wait-until
                   (lambda () (not (process-live-p process)))
                   process)
                  (should (eq (process-status process) status))
                  (should (= (process-exit-status process) code))
                  (if (eq state 'cancelled)
                      (progn
                        (with-current-buffer output
                          (insert "(:path \"/message\")"))
                        (cl-letf
                            (((symbol-function 'tessera-x-mu4e--item)
                              (lambda (_) (signal 'quit nil))))
                          (should
                           (eq (condition-case err
                                   (tessera-x-mu4e--query-done
                                    process context nil errors)
                                 (quit (car err)))
                               'quit))))
                    (tessera-x-mu4e--query-done
                     process context nil errors))
                  (should
                   (eq (tessera-x-context-state context) state))
                  (if (eq state 'ready)
                      (progn
                        (should
                         (eq tessera-x-current-context context))
                        (should (= calls 1)))
                    (should (eq tessera-x-current-context previous))
                    (should (= calls 0))
                    (should-not (tessera-x-context-buffer context))
                    (if (eq state 'failed)
                        (progn
                          (should (string-match-p
                                   "signal 2"
                                   (tessera-x-context-error context)))
                          (should-not
                           (string-match-p
                            "stderr finished"
                            (tessera-x-context-error context))))
                      (should-not (tessera-x-context-error context))))
                  (should-not tessera-x--pending-context)
                  (should-not (tessera-x-context-cleanup context))
                  (should-not (buffer-live-p output))
                  (should-not (buffer-live-p errors))
                  (tessera-x-mu4e--query-done
                   process context nil errors)
                  (should (= calls (if (eq state 'ready) 1 0))))
              (tessera-x-cancel-context)
              (tessera-x-mu4e--cancel-query
               process output errors))))))))

(ert-deftest tessera-x-mu-query-uses-muhome-and-path-identities ()
  (tessera-x-tests--with-snapshots
    (let* ((directory (make-temp-file "tessera-mu-query-" t))
           (mu4e-mu-binary (expand-file-name "mu" directory))
           (mu4e-mu-home
            (expand-file-name "index with space" directory))
           (message-file (expand-file-name "message.eml" directory))
           (record (list :path message-file
                         :message-id "indexed"
                         :references '("root")
                         :subject "Local indexed mail"
                         :date '(27000 0)))
           (args (expand-file-name "args" directory)))
      (unwind-protect
          (progn
            (with-temp-file message-file
              (insert
               "Content-Type: text/plain; charset=utf-8\n"
               "Content-Transfer-Encoding: quoted-printable\n\n"
               "caf=C3=A9\n"))
            (with-temp-file mu4e-mu-binary
              (let ((print-length nil)
                    (print-level nil))
                (insert "#!/bin/sh\n"
                        "printf '%s\\n' \"$@\" > "
                        (shell-quote-argument args) "\n"
                        "printf '%s\\n' "
                        (shell-quote-argument
                         (prin1-to-string record))
                        "\n")))
            (set-file-modes mu4e-mu-binary #o700)
            (with-temp-buffer
              (unwind-protect
                  (progn
                    (insert "point stays here")
                    (goto-char 4)
                    (let ((context (tessera-x-context-start
                                    'mu4e "query test" nil)))
                      (tessera-x-mu4e--query
                       context "date:today..now")
                      (should
                       (tessera-x-tests--wait-until
                        (lambda ()
                          (not (tessera-x-context-pending-p
                                context)))))
                      (should (eq (tessera-x-context-state context)
                                  'ready))
                      (should (= (point) 4))
                      (should (equal
                               (tessera-x-item-id
                                (car (tessera-x-context-items
                                      context)))
                               message-file))
                      (should (string-match-p
                               "café"
                               (tessera-x-item-body
                                (car (tessera-x-context-items
                                      context)))))))
                (tessera-x-cancel-context)))
            ;; Keep native-only children and the canonical root when
            ;; the current results contain duplicate Message-IDs.
            (with-temp-buffer
              (unwind-protect
                  (let* ((root (tessera-x-tests--item "root"))
                         (anchor (copy-tessera-x-item root))
                         (child (tessera-x-tests--item "native"))
                         (context (tessera-x-context-start
                                   'mu4e "subthread"
                                   (list root anchor child))))
                    (dolist (item (list root anchor child))
                      (setf (tessera-x-item-data item)
                            (list :path message-file)))
                    (setf (tessera-x-item-id anchor) "duplicate"
                          (tessera-x-item-parent child) "root")
                    (tessera-x-mu4e--query
                     context "msgid:root" anchor)
                    (should
                     (tessera-x-tests--wait-until
                      (lambda ()
                        (not (tessera-x-context-pending-p
                              context)))))
                    (should (eq (tessera-x-context-state context)
                                'ready))
                    (let ((items (tessera-x-context-items context)))
                      (should (eq (car items) root))
                      (should (equal (mapcar
                                      #'tessera-x-item-message-id
                                      items)
                                     '("root" "native" "indexed")))
                      (should (cl-every
                               (lambda (item)
                                 (string-match-p
                                  "café"
                                  (tessera-x-item-body item)))
                               items))))
                (tessera-x-cancel-context)))
            (with-temp-buffer
              (insert-file-contents args)
              (should (string-match-p "--include-related"
                                      (buffer-string)))
              (should (string-match-p
                       (regexp-quote
                        (concat "--muhome=" mu4e-mu-home))
                       (buffer-string)))))
        (delete-directory directory t)))))

(ert-deftest tessera-x-mu-query-reports-clean-utf8-stderr ()
  (skip-unless (executable-find "sleep"))
  (tessera-x-tests--with-snapshots
    (let* ((directory (make-temp-file "tessera-mu-stderr-" t))
           (mu4e-mu-binary (expand-file-name "mu" directory))
           (mu4e-mu-home nil)
           (default-process-coding-system
            '(iso-latin-1-unix . iso-latin-1-unix)))
      (unwind-protect
          (pcase-dolist
              (`(,name ,body ,expected)
               `(("exit-early-stderr"
                  ,(concat "printf 'caf\\303\\251 error\\n' >&2\n"
                           "exec 2>&-\n"
                           "sleep 0.05 2>/dev/null || sleep 1\n"
                           "exit 1\n")
                  "café error")
                 ("signal-early-stderr"
                  ,(concat "printf 'caf\\303\\251 signal\\n' >&2\n"
                           "exec 2>&-\n"
                           "sleep 0.05 2>/dev/null || sleep 1\n"
                           "kill -TERM $$\n")
                  "café signal")))
            (ert-info ((format "mu stderr case: %s" name))
              (with-temp-file mu4e-mu-binary
                (insert "#!/bin/sh\n" body))
              (set-file-modes mu4e-mu-binary #o700)
              (with-temp-buffer
                (unwind-protect
                    (let ((context (tessera-x-context-start
                                    'mu4e "stderr test" nil)))
                      (tessera-x-mu4e--query
                       context "date:today..now")
                      (should
                       (tessera-x-tests--wait-until
                        (lambda ()
                          (not (tessera-x-context-pending-p
                                context)))))
                      (should (eq (tessera-x-context-state context)
                                  'failed))
                      (let ((err (tessera-x-context-error context)))
                        (should (stringp err))
                        (should (string-match-p expected err))
                        (should-not (string-match-p "Process " err))
                        (should-not
                         (string-match-p "stderr finished" err))))
                  (tessera-x-cancel-context)))))
        (delete-directory directory t)))))

(ert-deftest tessera-x-mu-subthread-deduplicates-path-without-id ()
  (tessera-x-tests--with-snapshots
    (let ((mu4e-headers-mode-hook nil)
          (mu4e-index-updated-hook
           (copy-sequence mu4e-index-updated-hook))
          (mu4e-headers-fields '((:subject)))
          (mu4e-search-threads t)
          (mu4e-search-hide-enabled nil))
      (with-temp-buffer
        (mu4e-headers-mode)
        (let ((inhibit-read-only t)
              (source (current-buffer)))
          (cl-letf (((symbol-function 'mu4e-get-headers-buffer)
                     (lambda (&rest _) source)))
            (pcase-dolist
                (`(,docid ,id ,path ,subject ,meta)
                 '((1 "root" "/mail/1" "Root" (:level 0 :root t))
                   (2 nil "/mail/2" "No ID" (:level 1))
                   (3 nil "/mail/3" "Reply" (:level 2))))
              (mu4e~headers-insert-header
               (list :docid docid
                     :message-id id
                     :path path
                     :subject subject
                     :meta meta
                     :date '(27000 0)
                     :flags '(unread))
               (point-max))))
          (let* ((headers (tessera-x-mu4e--items))
                 (root (nth 0 headers))
                 (child (nth 1 headers))
                 (context (tessera-x-context-start
                           'mu4e "subthread" headers))
                 (output (generate-new-buffer " *mu dedup output*"))
                 (errors (generate-new-buffer " *mu dedup errors*"))
                 (process
                  (make-process
                   :name "tessera-query-dedup-test"
                   :command (list shell-file-name
                                  shell-command-switch "exit 0")
                   :buffer output
                   :stderr errors
                   :noquery t
                   :connection-type 'pipe
                   :sentinel #'ignore)))
            (unwind-protect
                (progn
                  (push (apply-partially
                         #'tessera-x-mu4e--cancel-query
                         process output errors)
                        (tessera-x-context-cleanup context))
                  (tessera-x-tests--wait-until
                   (lambda () (not (process-live-p process)))
                   process)
                  (with-current-buffer output
                    (let ((print-length nil)
                          (print-level nil))
                      (insert
                       (prin1-to-string
                        '( :path "/mail/2"
                           :references ("root")
                           :subject "No ID"
                           :date (27000 0)))
                       "\n"
                       (prin1-to-string
                        '( :path "/mail/4"
                           :message-id "indexed"
                           :references ("root")
                           :subject "Indexed"
                           :date (27000 0)))
                       "\n")))
                  (cl-letf (((symbol-function
                              'tessera-x-mu4e--read-body)
                             (lambda (item)
                               (setf (tessera-x-item-body item)
                                     "Body"))))
                    (tessera-x-mu4e--query-done
                     process context root errors))
                  (should (eq (tessera-x-context-state context)
                              'ready))
                  (let ((items (tessera-x-context-items context)))
                    (should (equal (mapcar #'tessera-x-item-id items)
                                   '(1 2 3 "/mail/4")))
                    (should (eq (nth 1 items) child))
                    (should (equal (mapcar #'tessera-x-item-parent
                                           items)
                                   '(nil "root" 2 nil)))
                    (should (cl-every
                             (lambda (item)
                               (equal (tessera-x-item-group item)
                                      "Root"))
                             items))))
              (tessera-x-cancel-context)
              (tessera-x-mu4e--cancel-query
               process output errors))))))))

;;;; Elfeed linked content decoding

(defun tessera-x-tests--populate-http-buffer (headers body)
  "Populate the current buffer with HTTP HEADERS and BODY.
Match `url-http.el' by placing `url-http-end-of-headers' at the
blank-line separator newline and return the body start position."
  (set-buffer-multibyte nil)
  (insert "HTTP/1.1 200 OK\r\n" headers "\r\n")
  (setq-local url-http-response-status 200
              url-http-end-of-headers (point-marker))
  (insert "\n")
  (prog1 (point)
    (insert body)))

(defun tessera-x-tests--http-response
    (headers body check &optional limit)
  "Run CHECK on an HTTP item and its stored body after parsing.
HEADERS and encoded BODY populate a private response buffer.
LIMIT bounds body parsing.  Assert completion and resource cleanup."
  (tessera-x-tests--with-snapshots
    (with-temp-buffer
      (tessera-tests--with-buffers
       ((response " *HTTP fixture*"))
       (let* ((item (tessera-x-tests--item "feed"))
              (stored (tessera-x-item-body item))
              (context (tessera-x-context-start
                        'elfeed "HTTP response" (list item)))
              (request (make-tessera-x-elfeed--request
                        :context context :max-bytes limit))
              (fetch (make-tessera-x-elfeed--fetch
                      :request request :item item)))
         (setf (tessera-x-elfeed--request-active request)
               (list fetch))
         (with-current-buffer response
           (tessera-x-tests--populate-http-buffer headers body)
           (tessera-x-elfeed--response nil fetch))
         (should (eq (tessera-x-context-state context) 'ready))
         (should-not (buffer-live-p response))
         (should-not (tessera-x-elfeed--request-active request))
         (funcall check item stored))))))

(ert-deftest tessera-x-elfeed-rejects-large-bodies-before-parsing ()
  (dolist (limit '(0 1 2 nil))
    (let ((too-large (and limit (< limit 2)))
          (parsed 0))
      (cl-letf (((symbol-function 'tessera-x-html-text)
                 (lambda (text) (cl-incf parsed) text)))
        (tessera-x-tests--http-response
         "" (encode-coding-string "é" 'utf-8)
         (lambda (item stored)
           (should (= parsed (if too-large 0 1)))
           (should (equal (tessera-x-item-body item)
                          (if too-large stored "é")))
           (when too-large
             (should (string-match-p "Linked body exceeds"
                                     (tessera-x-item-note item)))))
         limit)))))

(ert-deftest tessera-x-elfeed-http-parses-content-and-charset ()
  (dolist (header
           (list
            "Content-Type: text/html; charset=iso-8859-1"
            "Content-Type: text/html ; charset=iso-8859-1"
            "Content-Type:\ttext/html; charset=iso-8859-1"
            "Content-Type: TEXT/HTML; CHARSET=\"ISO-8859-1\" \t"
            (concat "X-Content-Type: application/json\r\n"
                    "Content-Type: text/html; charset=iso-8859-1")
            (concat "Set-Cookie: charset=utf-8\r\n"
                    "Content-Type: text/html; charset=iso-8859-1")
            "Content-Type: text/html;\r\n\tcharset=iso-8859-1"))
    (ert-info ((format "Response header: %S" header))
      (tessera-x-tests--http-response
       header (encode-coding-string
               "<p>café fetched body</p>" 'iso-latin-1)
       (lambda (item _stored)
         (should (equal (tessera-x-item-body item)
                        "café fetched body"))
         (should (equal (tessera-x-item-note item)
                        "Fetched linked page")))))))

(ert-deftest tessera-x-elfeed-http-detects-document-charset ()
  (pcase-dolist
      (`(,type ,declaration ,coding ,body . ,fragment)
       `(("text/html" "<meta charset=\"gb18030\">"
          chinese-gbk "中文正文")
         ("text/html" "<meta charset='iso-8859-1'>"
          iso-latin-1 "café")
         ("text/html"
          ,(concat "<meta http-equiv='Content-Type' "
                   "content='text/html; charset=iso-8859-1'>")
          iso-latin-1 "café")
         ("text/html"
          ,(concat "<meta content='text/html; charset=iso-8859-1' "
                   "http-equiv='Content-Type'>")
          iso-latin-1 "café")
         ("text/html" "<!doctype html><meta charset = 'iso-8859-1'>"
          iso-latin-1 "café" t)
         ("text/html" "<meta charset=iso-8859-1>"
          iso-latin-1 "café" t)
         ("text/html" "<META CHARSET\n=\t\"ISO-8859-1\">"
          iso-latin-1 "café" t)
         ("text/html"
          ,(concat "<meta content = 'text/html; charset = iso-8859-1'"
                   " http-equiv = 'CONTENT-TYPE'>")
          iso-latin-1 "café" t)
         ("text/html"
          ,(concat "<!-- <meta charset=utf-8> -->"
                   "<script>var x = '<meta charset=utf-8>';</script>"
                   "<meta data-note='<meta charset=utf-8>' "
                   "charset=iso-8859-1>")
          iso-latin-1 "café" t)
         ("text/html"
          ,(concat "<meta content='text/html; charset=utf-8'>"
                   "<meta charset=unknown-encoding>"
                   "<meta charset=iso-8859-1>")
          iso-latin-1 "café" t)
         ("text/html"
          ,(format "%1024s" "<meta charset=iso-8859-1>")
          iso-latin-1 "café" t)
         ("text/html"
          ,(format "%1025s" "<meta charset=iso-8859-15>")
          utf-8 "café" t)
         ("text/html"
          ,(concat (make-string 1024 ?\s)
                   "<meta charset=iso-8859-1>")
          utf-8 "café" t)
         ("application/xhtml+xml"
          "<?xml version=\"1.0\" encoding=\"iso-8859-1\"?>"
          iso-latin-1 "café")
         ("text/html; charset=utf-8"
          "<meta charset=\"iso-8859-1\">" utf-8 "café")
         ("text/html; charset=iso-8859-1" ""
          utf-8-with-signature "café")
         ("text/html" "<meta charset=iso-8859-1>"
          utf-8-with-signature "café")
         ("text/html" "" utf-16le-with-signature "中文正文")
         ("text/html; charset=utf-8" "<meta charset=utf-8>"
          utf-16be-with-signature "中文正文")
         ("application/xhtml+xml" "<?xml version=\"1.0\"?>"
          utf-16le-with-signature "café")
         ("application/xhtml+xml" "<?xml version=\"1.0\"?>"
          utf-16be-with-signature "café")
         ("text/plain" "" utf-8-with-signature "café")
         ("text/plain" "" utf-16le-with-signature "中文正文")
         ("text/plain" "" utf-16be-with-signature "中文正文")
         ("text/html" "" utf-8 "中文正文")
         ("text/plain" "<meta charset=\"iso-8859-1\">"
          utf-8 "café")))
    (ert-info ((format "%s: %s" type declaration))
      (let ((html
             (cond
              (fragment (concat declaration "<p>" body "</p>"))
              ((string-prefix-p "<?xml" declaration)
               (concat declaration "<html><body>" body
                       "</body></html>"))
              (t (concat "<html><head>" declaration
                         "</head><body>" body "</body></html>")))))
        (tessera-x-tests--http-response
         (concat "Content-Type: " type "\r\nX-Charset: utf-8")
         (encode-coding-string html coding)
         (lambda (item _stored)
           (should (equal (tessera-x-item-body item)
                          (if (equal type "text/plain") html body)))
           (should (equal (tessera-x-item-note item)
                          "Fetched linked page"))))))))

(ert-deftest tessera-x-elfeed-charset-scan-is-bounded ()
  (let ((parse (symbol-function 'libxml-parse-html-region)) sizes)
    (cl-letf (((symbol-function 'libxml-parse-html-region)
               (lambda (start end &rest args)
                 (push (- end start) sizes)
                 (apply parse start end args))))
      (dolist (size '(2048 2097152))
        (with-temp-buffer
          (let ((body-start
                 (tessera-x-tests--populate-http-buffer
                  ""
                  (concat "<meta charset=iso-8859-1><p>"
                          (make-string size ?x) "</p>"))))
            (should
             (coding-system-equal
              (tessera-x-elfeed--document-charset
               "text/html" body-start)
              'iso-latin-1))))))
    (should (= (length sizes) 2))
    (should (apply #'= sizes))))

(ert-deftest tessera-x-elfeed-response-handles-non-http-buffer ()
  (tessera-x-tests--with-snapshots
    (with-temp-buffer
      (tessera-tests--with-buffers
       ((response " *Non-HTTP*"))
       (let* ((item (tessera-x-tests--item "feed"))
              (stored (tessera-x-item-body item))
              (context (tessera-x-context-start
                        'elfeed "Non-HTTP" (list item)))
              (request (make-tessera-x-elfeed--request
                        :context context))
              (fetch (make-tessera-x-elfeed--fetch
                      :request request :item item)))
         (setf (tessera-x-elfeed--request-active request)
               (list fetch))
         (with-current-buffer response
           (should-not (boundp 'url-http-response-status))
           (should-not (boundp 'url-http-end-of-headers))
           (insert "Plain non-HTTP content")
           (tessera-x-elfeed--response nil fetch))
         (should (eq (tessera-x-context-state context) 'ready))
         (should-not (buffer-live-p response))
         (should-not (tessera-x-elfeed--request-active request))
         (should (equal (tessera-x-item-body item) stored))
         (should (equal (tessera-x-item-note item)
                        (concat "Using stored feed content: "
                                "HTTP failure nil"))))))))

;;;; Elfeed database selection

(defmacro tessera-x-tests--with-elfeed-db (records &rest body)
  "Run BODY with a private database of (ID DATE TAGS) RECORDS."
  (declare (indent 1) (debug (form body)))
  (let ((record (make-symbol "record"))
        (entry (make-symbol "entry")))
    `(let ((elfeed-db '(:version 4))
           (elfeed-db-feeds (make-hash-table :test #'equal))
           (elfeed-db-entries (make-hash-table :test #'equal))
           (elfeed-db-index (avl-tree-create #'elfeed-db-compare))
           (elfeed-ref-archive :empty))
       (puthash "feed" (elfeed-feed--create :id "feed" :title "Feed")
                elfeed-db-feeds)
       (dolist (,record ,records)
         (let ((,entry
                (elfeed-entry--create
                 :id (cons "feed" (car ,record))
                 :feed-id "feed"
                 :title "Entry"
                 :date (cadr ,record)
                 :tags (caddr ,record)
                 :content "Body"
                 :link "https://example.invalid/item")))
           (puthash (elfeed-entry-id ,entry) ,entry elfeed-db-entries)
           (avl-tree-enter elfeed-db-index (elfeed-entry-id ,entry))))
       ,@body)))

(ert-deftest tessera-x-elfeed-formats-authors-metadata ()
  (tessera-x-tests--with-snapshots
    (tessera-x-tests--with-elfeed-db nil
      (pcase-dolist
          (`(,authors ,expected)
           `(((( :name "Alice"
                 :email "a@example.invalid"
                 :uri "https://example.invalid/a"))
              "Alice <a@example.invalid> (https://example.invalid/a)")
             ((( :name "Alice"
                 :email "a@example.invalid")
               ( :name "Bob"
                 :uri "https://example.invalid/b"))
              ,(concat "Alice <a@example.invalid>, "
                       "Bob (https://example.invalid/b)"))
             (((:name "Alice" :email "" :uri "")) "Alice")
             (((:email "a@example.invalid")) "a@example.invalid")
             (((:uri "https://example.invalid/a"))
              "https://example.invalid/a")
             ((( :email "a@example.invalid"
                 :uri "https://example.invalid/a"))
              "a@example.invalid (https://example.invalid/a)")
             (((:name "" :email "  " :uri "") "Carol" "" nil) "Carol")
             ("  Plain Author  " "Plain Author")
             ("" nil)
             ("   " nil)
             (((:name "" :email "" :uri "")) nil)
             (nil nil)))
        (ert-info ((format "Authors: %S" authors))
          (let* ((entry (elfeed-entry--create
                         :id '("feed" . "authors")
                         :feed-id "feed"
                         :title "Authors"
                         :date 1
                         :content "Body"
                         :meta (when authors
                                 (list :authors authors))))
                 (item (tessera-x-elfeed--item entry)))
            (should (equal (cdr (assoc
                                 "Authors"
                                 (tessera-x-item-metadata item)))
                           expected))
            (with-temp-buffer
              (let ((context (tessera-x-context-start
                              'elfeed "Authors test" (list item))))
                (tessera-x-context-finish context)
                (should (eq (tessera-x-context-state context) 'ready))
                (let ((text (with-current-buffer
                                (tessera-x-context-buffer context)
                              (buffer-string))))
                  (should-not
                   (string-match-p ":name\\|:email\\|:uri" text))
                  (if expected
                      (should
                       (string-match-p
                        (concat "^Authors: "
                                (regexp-quote expected) "$")
                        text))
                    (should-not
                     (string-match-p "^Authors: .+" text))))))))))))

(ert-deftest tessera-x-elfeed-captures-buffer-local-body-limit ()
  (dolist (limit '(1 nil))
    (dolist (immediate '(nil t))
      (tessera-x-tests--with-snapshots
        (tessera-x-tests--with-elfeed-db '(("entry" 1 nil))
          (with-temp-buffer
            (setq-local major-mode 'elfeed-search-mode
                        tessera-x-elfeed-fetch-max-bytes limit)
            (let ((tessera-x-elfeed-fetch-linked-content t)
                  (tessera-x-elfeed-fetch-minimum-characters nil)
                  response callback arguments context request timer)
              (unwind-protect
                  (cl-letf
                      (((symbol-function 'elfeed-search-selected)
                        (lambda (&rest _)
                          (list (elfeed-db-get-entry
                                 '("feed" . "entry")))))
                       ((symbol-function 'url-retrieve)
                        (lambda (_url function args &rest _)
                          (setq callback function arguments args
                                request
                                (tessera-x-elfeed--fetch-request
                                 (car args))
                                response
                                (generate-new-buffer " *HTTP limit*"))
                          ;; Change the source option after capture,
                          ;; before either kind of completion.
                          (setq-local tessera-x-elfeed-fetch-max-bytes
                                      (if limit nil 0))
                          (with-current-buffer response
                            (tessera-x-tests--populate-http-buffer
                             "Content-Type: text/plain" "XY")
                            (when immediate
                              (apply callback nil arguments)))
                          response)))
                    (setq context (tessera-x-elfeed-prepare-context))
                    (should (equal
                             (tessera-x-elfeed--request-max-bytes
                              request)
                             limit))
                    (unless immediate
                      (should (tessera-x-context-pending-p context))
                      (setq timer (tessera-x-elfeed--fetch-timer
                                   (car arguments)))
                      (with-current-buffer response
                        (apply callback nil arguments)))
                    (should (eq (tessera-x-context-state context)
                                'ready))
                    (should (equal
                             (tessera-x-item-body
                              (car (tessera-x-context-items context)))
                             (if limit "Body" "XY")))
                    (should-not (buffer-live-p response))
                    (should-not (memq timer timer-list)))
                (when (and context
                           (tessera-x-context-pending-p context))
                  (tessera-x-cancel-context))
                (when (buffer-live-p response)
                  (kill-buffer response))))))))))

(ert-deftest tessera-x-elfeed-today-keeps-filter-and-local-boundaries
    ()
  (tessera-x-tests--with-snapshots
    (let* ((bounds (tessera-x-today-bounds))
           (start (float-time (car bounds)))
           (end (float-time (cdr bounds))))
      (tessera-x-tests--with-elfeed-db
          (cl-loop for date in (list (1- start) start (1+ start)
                                     (+ start 2) end)
                   for tags in '((keep) (keep) (drop) (keep) (keep))
                   for index from 0
                   collect (list (number-to-string index) date tags))
        (dolist (case '(("+keep" . ("1" "3"))
                        ("+keep #1" . ("3"))
                        ("+keep #0" . nil)))
          (with-temp-buffer
            (setq-local major-mode 'elfeed-search-mode)
            (setq-local elfeed-search-filter (car case))
            (cl-letf (((symbol-function 'tessera-x-today-bounds)
                       (lambda () bounds))
                      ((symbol-function 'url-retrieve)
                       (lambda (&rest _)
                         (ert-fail "Unexpected HTTP"))))
              (let ((context
                     (tessera-x-elfeed-prepare-today-context)))
                (should (eq (tessera-x-context-state context) 'ready))
                (should
                 (equal (mapcar #'tessera-x-item-id
                                (tessera-x-context-items context))
                        (mapcar (lambda (id) (cons "feed" id))
                                (cdr case))))))))))))

(ert-deftest tessera-x-elfeed-today-obeys-both-age-bounds ()
  (tessera-x-tests--with-snapshots
    (let* ((bounds (tessera-x-today-bounds))
           (start (car bounds))
           (now (+ (float-time start) 43200))
           (float-time-function (symbol-function 'float-time)))
      (tessera-x-tests--with-elfeed-db
          (mapcar (lambda (age)
                    (list (number-to-string age) (- now age)))
                  '(1800 3600 7200 10800 14400))
        (dolist (case '(("@3-hours-ago--1-hour-ago"
                         . ("10800" "7200"))
                        ("@3-hours-ago--1-hour-ago #1" . ("7200"))))
          (with-temp-buffer
            (setq-local major-mode 'elfeed-search-mode)
            (setq-local elfeed-search-filter (car case))
            (cl-letf (((symbol-function 'tessera-x-today-bounds)
                       (lambda () bounds))
                      ((symbol-function 'float-time)
                       (lambda (&optional time)
                         (if time (funcall float-time-function time)
                           now))))
              (let ((context
                     (tessera-x-elfeed-prepare-today-context)))
                (should
                 (equal (mapcar (lambda (item)
                                  (cdr (tessera-x-item-id item)))
                                (tessera-x-context-items context))
                        (cdr case)))))))))))

(ert-deftest tessera-x-elfeed-today-skips-unusable-dates ()
  (tessera-x-tests--with-snapshots
    (let* ((bounds (tessera-x-today-bounds))
           (start (truncate (float-time (car bounds)))))
      (tessera-x-tests--with-elfeed-db
          (list (list "broken" (+ start 3) '(keep))
                (list "newer" (+ start 2) '(keep))
                (list "older" (1+ start) '(keep))
                (list "yesterday" (1- start) '(keep)))
        (let ((entry (elfeed-db-get-entry '("feed" . "broken"))))
          (dolist (date '(nil invalid "invalid" (27000 0)
                              0.0e+NaN 1.0e+INF -1.0e+INF))
            ;; Keep the native index while changing a stored field.
            (setf (elfeed-entry-date entry) date)
            (dolist (case '(("+keep" . ("older" "newer"))
                            ("+keep #1" . ("newer"))))
              (ert-info ((format "Date: %S, filter: %s"
                                 date (car case)))
                (with-temp-buffer
                  (setq-local major-mode 'elfeed-search-mode)
                  (setq-local elfeed-search-filter (car case))
                  (cl-letf
                      (((symbol-function 'tessera-x-today-bounds)
                        (lambda () bounds)))
                    (let ((context
                           (tessera-x-elfeed-prepare-today-context)))
                      (should (eq (tessera-x-context-state context)
                                  'ready))
                      (should
                       (equal
                        (mapcar (lambda (item)
                                  (cdr (tessera-x-item-id item)))
                                (tessera-x-context-items context))
                        (cdr case)))
                      (should
                       (eq (elfeed-entry-date entry) date)))))))))))))

;;;; Elfeed fetch lifecycle

(ert-deftest tessera-x-elfeed-timeout-and-late-callback-finish-once ()
  (tessera-x-tests--with-snapshots
    (with-temp-buffer
      (let* ((item (tessera-x-tests--item "feed"))
             (context
              (tessera-x-context-start 'elfeed "test" (list item)))
             (request
              (make-tessera-x-elfeed--request :context context))
             (fetch (make-tessera-x-elfeed--fetch
                     :request request
                     :item item))
             (calls 0)
             (tessera-x-context-ready-hook
              (list (lambda (_) (cl-incf calls)))))
        (setf (tessera-x-elfeed--request-active request) (list fetch))
        (tessera-x-elfeed--timeout fetch)
        (should (= calls 1))
        (should (string-match-p "HTTP timeout"
                                (tessera-x-item-note item)))
        (tessera-tests--with-buffers
         ((response " *Late HTTP*"))
         (with-current-buffer response
           (insert "Late response must not replace the body")
           (tessera-x-elfeed--response nil fetch))
         (should-not (buffer-live-p response)))
        (should (= calls 1))
        (should (= (length (tessera-x-item-body item)) 1000))))))

(ert-deftest tessera-x-elfeed-redirects-release-all-transfers ()
  (pcase-dolist (`(,cancel ,reclaim)
                 '((nil nil) (t nil) (nil t) (t t)))
    (tessera-x-tests--with-snapshots
      (with-temp-buffer
        (let* ((item (tessera-x-tests--item "redirect"))
               (context (tessera-x-context-start
                         'elfeed "redirect" (list item)))
               (request
                (make-tessera-x-elfeed--request :context context))
               (url-dead-buffer-list nil)
               (buffers (cl-loop repeat 3 collect
                                 (generate-new-buffer " *Redirect*")))
               (process (make-pipe-process
                         :name "tessera-redirect"
                         :noquery t
                         :buffer (car (last buffers))))
               (fetch (make-tessera-x-elfeed--fetch
                       :request request
                       :item item
                       :buffer (car buffers))))
          (unwind-protect
              (progn
                (cl-loop for (buffer next) on buffers
                         do (with-current-buffer buffer
                              (setq-local
                               url-redirect-buffer next
                               url-callback-function
                               #'tessera-x-elfeed--response
                               url-callback-arguments
                               (list nil fetch))))
                (when reclaim
                  (url-mark-buffer-as-dead (car buffers))
                  (url-gc-dead-buffers)
                  (should-not (buffer-live-p (car buffers))))
                (setf (tessera-x-elfeed--request-active request)
                      (list fetch))
                (push (apply-partially
                       #'tessera-x-elfeed--cancel request)
                      (tessera-x-context-cleanup context))
                (if cancel
                    (tessera-x-cancel-context)
                  (tessera-x-elfeed--timeout fetch))
                (should (eq (tessera-x-context-state context)
                            (if cancel 'cancelled 'ready)))
                (should-not (tessera-x-elfeed--request-active
                             request))
                (should-not (cl-some #'buffer-live-p buffers))
                (should-not (process-live-p process))
                (tessera-x-elfeed--stop-fetch fetch))
            (when (process-live-p process) (delete-process process))
            (dolist (buffer buffers)
              (when (buffer-live-p buffer)
                (kill-buffer buffer)))))))))

(ert-deftest tessera-x-elfeed-cleanup-continues-after-buffer-hook ()
  (tessera-x-tests--with-snapshots
    (dolist (condition '(error quit))
      (dolist (cancel '(nil t))
        (with-temp-buffer
          (let* ((context (tessera-x-context-start
                           'elfeed "Test" nil))
                 (request (make-tessera-x-elfeed--request
                           :context context))
                 (buffers (cl-loop repeat 2 collect
                                   (generate-new-buffer " *HTTP*")))
                 (processes
                  (mapcar (lambda (buffer)
                            (make-pipe-process
                             :name "tessera-cleanup"
                             :buffer buffer
                             :noquery t)) buffers))
                 (fetches
                  (mapcar
                   (lambda (buffer)
                     (make-tessera-x-elfeed--fetch
                      :request request
                      :item (tessera-x-tests--item "feed")
                      :buffer buffer
                      :timer (run-at-time 60 nil #'ignore))) buffers))
                 (timers (mapcar #'tessera-x-elfeed--fetch-timer
                                 fetches)))
            (unwind-protect
                (progn
                  (with-current-buffer (car buffers)
                    (add-hook 'kill-buffer-hook
                              (lambda () (signal condition nil))
                              nil t))
                  (setf (tessera-x-elfeed--request-active request)
                        fetches)
                  (push (apply-partially
                         #'tessera-x-elfeed--cancel request)
                        (tessera-x-context-cleanup context))
                  (if cancel
                      (tessera-x-cancel-context)
                    (mapc #'tessera-x-elfeed--timeout fetches))
                  (should (eq (tessera-x-context-state context)
                              (if cancel 'cancelled 'ready)))
                  (should-not tessera-x--pending-context)
                  (should-not (tessera-x-elfeed--request-active
                               request))
                  (should-not (cl-some #'process-live-p processes))
                  (should-not (cl-intersection timers timer-list))
                  ;; Honor a failing hook, but release other buffers.
                  (should (buffer-live-p (car buffers)))
                  (should-not (buffer-live-p (cadr buffers))))
              (dolist (buffer buffers)
                (when (buffer-live-p buffer)
                  (with-current-buffer buffer
                    (setq-local kill-buffer-hook nil
                                kill-buffer-query-functions nil))
                  (kill-buffer buffer)))
              (mapc #'cancel-timer timers))))))))

(ert-deftest tessera-x-elfeed-stop-keeps-unrelated-transfers ()
  (with-temp-buffer
    (let* ((other (make-tessera-x-elfeed--fetch))
           (fetch (make-tessera-x-elfeed--fetch))
           (buffer (current-buffer)))
      (setq-local url-callback-function #'tessera-x-elfeed--response
                  url-callback-arguments (list nil other))
      (tessera-x-elfeed--stop-fetch fetch)
      (should (buffer-live-p buffer)))))

(ert-deftest tessera-x-elfeed-stop-ignores-unbound-callback-buffer ()
  (let* ((foreign (generate-new-buffer " *Foreign URL*"))
         (own (generate-new-buffer " *Own HTTP*"))
         (fetch (make-tessera-x-elfeed--fetch :buffer own)))
    (unwind-protect
        (progn
          (with-current-buffer foreign
            (should-not (boundp 'url-callback-function))
            (setq-local url-callback-arguments (list nil fetch)))
          (tessera-x-elfeed--auth-retain fetch)
          (should (memq fetch tessera-x-elfeed--auth-users))
          (should (advice-member-p
                   #'tessera-x-elfeed--skip-authentication
                   'url-http-handle-authentication))
          (should (advice-member-p
                   #'tessera-x-elfeed--skip-credentials
                   'url-get-authentication))
          (tessera-x-elfeed--stop-fetch fetch)
          (should (buffer-live-p foreign))
          (should-not (buffer-live-p own))
          (should-not (tessera-x-elfeed--fetch-buffer fetch))
          (tessera-x-tests--check-auth-advice-clean))
      (tessera-x-elfeed--auth-release fetch)
      (dolist (buffer (list foreign own))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest tessera-x-elfeed-teardown-silences-attached-process ()
  (dolist (path '(redirect done))
    (ert-info ((format "Elfeed teardown path: %s" path))
      (let* ((delete-proc (symbol-function 'delete-process))
             (buffer (generate-new-buffer " *Elfeed teardown*"))
             (sentinel-calls 0)
             (filter-calls 0)
             (process
              (make-pipe-process
               :name "tessera-elfeed-teardown"
               :buffer buffer
               :noquery t
               :filter (lambda (_proc _chunk)
                         (cl-incf filter-calls))
               :sentinel (lambda (_proc _event)
                           (cl-incf sentinel-calls))))
             (fetch (make-tessera-x-elfeed--fetch
                     :buffer buffer
                     :done (eq path 'done)
                     :max-redirects 1))
             delete-sentinel delete-filter next-target
             live-during-retrieve)
        (unwind-protect
            (progn
              (cl-letf
                  (((symbol-function 'delete-process)
                    (lambda (proc)
                      (when (eq proc process)
                        (setq delete-sentinel (process-sentinel proc)
                              delete-filter (process-filter proc)))
                      (funcall delete-proc proc)))
                   ((symbol-function 'tessera-x-elfeed--retrieve)
                    (lambda (_fetch target)
                      (setq next-target target
                            live-during-retrieve
                            (or (process-live-p process)
                                (buffer-live-p buffer)))
                      nil)))
                (with-current-buffer buffer
                  (tessera-x-elfeed--response
                   (when (eq path 'redirect)
                     '(:error (error http-redirect-limit
                                     "https://example.invalid/next")))
                   fetch)))
              (should (zerop sentinel-calls))
              (should (zerop filter-calls))
              (should (eq delete-sentinel #'ignore))
              (should (eq delete-filter #'ignore))
              (should-not (process-live-p process))
              (should-not (buffer-live-p buffer))
              (when (eq path 'redirect)
                (should-not live-during-retrieve)
                (should-not (tessera-x-elfeed--fetch-buffer fetch))
                (should (equal next-target
                               "https://example.invalid/next"))
                (should (= (tessera-x-elfeed--fetch-redirects fetch)
                           1))))
          (when (process-live-p process)
            (set-process-sentinel process #'ignore)
            (set-process-filter process #'ignore)
            (delete-process process))
          (when (buffer-live-p buffer)
            (kill-buffer buffer)))))))

(ert-deftest tessera-x-elfeed-quit-cancels-transfers ()
  (dolist (stage '(startup response))
    (tessera-x-tests--with-snapshots
      (with-temp-buffer
        (let* ((previous (tessera-x-context-start 'elfeed "Old" nil))
               (items (cl-loop repeat 3 collect
                               (tessera-x-tests--item "feed")))
               (calls 0)
               buffers fetches timers)
          (tessera-x-context-finish previous)
          (let* ((context
                  (tessera-x-context-start 'elfeed "New" items))
                 (request (make-tessera-x-elfeed--request
                           :context context
                           :queue (copy-sequence items)
                           :limit 2
                           :timeout 60)))
            (push (apply-partially #'tessera-x-elfeed--cancel request)
                  (tessera-x-context-cleanup context))
            (unwind-protect
                (progn
                  (cl-letf (((symbol-function 'url-retrieve)
                             (lambda (_url callback arguments &rest _)
                               (cl-incf calls)
                               (push (car arguments) fetches)
                               (push (generate-new-buffer " *HTTP*")
                                     buffers)
                               (with-current-buffer (car buffers)
                                 (setq-local
                                  url-callback-function callback
                                  url-callback-arguments
                                  (cons nil arguments)))
                               (when (= calls 2)
                                 (push (tessera-x-elfeed--fetch-timer
                                        (cadr fetches)) timers)
                                 (when (eq stage 'startup)
                                   (signal 'quit nil)))
                               (car buffers)))
                            ((symbol-function 'tessera-x-html-text)
                             (lambda (_) (signal 'quit nil))))
                    (should
                     (eq
                      (condition-case err
                          (progn
                            (tessera-x-elfeed--dispatch request)
                            (setq timers
                                  (mapcar
                                   #'tessera-x-elfeed--fetch-timer
                                   fetches))
                            (with-current-buffer (car buffers)
                              (tessera-x-tests--populate-http-buffer
                               "Content-Type: text/html"
                               "<p>Response body</p>")
                              (tessera-x-elfeed--response
                               nil (car fetches))))
                        (quit (car err)))
                      'quit)))
                  (should (= calls 2))
                  (should (eq (tessera-x-context-state context)
                              'cancelled))
                  (should-not tessera-x--pending-context)
                  (should-not (tessera-x-context-cleanup context))
                  (should-not
                   (tessera-x-elfeed--request-active request))
                  (should-not
                   (tessera-x-elfeed--request-queue request))
                  (should-not (tessera-x-elfeed--request-dispatching
                               request))
                  (should (cl-every #'tessera-x-elfeed--fetch-done
                                    fetches))
                  (should-not (cl-some #'buffer-live-p buffers))
                  (should (= (length timers)
                             (if (eq stage 'startup) 1 2)))
                  (should (cl-every #'timerp timers))
                  (should-not (cl-intersection timers timer-list))
                  (should (eq tessera-x-current-context previous))
                  (should (buffer-live-p
                           (tessera-x-context-buffer previous)))
                  (dolist (fetch fetches)
                    (tessera-x-elfeed--timeout fetch)
                    (tessera-tests--with-buffers
                     ((late " *Late HTTP*"))
                     (with-current-buffer late
                       (tessera-x-elfeed--response nil fetch))
                     (should-not (buffer-live-p late))))
                  (should (eq tessera-x-current-context previous))
                  (should (eq (tessera-x-context-state context)
                              'cancelled)))
              (tessera-x-cancel-context)
              (mapc #'cancel-timer timers)
              (dolist (buffer buffers)
                (when (buffer-live-p buffer)
                  (kill-buffer buffer))))))))))

(ert-deftest tessera-x-elfeed-startup-failures-dont-recurse ()
  (tessera-x-tests--with-snapshots
    (with-temp-buffer
      (let* ((items (cl-loop repeat 1000 collect
                             (tessera-x-tests--item "feed")))
             (context
              (tessera-x-context-start 'elfeed "failure" items))
             (request (make-tessera-x-elfeed--request
                       :context context
                       :queue (copy-sequence items))))
        (cl-letf (((symbol-function 'url-retrieve)
                   (lambda (&rest _) (error "Offline"))))
          (tessera-x-elfeed--dispatch request))
        (should (eq (tessera-x-context-state context) 'ready))
        (should (string-match-p
                 "Offline" (tessera-x-item-note (car items))))))))

(ert-deftest tessera-x-elfeed-dispatch-catches-completion-errors ()
  (dolist (path '(sync timeout))
    (ert-info ((format "Elfeed completion path: %s" path))
      (tessera-x-tests--with-snapshots
        (tessera-x-tests--with-elfeed-db '(("entry" 1 nil))
          (with-temp-buffer
            (setq-local major-mode 'elfeed-search-mode)
            (let ((special-mode-hook nil))
              (let* ((previous (tessera-x-context-start
                                'elfeed "Old" nil))
                     (_ready (tessera-x-context-finish previous))
                     (entry (elfeed-db-get-entry '("feed" . "entry")))
                     (tessera-x-elfeed-fetch-linked-content
                      (eq path 'timeout))
                     (tessera-x-elfeed-fetch-minimum-characters nil)
                     (tessera-x-elfeed-fetch-timeout 60)
                     (calls 0)
                     (tessera-x-context-ready-hook
                      (list (lambda (_) (cl-incf calls))))
                     (special-mode-hook
                      (list (lambda ()
                              (kill-buffer (current-buffer)))))
                     context fetch response timer)
                (unwind-protect
                    (progn
                      (cl-letf
                          (((symbol-function 'elfeed-search-selected)
                            (lambda (&rest _) (list entry)))
                           ((symbol-function 'url-retrieve)
                            (lambda (_url _cb args &rest _)
                              (setq fetch (car args)
                                    response
                                    (generate-new-buffer " *HTTP*"))
                              response)))
                        (setq context
                              (tessera-x-elfeed-prepare-context)))
                      (when (eq path 'timeout)
                        (should (tessera-x-context-pending-p context))
                        (should fetch)
                        (setq timer
                              (tessera-x-elfeed--fetch-timer fetch))
                        (tessera-x-elfeed--timeout fetch))
                      (should (eq (tessera-x-context-state context)
                                  'failed))
                      (should (string-match-p
                               "result buffer"
                               (tessera-x-context-error context)))
                      (should-not tessera-x--pending-context)
                      (should-not (tessera-x-context-buffer context))
                      (should-not (tessera-x-context-cleanup context))
                      (should (eq tessera-x-current-context previous))
                      (should (buffer-live-p
                               (tessera-x-context-buffer previous)))
                      (should-not (and response
                                       (buffer-live-p response)))
                      (should-not (memq timer timer-list))
                      (should (zerop calls)))
                  (when (and context
                             (tessera-x-context-pending-p context))
                    (tessera-x-cancel-context))
                  (when (timerp timer) (cancel-timer timer))
                  (when (buffer-live-p response)
                    (kill-buffer response)))))))))))

(defun tessera-x-tests--http-bytes (status headers &optional body)
  "Build raw HTTP/1.1 bytes for STATUS, HEADERS and optional BODY."
  (let ((data (or body "")))
    (concat
     (encode-coding-string
      (format (concat "HTTP/1.1 %s\r\n%s"
                      "Content-Length: %d\r\n"
                      "Connection: close\r\n\r\n")
              status
              (if (string-empty-p headers) ""
                (concat headers "\r\n"))
              (string-bytes data))
      'us-ascii)
     data)))

(defun tessera-x-tests--http-buffer-p (buffer)
  "Return non-nil if BUFFER belongs to URL or Tessera context work."
  (and (buffer-live-p buffer)
       (or (string-match-p "\\` \\*\\(?:http \\|url-\\)"
                           (buffer-name buffer))
           (local-variable-p 'url-callback-function buffer)
           (local-variable-p 'tessera-x-current-context buffer))))

(defun tessera-x-tests--http-value-p (value &optional seen depth)
  "Return non-nil if VALUE references URL or Tessera transfer state.
SEEN and DEPTH guard against cycles and deep traversal."
  (let ((depth (or depth 0))
        (seen (or seen (make-hash-table :test #'eq))))
    (when (< depth 6)
      (cond
       ((symbolp value)
        (string-match-p "\\`\\(?:tessera-x\\|url\\)-"
                        (symbol-name value)))
       ((bufferp value)
        (tessera-x-tests--http-buffer-p value))
       ((recordp value)
        (or (eq (type-of value) 'url)
            (tessera-x-tests--http-value-p
             (type-of value) seen (1+ depth))))
       ((consp value)
        (let ((cursor value)
              (limit 64)
              found)
          (while (and (not found) (consp cursor) (> limit 0)
                      (not (gethash cursor seen)))
            (puthash cursor t seen)
            (setq found (tessera-x-tests--http-value-p
                         (car cursor) seen (1+ depth))
                  cursor (cdr cursor)
                  limit (1- limit)))
          (or found
              (and cursor
                   (not (consp cursor))
                   (tessera-x-tests--http-value-p
                    cursor seen (1+ depth))))))
       ((and (or (vectorp value) (closurep value))
             (not (gethash value seen)))
        (puthash value t seen)
        (cl-loop for index below (length value)
                 thereis (tessera-x-tests--http-value-p
                          (aref value index) seen (1+ depth))))))))

(defun tessera-x-tests--http-timer-p (timer)
  "Return non-nil if TIMER belongs to URL or Tessera transfer work."
  (and (timerp timer)
       (or (tessera-x-tests--http-value-p (timer--function timer))
           (tessera-x-tests--http-value-p (timer--args timer)))))

(defun tessera-x-tests--http-process-p (process port)
  "Return non-nil if PROCESS belongs to loopback HTTP or Tessera.
PORT is the numeric TCP port of the test loopback server."
  (let ((name (process-name process))
        (buffer (process-buffer process)))
    (and (not (string-prefix-p "Compiling:" name))
         (or (string-match-p
              (concat "\\`\\(?:127\\.0\\.0\\.1\\|localhost\\|"
                      "url\\|tessera-x\\)")
              name)
             (and (bufferp buffer)
                  (tessera-x-tests--http-buffer-p buffer))
             (and (eq (process-type process) 'network)
                  (let ((host (process-contact process :host))
                        (service (process-contact process :service)))
                    (or (equal service port)
                        (member host '("127.0.0.1" "localhost"
                                       local)))))))))

(defun tessera-x-tests--check-auth-advice-clean ()
  "Assert no Elfeed auth suppression tokens or advice remain."
  (should-not tessera-x-elfeed--auth-users)
  (should-not (advice-member-p
               #'tessera-x-elfeed--skip-authentication
               'url-http-handle-authentication))
  (should-not (advice-member-p
               #'tessera-x-elfeed--skip-credentials
               'url-get-authentication))
  (dolist (target '(url-http-handle-authentication
                    url-get-authentication))
    (let (lingering)
      (advice-mapc
       (lambda (fn _props)
         (when (and (symbolp fn)
                    (string-prefix-p "tessera-x-elfeed--"
                                     (symbol-name fn)))
           (push fn lingering)))
       target)
      (should-not lingering))))

(defun tessera-x-tests--loopback-fetch (url check)
  "Fetch URL in an Elfeed context and pass the result item to CHECK."
  (tessera-x-tests--with-snapshots
    (tessera-x-tests--with-elfeed-db '(("entry" 1 nil))
      (let ((entry (elfeed-db-get-entry '("feed" . "entry")))
            context)
        (setf (elfeed-entry-link entry) url)
        (with-temp-buffer
          (unwind-protect
              (progn
                (setq context
                      (tessera-x-elfeed--build-context
                       (list entry) "Loopback" nil))
                (should
                 (tessera-x-tests--wait-until
                  (lambda ()
                    (not (tessera-x-context-pending-p context)))))
                (should (eq (tessera-x-context-state context) 'ready))
                (funcall check
                         (car (tessera-x-context-items context))))
            (tessera-x-cancel-context)))))))

(defun tessera-x-tests--call-with-loopback-http (handler body)
  "Start an isolated loopback HTTP server for HANDLER and run BODY.
HANDLER receives each request target path and raw request string,
returning raw response bytes or nil to keep the connection open.
BODY receives the base URL and a check function asserting zero
leaked HTTP, URL, or Tessera resources."
  (let* ((before-buffers (buffer-list))
         (before-timers (copy-sequence timer-list))
         (before-processes (process-list))
         (clients nil)
         (server
          (make-network-process
           :name "tessera-x-loopback"
           :server t
           :host 'local
           :family 'ipv4
           :service 0
           :noquery t
           :coding 'binary
           :log (lambda (_server client _message)
                  (push client clients))
           :filter
           (lambda (proc chunk)
             (let ((received
                    (concat (process-get proc :received) chunk)))
               (process-put proc :received received)
               (when (and (not (process-get proc :sent))
                          (string-match-p "\r\n\r\n" received))
                 (process-put proc :sent t)
                 (let* ((path
                         (and (string-match
                               "\\`[A-Z]+ \\([^ \r\n]+\\) " received)
                              (match-string 1 received)))
                        (reply (funcall handler path received)))
                   (when reply
                     (process-send-string proc reply)
                     (process-send-eof proc))))))))
         (port (process-contact server :service))
         (base-url (format "http://127.0.0.1:%d" port))
         (check-resources
          (lambda (allow-server)
            (should-not
             (cl-remove-if-not
              #'tessera-x-tests--http-buffer-p
              (cl-set-difference (buffer-list) before-buffers)))
            (should-not
             (cl-remove-if-not
              #'tessera-x-tests--http-timer-p
              (cl-set-difference timer-list before-timers)))
            (should-not
             (cl-remove-if-not
              (lambda (proc)
                (and (not (memq proc before-processes))
                     (not (and allow-server
                               (or (eq proc server)
                                   (memq proc clients))))
                     (tessera-x-tests--http-process-p proc port)))
              (process-list)))
            (tessera-x-tests--check-auth-advice-clean)))
         (check-leaks (lambda () (funcall check-resources t)))
         (url-configuration-directory
          (make-temp-name
           (expand-file-name "tessera-x-url-"
                             temporary-file-directory)))
         (url-cache-directory
          (expand-file-name "cache" url-configuration-directory))
         (url-cookie-file
          (expand-file-name "cookies" url-configuration-directory))
         (url-history-file
          (expand-file-name "history" url-configuration-directory))
         (url-proxy-services '(("no_proxy" . ".*") ("http")))
         (url-proxy-locator #'url-default-find-proxy-for-url)
         (url-gateway-method 'native)
         (url-gateway-unplugged nil)
         (url-automatic-caching nil)
         (url-http-attempt-keepalives nil)
         (url-http-open-connections (make-hash-table :test #'equal))
         (url-http-real-basic-auth-storage nil)
         (url-http-proxy-basic-auth-storage nil)
         (url-digest-auth-storage nil)
         (auth-sources nil)
         (auth-source-do-cache nil)
         (url-cookie-save-interval nil)
         (url-cookie-timer nil)
         (url-cookie-storage nil)
         (url-cookie-secure-storage nil)
         (url-cookie-trusted-urls nil)
         (url-cookie-untrusted-urls '(".*"))
         (url-cookies-changed-since-last-save nil)
         (url-history-save-interval nil)
         (url-history-timer nil)
         (url-history-track nil)
         (tessera-x-elfeed-fetch-linked-content t)
         (tessera-x-elfeed-fetch-minimum-characters nil)
         (tessera-x-elfeed-fetch-timeout 5)
         (tessera-x-elfeed-fetch-max-bytes (* 2 1024 1024)))
    (with-suppressed-warnings ((obsolete url-load-hook))
      (let ((url-setup-done url-setup-done)
            (url-load-hook nil))
        (unwind-protect
            (funcall body base-url check-leaks)
          (dolist (client clients)
            (when (memq client (process-list))
              (delete-process client)))
          (when (memq server (process-list))
            (delete-process server)))
        (funcall check-resources nil)))))

(ert-deftest tessera-x-elfeed-loopback-http-uses-real-headers ()
  (let ((payload nil))
    (tessera-x-tests--call-with-loopback-http
     (lambda (_path _request) payload)
     (lambda (base-url check-leaks)
       (let ((url (concat base-url "/item")))
         (pcase-dolist
             (`(,name ,headers ,body ,limit ,expected ,note)
              `(("utf8-bom"
                 "Content-Type: text/html; charset=iso-8859-1"
                 ,(encode-coding-string "<p>café</p>"
                                        'utf-8-with-signature)
                 nil "café" "Fetched linked page")
                ("utf16le-bom"
                 "Content-Type: text/html"
                 ,(encode-coding-string "<p>中文正文</p>"
                                        'utf-16le-with-signature)
                 nil "中文正文" "Fetched linked page")
                ("exact-limit"
                 "Content-Type: text/plain"
                 ,(encode-coding-string "é" 'utf-8)
                 2 "é" "Fetched linked page")
                ("over-limit"
                 "Content-Type: text/plain"
                 ,(encode-coding-string "é" 'utf-8)
                 1 "Body" "Linked body exceeds 1 bytes")))
           (ert-info ((format "Loopback case: %s" name))
             (setq payload
                   (tessera-x-tests--http-bytes
                    "200 OK" headers body))
             (let ((tessera-x-elfeed-fetch-max-bytes limit))
               (tessera-x-tests--loopback-fetch
                url
                (lambda (item)
                  (should (equal (tessera-x-item-body item) expected))
                  (should (string-match-p
                           note (tessera-x-item-note item))))))
             (funcall check-leaks))))))))

(ert-deftest tessera-x-elfeed-loopback-redirects-and-auth ()
  (let ((loop-hits 0))
    (tessera-x-tests--call-with-loopback-http
     (lambda (path _request)
       (pcase path
         ("/start"
          (tessera-x-tests--http-bytes
           "302 Found" "Location: /final"))
         ("/final"
          (tessera-x-tests--http-bytes
           "200 OK" "Content-Type: text/plain" "Final body"))
         ("/man"
          (tessera-x-tests--http-bytes
           "302 Found" "Location: man:ls"))
         ("/mailto"
          (tessera-x-tests--http-bytes
           "302 Found" "Location: mailto:x@example.invalid"))
         ("/file"
          (tessera-x-tests--http-bytes
           "302 Found" "Location: file:///etc/hosts"))
         ("/loop"
          (cl-incf loop-hits)
          (tessera-x-tests--http-bytes
           "302 Found" "Location: /loop"))
         ("/auth"
          (tessera-x-tests--http-bytes
           "401 Unauthorized"
           "WWW-Authenticate: Basic realm=\"R\""))
         (_ (tessera-x-tests--http-bytes "404 Not Found" ""))))
     (lambda (base-url check-leaks)
       (let ((url-max-redirections 2)
             (unsupported
              (concat "Using stored feed content: "
                      "Unsupported redirect scheme")))
         (cl-letf
             (((symbol-function 'url-man)
               (lambda (&rest _) (ert-fail "Unexpected url-man")))
              ((symbol-function 'url-mailto)
               (lambda (&rest _) (ert-fail "Unexpected url-mailto")))
              ((symbol-function 'url-file)
               (lambda (&rest _) (ert-fail "Unexpected url-file")))
              ((symbol-function 'read-string)
               (lambda (&rest _) (ert-fail "Unexpected read-string")))
              ((symbol-function 'read-passwd)
               (lambda (&rest _)
                 (ert-fail "Unexpected read-passwd"))))
           (pcase-dolist
               (`(,path ,expected ,note)
                `(("/start" "Final body" "Fetched linked page")
                  ("/man" "Body" ,unsupported)
                  ("/mailto" "Body" ,unsupported)
                  ("/file" "Body" ,unsupported)
                  ("/loop" "Body"
                   "Using stored feed content: Too many redirects")
                  ("/auth" "Body"
                   "Using stored feed content: HTTP failure 401")))
             (ert-info ((format "Redirect/auth path: %s" path))
               (tessera-x-tests--loopback-fetch
                (concat base-url path)
                (lambda (item)
                  (should (equal (tessera-x-item-body item) expected))
                  (should (equal (tessera-x-item-note item) note))))
               (funcall check-leaks)))
           (should (= loop-hits 3))))))))

(ert-deftest tessera-x-elfeed-loopback-suppresses-auth-challenges ()
  (let ((requests (make-hash-table :test #'equal)))
    (tessera-x-tests--call-with-loopback-http
     (lambda (path request)
       (push request (gethash path requests))
       (pcase path
         ("/basic"
          (tessera-x-tests--http-bytes
           "401 Unauthorized"
           (concat "WWW-Authenticate: Basic realm=\"R\"\r\n"
                   "Set-Cookie: sid=updated; Path=/\r\n"
                   "Set-Cookie: extra=1; Path=/")))
         ("/digest"
          (tessera-x-tests--http-bytes
           "401 Unauthorized"
           (concat "WWW-Authenticate: Digest realm=\"R\", "
                   "nonce=\"n1\", qop=\"auth\"")))
         ("/bearer"
          (tessera-x-tests--http-bytes
           "401 Unauthorized"
           "WWW-Authenticate: Bearer realm=\"R\""))
         ("/proxy"
          (tessera-x-tests--http-bytes
           "407 Proxy Authentication Required"
           "Proxy-Authenticate: Basic realm=\"P\""))
         (_ (tessera-x-tests--http-bytes "404 Not Found" ""))))
     (lambda (base-url check-leaks)
       (let ((url-cookie-storage nil)
             (url-cookie-secure-storage nil)
             (url-cookie-untrusted-urls nil)
             (url-cookie-confirmation nil)
             (url-privacy-level 'none)
             (tessera-x-elfeed-fetch-timeout 10)
             (auth-source-calls 0)
             saved-cookies)
         (let ((url-current-object (url-generic-parse-url base-url)))
           (url-cookie-store "sid" "secret" nil "127.0.0.1" "/" nil))
         (should (string-match-p
                  "Cookie: sid=secret"
                  (url-cookie-generate-header-lines
                   "127.0.0.1" "/basic" nil)))
         (setq saved-cookies (copy-tree url-cookie-storage))
         (cl-letf
             (((symbol-function 'auth-source-search)
               (lambda (&rest _)
                 (cl-incf auth-source-calls)
                 (list (list :user "alice"
                             :secret (lambda () "secret")))))
              ((symbol-function 'read-string)
               (lambda (&rest _) (ert-fail "Unexpected read-string")))
              ((symbol-function 'read-passwd)
               (lambda (&rest _)
                 (ert-fail "Unexpected read-passwd"))))
           (pcase-dolist
               (`(,path ,code)
                '(("/basic" 401)
                  ("/digest" 401)
                  ("/bearer" 401)
                  ("/proxy" 407)))
             (ert-info ((format "Auth challenge: %s (%d)" path code))
               (tessera-x-tests--loopback-fetch
                (concat base-url path)
                (lambda (item)
                  (should (equal (tessera-x-item-body item) "Body"))
                  (should
                   (equal (tessera-x-item-note item)
                          (format
                           (concat "Using stored feed content: "
                                   "HTTP failure %d")
                           code)))))
               (let ((seen (gethash path requests))
                     (case-fold-search t))
                 (should (= (length seen) 1))
                 (should-not (string-match-p "^Cookie:" (car seen)))
                 (should-not
                  (string-match-p "^Authorization:" (car seen))))
               (should (zerop auth-source-calls))
               (should (equal url-cookie-storage saved-cookies))
               (should-not url-cookie-secure-storage)
               (should-not url-http-real-basic-auth-storage)
               (should-not url-http-proxy-basic-auth-storage)
               (should-not url-digest-auth-storage)
               (funcall check-leaks)))))))))

(ert-deftest tessera-x-elfeed-loopback-suppresses-cached-credentials
    ()
  (let ((requests (make-hash-table :test #'equal)))
    (tessera-x-tests--call-with-loopback-http
     (lambda (path request)
       (push request (gethash path requests))
       (pcase path
         ("/ok"
          (tessera-x-tests--http-bytes
           "200 OK" "Content-Type: text/plain" "Fetched body"))
         ("/hold" nil)
         (_ (tessera-x-tests--http-bytes "404 Not Found" ""))))
     (lambda (base-url check-leaks)
       (url-do-setup)
       (let* ((hostport (string-remove-prefix "http://" base-url))
              (token (base64-encode-string "alice:secret" t))
              (expected-auth (concat "Basic " token))
              (url-http-real-basic-auth-storage
               (list (list hostport (cons "/" token))))
              (saved-basic (copy-tree
                            url-http-real-basic-auth-storage)))
         (should (equal (url-get-authentication
                         (concat base-url "/ok") nil 'any nil)
                        expected-auth))
         (tessera-x-tests--loopback-fetch
          (concat base-url "/ok")
          (lambda (item)
            (should (equal (tessera-x-item-body item) "Fetched body"))
            (should (equal (tessera-x-item-note item)
                           "Fetched linked page"))))
         (let ((seen (gethash "/ok" requests))
               (case-fold-search t))
           (should (= (length seen) 1))
           (should-not (string-match-p "^Authorization:" (car seen))))
         (should (equal url-http-real-basic-auth-storage saved-basic))
         (funcall check-leaks)
         (tessera-x-tests--with-snapshots
           (tessera-x-tests--with-elfeed-db '(("entry" 1 nil))
             (let ((entry (elfeed-db-get-entry '("feed" . "entry")))
                   (hold-url (concat base-url "/hold"))
                   context)
               (setf (elfeed-entry-link entry) hold-url)
               (with-temp-buffer
                 (unwind-protect
                     (progn
                       (setq context
                             (tessera-x-elfeed--build-context
                              (list entry) "Hold" nil))
                       (should
                        (tessera-x-tests--wait-until
                         (lambda () (gethash "/hold" requests))))
                       (should (tessera-x-context-pending-p context))
                       (let ((seen (gethash "/hold" requests))
                             (case-fold-search t))
                         (should (= (length seen) 1))
                         (should-not
                          (string-match-p
                           "^Authorization:" (car seen))))
                       (should tessera-x-elfeed--auth-users)
                       (should
                        (advice-member-p
                         #'tessera-x-elfeed--skip-authentication
                         'url-http-handle-authentication))
                       (should
                        (advice-member-p
                         #'tessera-x-elfeed--skip-credentials
                         'url-get-authentication))
                       (with-temp-buffer
                         (should
                          (equal (url-get-authentication
                                  hold-url nil 'any nil)
                                 expected-auth)))
                       (tessera-x-cancel-context)
                       (should (eq (tessera-x-context-state context)
                                   'cancelled)))
                   (tessera-x-cancel-context))))))
         (should (equal url-http-real-basic-auth-storage saved-basic))
         (funcall check-leaks))))))

(ert-deftest tessera-x-elfeed-loopback-isolates-request-and-cache ()
  (let ((requests nil))
    (tessera-x-tests--call-with-loopback-http
     (lambda (_path request)
       (push request requests)
       (let ((case-fold-search t))
         (if (string-match-p "^If-modified-since:" request)
             (tessera-x-tests--http-bytes "304 Not Modified" "")
           (tessera-x-tests--http-bytes
            "200 OK" "Content-Type: text/plain" "Fresh body"))))
     (lambda (base-url check-leaks)
       (let ((url-request-method "POST")
             (url-request-data "leaked")
             (url-request-extra-headers
              '(("Authorization" . "Bearer secret")
                ("Cookie" . "sid=secret"))))
         (cl-letf (((symbol-function 'url-is-cached)
                    (lambda (_url) '(27000 0))))
           (tessera-x-tests--loopback-fetch
            (concat base-url "/cached")
            (lambda (item)
              (should (equal (tessera-x-item-body item) "Fresh body"))
              (should (equal (tessera-x-item-note item)
                             "Fetched linked page"))))))
       (should (= (length requests) 1))
       (let* ((request (car requests))
              (parts (split-string request "\r\n\r\n"))
              (headers (car parts))
              (body (cadr parts))
              (case-fold-search t))
         (should (string-prefix-p "GET /cached " headers))
         (should (string-match-p "^Pragma: no-cache\r?$" headers))
         (should-not (string-match-p "^If-modified-since:" headers))
         (should-not (string-match-p "^Authorization:" headers))
         (should-not (string-match-p "^Cookie:" headers))
         (should-not (string-match-p "^Content-length:" headers))
         (should-not (string-match-p "leaked" request))
         (should (string-empty-p (or body ""))))
       (funcall check-leaks)))))

(ert-deftest tessera-x-elfeed-loopback-suppresses-referer-leakage ()
  (let ((requests nil))
    (tessera-x-tests--call-with-loopback-http
     (lambda (_path request)
       (push request requests)
       (tessera-x-tests--http-bytes
        "200 OK" "Content-Type: text/plain" "Linked body"))
     (lambda (base-url check-leaks)
       (let ((private (concat base-url "/private?token=SECRET"))
             (url-privacy-level '(email)))
         (dolist (level '(domain-match host-match))
           (ert-info ((format "Privacy level: %s" level))
             (let ((url-lastloc-privacy-level level))
               (tessera-x-tests--with-snapshots
                 (tessera-x-tests--with-elfeed-db '(("entry" 1 nil))
                   (let ((entry (elfeed-db-get-entry
                                 '("feed" . "entry")))
                         context)
                     (setf (elfeed-entry-link entry)
                           (concat base-url "/article"))
                     (with-temp-buffer
                       (setq-local url-current-lastloc private)
                       (unwind-protect
                           (progn
                             (setq context
                                   (tessera-x-elfeed--build-context
                                    (list entry) "Loopback" nil))
                             (should
                              (tessera-x-tests--wait-until
                               (lambda ()
                                 (not (tessera-x-context-pending-p
                                       context)))))
                             (should
                              (eq (tessera-x-context-state context)
                                  'ready)))
                         (tessera-x-cancel-context))
                       (should (local-variable-p
                                'url-current-lastloc))
                       (should (stringp url-current-lastloc))
                       (should (equal url-current-lastloc
                                      private))))))))))
       (should (= (length requests) 2))
       (dolist (request requests)
         (let ((case-fold-search t))
           (should-not (string-match-p "^Referer:" request))
           (should-not (string-match-p "SECRET" request))))
       (funcall check-leaks)))))

(ert-deftest tessera-x-elfeed-cancel-during-open-stream ()
  (tessera-x-tests--call-with-loopback-http
   (lambda (_path _request) nil)
   (lambda (base-url check-leaks)
     (let ((open-stream (symbol-function 'url-open-stream))
           (create-req (symbol-function 'url-http-create-request))
           (delete-proc (symbol-function 'delete-process))
           (retry-sentinel #'url-http-end-of-document-sentinel))
       (dolist (outcome '(return error quit))
         (ert-info ((format "Post-cancel outcome: %s" outcome))
           (tessera-x-tests--with-snapshots
             (tessera-x-tests--with-elfeed-db '(("entry" 1 nil))
               (with-temp-buffer
                 (let ((source (current-buffer))
                       (entry
                        (elfeed-db-get-entry '("feed" . "entry")))
                       (open-calls 0)
                       (sentinel-calls 0)
                       (filter-calls 0)
                       context result opened-proc retrieved-buffer
                       retrieved-name delete-sentinel delete-filter
                       signaled)
                   (setf (elfeed-entry-link entry)
                         (concat base-url "/slow"))
                   (unwind-protect
                       (progn
                         (cl-letf
                             (((symbol-function 'url-open-stream)
                               (lambda (&rest args)
                                 (cl-incf open-calls)
                                 (setq opened-proc
                                       (apply open-stream args))
                                 (let ((deadline (+ (float-time) 5)))
                                   (while
                                       (and (eq (process-status
                                                 opened-proc)
                                                'connect)
                                            (< (float-time) deadline))
                                     (accept-process-output
                                      nil 0.005)))
                                 (should (eq (process-status
                                              opened-proc)
                                             'open))
                                 (should (process-live-p opened-proc))
                                 (with-current-buffer source
                                   (setq context
                                         tessera-x--pending-context)
                                   (tessera-x-cancel-context))
                                 opened-proc))
                              ((symbol-function
                                'url-http-create-request)
                               (lambda (&rest args)
                                 (setq retrieved-buffer
                                       (current-buffer)
                                       retrieved-name (buffer-name))
                                 (should
                                  (eq (process-sentinel opened-proc)
                                      retry-sentinel))
                                 (should
                                  (eq (process-filter opened-proc)
                                      #'url-http-generic-filter))
                                 (pcase outcome
                                   ('error (error "boom"))
                                   ('quit (signal 'quit nil))
                                   (_ (apply create-req args)))))
                              ((symbol-function
                                'url-http-end-of-document-sentinel)
                               (lambda (&rest _)
                                 (cl-incf sentinel-calls)))
                              ((symbol-function
                                'url-http-generic-filter)
                               (lambda (&rest _)
                                 (cl-incf filter-calls)))
                              ((symbol-function 'delete-process)
                               (lambda (proc)
                                 (when (eq proc opened-proc)
                                   (setq delete-sentinel
                                         (process-sentinel proc)
                                         delete-filter
                                         (process-filter proc)))
                                 (funcall delete-proc proc))))
                           (setq
                            signaled
                            (condition-case err
                                (progn
                                  (setq
                                   result
                                   (tessera-x-elfeed--build-context
                                    (list entry)
                                    "Cancel connect" nil))
                                  nil)
                              (quit (car err)))))
                         (should (eq signaled
                                     (when (eq outcome 'quit) 'quit)))
                         (unless (eq outcome 'quit)
                           (should (eq result context)))
                         (should (= open-calls 1))
                         (should (zerop sentinel-calls))
                         (should (zerop filter-calls))
                         (should (eq delete-sentinel #'ignore))
                         (should (eq delete-filter #'ignore))
                         (should
                          (eq (tessera-x-context-state context)
                              'cancelled))
                         (should-not tessera-x--pending-context)
                         (should (bufferp retrieved-buffer))
                         (should (string-prefix-p
                                  " *http " retrieved-name))
                         (should-not
                          (buffer-live-p retrieved-buffer))
                         (should (processp opened-proc))
                         (should-not (process-live-p opened-proc))
                         (should-not
                          (memq opened-proc (process-list))))
                     (tessera-x-cancel-context))))))
           (funcall check-leaks)))))))

(provide 'tessera-x-tests)
;;; tessera-x-tests.el ends here
