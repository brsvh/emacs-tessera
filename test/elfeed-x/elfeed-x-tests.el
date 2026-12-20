;;; elfeed-x-tests.el --- Elfeed X runtime tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bingshan Chang <chang@bingshan.org>
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Test scheduling, native navigation, and optional widget fitting.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'elfeed-x)
(require 'elfeed-x-search)
(require 'elfeed-x-webkit)
(require 'elfeed)

(defvar tessera--current-entry)
(defvar tessera--entry-backends)
(defvar tessera-elfeed-search-glyphs)
(defvar tessera-glyph-style)
(declare-function tessera-elfeed-search--disable
                  "tessera-elfeed-search")
(declare-function tessera-elfeed-search--enable
                  "tessera-elfeed-search")
(declare-function tessera-elfeed-search--register
                  "tessera-elfeed-search")
(declare-function tessera-entry-point "tessera")

(ert-deftest elfeed-x-load-is-inactive-and-independent ()
  (let ((dir (file-name-directory
              (symbol-file 'elfeed-x-auto-update-mode 'defun))))
    (with-temp-buffer
      (let ((status
             (call-process
              (expand-file-name invocation-name invocation-directory)
              nil (current-buffer) nil "-Q" "--batch"
              "-L" dir
              "--eval"
              (let ((print-length nil)
                    (print-level nil))
                (prin1-to-string
                 `(progn
                    (setq load-no-native t
                          native-comp-jit-compilation nil
                          load-prefer-newer ,load-prefer-newer)
                    (require 'cl-lib)
                    (require 'elfeed-x)
                    (require 'elfeed-x-search)
                    (require 'elfeed-x-webkit)
                    (cl-assert (not (featurep 'elfeed)))
                    (cl-assert (not (featurep 'elfeed-webkit)))
                    (cl-assert (not (featurep 'tessera)))
                    (cl-assert (not elfeed-x-auto-update-mode))
                    (cl-assert (not elfeed-x-search-follow-mode))
                    (cl-assert (not elfeed-x-webkit-mode))
                    (cl-assert (not (elfeed-x-update-timer)))
                    (cl-assert
                     (not (advice-member-p
                           #'elfeed-x--start-update-timer 'elfeed)))
                    (cl-assert
                     (not (memq #'elfeed-x-search--enable
                                (bound-and-true-p
                                 elfeed-search-mode-hook))))
                    (cl-assert
                     (not (memq #'elfeed-x-webkit--fit
                                (bound-and-true-p
                                 elfeed-show-update-hook))))))))))
        (ert-info ((buffer-string))
          (should (equal status 0)))))))

(ert-deftest elfeed-x-auto-update-honors-saved-value ()
  (let ((file (symbol-file 'elfeed-x-auto-update-mode 'defun)))
    (with-temp-buffer
      (let ((status
             (call-process
              (expand-file-name invocation-name invocation-directory)
              nil (current-buffer) nil "-Q" "--batch"
              "--eval"
              (let ((print-length nil)
                    (print-level nil))
                (prin1-to-string
                 `(progn
                    (setq load-no-native t
                          native-comp-jit-compilation nil)
                    (custom-set-variables
                     '(elfeed-x-auto-update-mode t))
                    (require 'elfeed-x ,file)
                    (unless (eq elfeed-x-auto-update-mode t)
                      (error "Saved value ignored: %S"
                             elfeed-x-auto-update-mode))))))))
        (ert-info ((buffer-string))
          (should (equal status 0)))))))

(defmacro elfeed-x-tests--with-isolated-buffers (&rest body)
  "Run BODY hiding preexisting buffers from `match-buffers'."
  (declare (indent 0) (debug t))
  (let ((preexisting (make-symbol "preexisting"))
        (native (make-symbol "native")))
    `(let ((,preexisting (buffer-list))
           (,native (symbol-function 'match-buffers)))
       (cl-letf (((symbol-function 'match-buffers)
                  (lambda (condition &optional buffers &rest args)
                    (when-let* ((scoped
                                 (cl-remove-if
                                  (lambda (buffer)
                                    (memq buffer ,preexisting))
                                  (or buffers (buffer-list)))))
                      (apply ,native condition scoped args)))))
         ,@body))))

(defmacro elfeed-x-tests--with-auto-update-isolated (&rest body)
  "Run BODY with isolated `elfeed-x-auto-update-mode' state."
  (declare (indent 0) (debug t))
  (let ((had-advice (make-symbol "had-advice")))
    `(let ((,had-advice
            (advice-member-p #'elfeed-x--start-update-timer 'elfeed))
           (elfeed-x--update-timer nil)
           (elfeed-x--updating nil)
           (elfeed-x-auto-update-mode nil)
           (elfeed-x-auto-update-mode-hook nil)
           (elfeed-x-update-interval 900)
           (global-minor-modes
            (delq 'elfeed-x-auto-update-mode
                  (copy-sequence global-minor-modes))))
       (elfeed-x-tests--with-isolated-buffers
         (unwind-protect
             (progn
               (when ,had-advice
                 (advice-remove 'elfeed
                                #'elfeed-x--start-update-timer))
               ,@body)
           (elfeed-x--stop-update-timer)
           (if ,had-advice
               (advice-add 'elfeed :after
                           #'elfeed-x--start-update-timer)
             (advice-remove 'elfeed
                            #'elfeed-x--start-update-timer)))))))

(defmacro elfeed-x-tests--with-schedule (&rest body)
  "Run BODY with an isolated schedule and an existing Search buffer."
  (declare (indent 0) (debug t))
  `(elfeed-x-tests--with-auto-update-isolated
     (with-temp-buffer
       (setq major-mode 'elfeed-search-mode)
       ,@body)))

(ert-deftest elfeed-x-schedule-waits-for-entry ()
  (elfeed-x-tests--with-auto-update-isolated
    (let ((elfeed-entry-point #'ignore))
      (elfeed-x-auto-update-mode 1)
      (should-not (elfeed-x-update-timer))
      (elfeed)
      (should (timerp (elfeed-x-update-timer))))))

(ert-deftest elfeed-x-schedule-preserves-timer-and-cleans-up ()
  (elfeed-x-tests--with-schedule
    (let ((other (run-at-time 3600 nil #'ignore))
          (before (current-time)))
      (unwind-protect
          (progn
            (elfeed-x-auto-update-mode 1)
            (let ((timer (elfeed-x-update-timer))
                  (next (elfeed-x-next-update-time)))
              (should (time-less-p before next))
              (should (< (float-time (time-subtract next before))
                         901))
              (elfeed-x-auto-update-mode 1)
              (elfeed-x--start-update-timer)
              (should (eq timer (elfeed-x-update-timer)))
              (should (equal next (elfeed-x-next-update-time)))
              (elfeed-x-auto-update-mode -1)
              (should-not (memq timer timer-list))
              (should-not (elfeed-x-next-update-time))
              (should (memq other timer-list))
              (should-not
               (advice-member-p #'elfeed-x--start-update-timer
                                'elfeed))))
        (cancel-timer other)))))

(ert-deftest elfeed-x-schedule-recovers-cancelled-timer ()
  (elfeed-x-tests--with-schedule
    (elfeed-x-auto-update-mode 1)
    (let ((timer (elfeed-x-update-timer)))
      (cancel-timer timer)
      (should-not (elfeed-x-update-timer))
      (should-not (elfeed-x-next-update-time))
      (elfeed-x--start-update-timer)
      (should (elfeed-x-update-timer))
      (should-not (eq timer (elfeed-x-update-timer))))))

(ert-deftest elfeed-x-interval-restarts-only-an-active-schedule ()
  (elfeed-x-tests--with-schedule
    (setopt elfeed-x-update-interval 600)
    (should-not (elfeed-x-update-timer))
    (elfeed-x-auto-update-mode 1)
    (let ((timer (elfeed-x-update-timer)))
      (setopt elfeed-x-update-interval 300)
      (should-not (memq timer timer-list))
      (should (= 300 (timer--repeat-delay
                      (elfeed-x-update-timer))))
      (should-error
       (elfeed-x--set-update-interval 'elfeed-x-update-interval 0)
       :type 'user-error)
      (should (= elfeed-x-update-interval 300)))))

(ert-deftest elfeed-x-interval-rejects-invalid-and-preserves-timer ()
  (elfeed-x-tests--with-schedule
    (setopt elfeed-x-update-interval 300)
    (elfeed-x-auto-update-mode 1)
    (let ((timer (elfeed-x-update-timer))
          (next (elfeed-x-next-update-time)))
      (should (timerp timer))
      (dolist (valid '(0.5 900 1e10))
        (should (elfeed-x--positive-number-p valid)))
      (dolist (invalid (list 0 -1 5e-324 1e-315 1e-13 1e-12
                             1.0e+INF -1.0e+INF 0.0e+NaN 1e300
                             (expt 2 2000) "600"))
        (ert-info ((format "Invalid interval: %S" invalid))
          (let ((warnings nil))
            (cl-letf (((symbol-function 'warn)
                       (lambda (&rest args) (push args warnings))))
              (should-not (elfeed-x--positive-number-p invalid))
              (should-error
               (setopt elfeed-x-update-interval invalid)
               :type 'user-error))
            (should warnings)
            (should (= elfeed-x-update-interval 300))
            (should (eq (elfeed-x-update-timer) timer))
            (should (memq timer timer-list))
            (should (equal (elfeed-x-next-update-time) next)))))
      (pcase-dolist (`(,err ,expected)
                     '(((error "Specified time is not representable")
                        user-error)
                       ((overflow-error) user-error)
                       ((error "Timer boom") error)))
        (ert-info ((format "Timer failure: %S" err))
          (cl-letf (((symbol-function 'run-at-time)
                     (lambda (&rest _)
                       (signal (car err) (cdr err)))))
            (should-error
             (setopt elfeed-x-update-interval 120)
             :type expected))
          (should (= elfeed-x-update-interval 300))
          (should (eq (elfeed-x-update-timer) timer))
          (should (memq timer timer-list))
          (should (equal (elfeed-x-next-update-time) next)))))))

(ert-deftest elfeed-x-interval-watchers-preserve-timer-state ()
  (cl-flet ((new-timers (baseline)
              (cl-remove-if-not
               (lambda (timer)
                 (and (eq (timer--function timer)
                          #'elfeed-x--update)
                      (not (memq timer baseline))))
               timer-list)))
    (elfeed-x-tests--with-schedule
      (let ((baseline (copy-sequence timer-list))
            seen)
        (setopt elfeed-x-update-interval 300)
        (elfeed-x-auto-update-mode 1)
        (let* ((old (elfeed-x-update-timer))
               (watcher
                (lambda (_symbol _newval operation _where)
                  (when (eq operation 'set)
                    (setq seen (elfeed-x-update-timer))))))
          (add-variable-watcher 'elfeed-x-update-interval watcher)
          (unwind-protect
              (setopt elfeed-x-update-interval 120)
            (remove-variable-watcher
             'elfeed-x-update-interval watcher))
          (should (timerp seen))
          (should-not (eq seen old))
          (should (eq seen (elfeed-x-update-timer)))
          (should (= 120 (timer--repeat-delay seen)))
          (should-not (memq old timer-list))
          (should (memq seen timer-list))
          (should (equal (new-timers baseline) (list seen))))))
    (elfeed-x-tests--with-schedule
      (let ((baseline (copy-sequence timer-list))
            seen)
        (setopt elfeed-x-update-interval 300)
        (elfeed-x-auto-update-mode 1)
        (let* ((old (elfeed-x-update-timer))
               (watcher
                (lambda (_symbol _newval operation _where)
                  (when (eq operation 'set)
                    (setq seen (elfeed-x-update-timer))
                    (elfeed-x-auto-update-mode -1)))))
          (add-variable-watcher 'elfeed-x-update-interval watcher)
          (unwind-protect
              (setopt elfeed-x-update-interval 120)
            (remove-variable-watcher
             'elfeed-x-update-interval watcher))
          (should-not elfeed-x-auto-update-mode)
          (should (= elfeed-x-update-interval 120))
          (should (timerp seen))
          (should-not (eq seen old))
          (should-not elfeed-x--update-timer)
          (should-not (elfeed-x-update-timer))
          (should-not (memq old timer-list))
          (should-not (memq seen timer-list))
          (should-not (new-timers baseline)))))
    (elfeed-x-tests--with-schedule
      (let ((baseline (copy-sequence timer-list))
            seen)
        (setopt elfeed-x-update-interval 300)
        (elfeed-x-auto-update-mode 1)
        (let* ((old (elfeed-x-update-timer))
               (watcher
                (lambda (_symbol _newval operation _where)
                  (when (eq operation 'set)
                    (setq seen (elfeed-x-update-timer))
                    (error "Watcher boom")))))
          (add-variable-watcher 'elfeed-x-update-interval watcher)
          (unwind-protect
              (should-error (setopt elfeed-x-update-interval 120)
                            :type 'error)
            (remove-variable-watcher
             'elfeed-x-update-interval watcher))
          (should (= elfeed-x-update-interval 300))
          (should (timerp seen))
          (should-not (eq seen old))
          (should (eq (elfeed-x-update-timer) old))
          (should (memq old timer-list))
          (should-not (memq seen timer-list))
          (should (equal (new-timers baseline) (list old))))))
    (elfeed-x-tests--with-schedule
      (let ((baseline (copy-sequence timer-list))
            created)
        (should-not elfeed-x-auto-update-mode)
        (should-not (elfeed-x-update-timer))
        (let ((watcher
               (lambda (_symbol _newval operation _where)
                 (when (eq operation 'set)
                   (elfeed-x-auto-update-mode 1)
                   (setq created (elfeed-x-update-timer))))))
          (add-variable-watcher 'elfeed-x-update-interval watcher)
          (unwind-protect
              (setopt elfeed-x-update-interval 120)
            (remove-variable-watcher
             'elfeed-x-update-interval watcher))
          (should elfeed-x-auto-update-mode)
          (should (= elfeed-x-update-interval 120))
          (should (timerp created))
          (should (eq (elfeed-x-update-timer) created))
          (should (memq created timer-list))
          (should (equal (new-timers baseline) (list created))))))))

(ert-deftest elfeed-x-interval-watcher-keeps-orphaned-timer ()
  (elfeed-x-tests--with-schedule
    (let* ((baseline (copy-sequence timer-list))
           (orphaned (elfeed-x--create-update-timer 300))
           seen
           (watcher
            (lambda (_symbol _newval operation _where)
              (when (eq operation 'set)
                (elfeed-x-auto-update-mode 1)
                (setq seen (elfeed-x-update-timer))))))
      (unwind-protect
          (progn
            (setq elfeed-x--update-timer orphaned)
            (should-not elfeed-x-auto-update-mode)
            (should (eq (elfeed-x-update-timer) orphaned))
            (add-variable-watcher 'elfeed-x-update-interval watcher)
            (unwind-protect
                (setopt elfeed-x-update-interval 120)
              (remove-variable-watcher
               'elfeed-x-update-interval watcher))
            (should elfeed-x-auto-update-mode)
            (should (= elfeed-x-update-interval 120))
            (should (eq seen orphaned))
            (should (eq (elfeed-x-update-timer) orphaned))
            (should (memq orphaned timer-list))
            (should (equal (cl-remove-if-not
                            (lambda (timer)
                              (and (eq (timer--function timer)
                                       #'elfeed-x--update)
                                   (not (memq timer baseline))))
                            timer-list)
                           (list orphaned))))
        (when (memq orphaned timer-list)
          (cancel-timer orphaned))))))

(ert-deftest elfeed-x-interval-quit-after-timer-creation-cleans-up ()
  (cl-flet ((new-timers (baseline)
              (cl-remove-if-not
               (lambda (timer)
                 (and (eq (timer--function timer)
                          #'elfeed-x--update)
                      (not (memq timer baseline))))
               timer-list)))
    (elfeed-x-tests--with-schedule
      (let ((baseline (copy-sequence timer-list))
            (create (symbol-function 'elfeed-x--create-update-timer))
            created)
        (unwind-protect
            (progn
              (setopt elfeed-x-update-interval 300)
              (elfeed-x-auto-update-mode 1)
              (let ((old (elfeed-x-update-timer))
                    (next (elfeed-x-next-update-time))
                    quitted)
                (cl-letf
                    (((symbol-function 'elfeed-x--create-update-timer)
                      (lambda (interval)
                        (prog1
                            (setq created (funcall create interval))
                          (setq quit-flag t)))))
                  (setq quitted
                        (condition-case nil
                            (let ((inhibit-quit nil))
                              (setopt elfeed-x-update-interval 120)
                              nil)
                          (quit t))))
                (should quitted)
                (should (timerp created))
                (should-not (eq created old))
                (should-not (memq created timer-list))
                (should (= elfeed-x-update-interval 300))
                (should (eq (elfeed-x-update-timer) old))
                (should (memq old timer-list))
                (should (equal (elfeed-x-next-update-time) next))
                (should (equal (new-timers baseline) (list old)))))
          (setq quit-flag nil)
          (when (and created (memq created timer-list))
            (cancel-timer created)))))
    (elfeed-x-tests--with-schedule
      (let ((baseline (copy-sequence timer-list))
            old seen watcher)
        (unwind-protect
            (progn
              (setopt elfeed-x-update-interval 300)
              (elfeed-x-auto-update-mode 1)
              (setq old (elfeed-x-update-timer)
                    watcher
                    (lambda (_symbol _newval operation _where)
                      (when (eq operation 'set)
                        (setq seen (elfeed-x-update-timer)
                              quit-flag t))))
              (add-variable-watcher
               'elfeed-x-update-interval watcher)
              (let ((inhibit-quit t)
                    quitted pending)
                (unwind-protect
                    (setq quitted
                          (condition-case nil
                              (let ((inhibit-quit nil))
                                (setopt elfeed-x-update-interval 120)
                                nil)
                            (quit t))
                          pending quit-flag
                          quit-flag nil)
                  (remove-variable-watcher
                   'elfeed-x-update-interval watcher)
                  (setq watcher nil))
                (should-not quitted)
                (should pending))
              (should-not quit-flag)
              (should (= elfeed-x-update-interval 120))
              (should (timerp seen))
              (should-not (eq seen old))
              (should (eq (elfeed-x-update-timer) seen))
              (should (= 120 (timer--repeat-delay seen)))
              (should-not (memq old timer-list))
              (should (memq seen timer-list))
              (should (equal (new-timers baseline) (list seen))))
          (setq quit-flag nil)
          (when watcher
            (remove-variable-watcher
             'elfeed-x-update-interval watcher))
          (when (and old (memq old timer-list))
            (cancel-timer old))
          (when (and seen (memq seen timer-list))
            (cancel-timer seen)))))))

(ert-deftest elfeed-x-update-skips-busy-and-reentrant-dispatch ()
  (elfeed-x-tests--with-schedule
    (let ((queue 1)
          (calls 0))
      (cl-letf (((symbol-function 'elfeed-queue-count-total)
                 (lambda () queue))
                ((symbol-function 'elfeed-update)
                 (lambda ()
                   (cl-incf calls)
                   (elfeed-x--update))))
        (elfeed-x-auto-update-mode 1)
        (elfeed-x--update)
        (should (zerop calls))
        (setq queue 0)
        (elfeed-x--update)
        (should (= calls 1))
        (should-not elfeed-x--updating)
        (elfeed-x-auto-update-mode -1)
        (elfeed-x--update)
        (should (= calls 1))))))

(ert-deftest elfeed-x-update-error-retains-schedule ()
  (elfeed-x-tests--with-schedule
    (cl-letf (((symbol-function 'elfeed-queue-count-total)
               (lambda () 0))
              ((symbol-function 'elfeed-update)
               (lambda () (error "Fetch failed"))))
      (elfeed-x-auto-update-mode 1)
      (should-error (elfeed-x--update))
      (should-not elfeed-x--updating)
      (should (elfeed-x-next-update-time)))))

(ert-deftest elfeed-x-auto-update-failed-activation-rolls-back ()
  (dolist (invalid (list 0 5e-324 1e-12 1.0e+INF 0.0e+NaN 1e300))
    (ert-info ((format "Invalid interval: %S" invalid))
      (elfeed-x-tests--with-schedule
        (let* ((elfeed-x-update-interval invalid)
               (hook-called nil)
               (elfeed-x-auto-update-mode-hook
                (list (lambda () (setq hook-called t)))))
          (should-error (elfeed-x-auto-update-mode 1)
                        :type 'user-error)
          (should-not (memq 'elfeed-x-auto-update-mode
                            global-minor-modes))
          (should-not (default-value 'elfeed-x-auto-update-mode))
          (should-not elfeed-x--update-timer)
          (should-not (elfeed-x-update-timer))
          (should-not
           (advice-member-p #'elfeed-x--start-update-timer 'elfeed))
          (should-not hook-called))))))

(ert-deftest elfeed-x-auto-update-invalid-interval-without-buffers ()
  (dolist (invalid (list 0 -1 5e-324 1e-12 1.0e+INF 0.0e+NaN 1e300))
    (ert-info ((format "Invalid interval: %S" invalid))
      (elfeed-x-tests--with-auto-update-isolated
        (let* ((elfeed-x-update-interval invalid)
               (hook-called nil)
               (elfeed-x-auto-update-mode-hook
                (list (lambda () (setq hook-called t)))))
          (should-error (elfeed-x-auto-update-mode 1)
                        :type 'user-error)
          (should-not elfeed-x-auto-update-mode)
          (should-not (default-value 'elfeed-x-auto-update-mode))
          (should-not (memq 'elfeed-x-auto-update-mode
                            global-minor-modes))
          (should-not elfeed-x--update-timer)
          (should-not (elfeed-x-update-timer))
          (should-not
           (advice-member-p #'elfeed-x--start-update-timer 'elfeed))
          (should-not hook-called)))))
  (elfeed-x-tests--with-schedule
    (elfeed-x-auto-update-mode 1)
    (let ((timer (elfeed-x-update-timer))
          (elfeed-x-update-interval 0))
      (should (timerp timer))
      (elfeed-x-auto-update-mode 1)
      (should (eq (elfeed-x-update-timer) timer))
      (should (memq timer timer-list))))
  (let ((file (symbol-file 'elfeed-x-auto-update-mode 'defun)))
    (with-temp-buffer
      (let ((status
             (call-process
              (expand-file-name invocation-name invocation-directory)
              nil (current-buffer) nil "-Q" "--batch"
              "--eval"
              (let ((print-length nil)
                    (print-level nil))
                (prin1-to-string
                 `(progn
                    (setq load-no-native t
                          native-comp-jit-compilation nil)
                    (require 'cl-lib)
                    (require 'elfeed-x ,file)
                    (setq elfeed-x-update-interval 0)
                    (condition-case nil
                        (progn
                          (elfeed-x-auto-update-mode 1)
                          (error "Expected user-error"))
                      (user-error nil))
                    (cl-assert (not (featurep 'elfeed)))
                    (cl-assert (not elfeed-x-auto-update-mode))
                    (cl-assert
                     (not (advice-member-p
                           #'elfeed-x--start-update-timer
                           'elfeed)))))))))
        (ert-info ((buffer-string))
          (should (equal status 0)))))))

(ert-deftest elfeed-x-auto-update-repeat-skips-buffer-scan ()
  (elfeed-x-tests--with-schedule
    (elfeed-x-auto-update-mode 1)
    (let ((timer (elfeed-x-update-timer))
          (next (elfeed-x-next-update-time)))
      (should (timerp timer))
      (cl-letf (((symbol-function 'match-buffers)
                 (lambda (&rest _)
                   (ert-fail "Unexpected buffer scan"))))
        (elfeed-x-auto-update-mode 1))
      (should elfeed-x-auto-update-mode)
      (should (eq (elfeed-x-update-timer) timer))
      (should (equal (elfeed-x-next-update-time) next))
      (should (memq timer timer-list))
      (should
       (advice-member-p #'elfeed-x--start-update-timer 'elfeed)))))

(defmacro elfeed-x-tests--with-reading (&rest body)
  "Run BODY with native entries in Search and article windows."
  (declare (indent 0) (debug t))
  `(save-window-excursion
     (elfeed-x-tests--with-isolated-buffers
       (let ((search (generate-new-buffer " *elfeed-x-search*"))
             (article (generate-new-buffer " *elfeed-x-article*")))
         (unwind-protect
             (progn
               (delete-other-windows)
               (switch-to-buffer search)
               (let* ((entry (elfeed-entry--create
                              :id '("feed" . "entry")
                              :title "Elfeed X test"
                              :date 1755475200.0
                              :feed-id "feed"
                              :tags '(unread)))
                      (elfeed-db '(:version 4))
                      (elfeed-db-feeds
                       (make-hash-table :test #'equal))
                      (elfeed-ref-archive :empty)
                      (elfeed-x-search-follow-mode nil)
                      (elfeed-x-search-follow-mode-hook nil)
                      (elfeed-x-search-follow-commands
                       '(next-line previous-line))
                      (elfeed-search-mode-hook nil)
                      (elfeed-show-mode-hook nil)
                      (elfeed-show-update-hook nil)
                      (elfeed-untag-hook nil)
                      (elfeed-show-refresh-function #'ignore)
                      (global-minor-modes
                       (copy-sequence global-minor-modes))
                      this-command
                      article-window)
                 (unwind-protect
                     (progn
                       (setq major-mode 'elfeed-search-mode)
                       (use-local-map elfeed-search-mode-map)
                       (setq-local
                        elfeed-search-print-entry-function
                        #'elfeed-search-print-entry--default
                        elfeed-search-update-hook nil
                        elfeed-search-entries (list entry))
                       (elfeed-search--print-entry entry)
                       (insert "\n")
                       (setq this-command (key-binding (kbd "n")))
                       (goto-char (point-min))
                       (setq article-window (split-window-below))
                       (set-window-buffer article-window article)
                       (with-current-buffer article
                         (elfeed-show-mode))
                       (cl-letf
                           (((symbol-function
                              'elfeed-show--buffer-name)
                             (lambda (_) (buffer-name article))))
                         ,@body))
                   (elfeed-x-search-follow-mode -1))))
           (when (buffer-live-p search) (kill-buffer search))
           (when (buffer-live-p article) (kill-buffer article)))))))

(ert-deftest elfeed-x-follow-retains-search-focus-and-point ()
  (dolist (column '(0 10))
    (elfeed-x-tests--with-reading
      (let ((window (selected-window))
            (elfeed-search-remain-on-entry nil)
            (elfeed-show-entry-switch #'switch-to-buffer))
        (elfeed-x-search-follow-mode 1)
        (goto-char (point-max))
        (let ((this-command (key-binding (kbd "p"))))
          (call-interactively this-command)
          (move-to-column column)
          (run-hooks 'post-command-hook))
        (should (eq (selected-window) window))
        (should (eq (current-buffer) search))
        (should (= (current-column) column))
        (should (= (length (window-list)) 2))
        (should-not (elfeed-tagged-p 'unread entry))
        (should (eq (buffer-local-value 'elfeed-show-entry article)
                    entry))
        (should (eq elfeed-show-entry-switch #'switch-to-buffer))))))

(ert-deftest elfeed-x-follow-preserves-deactivate-mark ()
  (dolist (unread '(t nil))
    (dolist (deactivate '(nil t))
      (ert-info ((format "Unread: %S, deactivate: %S"
                         unread deactivate))
        (elfeed-x-tests--with-reading
          (puthash "feed"
                   (elfeed-feed--create
                    :id "feed"
                    :url "https://example.com/feed.xml"
                    :title "Example Feed")
                   elfeed-db-feeds)
          (setf (elfeed-entry-link entry)
                "https://example.com/entry")
          (unless unread
            (elfeed-untag entry 'unread)
            (elfeed-search-update-entry entry))
          (let* ((updated nil)
                 (elfeed-show-refresh-function
                  #'elfeed-show-refresh--mail-style)
                 (elfeed-show-update-hook
                  (list
                   (lambda ()
                     (let ((shown elfeed-show-entry))
                       (with-current-buffer search
                         (elfeed-search-update-entry shown)
                         (setq updated t))))))
                 (transient-mark-mode t)
                 (deactivate-mark deactivate))
            (push-mark (point-max) t t)
            (goto-char (point-min))
            (elfeed-x-search--follow)
            (should updated)
            (should (eq (current-buffer) search))
            (should-not (elfeed-tagged-p 'unread entry))
            (should
             (eq (buffer-local-value 'elfeed-show-entry article)
                 entry))
            (should (string-match-p
                     "Title: Elfeed X test"
                     (with-current-buffer article
                       (buffer-string))))
            (should (eq deactivate-mark deactivate))
            (should mark-active)
            (should (= (mark) (point-max)))
            (should (= (point) (point-min)))
            (should (use-region-p))))))))

(ert-deftest elfeed-x-follow-wraps-html-to-article-window-width ()
  (skip-unless (libxml-available-p))
  (elfeed-x-tests--with-reading
    (delete-window article-window)
    (setq article-window (split-window-right -26))
    (set-window-buffer article-window article)
    (puthash "feed"
             (elfeed-feed--create
              :id "feed"
              :url "https://example.com/feed.xml"
              :title "Example Feed")
             elfeed-db-feeds)
    (let* ((search-window (selected-window))
           (article-width (window-body-width article-window))
           (paragraph
            (concat "alpha bravo charlie delta echo foxtrot golf "
                    "hotel india juliet kilo lima mike november"))
           (elfeed-show-refresh-function
            #'elfeed-show-refresh--mail-style)
           (shr-width nil)
           (shr-max-width nil)
           (shr-use-fonts nil)
           (transient-mark-mode t)
           (deactivate-mark nil))
      (should (> (window-body-width search-window)
                 (+ article-width 20)))
      (setf (elfeed-entry-link entry) "https://example.com/entry"
            (elfeed-entry-content-type entry) 'html
            (elfeed-entry-content entry)
            (format "<p>%s</p>" paragraph))
      (push-mark (point-max) t t)
      (goto-char (point-min))
      (move-to-column 5)
      (let ((origin (point)))
        (elfeed-x-search--follow)
        (should (eq (selected-window) search-window))
        (should (eq (current-buffer) search))
        (should (= (point) origin))
        (should mark-active)
        (should (= (mark) (point-max)))
        (should-not deactivate-mark)
        (should (use-region-p))
        (should-not (elfeed-tagged-p 'unread entry)))
      (with-current-buffer article
        (goto-char (point-min))
        (should (search-forward "\n\n" nil t))
        (let* ((lines (split-string
                       (buffer-substring-no-properties
                        (point) (point-max))
                       "\n" t))
               (max-width
                (apply #'max (mapcar #'string-width lines))))
          (should (equal (mapconcat #'identity lines " ")
                         paragraph))
          (should (> (length lines) 2))
          (should (> max-width 15))
          (should (<= max-width article-width)))))))

(ert-deftest elfeed-x-follow-retains-tessera-title-anchor ()
  (require 'tessera-elfeed-search)
  (let ((tessera--entry-backends
         (copy-hash-table tessera--entry-backends))
        (tessera-elfeed-search-glyphs nil)
        (tessera-glyph-style 'ascii))
    (elfeed-x-tests--with-reading
      (unwind-protect
          (progn
            (tessera-elfeed-search--register)
            (tessera-elfeed-search--enable)
            (elfeed-x-search-follow-mode 1)
            (goto-char (point-max))
            (let ((this-command (key-binding (kbd "p"))))
              (call-interactively this-command)
              (should (= (point) (tessera-entry-point)))
              (should (looking-at "Elfeed X test"))
              (run-hooks 'post-command-hook)
              (should (= (point) (tessera-entry-point)))
              (should (looking-at "Elfeed X test")))
            (should tessera--current-entry)
            (should-not (elfeed-tagged-p 'unread entry))
            (should
             (eq (buffer-local-value 'elfeed-show-entry article)
                 entry)))
        (when (buffer-live-p search)
          (with-current-buffer search
            (tessera-elfeed-search--disable)))))))

(ert-deftest elfeed-x-follow-ignores-other-commands-and-empty-rows ()
  (elfeed-x-tests--with-reading
    (let ((this-command 'isearch-forward)
          (last-command-event ?n))
      (elfeed-x-search--follow)
      (should (elfeed-tagged-p 'unread entry)))
    (goto-char (point-max))
    (elfeed-x-search--follow)
    (should-not (buffer-local-value 'elfeed-show-entry article))))

(ert-deftest elfeed-x-follow-requires-an-available-article-window ()
  (elfeed-x-tests--with-reading
    (set-window-dedicated-p article-window t)
    (elfeed-x-search--follow)
    (should (elfeed-tagged-p 'unread entry))
    (set-window-dedicated-p article-window nil)
    (delete-window article-window)
    (elfeed-x-search--follow)
    (should (= (length (window-list)) 1))
    (should (elfeed-tagged-p 'unread entry))))

(ert-deftest elfeed-x-follow-does-not-render-the-same-entry-again ()
  (elfeed-x-tests--with-reading
    (let* ((renders 0)
           (elfeed-show-refresh-function
            (lambda () (cl-incf renders))))
      (elfeed-x-search--follow)
      (elfeed-x-search--follow)
      (should (= renders 1)))))

(ert-deftest elfeed-x-follow-supports-unique-article-buffers ()
  (let ((native-name (symbol-function 'elfeed-show--buffer-name))
        (elfeed-show-unique-buffers t)
        unique-name created)
    (unwind-protect
        (elfeed-x-tests--with-reading
          (cl-letf (((symbol-function 'elfeed-show--buffer-name)
                     native-name))
            (setq unique-name (funcall native-name entry))
            (elfeed-x-search--follow)
            (setq created (window-buffer article-window))
            (should-not (eq created article))
            (should (eq entry (buffer-local-value
                               'elfeed-show-entry created)))
            (should (eq (current-buffer) search))))
      (when (buffer-live-p created) (kill-buffer created))
      (when-let* ((buffer (and unique-name (get-buffer unique-name))))
        (kill-buffer buffer)))))

(ert-deftest elfeed-x-follow-overrides-local-entry-switch ()
  (let* ((native-name (symbol-function 'elfeed-show--buffer-name))
         (paragraph
          (concat "alpha bravo charlie delta echo foxtrot golf "
                  "hotel india juliet kilo lima mike november"))
         (switch-calls nil)
         (global-switch
          (lambda (_)
            (push 'global switch-calls)
            (error "Global switch")))
         (search-switch
          (lambda (_)
            (push 'search switch-calls)
            (error "Search switch")))
         (article-switch
          (lambda (_)
            (push 'article switch-calls)
            (error "Article switch")))
         (elfeed-show-entry-switch global-switch))
    (pcase-dolist (`(,unique ,search-local ,article-local)
                   '((nil t nil) (nil nil t) (nil t t)
                     (t t nil) (t nil t) (t t t)))
      (setq switch-calls nil)
      (ert-info ((format "Unique: %S, search: %S, article: %S"
                         unique search-local article-local))
        (elfeed-x-tests--with-reading
          (delete-window article-window)
          (setq article-window (split-window-right -26))
          (set-window-buffer article-window article)
          (puthash "feed"
                   (elfeed-feed--create
                    :id "feed"
                    :url "https://example.com/feed.xml"
                    :title "Example Feed")
                   elfeed-db-feeds)
          (setf (elfeed-entry-link entry) "https://example.com/entry"
                (elfeed-entry-content-type entry) 'html
                (elfeed-entry-content entry)
                (format "<p>%s</p>" paragraph))
          (let* ((search-window (selected-window))
                 (article-width (window-body-width article-window))
                 (elfeed-show-unique-buffers unique)
                 (elfeed-show-refresh-function
                  #'elfeed-show-refresh--mail-style)
                 (elfeed-show-mode-hook
                  (when article-local
                    (list
                     (lambda ()
                       (setq-local elfeed-show-entry-switch
                                   article-switch)))))
                 (shr-width nil)
                 (shr-max-width nil)
                 (shr-use-fonts nil)
                 (unique-name
                  (when unique (funcall native-name entry)))
                 (name-fn
                  (if unique
                      native-name
                    (symbol-function 'elfeed-show--buffer-name))))
            (should (> (window-body-width search-window)
                       (+ article-width 20)))
            (when search-local
              (setq-local elfeed-show-entry-switch search-switch))
            (when article-local
              (with-current-buffer article
                (setq-local elfeed-show-entry-switch article-switch)))
            (unwind-protect
                (cl-letf (((symbol-function 'elfeed-show--buffer-name)
                           name-fn))
                  (elfeed-x-search--follow)
                  (let ((shown (window-buffer article-window)))
                    (should-not switch-calls)
                    (should (eq (selected-window) search-window))
                    (should (eq (current-buffer) search))
                    (should (= (length (window-list)) 2))
                    (should-not (elfeed-tagged-p 'unread entry))
                    (if unique
                        (should-not (eq shown article))
                      (should (eq shown article)))
                    (should
                     (eq entry
                         (buffer-local-value
                          'elfeed-show-entry shown)))
                    (should
                     (eq (default-value 'elfeed-show-entry-switch)
                         global-switch))
                    (should
                     (eq (buffer-local-value
                          'elfeed-show-entry-switch search)
                         (if search-local
                             search-switch
                           global-switch)))
                    (when article-local
                      (should
                       (eq (buffer-local-value
                            'elfeed-show-entry-switch shown)
                           article-switch)))
                    (when (libxml-available-p)
                      (with-current-buffer shown
                        (goto-char (point-min))
                        (should (search-forward "\n\n" nil t))
                        (let* ((lines
                                (split-string
                                 (buffer-substring-no-properties
                                  (point) (point-max))
                                 "\n" t))
                               (max-width
                                (apply
                                 #'max
                                 (mapcar #'string-width lines))))
                          (should
                           (equal (mapconcat #'identity lines " ")
                                  paragraph))
                          (should (> (length lines) 2))
                          (should (> max-width 15))
                          (should (<= max-width article-width)))))))
              (when (and unique-name (get-buffer unique-name))
                (kill-buffer unique-name)))))))))

(ert-deftest elfeed-x-follow-cleans-existing-and-future-buffers ()
  (elfeed-x-tests--with-reading
    (elfeed-x-search-follow-mode 1)
    (elfeed-x-search-follow-mode 1)
    (should (= 1 (cl-count #'elfeed-x-search--follow
                           post-command-hook)))
    (with-temp-buffer
      (setq major-mode 'elfeed-search-mode)
      (run-hooks 'elfeed-search-mode-hook)
      (should (memq #'elfeed-x-search--follow post-command-hook))
      (elfeed-x-search-follow-mode -1)
      (should-not (memq #'elfeed-x-search--follow post-command-hook)))
    (should-not (memq #'elfeed-x-search--follow post-command-hook))
    (should-not (memq #'elfeed-x-search--enable
                      elfeed-search-mode-hook))))

(ert-deftest elfeed-x-follow-guards-untag-hook-buffer-changes ()
  (elfeed-x-tests--with-reading
    (let ((other (generate-new-buffer " *elfeed-x-other*"))
          (native-update
           (symbol-function 'elfeed-search-update-entry))
          (update-buffers nil)
          (messages nil))
      (unwind-protect
          (let ((elfeed-untag-hook
                 (list (lambda (&rest _) (set-buffer other)))))
            (move-to-column 5)
            (cl-letf (((symbol-function 'elfeed-search-update-entry)
                       (lambda (item)
                         (push (current-buffer) update-buffers)
                         (funcall native-update item)))
                      ((symbol-function 'message)
                       (lambda (fmt &rest args)
                         (push (apply #'format fmt args) messages))))
              (elfeed-x-search--follow))
            (should-not messages)
            (should (equal update-buffers (list search)))
            (should (eq (current-buffer) search))
            (should (= (current-column) 5))
            (should-not (elfeed-tagged-p 'unread entry))
            (should
             (eq (buffer-local-value 'elfeed-show-entry article)
                 entry))
            (should
             (equal (with-current-buffer other (buffer-string)) "")))
        (when (buffer-live-p other) (kill-buffer other)))))
  (elfeed-x-tests--with-reading
    (let ((other (generate-new-buffer " *elfeed-x-other*"))
          (native-update
           (symbol-function 'elfeed-search-update-entry))
          (update-buffers nil)
          (messages nil))
      (unwind-protect
          (progn
            (with-current-buffer other
              (insert "untouched"))
            (let ((elfeed-untag-hook
                   (list (lambda (&rest _)
                           (kill-buffer search)
                           (set-buffer other)))))
              (cl-letf (((symbol-function 'elfeed-search-update-entry)
                         (lambda (item)
                           (push (current-buffer) update-buffers)
                           (funcall native-update item)))
                        ((symbol-function 'message)
                         (lambda (fmt &rest args)
                           (push (apply #'format fmt args)
                                 messages))))
                (elfeed-x-search--follow)))
            (should-not messages)
            (should-not (buffer-live-p search))
            (should-not update-buffers)
            (should-not
             (buffer-local-value 'elfeed-show-entry article))
            (should
             (equal (with-current-buffer other (buffer-string))
                    "untouched")))
        (when (buffer-live-p other) (kill-buffer other))))))

(ert-deftest elfeed-x-follow-preserves-point-on-untag-window-switch ()
  (elfeed-x-tests--with-reading
    (let* ((search-window (selected-window))
           (elfeed-untag-hook
            (list (lambda (&rest _)
                    (select-window article-window)))))
      (move-to-column 10)
      (let ((origin (point)))
        (elfeed-x-search--follow)
        (should (eq (selected-window) search-window))
        (should (eq (current-buffer) search))
        (should (= (current-column) 10))
        (should (= (point) origin))
        (should (= (window-point search-window) origin))
        (should-not (elfeed-tagged-p 'unread entry))
        (should
         (eq (buffer-local-value 'elfeed-show-entry article)
             entry))))))

(ert-deftest elfeed-x-follow-isolates-entry-switch-from-untag-hook ()
  (let* ((global-switch
          (lambda (_) (error "Global switch")))
         (elfeed-show-entry-switch global-switch))
    (elfeed-x-tests--with-reading
      (let* ((search-window (selected-window))
             (seen nil)
             (hijack-calls 0)
             (hijack-switch
              (lambda (_)
                (cl-incf hijack-calls)
                (error "Hijacked switch")))
             (elfeed-untag-hook
              (list
               (lambda (&rest _)
                 (setq seen elfeed-show-entry-switch)
                 (with-current-buffer search
                   (setq-local elfeed-show-entry-switch
                               hijack-switch))))))
        (elfeed-x-search--follow)
        (should (eq seen global-switch))
        (should (zerop hijack-calls))
        (should (eq (selected-window) search-window))
        (should (eq (current-buffer) search))
        (should-not (elfeed-tagged-p 'unread entry))
        (should
         (eq (buffer-local-value 'elfeed-show-entry article) entry))
        (should
         (eq (buffer-local-value 'elfeed-show-entry-switch search)
             hijack-switch))
        (should
         (eq (default-value 'elfeed-show-entry-switch)
             global-switch))))))

(ert-deftest elfeed-x-follow-skips-when-untag-invalidates-window ()
  (let ((native-name (symbol-function 'elfeed-show--buffer-name)))
    (dolist (action '(switch dedicate))
      (ert-info ((format "Action: %S" action))
        (elfeed-x-tests--with-reading
          (let* ((other (generate-new-buffer " *elfeed-x-other*"))
                 (elfeed-show-unique-buffers t)
                 (unique-name (funcall native-name entry))
                 (messages nil)
                 (elfeed-untag-hook
                  (list
                   (lambda (&rest _)
                     (if (eq action 'switch)
                         (set-window-buffer article-window other)
                       (set-window-dedicated-p
                        article-window t))))))
            (unwind-protect
                (progn
                  (with-current-buffer other
                    (insert "unrelated"))
                  (should-not (get-buffer unique-name))
                  (cl-letf
                      (((symbol-function 'elfeed-show--buffer-name)
                        native-name)
                       ((symbol-function 'message)
                        (lambda (fmt &rest args)
                          (push (apply #'format fmt args)
                                messages))))
                    (elfeed-x-search--follow))
                  (should-not messages)
                  (should-not (elfeed-tagged-p 'unread entry))
                  (should-not (get-buffer unique-name))
                  (if (eq action 'switch)
                      (progn
                        (should
                         (eq (window-buffer article-window) other))
                        (should
                         (equal (with-current-buffer other
                                  (buffer-string))
                                "unrelated")))
                    (should (window-dedicated-p article-window))
                    (should
                     (eq (window-buffer article-window) article))
                    (should-not
                     (buffer-local-value
                      'elfeed-show-entry article))))
              (when (window-live-p article-window)
                (set-window-dedicated-p article-window nil))
              (when (get-buffer unique-name)
                (kill-buffer unique-name))
              (when (buffer-live-p other)
                (kill-buffer other)))))))))

(defmacro elfeed-x-tests--with-webkit (&rest body)
  "Run BODY with isolated `elfeed-x-webkit-mode' state."
  (declare (indent 0) (debug t))
  `(let ((elfeed-x-webkit-mode nil)
         (elfeed-x-webkit-mode-hook nil)
         (elfeed-show-update-hook nil)
         (after-load-alist
          (mapcar #'copy-sequence after-load-alist))
         (global-minor-modes
          (copy-sequence global-minor-modes)))
     (unwind-protect
         (progn ,@body)
       (elfeed-x-webkit-mode -1))))

(ert-deftest elfeed-x-webkit-fits-article-without-selecting-window ()
  (elfeed-x-tests--with-reading
    (elfeed-x-tests--with-webkit
      (let ((selected (selected-window))
            fitted)
        (cl-letf (((symbol-value 'features)
                   (cons 'xwidget-internal features))
                  ((symbol-function 'xwidget-at)
                   (lambda (_) 'widget))
                  ((symbol-function
                    'xwidget-webkit-adjust-size-to-window)
                   (lambda (widget window)
                     (setq fitted (cons widget window)))))
          (elfeed-x-webkit-mode 1)
          (should (equal fitted (cons 'widget article-window)))
          (setq fitted nil)
          (with-current-buffer article (elfeed-show-refresh))
          (should (eq (cdr fitted) article-window))
          (should (eq selected (selected-window)))
          (elfeed-x-webkit-mode -1)
          (setq fitted nil)
          (with-current-buffer article (elfeed-show-refresh))
          (should-not fitted))))))

(ert-deftest elfeed-x-webkit-skips-hidden-and-non-webkit-articles ()
  (elfeed-x-tests--with-reading
    (cl-letf (((symbol-value 'features)
               (cons 'xwidget-internal features))
              ((symbol-function 'xwidget-at) #'ignore)
              ((symbol-function
                'xwidget-webkit-adjust-size-to-window)
               (lambda (&rest _) (ert-fail "Unexpected resize"))))
      (with-current-buffer article (elfeed-x-webkit--fit))
      (delete-window article-window)
      (cl-letf (((symbol-function 'xwidget-at)
                 (lambda (_) (ert-fail "Hidden article"))))
        (with-current-buffer article (elfeed-x-webkit--fit))))))

(ert-deftest elfeed-x-webkit-without-xwidgets-is-inert ()
  (elfeed-x-tests--with-reading
    (elfeed-x-tests--with-webkit
      (let ((native-featurep (symbol-function 'featurep)))
        (cl-letf (((symbol-function 'featurep)
                   (lambda (feature &optional subfeature)
                     (unless (eq feature 'xwidget-internal)
                       (funcall native-featurep
                                feature subfeature))))
                  ((symbol-function 'xwidget-at)
                   (lambda (_) (ert-fail "Xwidgets unavailable")))
                  ((symbol-function
                    'xwidget-webkit-adjust-size-to-window)
                   (lambda (&rest _)
                     (ert-fail "Xwidgets unavailable"))))
          (elfeed-x-webkit-mode 1)
          (with-current-buffer article (elfeed-show-refresh)))))))

(ert-deftest elfeed-x-webkit-does-not-require-the-optional-renderer ()
  (elfeed-x-tests--with-reading
    (elfeed-x-tests--with-webkit
      (let ((renderer elfeed-show-refresh-function))
        (cl-letf (((symbol-value 'features)
                   (remq 'elfeed-webkit features))
                  ((symbol-function 'xwidget-at) nil))
          (elfeed-x-webkit-mode 1)
          (with-current-buffer article (elfeed-show-refresh))
          (should (eq renderer elfeed-show-refresh-function))
          (should-not (featurep 'elfeed-webkit)))))))

(ert-deftest elfeed-x-webkit-preserves-default-show-hook ()
  (let ((base (symbol-file 'elfeed-x-auto-update-mode 'defun))
        (webkit (symbol-file 'elfeed-x-webkit-mode 'defun))
        (emacs (expand-file-name
                invocation-name invocation-directory)))
    (cl-flet
        ((run (enabled body)
           (with-temp-buffer
             (let* ((print-length nil)
                    (print-level nil)
                    (program
                     (prin1-to-string
                      `(progn
                         (setq load-no-native t
                               native-comp-jit-compilation nil
                               load-path ',load-path)
                         (require 'cl-lib)
                         (require 'elfeed-x ,base)
                         (require 'elfeed-x-webkit ,webkit)
                         (elfeed-x-webkit-mode -1)
                         (cl-assert
                          (not (boundp 'elfeed-show-update-hook)))
                         (elfeed-x-webkit-mode 1)
                         (cl-assert (not (featurep 'elfeed-show)))
                         (cl-assert
                          (not (boundp 'elfeed-show-update-hook)))
                         (unless ,enabled
                           (elfeed-x-webkit-mode -1)
                           (cl-assert
                            (not (boundp 'elfeed-show-update-hook))))
                         (require 'elfeed-show)
                         ,@body)))
                    (status
                     (call-process emacs nil (current-buffer) nil
                                   "-Q" "--batch" "--eval" program)))
               (ert-info ((format "Enabled: %S\n%s"
                                  enabled (buffer-string)))
                 (should (equal status 0)))
               (buffer-string)))))
      (let* ((output
              (run
               nil
               '((cl-assert (consp elfeed-show-update-hook))
                 (cl-assert
                  (not (memq #'elfeed-x-webkit--fit
                             elfeed-show-update-hook)))
                 (let ((print-length nil)
                       (print-level nil))
                   (princ "\nelfeed-x-baseline:")
                   (prin1 elfeed-show-update-hook)
                   (terpri)))))
             (baseline
              (with-temp-buffer
                (insert output)
                (goto-char (point-max))
                (ert-info ((format "Enabled: nil\n%s" output))
                  (should
                   (re-search-backward "^elfeed-x-baseline:" nil t))
                  (goto-char (match-end 0))
                  (read (current-buffer))))))
        (should (consp baseline))
        (should-not (memq #'elfeed-x-webkit--fit baseline))
        (run
         t
         `((cl-assert
            (equal elfeed-show-update-hook
                   (append ',baseline '(elfeed-x-webkit--fit))))
           (add-hook 'elfeed-show-update-hook #'ignore 89)
           (add-hook 'elfeed-show-update-hook #'identity 91)
           (cl-assert
            (equal elfeed-show-update-hook
                   (append ',baseline
                           '(ignore
                             elfeed-x-webkit--fit
                             identity))))))))))

(provide 'elfeed-x-tests)
;;; elfeed-x-tests.el ends here
