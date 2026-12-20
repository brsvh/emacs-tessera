;;; run-x-tests.el --- Check Tessera X loads without clients -*- lexical-binding: t; -*-

;;; Commentary:

;; Run in batch Emacs with the Tessera X and core package directories.
;; Restrict `load-path' to Emacs's built-in Lisp tree and the isolated
;; package copy.  Allow the core library while rejecting clients and
;; display adapters during loading, including built-in Gnus clients.

;;; Code:

(require 'cl-lib)

(defun tessera-x-isolation--check-require (feature &rest _)
  "Reject native clients and display adapters required by FEATURE."
  (when (or (eq feature 'nnheader)
            (string-match-p "\\`\\(?:gnus\\|mu4e\\|elfeed\\)"
                            (symbol-name feature))
            (and (string-prefix-p "tessera-" (symbol-name feature))
                 (not (string-prefix-p "tessera-x"
                                       (symbol-name feature)))))
    (error "Unexpected dependency: %s" feature)))

(let* ((source (expand-file-name (pop command-line-args-left)))
       (core (expand-file-name (pop command-line-args-left)))
       (directory (make-temp-file "tessera-x-isolation-" t))
       (libraries '(tessera
                    tessera-x
                    tessera-x-gnus
                    tessera-x-mu4e
                    tessera-x-elfeed))
       (load-path
        (cons directory
              (cl-remove-if-not
               (lambda (path)
                 (and path (file-in-directory-p path lisp-directory)))
               load-path)))
       (load-prefer-newer
        (let ((value (getenv "TESSERA_TEST_PREFER_NEWER")))
          (if value
              (not (member value '("" "0" "nil")))
            load-prefer-newer)))
       (native-comp-jit-compilation nil)
       (load-no-native t))
  (unwind-protect
      (progn
        (dolist (library libraries)
          (let* ((base (symbol-name library))
                 (origin (if (eq library 'tessera) core source))
                 (el (concat base ".el"))
                 (elc (concat base ".elc"))
                 (elc-source (expand-file-name elc origin)))
            (copy-file (expand-file-name el origin)
                       (expand-file-name el directory)
                       nil t)
            (when (file-readable-p elc-source)
              (copy-file elc-source
                         (expand-file-name elc directory)
                         nil t))))
        (dolist (library '(mu4e elfeed))
          (cl-assert (not (locate-library (symbol-name library)))))
        (advice-add 'require :before
                    #'tessera-x-isolation--check-require)
        (dolist (library libraries)
          (let* ((base (symbol-name library))
                 (el (expand-file-name (concat base ".el") directory))
                 (elc (expand-file-name
                       (concat base ".elc") directory))
                 (expected (if (and (file-readable-p elc)
                                    (not (and load-prefer-newer
                                              (file-newer-than-file-p
                                               el elc))))
                               elc
                             el)))
            (require library)
            (cl-assert (assoc expected load-history))))
        (cl-assert (featurep 'tessera))
        (dolist (feature features)
          (tessera-x-isolation--check-require feature))
        (dolist (command '(tessera-x-gnus-prepare-context
                           tessera-x-mu4e-prepare-context
                           tessera-x-elfeed-prepare-context))
          (cl-assert (commandp command)))
        (dolist (entry '((tessera-x-gnus
                          body-policy subthread-scope)
                         (tessera-x-mu4e
                          subthread-scope today-query-function)
                         (tessera-x-elfeed
                          fetch-linked-content
                          fetch-minimum-characters fetch-timeout
                          fetch-concurrency fetch-max-bytes)))
          (dolist (suffix (cdr entry))
            (let ((option (intern (format "%s-%s"
                                          (car entry) suffix))))
              (cl-assert (boundp option))
              (cl-assert (get option 'standard-value))
              (cl-assert
               (assq option (get (car entry) 'custom-group))))))
        (princ "Loading without clients passed\n"))
    (advice-remove 'require #'tessera-x-isolation--check-require)
    (delete-directory directory t)))

;;; run-x-tests.el ends here
