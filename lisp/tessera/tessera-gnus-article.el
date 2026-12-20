;;; tessera-gnus-article.el --- Gnus article observations  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bingshan Chang <chang@bingshan.org>

;; Author: Bingshan Chang <chang@bingshan.org>
;; Maintainer: Bingshan Chang <chang@bingshan.org>
;; Keywords: convenience, mail, news

;; This file is not part of GNU Emacs.

;; This file is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published
;; by the Free Software Foundation, either version 3 of the License,
;; or (at your option) any later version.

;; This file is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this file.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Follow `gnus-art' for prepared-article hooks and MIME handles.
;; Inspect existing handles without fetching, verifying or decrypting.
;; The summary adapter owns per-article caches and row rendering.

;;; Code:

(require 'tessera)
(require 'cl-lib)
(require 'subr-x)

(eval-when-compile
  (when (bound-and-true-p byte-compile-current-file)
    (require 'mm-decode)))

(defvar gnus-article-buffer)
(defvar gnus-article-current-summary)
(defvar gnus-article-mime-handles)
(defvar gnus-current-headers)
(defvar tessera-gnus-summary--active)

(declare-function mail-fetch-field "mail-utils")
(declare-function mail-header-number "nnheader")
(declare-function mail-header-parse-content-disposition "mail-parse")
(declare-function mail-narrow-to-head "mail-parse")
(declare-function mm-handle-filename "mm-decode")
(declare-function mm-handle-media-type "mm-decode")
(declare-function tessera-gnus-summary--observe-content
                  "tessera-gnus-summary")
(declare-function tessera-gnus-summary--refresh-content
                  "tessera-gnus-summary")

;;;; Observed MIME properties

(defvar tessera-gnus-article--control-types
  '("application/pgp-signature" "application/pgp-encrypted"
    "application/pkcs7-signature" "application/x-pkcs7-signature")
  "MIME control parts that do not count as attachments.")

(defun tessera-gnus-article--unknown-content ()
  "Return a fresh set of unknown content properties."
  (list :attachment 'unknown
        :signature 'unknown
        :encryption 'unknown))

(defun tessera-gnus-article--merge-state (old new)
  "Combine independent observations OLD and NEW conservatively."
  (cl-find-if (lambda (state) (or (eq state old) (eq state new)))
              '(error present processed unknown)))

(defun tessera-gnus-article--attachment-p (handle)
  "Return non-nil when MIME HANDLE declares an attachment.
Treat unknown disposition types as attachments, per RFC 2183."
  (let ((disposition (car (mm-handle-disposition handle))))
    (and (not (equal disposition "inline"))
         (or disposition (mm-handle-filename handle)))))

(defun tessera-gnus-article--remember-disposition (type _from)
  "Retain attachment declarations on multipart content TYPE.
Run before `mm-dissect-multipart' discards the container headers."
  (require 'mail-parse)
  (require 'mail-utils)
  (require 'mm-decode)
  (save-excursion
    (save-restriction
      (mail-narrow-to-head)
      (let* ((value (mail-fetch-field "Content-Disposition"))
             (disposition
              (and value (mail-header-parse-content-disposition
                          value)))
             (handle (mm-make-handle nil type nil nil disposition)))
        (when (tessera-gnus-article--attachment-p handle)
          (put-text-property 0 (length (car type))
                             'tessera-gnus-article--attachment t
                             (car type)))))))

(defun tessera-gnus-article--mime-content (handles)
  "Inspect existing MIME HANDLES without changing or decoding them.
A processed security part has native result details, not necessarily
successful verification.  Never infer trust from a result string."
  (if (null handles)
      (tessera-gnus-article--unknown-content)
    (require 'mm-decode)
    (let ((result (list :attachment nil
                        :signature nil
                        :encryption nil))
          opaque)
      (cl-labels
          ((observe (key state details)
             (setq result
                   (plist-put result key
                              (tessera-gnus-article--merge-state
                               (plist-get result key) state)))
             (when (and details (not (string-empty-p details)))
               (let ((field (if (eq key :signature)
                                :signature-details
                              :encryption-details)))
                 (setq result
                       (plist-put
                        result field
                        (cons details (plist-get result field)))))))
           (walk (part)
             (cond
              ((stringp (car-safe part))
               (let* ((type (car part))
                      (protocol
                       (mm-handle-multipart-ctl-parameter
                        part 'protocol))
                      (key
                       (cond
                        ((or (equal type "multipart/signed")
                             (and (stringp protocol)
                                  (string-suffix-p "_signed-data"
                                                   protocol)))
                         :signature)
                        ((or (equal type "multipart/encrypted")
                             (and (stringp protocol)
                                  (string-suffix-p "_enveloped-data"
                                                   protocol)))
                         :encryption)))
                      (info
                       (mm-handle-multipart-ctl-parameter
                        part 'gnus-info))
                      (error
                       (mm-handle-multipart-ctl-parameter
                        part 'sec-error)))
                 (when (mm-handle-multipart-ctl-parameter
                        part 'tessera-gnus-article--attachment)
                   (setq result (plist-put result :attachment
                                           'present)))
                 (when key
                   (observe
                    key (cond (error 'error)
                              (info 'processed)
                              (t 'present))
                    (when-let*
                        ((parts
                          (delq nil
                                (list
                                 info
                                 (mm-handle-multipart-ctl-parameter
                                  part 'gnus-details)))))
                      (string-join parts "\n"))))
                 (if (and (or (eq key :encryption)
                              (and (stringp protocol)
                                   (string-suffix-p "_signed-data"
                                                    protocol)))
                          (or error (not info)))
                     (setq opaque t)
                   (mapc #'walk (cdr part)))))
              ((bufferp (car-safe part))
               (let ((type (mm-handle-media-type part)))
                 (unless (member
                          type tessera-gnus-article--control-types)
                   (when (tessera-gnus-article--attachment-p part)
                     (setq result (plist-put result :attachment
                                             'present))))))
              ((consp part) (mapc #'walk part)))))
        (walk handles))
      (dolist (field '(:signature-details :encryption-details))
        (when-let* ((details (plist-get result field)))
          (setq result
                (plist-put result field (nreverse details)))))
      (when opaque
        (dolist (key '(:attachment :signature :encryption))
          (unless (plist-get result key)
            (setq result (plist-put result key 'unknown)))))
      result)))

;;;; Prepared article updates

(defun tessera-gnus-article--queue-update ()
  "Coalesce native part-display events into one MIME observation."
  (when (derived-mode-p 'gnus-article-mode)
    (when-let*
        ((summary
          (tessera--live-buffer
           (bound-and-true-p gnus-article-current-summary))))
      (add-hook 'post-command-hook
                #'tessera-gnus-article--updated t t)
      (with-current-buffer summary
        (add-hook 'post-command-hook
                  #'tessera-gnus-article--updated t t)))))

(defun tessera-gnus-article--updated (&rest _arguments)
  "Observe the displayed article and refresh its summary entry."
  (remove-hook 'post-command-hook
               #'tessera-gnus-article--updated t)
  ;; Gnus also runs preparation and queued updates in the summary.
  (if (derived-mode-p 'gnus-summary-mode)
      (when-let* ((article
                   (tessera--live-buffer
                    (bound-and-true-p gnus-article-buffer))))
        (with-current-buffer article
          (tessera-gnus-article--updated)))
    (when (derived-mode-p 'gnus-article-mode)
      (when-let*
          ((summary
            (tessera--live-buffer
             (bound-and-true-p gnus-article-current-summary))))
        (let ((handles gnus-article-mime-handles))
          (with-current-buffer summary
            (remove-hook 'post-command-hook
                         #'tessera-gnus-article--updated t)
            (when (and (bound-and-true-p
                        tessera-gnus-summary--active)
                       gnus-current-headers
                       (tessera-gnus-summary--observe-content
                        gnus-current-headers handles))
              (tessera-gnus-summary--refresh-content
               (mail-header-number gnus-current-headers)))))))))

;;;; Observation lifecycle

(defun tessera-gnus-article--track-content (enable)
  "Observe native MIME lifecycle events when ENABLE is non-nil."
  ;; Security processing can mutate existing handle properties,
  ;; including calls outside article commands.
  (tessera--toggle-advices
   enable
   (list (list 'mm-dissect-multipart :before
               #'tessera-gnus-article--remember-disposition)
         (list 'gnus-mime-security-verify-or-decrypt :after
               #'tessera-gnus-article--updated)))
  (if enable
      (progn
        (add-hook 'gnus-article-prepare-hook
                  #'tessera-gnus-article--updated t)
        (add-hook 'gnus-part-display-hook
                  #'tessera-gnus-article--queue-update t))
    (remove-hook 'gnus-article-prepare-hook
                 #'tessera-gnus-article--updated)
    (remove-hook 'gnus-part-display-hook
                 #'tessera-gnus-article--queue-update)
    (dolist (mode '(gnus-article-mode gnus-summary-mode))
      (tessera--map-mode-buffers
       mode
       (lambda ()
         (remove-hook 'post-command-hook
                      #'tessera-gnus-article--updated t))))))

(provide 'tessera-gnus-article)
;;; tessera-gnus-article.el ends here
