;;; tessera-x-gnus.el --- Experimental Tessera features for Gnus  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bingshan Chang <chang@bingshan.org>

;; Author: Bingshan Chang <chang@bingshan.org>
;; Maintainer: Bingshan Chang <chang@bingshan.org>
;; Keywords: convenience, mail, news
;; URL: https://github.com/brsvh/emacs-tessera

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

;; Experimental Tessera features for Gnus.
;; The `x' in the package name stands for experimental.
;; Currently provides context snapshots independent of layout modes.

;;; Code:

(require 'cl-lib)
(require 'tessera-x)

(defvar gnus-agent)
(defvar gnus-agent-cache)
(defvar gnus-agent-file-coding-system)
(defvar gnus-command-method)
(defvar gnus-newsgroup-data)
(defvar gnus-newsgroup-name)
(defvar gnus-newsgroup-process-stack)
(defvar gnus-newsgroup-undownloaded)
(defvar gnus-show-threads)
(defvar gnus-summary-buffer)
(defvar gnus-summary-display-arrow)
(defvar gnus-topic-alist)
(defvar nnheader-fake-message-id)

(declare-function gnus-agent-article-name
                  "gnus-agent" (article group))
(declare-function gnus-agent-fetch-articles
                  "gnus-agent" (group articles))
(declare-function gnus-agent-method-p "gnus" (method-or-server))
(declare-function gnus-agent-request-article
                  "gnus-agent" (article group))
(declare-function gnus-data-header "gnus-sum" (data))
(declare-function gnus-data-level "gnus-sum" (data))
(declare-function gnus-data-number "gnus-sum" (data))
(declare-function gnus-data-pos "gnus-sum" (data))
(declare-function gnus-find-method-for-group
                  "gnus" (group &optional info))
(declare-function gnus-group-group-name "gnus-group" ())
(declare-function gnus-group-topic-name "gnus-topic" ())
(declare-function gnus-sorted-ndifference "gnus-range" (list1 list2))
(declare-function gnus-summary-article-number "gnus-sum" ())
(declare-function gnus-summary-goto-subject
                  "gnus-sum" (article &optional force silent))
(declare-function gnus-summary-update-download-mark
                  "gnus-sum" (article))
(declare-function gnus-summary-work-articles "gnus-sum" (n))
(declare-function gnus-topic-find-topology
                  "gnus-topic"
                  (topic &optional topology level remove))
(declare-function mail-header-date "nnheader" (header))
(declare-function mail-header-from "nnheader" (header))
(declare-function mail-header-message-id "nnheader" (header))
(declare-function mail-header-number "nnheader" (header))
(declare-function mail-header-references "nnheader" (header))
(declare-function mail-header-subject "nnheader" (header))
(declare-function nnheader-fake-message-id-p "nnheader" (id))
(declare-function nnheader-parse-nov "nnheader" (&optional number))

(declare-function tessera-gnus-summary-header-field
                  "tessera-gnus-summary" (name header))
(declare-function tessera-gnus-summary-label-data
                  "tessera-gnus-summary" (header))

(defgroup tessera-x-gnus nil
  "Experimental Tessera features for Gnus."
  :group 'tessera-x
  :prefix "tessera-x-gnus-")

;;;; Context options

(defcustom tessera-x-gnus-body-policy 'download
  "How selected and subthread contexts obtain article bodies.
Download fetches missing bodies into the Agent.  Local-only keeps
metadata and an explicit note when the Agent has no body.
Today contexts always use local-only, regardless of this option."
  :type '(choice (const download) (const local-only))
  :group 'tessera-x-gnus)

(defcustom tessera-x-gnus-subthread-scope 'results
  "Default source of context subthread members.
Results includes folded articles; local-index also consults the
current group's Agent overview, which can itself be incomplete."
  :type '(choice (const results) (const local-index))
  :group 'tessera-x-gnus)

;;;; Article metadata and selection

(defun tessera-x-gnus--message-id (header)
  "Return HEADER's normalized real Message-ID, or nil."
  (let ((id (mail-header-message-id header)))
    (unless (and (stringp id) (nnheader-fake-message-id-p id))
      (car (tessera-x-message-ids id)))))

(cl-defun tessera-x-gnus--item
    (header group &optional
            (date (ignore-errors
                    (date-to-time (mail-header-date header)))))
  "Snapshot HEADER from GROUP, with complete names and labels.
Reuse an already parsed DATE when supplied, including nil."
  (make-tessera-x-item
   :id (cons group (mail-header-number header))
   :message-id (tessera-x-gnus--message-id header)
   :references (tessera-x-message-ids (mail-header-references header))
   :subject (mail-header-subject header)
   :date date
   :metadata
   (append
    (list (cons "From" (mail-header-from header))
          (cons "Newsgroup" group)
          (cons "Labels"
                (mapconcat
                 #'car (tessera-gnus-summary-label-data header) ",")))
    (mapcar (lambda (field)
              (cons field
                    (tessera-gnus-summary-header-field field header)))
            '("To" "Cc")))))

(defun tessera-x-gnus--items (&optional selected)
  "Snapshot Summary records, or SELECTED articles, including folds."
  (unless (derived-mode-p 'gnus-summary-mode)
    (user-error "Run this command in Gnus Summary"))
  (let* ((gnus-summary-buffer (current-buffer))
         ;; Reading a selection must not push process-mark history.
         (gnus-newsgroup-process-stack nil)
         (numbers (and selected
                       (save-excursion
                         (gnus-summary-work-articles nil))))
         (wanted (make-hash-table))
         stack items)
    (dolist (number numbers) (puthash number t wanted))
    (save-restriction
      (widen)
      (let ((prev-pos (point-min)))
        (dolist (data gnus-newsgroup-data)
          (let ((header (gnus-data-header data)))
            (when (vectorp header)
              (let* ((number (mail-header-number header))
                     (data-number (gnus-data-number data))
                     (real (and (integerp number) (> number 0)
                                (integerp data-number)
                                (> data-number 0)))
                     (level (if gnus-show-threads
                                (or (gnus-data-level data) 0)
                              0))
                     (message-id (tessera-x-gnus--message-id header))
                     (raw-pos (gnus-data-pos data))
                     (pos (and (integerp raw-pos)
                               (<= (point-min) raw-pos (point-max))
                               raw-pos)))
                (when (and pos (< prev-pos pos))
                  (when (and gnus-show-threads
                             (text-property-not-all
                              prev-pos pos 'gnus-intangible nil))
                    (setq stack nil))
                  (setq prev-pos pos))
                (if real
                    (progn
                      (setq stack
                            (tessera-x-native-parent-stack
                             (or message-id
                                 (cons gnus-newsgroup-name number))
                             level stack))
                      (when (or (not selected)
                                (gethash number wanted))
                        (let ((item (tessera-x-gnus--item
                                     header gnus-newsgroup-name)))
                          (setf (tessera-x-item-parent item)
                                (cdadr stack))
                          (push item items))))
                  ;; Omit synthetic headers without losing ancestry
                  ;; across sparse placeholders.
                  (while (and stack (>= (caar stack) level))
                    (pop stack))
                  (when (and gnus-show-threads
                             (null stack)
                             message-id)
                    (setq stack
                          (list (cons level message-id)))))))))))
    (nreverse items)))

(defun tessera-x-gnus--overview (groups &optional bounds)
  "Read local Agent overview GROUPS within optional BOUNDS.
BOUNDS is a pair of Emacs times.  No articles or headers are fetched."
  (let (items)
    (dolist (group (delete-dups (copy-sequence groups)))
      (when (gnus-agent-method-p (gnus-find-method-for-group group))
        (let ((file (tessera-x-gnus--agent-file group ".overview")))
          (when (file-readable-p file)
            (with-temp-buffer
              (let ((coding-system-for-read
                     gnus-agent-file-coding-system))
                (insert-file-contents file))
              (goto-char (point-min))
              (let ((gnus-newsgroup-name group)
                    (nnheader-fake-message-id
                     (bound-and-true-p nnheader-fake-message-id)))
                (while (not (eobp))
                  (when-let* (((looking-at-p "[0-9]+\t"))
                              (header
                               (save-restriction
                                 (narrow-to-region (point) (pos-eol))
                                 (ignore-errors
                                   (save-excursion
                                     (nnheader-parse-nov))))))
                    (let ((number (mail-header-number header))
                          (date (ignore-errors
                                  (date-to-time
                                   (mail-header-date header)))))
                      (when (and (integerp number) (> number 0)
                                 (or (not bounds)
                                     (and date
                                          (not (time-less-p
                                                date (car bounds)))
                                          (time-less-p
                                           date (cdr bounds)))))
                        (push (tessera-x-gnus--item header group date)
                              items))))
                  (forward-line 1))))))))
    (sort (nreverse items)
          (lambda (left right)
            (time-less-p (or (tessera-x-item-date left) 0)
                         (or (tessera-x-item-date right) 0))))))

(defun tessera-x-gnus--topic-groups (topic)
  "Return groups in TOPIC and its descendants."
  (cl-labels
      ((groups (node)
         (append (copy-sequence
                  (cdr (assoc (caar node) gnus-topic-alist)))
                 (cl-mapcan #'groups (cdr node)))))
    (if-let* ((node (cdr (gnus-topic-find-topology topic))))
        (groups node)
      (copy-sequence (cdr (assoc topic gnus-topic-alist))))))

;;;; Agent content and download state

(defun tessera-x-gnus--agent-file (group name)
  "Return Agent file NAME belonging to GROUP."
  (let ((gnus-command-method (gnus-find-method-for-group group)))
    (gnus-agent-article-name name group)))

(defun tessera-x-gnus--available-p (item)
  "Return non-nil when ITEM has a nonempty Agent body."
  (pcase-let* ((`(,group . ,number) (tessera-x-item-id item))
               (file (tessera-x-gnus--agent-file
                      group (number-to-string number))))
    (and (file-readable-p file)
         (> (file-attribute-size (file-attributes file)) 0))))

(defun tessera-x-gnus--refresh-downloads (group items)
  "Refresh native availability marks for cached ITEMS in GROUP."
  (when (and (derived-mode-p 'gnus-summary-mode)
             (equal group gnus-newsgroup-name))
    (when-let* ((numbers
                 (sort
                  (cl-loop for item in items
                           when (tessera-x-gnus--available-p item)
                           collect (cdr (tessera-x-item-id item)))
                  #'<)))
      (setq gnus-newsgroup-undownloaded
            (gnus-sorted-ndifference
             gnus-newsgroup-undownloaded numbers))
      (widen)
      (let ((gnus-summary-display-arrow nil))
        (dolist (number numbers)
          (when (gnus-summary-goto-subject number nil t)
            (gnus-summary-update-download-mark number)))))))

(defun tessera-x-gnus--download (items)
  "Download missing ITEMS into their native Agent groups.
Leave failures as content notes so other bodies remain usable."
  (let ((missing (make-hash-table :test #'equal)))
    (dolist (item items)
      (unless (tessera-x-gnus--available-p item)
        (push item (gethash
                    (car (tessera-x-item-id item)) missing))))
    (maphash
     (lambda (group group-items)
       (condition-case err
           (let ((gnus-command-method
                  (gnus-find-method-for-group group)))
             (unless (gnus-agent-method-p gnus-command-method)
               (error "Gnus method is not agentized"))
             (save-window-excursion
               (save-current-buffer
                 (gnus-agent-fetch-articles
                  group (sort (mapcar
                               (lambda (item)
                                 (cdr (tessera-x-item-id item)))
                               group-items) #'<)))))
         (error
          (dolist (item group-items)
            (setf (tessera-x-item-note item)
                  (concat "Agent download: "
                          (error-message-string err))))))
       (tessera-x-gnus--refresh-downloads group group-items))
     missing)))

(defun tessera-x-gnus--read-body (item)
  "Fill ITEM from the Agent, without displaying or marking it read."
  (if (tessera-x-gnus--available-p item)
      (progn
        (setf (tessera-x-item-note item) nil)
        (tessera-x-read-message
         item
         (lambda ()
           (pcase-let ((`(,group . ,number)
                        (tessera-x-item-id item)))
             (let ((gnus-agent-cache t))
               (unless (gnus-agent-request-article number group)
                 (error "Article absent from Agent")))))))
    (unless (tessera-x-item-note item)
      (setf (tessera-x-item-note item)
            "Body absent from local Agent"))))

;;;; Context construction

(defun tessera-x-gnus--build-context (items scope local-only)
  "Build a context from ITEMS for SCOPE.
Download missing bodies unless LOCAL-ONLY forbids it."
  (unless gnus-agent (user-error "Gnus Agent is not enabled"))
  (let ((context (tessera-x-context-start 'gnus scope items)))
    (tessera-x--run-context
     context
     (lambda ()
       (unless (or local-only
                   (eq tessera-x-gnus-body-policy 'local-only))
         (let ((source (tessera-x-context-source context))
               (positions (tessera-entry-save-positions)))
           (unwind-protect
               (save-window-excursion
                 (save-current-buffer
                   (tessera-x-gnus--download items)))
             (when (buffer-live-p source)
               (with-current-buffer source
                 (tessera-entry-restore-positions positions))))))
       (tessera-x--finish-threaded-context
        context items #'tessera-x-gnus--read-body)))
    context))

;;;; Context commands

;;;###autoload
(defun tessera-x-gnus-prepare-context ()
  "Prepare Gnus work articles using native region and process marks.
When neither is present, use the article at point.  The body policy
controls downloading to the Agent; no article is marked read."
  (interactive)
  (require 'gnus-agent)
  (require 'tessera-gnus-summary)
  (let ((items (tessera-x-gnus--items t)))
    (unless items (user-error "No Gnus articles selected"))
    (tessera-x-gnus--build-context
     items "Selected Gnus articles" nil)))

;;;###autoload
(defun tessera-x-gnus-prepare-subthread-context
    (&optional local-index)
  "Prepare the current article and replies from loaded results.
With prefix LOCAL-INDEX, supplement replies from this group's Agent
overview.  That local index may omit articles absent from the Agent."
  (interactive "P")
  (require 'gnus-agent)
  (require 'tessera-gnus-summary)
  (let* ((items (tessera-x-gnus--items))
         (id (save-excursion (gnus-summary-article-number)))
         (anchor
          (and (integerp id) (> id 0)
               (cl-find (cons gnus-newsgroup-name id) items
                        :key #'tessera-x-item-id
                        :test #'equal)))
         (expanded (or local-index
                       (eq tessera-x-gnus-subthread-scope
                           'local-index))))
    (unless anchor (user-error "No current Gnus article"))
    (when expanded
      (setq items
            (tessera-x--dedup-items
             (append items
                     (tessera-x-gnus--overview
                      (list gnus-newsgroup-name)))
             #'tessera-x-item-id)))
    (tessera-x-gnus--build-context
     (tessera-x-subthread items anchor)
     (if expanded
         "Subthread; group Agent overview, possibly incomplete"
       "Subthread; current results, including folds")
     nil)))

;;;###autoload
(defun tessera-x-gnus-prepare-today-context ()
  "Prepare today's local Agent articles in the native scope.
Use the Summary group, or the Group buffer's group or topic at point.
Never download bodies or overview data in this command."
  (interactive)
  (require 'gnus-agent)
  (require 'tessera-gnus-summary)
  (require 'gnus-topic)
  (let ((groups
         (cond
          ((derived-mode-p 'gnus-summary-mode)
           (list gnus-newsgroup-name))
          ((derived-mode-p 'gnus-group-mode)
           (if-let* ((group (gnus-group-group-name)))
               (list group)
             (if-let* ((topic (gnus-group-topic-name)))
                 (tessera-x-gnus--topic-groups topic)
               (user-error
                "Point is not on a Gnus group or topic"))))
          (t (user-error "Run in Gnus Summary or Group")))))
    (tessera-x-gnus--build-context
     (tessera-x-gnus--overview groups (tessera-x-today-bounds))
     (format "Today; local Agent only; groups: %s"
             (string-join groups ", "))
     t)))

(provide 'tessera-x-gnus)
;;; tessera-x-gnus.el ends here
