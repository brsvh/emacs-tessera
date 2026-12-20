;;; tessera-mu4e-headers.el --- Mu4e header layouts  -*- lexical-binding: t; -*-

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

;; Reversible thread and entry layouts over native mu4e rows.
;; The native docid cookie, mark fringe, and message identity remain.

;;; Code:

(require 'cl-lib)
(require 'hl-line)
(require 'subr-x)
(require 'tessera-mu4e)
(require 'tessera-mu4e-thread)

(defvar mu4e-search-threads)
(defvar mu4e-headers-visible-flags)
(defvar mu4e-headers-show-target)
(defvar mu4e-headers-date-format)
(defvar mu4e-headers-time-format)
(defvar mu4e-headers-open-after-move)
(defvar mu4e--mark-map)
(defvar mu4e--mark-fringe-len)
(defvar mu4e~headers-docid-pre)
(defvar mu4e~headers-docid-post)
(defvar mu4e~end-of-results)
(defvar mu4e~headers-view-win)

(declare-function mu4e~headers-human-date "mu4e-headers")
(declare-function mu4e-mark-at-point "mu4e-mark")
(declare-function mu4e~headers-apply-flags "mu4e-headers")
(declare-function mu4e~headers-thread-root-p "mu4e-headers")
(declare-function mu4e~headers-view-win-p "mu4e-headers")
(declare-function mu4e-get-headers-buffer "mu4e-window")
(declare-function mu4e-headers-view-message "mu4e-headers")
(declare-function mu4e-thread-next "mu4e-thread")
(declare-function mu4e~headers-docid-at-point "mu4e-headers")
(declare-function mu4e~headers-goto-docid "mu4e-headers")
(declare-function mu4e~headers-field-for-docid "mu4e-headers")
(declare-function mu4e-headers-find-if-next "mu4e-headers")

(defvar mu4e-index-update-status)
(defvar mu4e--server-indexing)
(defvar mu4e--update-buffer)
(defvar mu4e--update-timer)
(declare-function mu4e-update-mail-and-index "mu4e-update")
(declare-function mu4e-context-current "mu4e-context")
(declare-function mu4e-context-name "mu4e-context")

(defgroup tessera-mu4e-headers nil
  "Tessera message headers for mu4e."
  :group 'tessera-mu4e
  :prefix "tessera-mu4e-headers-")

;;;; Month options

(defcustom tessera-mu4e-headers-month-grouping 'inherit
  "Whether mu4e headers buffers use month grouping.
The value `inherit' follows `tessera-month-grouping'."
  :type '(choice
          (const :tag "Inherit global setting" inherit)
          (const :tag "Enabled" t)
          (const :tag "Disabled" nil))
  :initialize #'custom-initialize-default
  :set #'tessera--set-month-option
  :group 'tessera-mu4e-headers)

(defcustom tessera-mu4e-headers-month-thread-date 'latest
  "Date policy used to place mu4e threads in a month.
Mu4e always uses the latest thread message.  The value `inherit'
therefore maps a global `root' policy back to `latest'."
  :type '(choice
          (const :tag "Inherit global setting" inherit)
          (const :tag "Latest thread message" latest))
  :initialize #'custom-initialize-default
  :set #'tessera--set-month-option
  :group 'tessera-mu4e-headers)

;;;; Glyph options

(defvar tessera-mu4e-headers--glyph-defaults
  '((status-trashed
     :ascii "T"
     :unicode "⌫"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-trash_can_outline")
     :face tessera-glyph-negative-face)
    (status-draft
     :ascii "D"
     :unicode "✎"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-email_edit_outline")
     :face tessera-glyph-informational-face)
    (status-new
     :ascii "N"
     :unicode "✦"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-new_box")
     :face tessera-glyph-accent-face)
    (status-unread
     :ascii "u"
     :unicode "●"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-email")
     :face tessera-glyph-accent-face)
    (status-seen
     :ascii "S"
     :unicode "○"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-email_open_outline")
     :face tessera-glyph-muted-face)
    (priority-high
     :ascii "H"
     :unicode "↑"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-arrow_up_bold")
     :face tessera-glyph-warning-face)
    (priority-flagged
     :ascii "F"
     :unicode "★"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-star")
     :face tessera-glyph-attention-face)
    (priority-low
     :ascii "L"
     :unicode "↓"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-arrow_down_bold")
     :face tessera-glyph-muted-face)
    (operation-move
     :ascii "m"
     :unicode "→"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-folder_move_outline")
     :face tessera-glyph-attention-face)
    (operation-refile
     :ascii "r"
     :unicode "↧"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-archive_arrow_down_outline")
     :face tessera-glyph-attention-face)
    (operation-trash
     :ascii "d"
     :unicode "⌫"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-trash_can_outline")
     :face tessera-glyph-negative-face)
    (operation-untrash
     :ascii "="
     :unicode "↶"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-restore")
     :face tessera-glyph-attention-face)
    (operation-delete
     :ascii "D"
     :unicode "×"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-delete_forever_outline")
     :face tessera-glyph-negative-face)
    (operation-flag
     :ascii "+"
     :unicode "☆"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-star_plus_outline")
     :face tessera-glyph-attention-face)
    (operation-unflag
     :ascii "-"
     :unicode "⊖"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-star_minus_outline")
     :face tessera-glyph-attention-face)
    (operation-read
     :ascii "!"
     :unicode "○"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-email_open_outline")
     :face tessera-glyph-attention-face)
    (operation-mark-unread
     :ascii "?"
     :unicode "●"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-email")
     :face tessera-glyph-attention-face)
    (operation-label
     :ascii "l"
     :unicode "+"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-tag_plus_outline")
     :face tessera-glyph-attention-face)
    (operation-unlabel
     :ascii "L"
     :unicode "−"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-tag_remove_outline")
     :face tessera-glyph-attention-face)
    (operation-action
     :ascii "a"
     :unicode "▶"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-play_circle_outline")
     :face tessera-glyph-attention-face)
    (operation-something
     :ascii "*"
     :unicode "◆"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-clipboard_clock_outline")
     :face tessera-glyph-attention-face)
    (secondary-replied
     :ascii "R"
     :unicode "↶"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-reply")
     :face tessera-glyph-positive-face)
    (secondary-passed
     :ascii "P"
     :unicode "↷"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-forward")
     :face tessera-glyph-informational-face)
    (secondary-personal
     :ascii "p"
     :unicode "♙"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-account_outline")
     :face tessera-glyph-accent-face)
    (secondary-list
     :ascii "l"
     :unicode "≡"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-format_list_bulleted")
     :face tessera-glyph-informational-face)
    (attachment
     :ascii "a"
     :unicode "📎"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-paperclip")
     :face tessera-glyph-informational-face)
    (signature
     :ascii "S"
     :unicode "✍︎"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-file_sign")
     :face tessera-glyph-informational-face)
    (encryption
     :ascii "E"
     :unicode "🔒"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-lock_outline")
     :face tessera-glyph-accent-face)
    (calendar
     :ascii "c"
     :unicode "▦"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-calendar")
     :face tessera-glyph-attention-face)
    (target
     :ascii ">"
     :unicode "→"
     :face tessera-glyph-attention-face))
  "Default glyph representations and shared semantic faces.")

(defun tessera-mu4e-headers--set-glyphs
    (symbol value)
  "Set glyph option SYMBOL to validated VALUE and refresh views."
  (tessera--set-glyphs
   symbol value tessera-mu4e-headers--glyph-defaults))

(defcustom tessera-mu4e-headers-glyphs nil
  "Overrides for the named fields of this view's glyphs.
Each alist entry maps a glyph ID to a property list.  Missing fields
keep their defaults.  Use :ascii, :unicode, :nerd-icons, :face, and
:hidden; see `tessera-glyph-resolve'.  Customize and `setopt' redraw
active views.  After `setq', call `tessera-refresh-glyphs'."
  :type (tessera--glyph-custom-type
         tessera-mu4e-headers--glyph-defaults)
  :initialize #'custom-initialize-default
  :set #'tessera-mu4e-headers--set-glyphs
  :group 'tessera-mu4e-headers)

;;;; Header line options

(defcustom tessera-mu4e-headers-header-line-action-function
  #'tessera-mu4e-headers-header-line-action
  "Function rendering the action header region, or nil to hide it.
The function receives a `tessera-header-line-context' and returns
single-line text with optional face, help and keymap properties."
  :type '(choice (const nil) function)
  :initialize #'custom-initialize-default
  :set #'tessera--set-header-line-option
  :group 'tessera-mu4e-headers)

(defcustom tessera-mu4e-headers-header-line-info-function
  #'tessera-mu4e-headers-header-line-info
  "Function rendering the info header region, or nil to hide it.
The function receives a `tessera-header-line-context' and returns
single-line text with optional face, help and keymap properties."
  :type '(choice (const nil) function)
  :initialize #'custom-initialize-default
  :set #'tessera--set-header-line-option
  :group 'tessera-mu4e-headers)

(defcustom tessera-mu4e-headers-header-line-extra-function
  #'tessera-mu4e-headers-header-line-extra
  "Function rendering the extra header region, or nil to hide it.
The function receives a `tessera-header-line-context' and returns
single-line text with optional face, help and keymap properties."
  :type '(choice (const nil) function)
  :initialize #'custom-initialize-default
  :set #'tessera--set-header-line-option
  :group 'tessera-mu4e-headers)

(defcustom tessera-mu4e-headers-header-line-statistics-function
  #'tessera-header-line-statistics
  "Function rendering the statistics header region, or nil to hide it.
The function receives a `tessera-header-line-context' and returns
single-line text with optional face, help and keymap properties."
  :type '(choice (const nil) function)
  :initialize #'custom-initialize-default
  :set #'tessera--set-header-line-option
  :group 'tessera-mu4e-headers)

(defcustom tessera-mu4e-headers-header-line-next-update-function
  #'tessera-mu4e-headers--next-update
  "Function returning the next update time, or nil when unknown.
The function receives a `tessera-header-line-context'.  It must
return an absolute Emacs time value or nil, without scheduling work."
  :type '(choice (const nil) function)
  :initialize #'custom-initialize-default
  :set #'tessera--set-header-line-option
  :group 'tessera-mu4e-headers)

;;;; Faces

(defface tessera-mu4e-headers-subject-face
  '((t :extend nil))
  "Subject adjustments composed over native message state."
  :group 'tessera-mu4e-headers)

(defface tessera-mu4e-headers-unread-subject-face
  '((t :inherit (bold tessera-mu4e-headers-subject-face)
       :extend nil))
  "Unread emphasis over the native subject state."
  :group 'tessera-mu4e-headers)

(defface tessera-mu4e-headers-read-contact-face
  '((t :inherit (italic mu4e-header-face default)
       :weight normal
       :extend nil))
  "Read contacts, independent of special message states."
  :group 'tessera-mu4e-headers)

(defface tessera-mu4e-headers-unread-contact-face
  '((t :inherit (bold-italic mu4e-unread-face default)
       :extend nil))
  "Unread contacts, independent of special message states."
  :group 'tessera-mu4e-headers)

(defface tessera-mu4e-headers-thread-subject-face
  '((t :inherit (mu4e-header-face default)
       :weight bold
       :slant normal
       :extend nil))
  "Subjects of threads with no unread messages."
  :group 'tessera-mu4e-headers)

(defface tessera-mu4e-headers-thread-unread-subject-face
  '((t :inherit (mu4e-unread-face default)
       :weight bold
       :slant normal
       :extend nil))
  "Subjects of threads containing unread messages."
  :group 'tessera-mu4e-headers)

(defface tessera-mu4e-headers-thread-contact-face
  '((t :inherit italic :extend nil))
  "Contact adjustments over each message's native state."
  :group 'tessera-mu4e-headers)

(defface tessera-mu4e-headers-thread-unread-contact-face
  '((t :inherit (bold-italic
                 tessera-mu4e-headers-thread-contact-face)
       :extend nil))
  "Unread contacts retaining their native state and italics."
  :group 'tessera-mu4e-headers)

(defface tessera-mu4e-headers-thread-count-face
  '((t :inherit (mu4e-header-face default) :extend nil))
  "Counts of threads with no unread messages."
  :group 'tessera-mu4e-headers)

(defface tessera-mu4e-headers-thread-unread-count-face
  '((t :inherit (mu4e-unread-face default)
       :weight bold
       :extend nil))
  "Counts of threads containing unread messages."
  :group 'tessera-mu4e-headers)

(defface tessera-mu4e-headers-date-face
  '((t :inherit (mu4e-header-face default)
       :weight normal
       :slant normal
       :extend nil))
  "Read message dates."
  :group 'tessera-mu4e-headers)

(defface tessera-mu4e-headers-unread-date-face
  '((t :inherit (mu4e-unread-face default)
       :weight bold
       :slant normal
       :extend nil))
  "Unread message dates."
  :group 'tessera-mu4e-headers)

(defface tessera-mu4e-headers-label-face
  '((t :inherit mu4e-header-value-face
       :weight normal
       :slant normal
       :extend nil))
  "Individual classification labels, excluding separators."
  :group 'tessera-mu4e-headers)

(defface tessera-mu4e-headers-operation-face
  '((t :inherit tessera-glyph-attention-face :extend nil))
  "Pending actions, separate from current message state."
  :group 'tessera-mu4e-headers)

;;;; Native marks and buffer state

(defvar tessera-mu4e-headers--states
  '((status
     (trashed "Trashed")
     (draft "Draft")
     (new "New")
     (unread "Unread")
     (seen "Read"))
    (priority
     (high "High priority")
     (flagged "Flagged")
     (low "Low priority"))
    (operation
     (move "Move")
     (refile "Refile")
     (trash "Trash action")
     (untrash "Untrash action")
     (delete "Delete action")
     (flag "Flag action")
     (unflag "Unflag action")
     (read "Read action")
     (mark-unread "Unread action")
     (label "Add/remove labels")
     (unlabel "Clear labels")
     (action "Custom action")
     (something "Deferred"))
    (secondary
     (replied "Replied")
     (passed "Forwarded")
     (personal "Personal")
     (list "Mailing list"))
    (attach (attach "Attachment present"))
    (signed (signed "Signed; not verified"))
    (encrypted (encrypted "Encrypted"))
    (calendar (calendar "Calendar invitation")))
  "Native glyph variants and help labels, grouped by slot.")

(defvar tessera-mu4e-headers--auxiliary
  '((status trashed draft)
    (priority flagged)
    (secondary replied passed personal list))
  "Optional flags grouped by semantic slot, in display priority order.
These flags follow `mu4e-headers-visible-flags'.")

(defvar-local tessera-mu4e-headers--active nil
  "Whether presentation synchronization is enabled.")
(defvar-local tessera-mu4e-headers--updating nil
  "Whether Tessera is currently modifying the buffer.")
(defvar-local tessera-mu4e-headers--dirty t
  "Whether native edits require another render.")
(defvar-local tessera-mu4e-headers--appearance nil
  "Last rendered appearance settings.")
(defvar-local tessera-mu4e-headers--leading-width 8
  "Shared leading width for thread counts and four status slots.")
(defvar-local tessera-mu4e-headers--saved-settings nil
  "Snapshot of layout and logical navigation settings.")
(defvar-local tessera-mu4e-headers--saved-hl-line nil
  "Whether native line highlighting was enabled before activation.")

(defvar tessera-mu4e-headers--moving nil
  "Non-nil while an outer native header move is in progress.")

(defvar tessera-mu4e-headers--navigation-users nil
  "Live mu4e headers buffers using shared navigation integration.")

;;;; Message metadata

(defun tessera-mu4e-headers-labels (message)
  "Return unique label and tag names from native MESSAGE.
Preserve first occurrence order, with labels before tags.  Return a
fresh list without changing MESSAGE.  No Tessera mode is needed."
  (delete-dups (append (plist-get message :labels)
                       (plist-get message :tags) nil)))

(defun tessera-mu4e-headers--unread-p (message)
  "Return non-nil when native MESSAGE flags indicate unread or new."
  (let ((flags (plist-get message :flags)))
    (or (memq 'unread flags) (memq 'new flags))))

;;;; Thread contexts

(defvar-local tessera-mu4e-headers--threads nil
  "Native docids mapped to shared thread contexts.")

(defun tessera-mu4e-headers--thread-context (message)
  "Return the shared thread context for native MESSAGE."
  (when (and mu4e-search-threads
             tessera-mu4e-headers--threads)
    (gethash (plist-get message :docid)
             tessera-mu4e-headers--threads)))

(defun tessera-mu4e-headers--thread-leading-width (_context)
  "Return the leading width for the current headers thread view."
  tessera-mu4e-headers--leading-width)

(defun tessera-mu4e-headers--build-threads ()
  "Build contexts using native root boundaries and display levels.
The first hidden row represents the visible native fold summary
for padding purposes.  Threading follows `mu4e-search-threads'."
  (let (entries stack representative)
    (when mu4e-search-threads
      (let ((docid-pre (regexp-quote mu4e~headers-docid-pre)))
        (save-excursion
          (goto-char (point-min))
          (while (< (point) (point-max))
            (when-let* ((message (get-text-property (point) 'msg))
                        (id (plist-get message :docid))
                        ;; The footer may inherit the preceding msg.
                        (_ (looking-at-p docid-pre)))
              (let* ((meta (plist-get message :meta))
                     (level (or (plist-get meta :level) 0))
                     (fold (tessera-mu4e-thread-fold-at (point))))
                (when (or (= level 0) (null representative)
                          (mu4e~headers-thread-root-p message))
                  (setq representative nil stack nil))
                (while (and stack (>= (caar stack) level))
                  (pop stack))
                (push (list id (or (cdar stack) representative)
                            (tessera-mu4e-headers--unread-p message)
                            (or (null fold)
                                (= (point) (overlay-start fold))))
                      entries)
                (unless representative (setq representative id))
                (push (cons level id) stack)))
            (forward-line 1)))))
    (let ((contexts (tessera-thread-build-contexts
                     (nreverse entries))))
      (setq tessera-mu4e-headers--threads contexts
            tessera-mu4e-headers--leading-width
            (tessera--thread-leading-width
             contexts 8
             'tessera-mu4e-headers-thread-count-face
             'tessera-mu4e-headers-thread-unread-count-face)))))

(defun tessera-mu4e-headers--context (object buffer window)
  "Build a context for native OBJECT in BUFFER and WINDOW."
  (make-tessera-entry-context
   :backend 'mu4e-headers
   :object object
   :buffer buffer
   :window window
   :thread (tessera-mu4e-headers--thread-context object)))

;;;; Month contexts

(defun tessera-mu4e-headers--month-enabled-p ()
  "Return the effective mu4e month grouping setting."
  (tessera--month-resolve-enabled
   tessera-mu4e-headers-month-grouping))

(defun tessera-mu4e-headers--month-thread-date ()
  "Return the effective mu4e thread date policy."
  (tessera--month-resolve-thread-date
   tessera-mu4e-headers-month-thread-date nil))

(defun tessera-mu4e-headers--month-date (context)
  "Return CONTEXT's native date, excluding mu4e's no-date marker."
  (let ((date
         (plist-get (tessera-entry-context-object context) :date)))
    (unless (equal date '(0 0 0)) date)))

(defun tessera-mu4e-headers--month-unread-p (context)
  "Return non-nil when CONTEXT contains an unread message."
  (tessera-mu4e-headers--unread-p
   (tessera-entry-context-object context)))

(defun tessera-mu4e-headers--month-glyph (state _context)
  "Return the configured mu4e status glyph for STATE."
  (tessera-glyph-resolve
   (if (eq state 'unread) 'status-unread 'status-seen)
   tessera-mu4e-headers--glyph-defaults
   tessera-mu4e-headers-glyphs))

(defun tessera-mu4e-headers--month-warning-segment (context)
  "Return the segment that carries CONTEXT's date warning."
  (if (tessera-entry-context-thread context) 'contact 'subject))

(defun tessera-mu4e-headers--month-goto (context)
  "Use native mu4e positioning to select CONTEXT."
  (let ((docid
         (plist-get (tessera-entry-context-object context) :docid)))
    (when (mu4e~headers-goto-docid docid)
      (while (and-let* ((fold (tessera-mu4e-thread-fold-at (point)))
                        (start (overlay-start fold))
                        ((> start (point-min))))
               (goto-char (1- start))
               (beginning-of-line)
               t))
      (tessera-mu4e-headers--position-point (current-buffer))
      (when (and mu4e-headers-open-after-move
                 (if (fboundp 'mu4e~headers-view-win-p)
                     (mu4e~headers-view-win-p)
                   (window-live-p mu4e~headers-view-win)))
        (mu4e-headers-view-message))
      t)))

;;;; Fields and glyphs

(defun tessera-mu4e-headers--styled-text (role message text &optional
                                               thread)
  "Return TEXT styled for ROLE and native MESSAGE without mutation.
ROLE is subject, contact, date, or label.  Subject styling preserves
mu4e's native state evaluator, including theme-supplied attributes.
Contacts and dates depend only on unread state outside THREAD.
THREAD is an optional shared thread context; its subject uses the
aggregate unread state, while contacts retain native message state."
  (let* ((result (copy-sequence text))
         (unread (tessera-mu4e-headers--unread-p message))
         (face
          (pcase role
            ('subject
             (if thread
                 (if (> (tessera-thread-context-unread thread) 0)
                     'tessera-mu4e-headers-thread-unread-subject-face
                   'tessera-mu4e-headers-thread-subject-face)
               (if unread 'tessera-mu4e-headers-unread-subject-face
                 'tessera-mu4e-headers-subject-face)))
            ('contact
             (if thread
                 (if unread
                     'tessera-mu4e-headers-thread-unread-contact-face
                   'tessera-mu4e-headers-thread-contact-face)
               (if unread 'tessera-mu4e-headers-unread-contact-face
                 'tessera-mu4e-headers-read-contact-face)))
            ('date (if unread
                       'tessera-mu4e-headers-unread-date-face
                     'tessera-mu4e-headers-date-face))
            ('label 'tessera-mu4e-headers-label-face)
            (_ (error "Unknown mu4e face role: %S" role)))))
    ;; A previously styled string must not carry an old state forward.
    (remove-text-properties 0 (length result) '(face nil) result)
    (when (or (and (eq role 'subject) (null thread))
              (and (eq role 'contact) thread))
      (require 'mu4e-headers)
      (mu4e~headers-apply-flags message result))
    (add-face-text-property 0 (length result) face nil result)
    result))

(defun tessera-mu4e-headers--mark (message)
  "Return the native pending mark and target for MESSAGE."
  (when (hash-table-p mu4e--mark-map)
    (gethash (plist-get message :docid) mu4e--mark-map)))

(defun tessera-mu4e-headers--states (slot message)
  "Return active states of SLOT for native MESSAGE, by priority."
  (let* ((flags (plist-get message :flags))
         (priority (plist-get message :priority))
         (optional
          (cl-remove-if-not
           (lambda (flag)
             (and (memq flag flags)
                  (memq flag mu4e-headers-visible-flags)))
           (cdr (assq slot tessera-mu4e-headers--auxiliary)))))
    (pcase slot
      ('status
       (append optional
               (or (append (when (memq 'new flags) '(new))
                           (when (memq 'unread flags) '(unread)))
                   '(seen))))
      ('priority
       (append (when (eq priority 'high) '(high)) optional
               (when (eq priority 'low) '(low))))
      ('secondary optional)
      ('operation
       (when-let* ((mark (car (tessera-mu4e-headers--mark message))))
         (list (if (eq mark 'unread) 'mark-unread mark))))
      (_ (and (memq slot flags)
              (memq slot mu4e-headers-visible-flags) (list slot))))))

(defun tessera-mu4e-headers--state (slot context)
  "Select the highest-priority state of SLOT in CONTEXT."
  (car (tessera-mu4e-headers--states
        slot (tessera-entry-context-object context))))

(defun tessera-mu4e-headers--help
    (slot label window object position)
  "Describe SLOT at POSITION in OBJECT or WINDOW, defaulting to LABEL.
Include all active states hidden by the selected icon, respecting
visibility settings.  Pending operations also show their target."
  (let ((buffer (tessera--help-echo-buffer window object)))
    (if (and buffer (integer-or-marker-p position))
        (with-current-buffer buffer
          (if-let* ((message (get-text-property position 'msg)))
              (if (eq slot 'operation)
                  (let ((mark (tessera-mu4e-headers--mark message)))
                    (if (cdr mark)
                        (format "%s: %s" label (cdr mark)) label))
                (let ((labels (alist-get
                               slot tessera-mu4e-headers--states)))
                  (mapconcat
                   (lambda (state) (cadr (assq state labels)))
                   (tessera-mu4e-headers--states slot message)
                   "; ")))
            label))
      label)))

(defun tessera-mu4e-headers--glyph (slot variant)
  "Return the configured glyph for native SLOT and VARIANT."
  (tessera-glyph-resolve
   (pcase slot
     ('attach 'attachment)
     ('signed 'signature)
     ('encrypted 'encryption)
     ('calendar 'calendar)
     (_ (intern (format "%s-%s" slot variant))))
   tessera-mu4e-headers--glyph-defaults
   tessera-mu4e-headers-glyphs))

(defun tessera-mu4e-headers--slot (name)
  "Make semantic or content glyph slot NAME."
  (make-tessera-glyph-slot
   :name name
   :width 2
   :align 'center
   :selector (apply-partially #'tessera-mu4e-headers--state name)
   :glyphs
   (mapcar
    (lambda (spec)
      (list (car spec)
            :glyph (tessera-mu4e-headers--glyph name (car spec))
            :help-echo
            (if (memq name '(status priority secondary operation))
                (apply-partially #'tessera-mu4e-headers--help
                                 name (nth 1 spec))
              (nth 1 spec))))
    (cdr (assq name tessera-mu4e-headers--states)))))

(defun tessera-mu4e-headers--contact-label (contact &optional full)
  "Return a display string for native mu4e CONTACT.
Include both name and address when FULL is non-nil."
  (let* ((raw-name (plist-get contact :name))
         (raw-email (plist-get contact :email))
         (name (and (stringp raw-name)
                    (not (string-empty-p raw-name))
                    raw-name))
         (email (and (stringp raw-email)
                     (not (string-empty-p raw-email))
                     raw-email)))
    (cond
     ((and full name email) (format "%s <%s>" name email))
     (full (or email name "?"))
     (t (or name email "?")))))

(defun tessera-mu4e-headers--contact (message)
  "Return sender names for MESSAGE, falling back to email addresses."
  (if-let* ((contacts (plist-get message :from)))
      (mapconcat #'tessera-mu4e-headers--contact-label contacts ", ")
    "?"))

(defun tessera-mu4e-headers--format-contacts (contacts)
  "Format native mu4e CONTACTS as a comma-separated string."
  (mapconcat
   (lambda (contact)
     (tessera-mu4e-headers--contact-label contact t))
   contacts ", "))

(defun tessera-mu4e-headers--contact-help (message)
  "Format sender and recipient tooltip text for native MESSAGE."
  (let ((from (plist-get message :from))
        (to (plist-get message :to)))
    (concat
     "From: "
     (if from (tessera-mu4e-headers--format-contacts from) "?")
     (when to
       (concat "\nTo: "
               (tessera-mu4e-headers--format-contacts to))))))

(defun tessera-mu4e-headers--overflow-help (window object position)
  "Describe the clipped message at POSITION in OBJECT or WINDOW."
  (when-let* ((buffer (tessera--help-echo-buffer window object)))
    (with-current-buffer buffer
      (when-let* ((message (get-text-property position 'msg))
                  (node
                   (tessera-mu4e-headers--thread-context message)))
        (let* ((parent (tessera-thread-context-parent node))
               (from (and parent
                          (mu4e~headers-field-for-docid
                           parent :from))))
          (tessera--thread-overflow-help
           node
           (tessera-mu4e-headers--contact message)
           (plist-get message :subject)
           (and from
                (tessera-mu4e-headers--contact
                 (list :from from)))))))))

(defun tessera-mu4e-headers--field (role context)
  "Return a native message element for ROLE in CONTEXT."
  (let* ((message (tessera-entry-context-object context))
         (thread (tessera-entry-context-thread context)))
    (pcase role
      ('thread-tree
       (tessera--thread-tree-segment
        context #'tessera-mu4e-headers--overflow-help))
      ('thread-count
       (tessera-thread-count
        context
        'tessera-mu4e-headers-thread-count-face
        'tessera-mu4e-headers-thread-unread-count-face))
      ('labels
       (when-let* ((labels (tessera-mu4e-headers-labels message)))
         (mapconcat
          (lambda (label)
            (propertize
             (tessera-mu4e-headers--styled-text 'label message label)
             'help-echo
             (format "%s (%s)" label
                     (string-join
                      (append
                       (when (member label
                                     (plist-get message :labels))
                         '("label"))
                       (when (member label (plist-get message :tags))
                         '("tag")))
                      ", "))))
          labels
          (propertize "," 'face 'default 'mouse-face 'default))))
      ('target
       (let ((mark (tessera-mu4e-headers--mark message)))
         (when (and mu4e-headers-show-target (cdr mark))
           (let* ((raw (cdr mark))
                  (target
                   (replace-regexp-in-string
                    "[[:cntrl:]]+" " "
                    (if (stringp raw) raw (format "%S" raw))))
                  (indicator
                   (tessera-glyph-render
                    (tessera-glyph-resolve
                     'target tessera-mu4e-headers--glyph-defaults
                     tessera-mu4e-headers-glyphs) context)))
             (concat
              (unless (string-empty-p indicator)
                (concat indicator
                        (propertize " " 'face 'default
                                    'mouse-face 'default)))
              (propertize target
                          'face 'tessera-mu4e-headers-operation-face
                          'help-echo
                          (format "%s: %s" (car mark) target)))))))
      (_
       (let* ((text
               (pcase role
                 ('subject (let ((subject
                                  (plist-get message :subject)))
                             (if (or (null subject)
                                     (string-empty-p subject))
                                 "(no subject)" subject)))
                 ('contact (tessera-mu4e-headers--contact message))
                 ('date
                  (if (tessera--valid-time
                       (tessera-mu4e-headers--month-date context))
                      (mu4e~headers-human-date message)
                    "None"))))
              (help (if (eq role 'contact)
                        (tessera-mu4e-headers--contact-help message)
                      text)))
         (propertize (tessera-mu4e-headers--styled-text
                      role message text thread)
                     'help-echo help))))))

;;;; Layout registration

(defun tessera-mu4e-headers--register ()
  "Register the native mu4e headers backend."
  (tessera--validate-glyph-overrides
   tessera-mu4e-headers--glyph-defaults
   tessera-mu4e-headers-glyphs 2)
  (let* ((content '(:slots (attach :optional t) (signed :optional t)
                           (encrypted :optional t)
                           (calendar :optional t)))
         (subject '(subject :grow t :min-width 4 :truncate tail))
         (entry-subject (append subject '(:point t)))
         (target '(target :grow t
                          :max-width 24
                          :min-width 0
                          :truncate tail
                          :optional t))
         (labels '(labels :grow t
                          :max-width 24
                          :min-width 0
                          :truncate tail
                          :priority -1
                          :optional t)))
    (tessera-entry-register
     'mu4e-headers :context #'tessera-mu4e-headers--context
     :month-date #'tessera-mu4e-headers--month-date
     :month-unread-p #'tessera-mu4e-headers--month-unread-p
     :month-glyph #'tessera-mu4e-headers--month-glyph
     :month-warning-segment
     #'tessera-mu4e-headers--month-warning-segment
     :month-goto #'tessera-mu4e-headers--month-goto
     :segments
     (mapcar (lambda (role)
               (cons role (apply-partially
                           #'tessera-mu4e-headers--field role)))
             '(subject contact date labels target
                       thread-tree thread-count))
     :glyph-slots
     (mapcar (lambda (spec)
               (tessera-mu4e-headers--slot (car spec)))
             tessera-mu4e-headers--states)
     :thread-layout
     (let ((leading '(priority operation secondary status))
           (width #'tessera-mu4e-headers--thread-leading-width)
           (left (list 'thread-tree
                       '(contact :grow t
                                 :min-width 4
                                 :truncate tail
                                 :point t)
                       content target))
           (right (list labels 'date)))
       (make-tessera-thread-layout
        :head
        (make-tessera-entry-layout
         :glyph-slots-align 'right
         :leading-width width
         :main-leading-segments '(thread-count)
         :main-left-segments (list subject)
         :extra-glyph-slots leading
         :extra-left-segments left
         :extra-right-segments right)
        :child
        (make-tessera-entry-layout
         :glyph-slots-align 'right
         :leading-width width
         :main-glyph-slots leading
         :main-left-segments left
         :main-right-segments right)))
     :layouts
     (list
      (cons 'single-line
            (make-tessera-entry-layout
             :glyph-slots-align 'right
             :main-glyph-slots
             '(operation priority secondary status)
             :main-left-segments (list entry-subject target content)
             :main-right-segments
             (list labels '(contact :max-width 20
                                    :truncate tail
                                    :optional t) 'date)))
      (cons 'two-line
            (make-tessera-entry-layout
             :glyph-slots-align 'right
             :main-glyph-slots '(operation status)
             :extra-glyph-slots '(priority secondary)
             :main-left-segments (list entry-subject target)
             :main-right-segments (list labels)
             :extra-left-segments
             (list '(contact :grow t :min-width 4 :truncate tail)
                   content)
             :extra-right-segments '(date)))))))

;;;; Native row synchronization

(defun tessera-mu4e-headers--body-start (&optional docid-pre)
  "Return the native body start on this logical line, or nil.
Optional DOCID-PRE is a pre-quoted `mu4e~headers-docid-pre' regexp."
  (save-excursion
    (goto-char (line-beginning-position))
    (when (and (looking-at-p
                (or docid-pre (regexp-quote mu4e~headers-docid-pre)))
               (search-forward mu4e~headers-docid-post
                               (line-end-position) t))
      (+ (point) mu4e--mark-fringe-len))))

(defun tessera-mu4e-headers--sync-line
    (native &optional force thread-paths docid-pre)
  "Render the changed row, or restore it when NATIVE is non-nil.
FORCE also redraws rows whose message and thread state are unchanged.
THREAD-PATHS caches shared ancestor comparisons for this update.
Optional DOCID-PRE is a pre-quoted `mu4e~headers-docid-pre' regexp."
  (when-let* ((body (tessera-mu4e-headers--body-start docid-pre)))
    (let* ((start (line-beginning-position))
           (end (line-end-position))
           (fringe (- body mu4e--mark-fringe-len))
           (message (get-text-property start 'msg))
           (saved (get-text-property body 'tessera-mu4e-native))
           (previous (get-text-property body 'tessera-mu4e-state))
           (original (or saved (buffer-substring body end)))
           (thread (unless native
                     (tessera-mu4e-headers--thread-context message)))
           (state (unless native
                    (list message (tessera-mu4e-headers--mark message)
                          (tessera-thread-context-key thread))))
           (redraw
            (if native saved
              (or force (not saved)
                  ;; Reapplying a mark replaces its hidden text too.
                  (not (equal (get-text-property fringe 'display) ""))
                  (not (equal (car state) (car previous)))
                  (not (equal (cadr state) (cadr previous)))
                  (not (tessera-thread-context-key-equal-p
                        (nth 2 previous) (nth 2 state)
                        thread-paths))))))
      (if redraw
          (progn
            ;; Native mark edits can move old padding into the fringe.
            ;; Clear the whole row so no clipped decoration survives.
            (tessera-entry-clear-layout start (1+ end))
            (remove-overlays start (1+ end) 'mu4e-mark t)
            (delete-region body end)
            (goto-char body)
            (if native
                (progn
                  (insert original)
                  (remove-text-properties
                   start (1+ (point))
                   '( tessera-mu4e-native nil
                      tessera-mu4e-state nil
                      tessera--entry-layout nil
                      tessera--layout-overlay nil))
                  (remove-text-properties fringe body '(display nil)))
              (let ((text
                     (tessera-entry-render 'mu4e-headers message)))
                (when (> (length text) 0)
                  (add-text-properties
                   0 1
                   (list 'tessera-mu4e-native original
                         'tessera-mu4e-state
                         (list (copy-tree (car state))
                               (copy-tree (cadr state))
                               (caddr state)))
                   text))
                (insert text)
                (put-text-property
                 start body 'tessera--entry-layout
                 (get-text-property body 'tessera--entry-layout))
                (put-text-property fringe body 'display "")))
            (add-text-properties
             start (1+ (point))
             (list 'docid (plist-get message :docid) 'msg message))
            (when native
              (when-let* ((mark (tessera-mu4e-headers--mark message)))
                (goto-char start)
                (mu4e-mark-at-point (car mark) (cdr mark)))))
        (unless native
          ;; Even unchanged rows must share this generation's paths.
          ;; Only native messages and marks need mutable-data copies.
          (when previous
            (setf (nth 2 previous) (nth 2 state)))
          (when-let*
              ((context
                (get-text-property body 'tessera-entry-context)))
            (setf (tessera-entry-context-thread context) thread))))
      (unless native
        (if (and mu4e-search-threads
                 (tessera-mu4e-thread-fold-at start))
            (when (tessera-entry-layout-applied-p body)
              (tessera-entry-clear-layout
               body (1+ (line-end-position))))
          (unless (tessera-entry-layout-applied-p body)
            (tessera-entry-apply-layout
             body (line-end-position))))))))

(defun tessera-mu4e-headers--hide-footer ()
  "Hide the native end-of-results notice with a removable overlay."
  (save-excursion
    (goto-char (point-max))
    (let ((start (line-beginning-position)))
      (when (and (eq (get-text-property start 'face)
                     'mu4e-system-face)
                 (equal (buffer-substring-no-properties
                         start (point-max)) mu4e~end-of-results))
        (let ((overlay (make-overlay start (point-max))))
          (overlay-put overlay 'tessera-mu4e-footer t)
          (overlay-put overlay 'display ""))))))

(defun tessera-mu4e-headers--sync (native &optional force)
  "Synchronize the result buffer, using NATIVE presentation if set.
FORCE also redraws unchanged messages after presentation changes."
  (save-match-data
    (let ((positions (tessera-entry-save-positions))
          (docid-pre (regexp-quote mu4e~headers-docid-pre))
          (tessera-mu4e-headers--updating t)
          (thread-paths (make-hash-table :test #'eq))
          (inhibit-read-only t)
          (inhibit-modification-hooks t))
      (unwind-protect
          (progn
            (widen)
            (tessera--month-clear-display)
            (tessera-entry-clear-current)
            (when native (tessera-entry-clear-layout))
            (remove-overlays nil nil 'tessera-mu4e-footer t)
            (unless native
              (let ((previous tessera-mu4e-headers--leading-width))
                (tessera-mu4e-headers--build-threads)
                (unless (= tessera-mu4e-headers--leading-width
                           previous)
                  (setq force t))))
            (goto-char (point-min))
            (while (< (point) (point-max))
              (tessera-mu4e-headers--sync-line
               native force thread-paths docid-pre)
              (forward-line 1))
            (when (and tessera-mu4e-headers--active (not native))
              (if mu4e-search-threads
                  (tessera-mu4e-thread-pad-folds
                   tessera-mu4e-headers--threads)
                (remove-overlays nil nil
                                 'tessera-mu4e-fold-padding t))
              (tessera-mu4e-headers--hide-footer)))
        (tessera-entry-restore-positions positions))
      (when (and tessera-mu4e-headers--active (not native))
        (tessera-month-sync)))))

(defun tessera-mu4e-headers--appearance (&optional copy)
  "Return native and shared options affecting the presentation.
Copy mutable settings when COPY is non-nil."
  (cons (tessera--entry-appearance t t copy)
        (list mu4e-search-threads
              mu4e-headers-visible-flags
              mu4e-headers-show-target
              mu4e-headers-date-format
              mu4e-headers-time-format
              (tessera-mu4e-headers--month-enabled-p)
              (tessera-mu4e-headers--month-thread-date))))

(defun tessera-mu4e-headers--changed (&rest _arguments)
  "Record native buffer changes without reacting to our own edits."
  (unless tessera-mu4e-headers--updating
    (setq tessera-mu4e-headers--dirty t)))

(defun tessera-mu4e-headers--refresh (&optional _window)
  "Synchronize changed messages before display or after a command."
  (when (and tessera-mu4e-headers--active
             (not tessera-mu4e-headers--updating))
    (setq-local tessera--month-enabled
                (tessera-mu4e-headers--month-enabled-p))
    (setq-local tessera--month-thread-date
                (tessera-mu4e-headers--month-thread-date))
    (let* ((tessera-mu4e-headers--updating t)
           (force (not (equal (tessera-mu4e-headers--appearance)
                              tessera-mu4e-headers--appearance))))
      (when (or tessera-mu4e-headers--dirty force)
        (tessera-mu4e-headers--sync nil force)
        (setq tessera-mu4e-headers--dirty nil
              tessera-mu4e-headers--appearance
              (tessera-mu4e-headers--appearance t)))
      (tessera--header-line-prepare)
      (tessera-month-reveal-point)
      (if (tessera-mu4e-thread-fold-at (point))
          (tessera-entry-clear-current)
        (tessera-entry-highlight-current)))))

;;;; Header line providers

(defun tessera-mu4e-headers--header-line-state ()
  "Count distinct messages, excluding inherited footer properties."
  (let ((messages (make-hash-table :test #'eql))
        (docid-pre (regexp-quote mu4e~headers-docid-pre))
        (unread 0))
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (while (< (point) (point-max))
          (when-let* ((message (get-text-property (point) 'msg))
                      (id (plist-get message :docid))
                      (_ (looking-at-p docid-pre)))
            (unless (gethash id messages)
              (puthash id t messages)
              (when (tessera-mu4e-headers--unread-p message)
                (cl-incf unread))))
          (forward-line 1))))
    (list :shown (hash-table-count messages)
          :unread unread
          :query list-buffers-directory
          :scope (concat "All inserted messages, including folded "
                         "and off-screen messages; "
                         "excludes the footer.")
          :glyph-defaults 'tessera-mu4e-headers--glyph-defaults
          :glyph-overrides 'tessera-mu4e-headers-glyphs)))

(defun tessera-mu4e-headers-header-line-info (context)
  "Return the current headers query for CONTEXT."
  (let ((query (or (plist-get
                    (tessera-header-line-context-state context)
                    :query) "")))
    (tessera-header-line-field
     context 'info "Query" query (concat "Search query:\n" query))))

(defun tessera-mu4e-headers-header-line-extra (_context)
  "Return the current mu4e context name for render _CONTEXT."
  (when-let* ((current (mu4e-context-current))
              (name (mu4e-context-name current)))
    (propertize name 'help-echo (concat "mu4e context: " name))))

(defun tessera-mu4e-headers--next-update (_context)
  "Return the active native timer's next time for _CONTEXT."
  (when (and (timerp mu4e--update-timer)
             (memq mu4e--update-timer timer-list))
    (timer--time mu4e--update-timer)))

(defun tessera-mu4e-headers-header-line-action (context)
  "Return the mail retrieval and indexing action for CONTEXT."
  (tessera-header-line-update
   context (plist-get mu4e-index-update-status :tstamp)
   (when tessera-mu4e-headers-header-line-next-update-function
     (funcall tessera-mu4e-headers-header-line-next-update-function
              context))
   (or mu4e--server-indexing
       (and (buffer-live-p mu4e--update-buffer)
            (process-live-p
             (get-buffer-process mu4e--update-buffer))))
   #'mu4e-update-mail-and-index
   (concat "Retrieve mail and update the index.\n"
           "Last time records index completion, "
           "not retrieval success.")))

(defun tessera-mu4e-headers--header-line-notify (&rest _ignored)
  "Redraw update and context information without recounting messages."
  (tessera--header-line-notify 'mu4e-headers))

(defun tessera-mu4e-headers--header-line-changed (&rest _ignored)
  "Invalidate counts and query data in the affected headers buffer."
  (when-let* ((buffer (tessera-mu4e-headers--active-buffer)))
    (with-current-buffer buffer
      (tessera--header-line-changed)
      (force-mode-line-update))))

(defun tessera-mu4e-headers--header-line-track (enable)
  "Observe native updates and context changes when ENABLE is non-nil."
  (pcase-dolist
      (`(,function . ,hooks)
       '((tessera-mu4e-headers--header-line-notify
          mu4e-update-pre-hook mu4e-index-updated-hook
          mu4e-context-changed-hook)
         (tessera-mu4e-headers--header-line-changed
          mu4e-message-changed-hook mu4e-headers-found-hook)))
    (dolist (hook hooks)
      (if enable
          (add-hook hook function)
        (remove-hook hook function)))))

(defun tessera-mu4e-headers--header-line-enable ()
  "Attach the four-region header to this native view."
  (tessera--header-line-enable
   'mu4e-headers #'tessera-mu4e-headers--header-line-state
   '((action . tessera-mu4e-headers-header-line-action-function)
     (info . tessera-mu4e-headers-header-line-info-function)
     (extra . tessera-mu4e-headers-header-line-extra-function)
     (statistics
      . tessera-mu4e-headers-header-line-statistics-function))))

;;;; Native navigation

(defun tessera-mu4e-headers--active-buffer ()
  "Return the live mu4e headers buffer when its adapter is active."
  (when-let* ((buffer (tessera--live-buffer
                       (mu4e-get-headers-buffer))))
    (and (buffer-local-value 'tessera-mu4e-headers--active buffer)
         buffer)))

(defun tessera-mu4e-headers--position-point
    (&optional buffer no-refresh)
  "Place point at the selected message's layout anchor.
Use the subject in flat layouts and the contact in thread layouts.
Resolve the related headers buffer when BUFFER is nil, such as from
a message view or a native search hook.  Skip refreshing when
NO-REFRESH is non-nil.  Preserve folded rows and native selection."
  (when-let* ((buffer
               (if buffer
                   (and (tessera--live-buffer buffer)
                        (buffer-local-value
                         'tessera-mu4e-headers--active buffer)
                        buffer)
                 (tessera-mu4e-headers--active-buffer))))
    (with-current-buffer buffer
      (unless no-refresh
        (tessera-mu4e-headers--refresh))
      (when-let* ((_ (not (tessera-mu4e-thread-fold-at (point))))
                  (position (tessera-entry-point)))
        (goto-char position)
        (dolist (window (get-buffer-window-list buffer nil t))
          (set-window-point window position))))))

(defun tessera-mu4e-headers--moved (result)
  "Normalize a successful native navigation RESULT's layout anchor.
Return RESULT unchanged, including native docids and positions."
  (when (numberp result)
    (tessera-mu4e-headers--position-point))
  result)

(defun tessera-mu4e-headers--visible-target-p (buffer)
  "Return non-nil when BUFFER's selected message is month-visible."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (or (not tessera--month-enabled)
          (tessera-month-entry-visible-p
           (line-beginning-position))))))

(defun tessera-mu4e-headers--position-after-move (_result)
  "Normalize the layout anchor after identity-changing navigation."
  (tessera-mu4e-headers--position-point))

(defun tessera-mu4e-headers--move-across-months
    (buffer function arguments)
  "Run native move FUNCTION with ARGUMENTS in BUFFER.
Search for each next month-visible message before asking FUNCTION
to finish the native selection and preview behavior."
  (let* ((lines (car arguments))
         (backward (and (integerp lines) (< lines 0)))
         (remaining (and (integerp lines) (abs lines))))
    (if (or (null remaining) (zerop remaining))
        (apply function arguments)
      (when-let*
          ((synced
            (or (eq major-mode 'mu4e-headers-mode)
                (let ((tessera--month-navigation nil)
                      (mu4e-headers-open-after-move nil))
                  (cl-letf (((symbol-function
                              'mu4e-headers-view-message)
                             #'ignore)
                            ((symbol-function
                              'mu4e~headers-highlight)
                             #'ignore))
                    (funcall function 0))))))
        (with-current-buffer buffer
          ;; `move-to-column' inside `mu4e~headers-move' can leave a
          ;; folded-month line; return to the synced message first.
          (when (and (integerp synced)
                     (not (eql (mu4e~headers-docid-at-point) synced)))
            (mu4e~headers-goto-docid synced))
          (while (and (> remaining 0)
                      (mu4e-headers-find-if-next
                       (lambda (_message)
                         (not (tessera-mu4e-thread-fold-at
                               (point))))
                       backward))
            (setq remaining (1- remaining)))
          (when (zerop remaining)
            (funcall function 0)))))))

(defun tessera-mu4e-headers--move (function &rest arguments)
  "Run native move FUNCTION with ARGUMENTS atomically.
Retain native return values.  A numeric result identifies the
selected target; otherwise restore point and all headers windows."
  (let ((buffer (tessera-mu4e-headers--active-buffer)))
    (if (or tessera-mu4e-headers--moving (null buffer))
        (apply function arguments)
      (let ((tessera-mu4e-headers--moving t)
            (tessera--month-navigation t)
            (across-months
             (and (integerp (car arguments))
                  (not (zerop (car arguments)))
                  (tessera--month-any-folded-p buffer))))
        (tessera--navigation-call
         buffer
         (if across-months
             #'tessera-mu4e-headers--move-across-months
           function)
         (if across-months
             (list buffer function arguments)
           arguments)
         (lambda (result)
           (and (numberp result)
                (tessera-mu4e-headers--visible-target-p buffer)))
         #'tessera-mu4e-headers--moved)))))

(defun tessera-mu4e-headers--move-interactively
    (function &rest arguments)
  "Run interactive navigation FUNCTION with ARGUMENTS atomically."
  (if (called-interactively-p 'any)
      (apply #'tessera-mu4e-headers--move function arguments)
    (apply function arguments)))

(defun tessera-mu4e-headers--docid (buffer)
  "Return the selected native message identity in BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (mu4e~headers-docid-at-point))))

(defun tessera-mu4e-headers--goto-message-id
    (function &rest arguments)
  "Run message-id FUNCTION with ARGUMENTS atomically.
An explicit target remains reachable inside a folded month."
  (let ((tessera--month-navigation nil)
        (buffer (tessera-mu4e-headers--active-buffer)))
    (if (or tessera-mu4e-headers--moving (null buffer))
        (apply function arguments)
      (let ((tessera-mu4e-headers--moving t))
        (tessera--navigation-call
         buffer function arguments #'numberp
         #'tessera-mu4e-headers--moved)))))

(defun tessera-mu4e-headers--move-unread (function &rest arguments)
  "Run unread navigation FUNCTION with ARGUMENTS across open months."
  (let ((tessera--month-navigation t))
    (tessera-mu4e-headers--moved (apply function arguments))))

(defun tessera-mu4e-headers--move-to-identity
    (function &rest arguments)
  "Run identity-changing FUNCTION with ARGUMENTS atomically."
  (let ((buffer (tessera-mu4e-headers--active-buffer)))
    (if (or (not (called-interactively-p 'any))
            tessera-mu4e-headers--moving
            (null buffer))
        (apply function arguments)
      (let ((before (tessera-mu4e-headers--docid buffer))
            (tessera-mu4e-headers--moving t)
            (tessera--month-navigation t))
        (tessera--navigation-call
         buffer function arguments
         (lambda (_result)
           (and (not (eql before
                          (tessera-mu4e-headers--docid buffer)))
                (tessera-mu4e-headers--visible-target-p buffer)))
         #'tessera-mu4e-headers--position-after-move)))))

(defun tessera-mu4e-headers--fold-move-target (buffer)
  "Return BUFFER's next thread start if a visible target exists."
  (with-current-buffer buffer
    (if (tessera--month-any-folded-p)
        (when (let ((tessera--month-navigation t))
                (mu4e-thread-next))
          (let ((tessera--month-navigation nil))
            (mu4e-thread-next)))
      (mu4e-thread-next))))

(defun tessera-mu4e-headers--fold-move-in-headers
    (buffer function arguments)
  "Run folding navigation FUNCTION with ARGUMENTS in BUFFER.
Return (MOVED . RESULT) when a following visible target exists."
  (let ((before (tessera-mu4e-headers--docid buffer)))
    (when-let* ((target
                 (tessera-mu4e-headers--fold-move-target buffer)))
      (let ((tessera--month-navigation t)
            result)
        (cl-letf (((symbol-function 'mu4e-thread-next)
                   (lambda () target)))
          (setq result (apply function arguments)))
        (cons (and (not (eql before
                             (tessera-mu4e-headers--docid buffer)))
                   (tessera-mu4e-headers--visible-target-p buffer))
              result)))))

(defun tessera-mu4e-headers--fold-move-to-identity
    (function &rest arguments)
  "Run folding navigation FUNCTION with ARGUMENTS.
Do so only when the current thread has a following target."
  (let ((buffer (tessera-mu4e-headers--active-buffer)))
    (if (or (not (called-interactively-p 'any))
            tessera-mu4e-headers--moving
            (null buffer))
        (apply function arguments)
      (let ((tessera-mu4e-headers--moving t)
            moved)
        (cl-labels
            ((run-in-headers (native-function native-arguments)
               (let ((outcome
                      (tessera-mu4e-headers--fold-move-in-headers
                       buffer native-function native-arguments)))
                 (setq moved (car outcome))
                 (cdr outcome))))
          (tessera--navigation-call
           buffer
           (if (eq major-mode 'mu4e-headers-mode)
               (lambda (&rest native-arguments)
                 (run-in-headers function native-arguments))
             (lambda (&rest native-arguments)
               (let ((toggle
                      (symbol-function
                       'mu4e-thread-fold-toggle-goto-next))
                     (tessera--month-navigation nil))
                 (cl-letf
                     (((symbol-function
                        'mu4e-thread-fold-toggle-goto-next)
                       (lambda (&rest toggle-arguments)
                         (run-in-headers toggle toggle-arguments))))
                   (apply function native-arguments)))))
           arguments
           (lambda (_result) moved)
           #'tessera-mu4e-headers--position-after-move))))))

(defun tessera-mu4e-headers--view-prev-or-next
    (function move backwards)
  "Call native view FUNCTION using MOVE and BACKWARDS.
Select the other view and display the new message after MOVE returns
a numeric target on a month-visible message.  Suppress those view
side effects and restore headers state at a boundary only when the
associated headers buffer has an active adapter."
  (let ((buffer (tessera-mu4e-headers--active-buffer)))
    (if (null buffer)
        (funcall function move backwards)
      (let ((select-function
             (symbol-function 'mu4e-select-other-view))
            (view-function
             (symbol-function 'mu4e-headers-view-message))
            (tessera--month-navigation t)
            moved)
        (cl-labels
            ((run ()
               (let (move-result result)
                 (cl-letf (((symbol-function 'mu4e-select-other-view)
                            #'ignore)
                           ((symbol-function
                             'mu4e-headers-view-message)
                            #'ignore))
                   (setq result
                         (funcall
                          function
                          (lambda (&rest arguments)
                            (setq move-result
                                  (apply move arguments)))
                          backwards)))
                 (setq moved
                       (and (numberp move-result)
                            (tessera-mu4e-headers--visible-target-p
                             buffer)))
                 (if (not moved)
                     result
                   (funcall select-function)
                   (funcall view-function)))))
          (if tessera-mu4e-headers--moving
              (run)
            (let ((tessera-mu4e-headers--moving t))
              (tessera--navigation-call
               buffer #'run nil
               (lambda (_result) moved)
               #'tessera-mu4e-headers--position-after-move))))))))

(defun tessera-mu4e-headers--find-if
    (function predicate &optional backward)
  "Call native search FUNCTION with a month-visible PREDICATE.
BACKWARD retains the native search direction.  Filter only while
running sequential navigation, not during explicit record lookup."
  (if (not (and tessera-mu4e-headers--active
                tessera--month-enabled
                tessera--month-navigation))
      (funcall function predicate backward)
    (funcall
     function
     (lambda (message)
       (and (tessera-month-entry-visible-p
             (line-beginning-position))
            (funcall predicate message)))
     backward)))

(defun tessera-mu4e-headers--update (function &rest arguments)
  "Preserve a layout anchor across native FUNCTION with ARGUMENTS.
Native updates replace rows and restore a column.  Follow the old
message only while it remains selected after the native update."
  (let* ((buffer (tessera-mu4e-headers--active-buffer))
         (docid
          (when buffer
            (with-current-buffer buffer
              (when (get-text-property (point) 'tessera-entry-point)
                (mu4e~headers-docid-at-point))))))
    (prog1 (apply function arguments)
      (when (and docid (buffer-live-p buffer))
        (with-current-buffer buffer
          (when (eql docid (mu4e~headers-docid-at-point))
            (tessera-mu4e-headers--position-point buffer)))))))

(defun tessera-mu4e-headers--navigation (enable)
  "Install navigation integration when ENABLE is non-nil, or remove."
  (tessera-mu4e-thread-track enable)
  (tessera--toggle-advices
   enable
   `((mu4e--view-prev-or-next
      :around ,#'tessera-mu4e-headers--view-prev-or-next)
     (mu4e~headers-move
      :around ,#'tessera-mu4e-headers--move)
     (mu4e~headers-prev-or-next-unread
      :around ,#'tessera-mu4e-headers--move-unread)
     (mu4e-headers-goto-message-id
      :around ,#'tessera-mu4e-headers--goto-message-id)
     ((mu4e-headers-prev-thread mu4e-headers-next-thread)
      :around ,#'tessera-mu4e-headers--move-interactively)
     ((mu4e-thread-goto-root mu4e-headers-thread-goto-root)
      :around ,#'tessera-mu4e-headers--move-to-identity)
     ((mu4e-thread-fold-goto-next
       mu4e-thread-unfold-goto-next
       mu4e-thread-fold-toggle-goto-next
       mu4e-headers-thread-fold-toggle-goto-next)
      :around ,#'tessera-mu4e-headers--fold-move-to-identity)
     (mu4e-headers-find-if
      :around ,#'tessera-mu4e-headers--find-if)
     (mu4e~headers-update-handler
      :around ,#'tessera-mu4e-headers--update)))
  (if enable
      (add-hook 'mu4e-headers-found-hook
                #'tessera-mu4e-headers--position-point t)
    (remove-hook 'mu4e-headers-found-hook
                 #'tessera-mu4e-headers--position-point)))

(defun tessera-mu4e-headers--update-navigation (buffer enable)
  "Track BUFFER's shared navigation usage according to ENABLE.
When BUFFER and ENABLE are both nil, release all tracked users."
  (tessera--shared-resource-update
   'tessera-mu4e-headers--navigation-users buffer enable
   #'tessera-mu4e-headers--navigation))

(defun tessera-mu4e-headers--release-all-navigation ()
  "Release shared navigation integration for all headers buffers."
  (tessera-mu4e-headers--update-navigation nil nil))

;;;; Configuration changes

(defun tessera-mu4e-headers--refresh-active ()
  "Force a full redraw in the current buffer when active."
  (when tessera-mu4e-headers--active
    (tessera-entry-clear-current)
    (setq tessera-mu4e-headers--appearance nil)
    (tessera-mu4e-headers--refresh)))

(defun tessera-mu4e-headers--glyphs-changed (option)
  "Refresh active mu4e views after glyph OPTION changes.
Nil means explicitly refresh all glyphs and their hover faces."
  (when (tessera--glyph-option-relevant-p
         option 'tessera-mu4e-headers-glyphs t)
    (tessera--refresh-backend-views
     'mu4e-headers 'mu4e-headers-mode
     #'tessera-mu4e-headers--refresh-active
     #'tessera-mu4e-headers--register)))

(defun tessera-mu4e-headers--months-changed (option)
  "Refresh active mu4e views affected by month OPTION.
Nil requests a full refresh, including glyphs."
  (when (or (null option)
            (memq option '(tessera-month-grouping
                           tessera-mu4e-headers-month-grouping
                           tessera-mu4e-headers-month-thread-date)))
    (tessera--refresh-backend-views
     'mu4e-headers 'mu4e-headers-mode
     #'tessera-mu4e-headers--refresh-active
     (when (null option) #'tessera-mu4e-headers--register))))

;;;; Buffer lifecycle

(defun tessera-mu4e-headers--kill-buffer ()
  "Release navigation resources before killing this headers buffer."
  (when tessera-mu4e-headers--active
    (setq tessera-mu4e-headers--active nil)
    (tessera-mu4e-headers--update-navigation (current-buffer) nil)))

(defun tessera-mu4e-headers--restore-native-state
    (&optional teardown)
  "Restore native state in the current mu4e headers buffer.
Skip restoring `hl-line-mode' when TEARDOWN is non-nil."
  (tessera--header-line-disable)
  (setq tessera-mu4e-headers--active nil)
  (remove-hook 'after-change-functions
               #'tessera-mu4e-headers--changed t)
  (remove-hook 'tessera-mu4e-thread-change-hook
               #'tessera-mu4e-headers--changed t)
  (remove-hook 'post-command-hook
               #'tessera-mu4e-headers--refresh t)
  (remove-hook 'pre-redisplay-functions
               #'tessera-mu4e-headers--refresh t)
  (remove-hook 'change-major-mode-hook
               #'tessera-mu4e-headers--teardown t)
  (remove-hook 'kill-buffer-hook
               #'tessera-mu4e-headers--kill-buffer t)
  (tessera-month-clear)
  (let ((native-hl-line tessera-mu4e-headers--saved-hl-line))
    (unwind-protect
        (tessera-mu4e-headers--sync t)
      (save-restriction
        (widen)
        (tessera-entry-clear-current)
        (tessera-entry-clear-layout)
        (remove-overlays nil nil 'tessera-mu4e-footer t))
      (tessera--restore-settings
       tessera-mu4e-headers--saved-settings)
      (setq tessera-mu4e-headers--saved-settings nil
            tessera-mu4e-headers--saved-hl-line nil
            tessera-mu4e-headers--appearance nil
            tessera-mu4e-headers--dirty t
            tessera-mu4e-headers--threads nil
            tessera-mu4e-headers--leading-width 8)
      (tessera-mu4e-headers--update-navigation (current-buffer) nil)
      (unless teardown
        (hl-line-mode (if native-hl-line 1 -1))))))

(defun tessera-mu4e-headers--teardown ()
  "Restore native state on a major-mode change."
  (when tessera-mu4e-headers--active
    (tessera-mu4e-headers--restore-native-state t)))

(defun tessera-mu4e-headers--enable ()
  "Enable reversible layout synchronization in this headers buffer."
  (require 'mu4e-update)
  (require 'mu4e-context)
  (unless tessera-mu4e-headers--active
    (setq tessera-mu4e-headers--saved-settings
          (tessera--save-settings
           '(tessera-entry-layout line-move-ignore-invisible))
          tessera-mu4e-headers--saved-hl-line hl-line-mode
          tessera-mu4e-headers--active t
          tessera-mu4e-headers--dirty t)
    (let (completed)
      (unwind-protect
          (progn
            ;; Native line highlighting also covers virtual headings.
            (hl-line-mode -1)
            (setq-local tessera-entry-layout 'two-line)
            (setq-local tessera--month-enabled
                        (tessera-mu4e-headers--month-enabled-p))
            (setq-local tessera--month-thread-date
                        (tessera-mu4e-headers--month-thread-date))
            ;; Mu4e skips folded messages itself.  Its logical line
            ;; motion must not stop at visual padding newlines.
            (setq-local line-move-ignore-invisible nil)
            (add-hook 'after-change-functions
                      #'tessera-mu4e-headers--changed nil t)
            (add-hook 'tessera-mu4e-thread-change-hook
                      #'tessera-mu4e-headers--changed nil t)
            (add-hook 'post-command-hook
                      #'tessera-mu4e-headers--refresh t t)
            (add-hook 'pre-redisplay-functions
                      #'tessera-mu4e-headers--refresh nil t)
            (add-hook 'change-major-mode-hook
                      #'tessera-mu4e-headers--teardown nil t)
            (add-hook 'kill-buffer-hook
                      #'tessera-mu4e-headers--kill-buffer nil t)
            (tessera-mu4e-headers--update-navigation
             (current-buffer) t)
            (tessera-mu4e-headers--refresh)
            (tessera-mu4e-headers--header-line-enable)
            (tessera-mu4e-headers--position-point
             (current-buffer) t)
            (setq completed t))
        (unless completed
          (condition-case nil
              (tessera-mu4e-headers--restore-native-state)
            (error nil)))))))

(defun tessera-mu4e-headers--disable ()
  "Restore native text, marks, settings, and header line."
  (when tessera-mu4e-headers--active
    (tessera-mu4e-headers--restore-native-state)))

(provide 'tessera-mu4e-headers)
;;; tessera-mu4e-headers.el ends here
