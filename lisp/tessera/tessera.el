;;; tessera.el --- Common foundation for Tessera  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bingshan Chang <chang@bingshan.org>

;; Author: Bingshan Chang <chang@bingshan.org>
;; Maintainer: Bingshan Chang <chang@bingshan.org>
;; Version: 0.1.1
;; Package-Requires: ((emacs "30.1") (alert "1.2"))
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

;; Tessera is a modern interface suite for `elfeed', `gnus', and
;; `mu4e'.

;;; Code:

(require 'cl-lib)
(require 'color)
(require 'gv)
(require 'subr-x)
(require 'wid-edit)

(defgroup tessera nil
  "Modern interfaces for Emacs communication tools."
  :group 'applications
  :prefix "tessera-")

;;;; Entry options and faces

(defun tessera--nonnegative-number-p (value)
  "Return non-nil when VALUE is a nonnegative number."
  (and (numberp value) (>= value 0)))

(define-widget 'tessera--line-height 'restricted-sexp
  "A nonnegative vertical spacing in normal line heights."
  :tag "Normal line heights"
  :match-alternatives '(tessera--nonnegative-number-p))

(defcustom tessera-entry-layout 'single-line
  "Layout used to render Tessera entries."
  :type 'symbol
  :safe #'symbolp
  :group 'tessera)

(defcustom tessera-safe-gap 1
  "Width in columns outside each side of a Tessera surface."
  :type 'natnum
  :safe #'natnump
  :group 'tessera)

(defcustom tessera-entry-left-padding 1
  "Width in columns inside the left edge of an entry surface."
  :type 'natnum
  :safe #'natnump
  :group 'tessera)

(defcustom tessera-entry-right-padding 1
  "Width in columns inside the right edge of an entry surface."
  :type 'natnum
  :safe #'natnump
  :group 'tessera)

(defcustom tessera-entry-top-padding 0.2
  "Height above entry content in normal line heights."
  :type 'tessera--line-height
  :safe #'tessera--nonnegative-number-p
  :group 'tessera)

(defcustom tessera-entry-bottom-padding 0.2
  "Height below entry content in normal line heights."
  :type 'tessera--line-height
  :safe #'tessera--nonnegative-number-p
  :group 'tessera)

(defcustom tessera-thread-outer-top-padding 0.2
  "Height above the first thread member in normal line heights."
  :type 'tessera--line-height
  :safe #'tessera--nonnegative-number-p
  :group 'tessera)

(defcustom tessera-thread-outer-bottom-padding 0.2
  "Height below the last visible member in normal line heights."
  :type 'tessera--line-height
  :safe #'tessera--nonnegative-number-p
  :group 'tessera)

(defcustom tessera-thread-inner-top-padding 0.05
  "Height above non-first thread members in normal line heights."
  :type 'tessera--line-height
  :safe #'tessera--nonnegative-number-p
  :group 'tessera)

(defcustom tessera-thread-inner-bottom-padding 0.05
  "Height below non-last visible members in normal line heights."
  :type 'tessera--line-height
  :safe #'tessera--nonnegative-number-p
  :group 'tessera)

(defcustom tessera-entry-segment-gap 1
  "Width in columns between adjacent entry segments."
  :type 'natnum
  :safe #'natnump
  :group 'tessera)

(defcustom tessera-flex-gap-min-width 1
  "Minimum width in columns between left and right content."
  :type 'natnum
  :safe #'natnump
  :group 'tessera)

(defface tessera-entry-current-face
  '((t :inherit hl-line :extend nil))
  "Face used for the entry containing point."
  :group 'tessera)

(defface tessera-entry-hover-face
  '((t :inherit highlight))
  "Face used when the pointer is over an entry surface."
  :group 'tessera)

;;;; Month options and faces

(defvar tessera--month-change-functions nil
  "Functions called after a month display option changes.
Each function receives the option symbol, or nil for an explicit
refresh of all month appearance settings.")

(defun tessera--run-month-change-functions (option)
  "Notify every month callback about OPTION."
  (tessera--run-change-functions
   'tessera--month-change-functions option))

(defvar tessera--month-heading-options
  '(tessera-month-format
    tessera-month-left-padding
    tessera-month-right-padding
    tessera-month-top-padding
    tessera-month-bottom-padding
    tessera-month-count-gap)
  "Options affecting only month heading presentation.")

(defun tessera--set-month-option (symbol value)
  "Set month option SYMBOL to VALUE and refresh active views."
  (set-default symbol value)
  (if (memq symbol tessera--month-heading-options)
      (tessera--map-mode-buffers
       nil #'tessera--month-window-change)
    (tessera--run-month-change-functions symbol)))

(defun tessera--month-thread-date-p (value)
  "Return non-nil when VALUE selects a supported thread date."
  (memq value '(latest root)))

(defcustom tessera-month-grouping t
  "Whether Tessera groups entries under interactive month headings.
Backend-specific options can inherit or override this value."
  :type 'boolean
  :initialize #'custom-initialize-default
  :set #'tessera--set-month-option
  :group 'tessera)

(defcustom tessera-month-thread-date 'latest
  "Date used to assign a native thread to a month.
The value `latest' uses the newest valid date among its members.
The value `root' uses the first real member as the thread root."
  :type '(choice
          (const :tag "Latest thread message" latest)
          (const :tag "Thread root" root))
  :safe #'tessera--month-thread-date-p
  :initialize #'custom-initialize-default
  :set #'tessera--set-month-option
  :group 'tessera)

(defcustom tessera-month-format "%Y %B"
  "Format used for month heading titles.
The value is passed to `format-time-string' with a representative
time in the current Emacs time zone."
  :type 'string
  :safe #'stringp
  :initialize #'custom-initialize-default
  :set #'tessera--set-month-option
  :group 'tessera)

(defcustom tessera-month-left-padding 2
  "Width inside the left edge of a month heading surface."
  :type 'natnum
  :safe #'natnump
  :initialize #'custom-initialize-default
  :set #'tessera--set-month-option
  :group 'tessera)

(defcustom tessera-month-right-padding 1
  "Width inside the right edge of a month heading surface."
  :type 'natnum
  :safe #'natnump
  :initialize #'custom-initialize-default
  :set #'tessera--set-month-option
  :group 'tessera)

(defcustom tessera-month-top-padding 0.5
  "Height above a month heading in normal line heights."
  :type 'tessera--line-height
  :safe #'tessera--nonnegative-number-p
  :initialize #'custom-initialize-default
  :set #'tessera--set-month-option
  :group 'tessera)

(defcustom tessera-month-bottom-padding 0.5
  "Height below a month heading in normal line heights."
  :type 'tessera--line-height
  :safe #'tessera--nonnegative-number-p
  :initialize #'custom-initialize-default
  :set #'tessera--set-month-option
  :group 'tessera)

(defcustom tessera-month-count-gap 2
  "Width between unread and read counts in a month heading."
  :type 'natnum
  :safe #'natnump
  :initialize #'custom-initialize-default
  :set #'tessera--set-month-option
  :group 'tessera)

(defface tessera-month-face
  '((t :inherit (font-lock-keyword-face default)
       :weight bold
       :extend nil))
  "Base face for the complete month heading surface."
  :group 'tessera)

(defface tessera-month-title-face
  '((t :height 1.3 :weight bold :extend nil))
  "Face for a month heading title."
  :group 'tessera)

(defface tessera-month-statistics-face
  '((t :height 1.0 :weight normal :extend nil))
  "Face for counts in a collapsed month heading."
  :group 'tessera)

(defface tessera-month-hover-face
  '((t :inherit highlight))
  "Face used when the pointer is over a month heading."
  :group 'tessera)

(defface tessera-month-undated-face
  '((t :extend nil))
  "Face applied to entries without a usable date.
When this face does not specify a background, Tessera computes one
from the current `warning' foreground and `default' background."
  :group 'tessera)

(defvar-local tessera--month-enabled nil
  "Non-nil when month grouping participates in this buffer.")

(defvar-local tessera--month-thread-date nil
  "Effective thread date policy in the current buffer.")

(defun tessera--month-resolve-enabled (value)
  "Resolve backend month-grouping option VALUE."
  (if (eq value 'inherit) tessera-month-grouping value))

(defun tessera--month-resolve-thread-date (value &optional allow-root)
  "Resolve backend thread-date option VALUE.
When ALLOW-ROOT is non-nil, `root' is permitted directly or inherited;
otherwise explicit `root' signals an error and inherited `root' falls
back to `latest'."
  (if (eq value 'inherit)
      (if (tessera--month-thread-date-p tessera-month-thread-date)
          (if allow-root tessera-month-thread-date 'latest)
        (error "Unsupported global month thread date: %S"
               tessera-month-thread-date))
    (if (if allow-root (tessera--month-thread-date-p value)
          (eq value 'latest))
        value
      (error "Unsupported month thread date: %S" value))))

;;;; Data model

(cl-defstruct tessera-entry-context
  "Describe one backend entry and its display environment.

BACKEND identifies the registered adapter.  OBJECT is the backend's
native object.  BUFFER and WINDOW identify where the entry is being
rendered.  METADATA belongs to the adapter and remains opaque to the
Tessera core.  THREAD is an optional `tessera-thread-context'
provided only when the native backend enables threading.  MONTH-TIME,
MONTH-UNREAD, and MONTH-UNDATED hold normalized month metadata when
month grouping is enabled."
  backend
  object
  buffer
  window
  metadata
  thread
  month-time
  month-unread
  month-undated)

(cl-defstruct (tessera-thread-context
               (:constructor make-tessera-thread-context
                             (&key id parent root path
                                   first last total unread
                                   &aux (forward-path path)
                                   (reverse-path (reverse path)))))
  "Describe one displayed member of a native thread.
ID, PARENT, and ROOT are opaque backend identifiers.  PATH lists
ancestor branches from the root, excluding the root itself; each
boolean says whether that branch has a following sibling.
FIRST identifies the displayed representative, LAST the last visible
member.  TOTAL and UNREAD include folded members of the result set."
  id parent root forward-path reverse-path first last total unread)

(cl-defstruct tessera-thread-layout
  "Compose ordinary entry layouts for thread HEAD and CHILD members."
  head child)

(cl-defstruct tessera-glyph
  "Describe a glyph's forms, FACE, and optional HIDDEN state."
  ascii unicode nerd-icons face hidden)

(cl-defstruct tessera-glyph-slot
  "Describe a fixed-width, single-choice glyph channel.

NAME identifies the slot within its backend.  SELECTOR is called with
an entry context and returns a variant ID or nil.  WIDTH is measured
in columns.  ALIGN is one of `left', `center', or `right'.  GLYPHS is
an alist of variant specifications.  On graphical frames, oversized
glyphs are scaled down to fit WIDTH without changing the slot."
  name
  selector
  width
  align
  glyphs)

(cl-defstruct tessera-entry-layout
  "Describe the placement of slots and segments in an entry.
Non-nil extra fields add a second visual line to the logical entry.
Segment lists also accept `(:slots SLOT...)' for an inline group
of fixed-width glyph slots.
The segment option `:point t' marks its first displayed character as
the preferred navigation position, found by `tessera-entry-point'.
Glyph slot lists accept slot names and `(NAME :reserve t)'
references.  A reserved reference occupies the selected glyph's
display width without showing it.  `(NAME :optional t)' omits the
slot (including its width) when its selector returns nil or selects
a `:hidden t' glyph, provided GLYPH-SLOTS-ALIGN is nil or the slot
is inside an inline `(:slots ...)' group.
GLYPH-SLOTS-ALIGN, when `left' or `right', packs visible prefix icons
within the full area of all referenced slots.  Nil preserves each
slot position.  Inline slot groups are unaffected.
MAIN-LEADING-SEGMENTS and EXTRA-LEADING-SEGMENTS replace glyph slots
on their respective lines with a right-aligned segment group.
LEADING-WIDTH is a minimum column width, or a context function
returning one, shared by both lines."
  main-glyph-slots
  main-left-segments
  main-right-segments
  extra-glyph-slots
  extra-left-segments
  extra-right-segments
  glyph-slots-align
  main-leading-segments extra-leading-segments leading-width)

(cl-defstruct (tessera--rendered-segment
               (:constructor tessera--make-rendered-segment))
  "Store one rendered segment and its width policy."
  string
  width
  pixel-width
  target-width
  grow
  min-width
  max-width
  truncate
  priority
  optional
  visible
  point)

;;;; Shared validation and buffer utilities

(defun tessera--save-settings (variables)
  "Snapshot current values and buffer locality of VARIABLES."
  (mapcar (lambda (variable)
            (list variable (local-variable-p variable)
                  (symbol-value variable)))
          variables))

(defun tessera--restore-settings (settings)
  "Restore a SETTINGS snapshot in the current buffer."
  (dolist (setting settings)
    (pcase-let ((`(,variable ,local ,value) setting))
      (if local
          (set (make-local-variable variable) value)
        (kill-local-variable variable)))))

(defun tessera--map-mode-buffers (mode function)
  "Call FUNCTION in every live buffer derived from MODE.
When MODE is nil, visit every live buffer.
Continue after errors or quits, then signal the first condition."
  (let (condition-data)
    (dolist (buffer (buffer-list))
      (when (buffer-live-p buffer)
        (condition-case condition
            (with-current-buffer buffer
              (when (or (null mode) (derived-mode-p mode))
                (funcall function)))
          ((error quit)
           (unless condition-data
             (setq condition-data condition))))))
    (when condition-data
      (signal (car condition-data) (cdr condition-data)))))

(defun tessera--ensure-list (value description)
  "Ensure VALUE is a proper list described by DESCRIPTION."
  (unless (proper-list-p value)
    (error "%s must be a proper list" description)))

(defun tessera--ensure-unique (values description)
  "Ensure VALUES contains unique symbols described by DESCRIPTION."
  (cl-loop for (value . rest) on values
           when (memq value rest)
           do (error "%s must not contain duplicate IDs"
                     description)))

(defun tessera--ensure-plist-keys (plist allowed description)
  "Ensure PLIST uses ALLOWED keys for DESCRIPTION."
  (unless (plistp plist)
    (error "%s contains invalid properties" description))
  (let (seen duplicate)
    (cl-loop for (key _) on plist by #'cddr
             do (unless (memq key allowed)
                  (error "%s contains invalid properties"
                         description))
             (if (memq key seen)
                 (setq duplicate t)
               (push key seen)))
    (when duplicate
      (error "%s must not contain duplicate IDs" description))))

(defun tessera--live-buffer (buffer-or-name)
  "Return the live buffer for BUFFER-OR-NAME, or nil."
  (when-let* ((buffer (and buffer-or-name
                           (get-buffer buffer-or-name)))
              ((buffer-live-p buffer)))
    buffer))

(defun tessera--help-echo-buffer (window object)
  "Return the live buffer for a `help-echo' WINDOW and OBJECT."
  (let ((buffer (if (bufferp object) object
                  (and (window-live-p window)
                       (window-buffer window)))))
    (and (buffer-live-p buffer) buffer)))

(defun tessera--toggle-advices (enable specs)
  "Install or remove advice SPECS according to ENABLE.
Each element of SPECS is (TARGETS HOW FUNCTION), where TARGETS is a
function symbol or list of function symbols."
  (pcase-dolist (`(,targets ,how ,function) specs)
    (dolist (target (ensure-list targets))
      (if enable
          (advice-add target how function)
        (advice-remove target function)))))

(defun tessera--shared-resource-update
    (users-var buffer enable toggle)
  "Track BUFFER in USERS-VAR and call TOGGLE on empty transitions.
Prune dead buffers before deciding whether shared integration stays
active.  When BUFFER and ENABLE are both nil, clear every user."
  (let* ((raw (symbol-value users-var))
         (was-active (not (null raw)))
         (old (cl-remove-if-not #'buffer-live-p raw))
         (new (cond
               (enable
                (if (memq buffer old) old (cons buffer old)))
               (buffer (delq buffer old))
               (t nil))))
    (set users-var new)
    (cond
     ((and (not was-active) new) (funcall toggle t))
     ((and was-active (null new)) (funcall toggle nil)))))

(defun tessera--adapter-toggle
    (mode-var installed-var activate deactivate)
  "Toggle global adapter MODE-VAR tracked by INSTALLED-VAR.
Call ACTIVATE once on enable, rolling back with DEACTIVATE on error
or quit.  Call DEACTIVATE on disable."
  (if (default-value mode-var)
      (unless (symbol-value installed-var)
        (let (completed)
          (unwind-protect
              (progn
                (funcall activate)
                (set installed-var t)
                (setq completed t))
            (unless completed
              (set-default mode-var nil)
              (setq global-minor-modes
                    (delq mode-var global-minor-modes))
              (set installed-var nil)
              (condition-case nil
                  (funcall deactivate)
                ((error quit) nil))))))
    (unwind-protect
        (funcall deactivate)
      (set installed-var nil))))

(defun tessera--run-change-functions (hook option)
  "Notify every callback on HOOK about OPTION.
Continue after errors or quits, then signal the first condition."
  (let (condition-data)
    (run-hook-wrapped
     hook
     (lambda (function)
       (condition-case condition
           (funcall function option)
         ((error quit)
          (unless condition-data
            (setq condition-data condition))))
       nil))
    (when condition-data
      (signal (car condition-data) (cdr condition-data)))))

(defun tessera--valid-time (value)
  "Return VALUE as an Emacs time value, or nil when invalid."
  (when value
    (condition-case nil
        (let ((time (time-convert value 'list)))
          (ignore (decode-time time))
          time)
      (error nil))))

;;;; Glyph configuration

(defface tessera-glyph-accent-face
  '((t :inherit font-lock-keyword-face :weight bold))
  "Theme emphasis for new, unread, and distinctive content."
  :group 'tessera)

(defface tessera-glyph-attention-face
  '((t :inherit warning :weight bold))
  "Theme warning color for important or pending actions."
  :group 'tessera)

(defface tessera-glyph-informational-face
  '((t :inherit font-lock-type-face))
  "Theme information color for attributes and correspondence."
  :group 'tessera)

(defface tessera-glyph-muted-face
  '((t :inherit shadow))
  "Face used for muted Tessera content."
  :group 'tessera)

(defface tessera-glyph-negative-face
  '((t :inherit error))
  "Theme error color for failures and destructive actions."
  :group 'tessera)

(defface tessera-glyph-neutral-face
  '((t :inherit default))
  "Face used for neutral Tessera content."
  :group 'tessera)

(defface tessera-glyph-positive-face
  '((t :inherit success))
  "Theme success color for completed actions and availability."
  :group 'tessera)

(defface tessera-glyph-warning-face
  '((t :inherit warning))
  "Theme warning color for urgent or uncertain states."
  :group 'tessera)

(defvar tessera--glyph-change-functions nil
  "Functions called with a changed glyph option, or nil for all.
Modes install these callbacks only while enabled.")

(defun tessera--run-glyph-change-functions (option)
  "Notify every glyph callback and active header line about OPTION."
  (unwind-protect
      (tessera--run-change-functions
       'tessera--glyph-change-functions option)
    (unless (memq option '(tessera-month-glyphs
                           tessera-thread-glyphs
                           tessera-entry-ellipsis))
      (tessera--header-line-notify))))

(defun tessera--glyph-string-p (value)
  "Return non-nil for nonempty, single-line display text VALUE."
  (and (stringp value) (> (string-width value) 0)
       (not (string-match-p "[[:cntrl:]]" value))))

(defun tessera--validate-glyph (glyph description)
  "Validate GLYPH described by DESCRIPTION."
  (unless (tessera-glyph-p glyph)
    (error "%s must contain a Tessera glyph" description))
  (let ((ascii (tessera-glyph-ascii glyph))
        (unicode (tessera-glyph-unicode glyph))
        (icons (tessera-glyph-nerd-icons glyph))
        (face (tessera-glyph-face glyph)))
    (unless (and (tessera--glyph-string-p ascii)
                 (cl-every (lambda (char) (< char 128)) ascii))
      (error "%s has an invalid :ascii representation" description))
    (unless (or (null unicode) (tessera--glyph-string-p unicode))
      (error "%s has an invalid :unicode representation" description))
    (when icons
      (tessera--ensure-plist-keys
       icons '(:function :name) description)
      (unless (and (plist-get icons :function)
                   (symbolp (plist-get icons :function))
                   (stringp (plist-get icons :name))
                   (not (string-empty-p (plist-get icons :name))))
        (error "%s has an invalid :nerd-icons descriptor"
               description)))
    (unless (or (null face) (facep face))
      (error "%s has an invalid :face: %S" description face))
    (unless (booleanp (tessera-glyph-hidden glyph))
      (error "%s has an invalid :hidden value" description))))

(define-widget 'tessera--glyph-spec 'plist
  "Overrides for the named fields of a Tessera glyph."
  :options
  '((:ascii (choice :tag "ASCII"
                    (const :tag "Native mark" nil) string))
    (:unicode (choice :tag "Unicode"
                      (const :tag "Use ASCII" nil) string))
    (:nerd-icons
     (choice :tag "Nerd Icons"
             (const :tag "Use Unicode or ASCII" nil)
             (plist :options
                    ((:function (symbol :tag "Function"))
                     (:name (string :tag "Icon name"))))))
    (:face (choice :tag "Face"
                   (const :tag "Inherit surrounding text" nil) face))
    (:hidden boolean)))

(defun tessera--glyph-custom-type (defaults)
  "Return a Customize type for overrides of DEFAULTS."
  `(alist :key-type
          (choice ,@(mapcar (lambda (entry) `(const ,(car entry)))
                            defaults))
          :value-type tessera--glyph-spec))

(defun tessera--glyph-merge-plist (id base override)
  "Merge glyph ID property lists BASE and OVERRIDE.
Fields in OVERRIDE replace those in BASE, retaining explicit nil
values.  Merge nested :nerd-icons descriptors field by field."
  (let ((description (format "Glyph `%s'" id))
        (keys '(:ascii :unicode :nerd-icons :face :hidden)))
    (tessera--ensure-plist-keys base keys description)
    (tessera--ensure-plist-keys override keys description)
    (when-let* ((icons (plist-get base :nerd-icons)))
      (tessera--ensure-plist-keys
       icons '(:function :name) description))
    (let ((merged (copy-tree base)))
      (cl-loop for (key value) on override by #'cddr
               do
               (when (and (eq key :nerd-icons) value)
                 (tessera--ensure-plist-keys
                  value '(:function :name) description)
                 (let ((icons (plist-get merged :nerd-icons)))
                   (cl-loop for (field setting) on value by #'cddr
                            do (setq icons
                                     (plist-put icons field setting)))
                   (setq value icons)))
               (setq merged (plist-put merged key value)))
      merged)))

(defun tessera--glyph-definition (id defaults overrides)
  "Merge the named fields of glyph ID in DEFAULTS and OVERRIDES."
  (let ((base (assq id defaults)))
    (unless base (error "Unknown glyph: %S" id))
    (tessera--glyph-merge-plist
     id (cdr base) (cdr (assq id overrides)))))

(defun tessera-glyph-resolve (id defaults overrides &optional ascii)
  "Return glyph ID from DEFAULTS merged with OVERRIDES.
Both tables are alists mapping symbols to glyph property lists.
Missing fields inherit defaults; explicit nil values are retained.
Nerd Icons descriptors merge their named fields as well.  ASCII
supplies the native fallback when the default :ascii value is nil.
Signal an error for invalid representations, faces, or properties."
  (let* ((definition
          (tessera--glyph-definition id defaults overrides))
         (text (plist-get definition :ascii))
         (glyph
          (make-tessera-glyph
           :ascii (if (and (null text)
                           (null (plist-get (cdr (assq id defaults))
                                            :ascii)))
                      ascii text)
           :unicode (plist-get definition :unicode)
           :nerd-icons (plist-get definition :nerd-icons)
           :face (plist-get definition :face)
           :hidden (plist-get definition :hidden))))
    (tessera--validate-glyph glyph (format "Glyph `%s'" id))
    glyph))

(defun tessera--validate-glyph-overrides (defaults value width)
  "Validate glyph overrides VALUE against DEFAULTS and WIDTH.
WIDTH is a maximum column count, or nil to skip width checks."
  (tessera--ensure-list value "Glyph overrides")
  (dolist (entry value)
    (unless (and (consp entry) (assq (car entry) defaults))
      (error "Unknown glyph override: %S" entry)))
  (tessera--ensure-unique (mapcar #'car value) "Glyph overrides")
  (dolist (entry defaults)
    (let* ((id (car entry))
           (glyph (tessera-glyph-resolve id defaults value "?")))
      (when width
        (dolist (text (list (tessera-glyph-ascii glyph)
                            (tessera-glyph-unicode glyph)))
          (when (and text (> (string-width text) width))
            (error "Glyph `%s' exceeds its %d-column width"
                   id width)))))))

(defun tessera--set-glyphs (symbol value defaults)
  "Set glyph option SYMBOL to VALUE validated against DEFAULTS.
Validate before changing the option or notifying active adapters."
  (tessera--validate-glyph-overrides defaults value 2)
  (set-default symbol value)
  (tessera--run-glyph-change-functions symbol))

(defun tessera--validate-glyph-appearance (symbol value)
  "Validate appearance option SYMBOL with proposed VALUE."
  (unless
      (pcase symbol
        ('tessera-glyph-style
         (memq value '(ascii unicode nerd-icons)))
        ('tessera-glyph-color
         (or (booleanp value)
             (and (stringp value) (color-defined-p value))))
        ('tessera-entry-ellipsis (tessera--glyph-string-p value)))
    (error "Invalid %s value: %S" symbol value)))

(defun tessera--set-glyph-appearance (symbol value)
  "Validate appearance option SYMBOL, set VALUE, and redraw glyphs."
  (tessera--validate-glyph-appearance symbol value)
  (set-default symbol value)
  (tessera--run-glyph-change-functions symbol))

(defcustom tessera-glyph-style 'unicode
  "Preferred visual style for Tessera glyphs."
  :type '(choice
          (const :tag "ASCII" ascii)
          (const :tag "Unicode" unicode)
          (const :tag "Nerd Icons" nerd-icons))
  :safe #'symbolp
  :initialize #'custom-initialize-default
  :set #'tessera--set-glyph-appearance
  :group 'tessera)

(defcustom tessera-glyph-color t
  "Color treatment applied to Tessera glyphs.

A nil value inherits the surrounding foreground.  A t value uses
the glyph's semantic face.  A color string applies that foreground
to every glyph."
  :type '(choice
          (const :tag "Monochrome" nil)
          (const :tag "Semantic colors" t)
          (color :tag "Uniform color"))
  :initialize #'custom-initialize-default
  :set #'tessera--set-glyph-appearance
  :group 'tessera)

(defvar tessera--thread-glyph-defaults
  '((branch :ascii "+-" :unicode "├─" :face tessera-glyph-muted-face)
    (last :ascii "`-" :unicode "└─" :face tessera-glyph-muted-face)
    (vertical :ascii "|" :unicode "│" :face tessera-glyph-muted-face))
  "Default thread connectors, with fixed two- and one-column widths.")

(defun tessera--validate-thread-glyphs (value)
  "Validate thread connector overrides VALUE and their geometry."
  (tessera--validate-glyph-overrides
   tessera--thread-glyph-defaults value nil)
  (pcase-dolist (`(,id . ,plist) value)
    (let ((width (if (eq id 'vertical) 1 2)))
      (when (or (plist-get plist :hidden)
                (plist-get plist :nerd-icons))
        (error "Thread glyph `%s' must be visible text" id))
      (dolist (key '(:ascii :unicode))
        (when-let* ((text (plist-get plist key)))
          (when (/= (string-width text) width)
            (error "Thread glyph `%s' must occupy %d columns"
                   id width)))))))

(defun tessera--set-thread-glyphs (symbol value)
  "Set thread glyph option SYMBOL to validated VALUE."
  (tessera--validate-thread-glyphs value)
  (set-default symbol value)
  (tessera--run-glyph-change-functions symbol))

(defcustom tessera-thread-glyphs nil
  "Overrides for thread connectors, as an alist of glyph plists.
IDs are `branch', `last', and `vertical'.  Omitted fields keep their
defaults.  Branch and last occupy two columns; vertical occupies
one.  Connectors cannot be hidden or use Nerd Icons.  See
`tessera-glyph-resolve' for the common fields."
  :type (tessera--glyph-custom-type tessera--thread-glyph-defaults)
  :initialize #'custom-initialize-default
  :set #'tessera--set-thread-glyphs
  :group 'tessera)

(defvar tessera--month-glyph-defaults
  '((undated
     :ascii "!"
     :unicode "⚠"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-calendar_alert")
     :face tessera-glyph-warning-face))
  "Default glyph for entries without a usable date.")

(defun tessera--set-month-glyphs (symbol value)
  "Set month glyph option SYMBOL to validated VALUE."
  (tessera--set-glyphs symbol value tessera--month-glyph-defaults))

(defcustom tessera-month-glyphs nil
  "Overrides for glyphs used by month grouping.
The `undated' glyph marks an entry whose date is missing, invalid,
or unavailable.  See `tessera-glyph-resolve' for supported fields."
  :type (tessera--glyph-custom-type tessera--month-glyph-defaults)
  :initialize #'custom-initialize-default
  :set #'tessera--set-month-glyphs
  :group 'tessera)

(defcustom tessera-entry-ellipsis "…"
  "Text indicating truncated entry content.
Use nonempty single-line text.  Narrow areas may clip this marker."
  :type 'string
  :initialize #'custom-initialize-default
  :set #'tessera--set-glyph-appearance
  :group 'tessera)

(defvar tessera--nerd-icons-availability nil
  "Cached availability of the optional Nerd Icons library.")

(defvar tessera-header-line-glyphs)

;;;###autoload
(defun tessera-refresh-glyphs ()
  "Validate glyph settings and redraw all active Tessera views.
Use after `setq' or face customization.  Customize and `setopt'
refresh affected views automatically.  Disabled adapters stay off.
Also retry loading Nerd Icons when next needed, for example after
installing the library or changing `load-path'."
  (interactive)
  (tessera--validate-thread-glyphs tessera-thread-glyphs)
  (tessera--validate-glyph-overrides
   tessera--month-glyph-defaults tessera-month-glyphs 2)
  (dolist (option '(tessera-glyph-style tessera-glyph-color
                                        tessera-entry-ellipsis))
    (tessera--validate-glyph-appearance option (symbol-value option)))
  (tessera--header-line-validate-glyphs tessera-header-line-glyphs)
  (setq tessera--nerd-icons-availability nil)
  (tessera--run-glyph-change-functions nil))

(defun tessera--entry-appearance (&optional threaded width copy)
  "Return a snapshot of shared Tessera entry appearance settings.
Include thread options when THREADED is non-nil, the current buffer's
window body width when WIDTH is non-nil, and copies of
`custom-enabled-themes' and `face-remapping-alist' when COPY is
non-nil."
  (list (when-let* ((_ width)
                    (window (get-buffer-window (current-buffer))))
          (window-body-width window))
        (if copy
            (copy-sequence custom-enabled-themes)
          custom-enabled-themes)
        (if copy
            (copy-tree face-remapping-alist)
          face-remapping-alist)
        tessera-entry-layout
        tessera-glyph-style
        tessera-glyph-color
        tessera-entry-ellipsis
        tessera-safe-gap
        tessera-entry-left-padding
        tessera-entry-right-padding
        tessera-entry-top-padding
        tessera-entry-bottom-padding
        tessera-entry-segment-gap
        tessera-flex-gap-min-width
        tessera-month-glyphs
        (and threaded
             (list tessera-thread-outer-top-padding
                   tessera-thread-outer-bottom-padding
                   tessera-thread-inner-top-padding
                   tessera-thread-inner-bottom-padding
                   tessera-thread-glyphs))))

(defun tessera--glyph-option-relevant-p
    (option own-option &optional threaded)
  "Return non-nil when glyph OPTION affects a view with OWN-OPTION.
Include `tessera-thread-glyphs' when THREADED is non-nil."
  (or (null option)
      (eq option own-option)
      (and threaded (eq option 'tessera-thread-glyphs))
      (memq option '(tessera-month-glyphs
                     tessera-entry-ellipsis
                     tessera-glyph-style
                     tessera-glyph-color))))

;;;; Backend validation and registration

(cl-defstruct (tessera--entry-backend
               (:constructor tessera--make-entry-backend))
  "Store a validated backend entry definition."
  name
  context
  segments
  glyph-slots
  layouts
  thread-layout
  month-date
  month-unread-p
  month-glyph
  month-warning-segment
  month-goto
  month-entry-start)

(defvar tessera--entry-backends (make-hash-table :test #'eq)
  "Registered Tessera entry backends.")

(defun tessera--refresh-backend-views
    (backend mode refresh-fn &optional register-fn)
  "Optionally re-register BACKEND and run REFRESH-FN in MODE buffers.
Invoke REGISTER-FN only when non-nil and BACKEND is registered."
  (when (and register-fn (gethash backend tessera--entry-backends))
    (funcall register-fn))
  (save-selected-window
    (tessera--map-mode-buffers mode refresh-fn)))

(defvar tessera--segment-properties
  '(:grow :min-width :max-width :truncate :priority :optional :point)
  "Properties accepted in a layout segment reference.")

(defvar tessera--glyph-slot-properties
  '(:reserve :optional)
  "Properties accepted in a layout glyph slot reference.")

(defvar tessera--glyph-variant-properties
  '(:glyph :mouse-face :help-echo :keymap :pointer :follow-link)
  "Properties accepted in a glyph variant specification.")

(defun tessera--validate-glyph-variant (variant slot-name)
  "Validate VARIANT belonging to SLOT-NAME and return its glyph."
  (unless (and (consp variant)
               (car variant)
               (symbolp (car variant)))
    (error "Glyph slot `%s' has an invalid variant" slot-name))
  (let ((description
         (format "Glyph variant `%s' in slot `%s'"
                 (car variant) slot-name))
        (properties (cdr variant)))
    (tessera--ensure-plist-keys properties
                                tessera--glyph-variant-properties
                                description)
    (unless (plist-member properties :glyph)
      (error "%s has no :glyph property" description))
    (let ((glyph (plist-get properties :glyph)))
      (tessera--validate-glyph glyph description)
      glyph)))

(defun tessera--validate-glyph-slot (slot)
  "Validate glyph SLOT."
  (unless (tessera-glyph-slot-p slot)
    (error "Glyph slots must be Tessera glyph slots"))
  (let ((name (tessera-glyph-slot-name slot))
        (selector (tessera-glyph-slot-selector slot))
        (width (tessera-glyph-slot-width slot))
        (align (tessera-glyph-slot-align slot))
        (glyphs (tessera-glyph-slot-glyphs slot)))
    (unless (and name (symbolp name))
      (error "Glyph slot names must be non-nil symbols"))
    (unless (functionp selector)
      (error "Glyph slot `%s' has an invalid selector" name))
    (unless (and (integerp width) (> width 0))
      (error "Glyph slot `%s' has an invalid width" name))
    (unless (memq align '(left center right))
      (error "Glyph slot `%s' has an invalid alignment" name))
    (tessera--ensure-list glyphs (format "Glyphs in slot `%s'" name))
    (dolist (variant glyphs)
      (let* ((glyph (tessera--validate-glyph-variant variant name))
             (ascii (tessera-glyph-ascii glyph)))
        (when (> (string-width ascii) width)
          (error "Glyph variant `%s' exceeds slot `%s' width"
                 (car variant) name))))
    (tessera--ensure-unique (mapcar #'car glyphs)
                            (format "Glyphs in slot `%s'" name))))

(defun tessera--reference-name (reference kind)
  "Return the name in REFERENCE, or report an invalid KIND reference."
  (cond
   ((and reference (symbolp reference))
    reference)
   ((and (consp reference)
         (symbolp (car reference))
         (car reference))
    (car reference))
   (t
    (error "Invalid %s reference `%S'" kind reference))))

(defun tessera--validate-segment-reference (reference names)
  "Validate segment REFERENCE against registered NAMES."
  (let ((name (tessera--reference-name reference "segment")))
    (unless (memq name names)
      (error "Layout references unknown segment `%s'" name))
    (when (consp reference)
      (tessera--ensure-plist-keys
       (cdr reference)
       tessera--segment-properties
       (format "Segment reference `%s'" name))
      (let* ((properties (cdr reference))
             (grow (plist-get properties :grow))
             (minimum (plist-get properties :min-width))
             (maximum (plist-get properties :max-width))
             (truncate (plist-get properties :truncate))
             (priority (plist-get properties :priority))
             (optional (plist-get properties :optional))
             (point (plist-get properties :point)))
        (unless (booleanp grow)
          (error "Segment reference `%s' has invalid :grow" name))
        (unless (or (null minimum) (natnump minimum))
          (error "Segment reference `%s' has invalid :min-width"
                 name))
        (unless (or (null maximum) (natnump maximum))
          (error "Segment reference `%s' has invalid :max-width"
                 name))
        (when (and minimum maximum (> minimum maximum))
          (error
           "Segment reference `%s' has :min-width above :max-width"
           name))
        (unless (memq truncate '(nil head middle tail))
          (error "Segment reference `%s' has invalid :truncate" name))
        (unless (or (null priority) (integerp priority))
          (error "Segment reference `%s' has invalid :priority" name))
        (unless (booleanp optional)
          (error "Segment reference `%s' has invalid :optional"
                 name))
        (unless (booleanp point)
          (error "Segment reference `%s' has invalid :point"
                 name))))))

(defun tessera--validate-glyph-slot-reference
    (reference names description)
  "Validate glyph slot REFERENCE against NAMES for DESCRIPTION."
  (let ((name (tessera--reference-name reference "glyph slot")))
    (unless (memq name names)
      (error "%s references unknown glyph slot `%s'"
             description name))
    (when (consp reference)
      (tessera--ensure-plist-keys
       (cdr reference)
       tessera--glyph-slot-properties
       (format "Glyph slot reference `%s'" name))
      (dolist (property tessera--glyph-slot-properties)
        (unless (booleanp (plist-get (cdr reference) property))
          (error "Glyph slot reference `%s' has invalid %s"
                 name property))))))

(defun tessera--validate-layout
    (layout segment-names slot-names description)
  "Validate LAYOUT for SEGMENT-NAMES and SLOT-NAMES.
DESCRIPTION identifies the layout in errors."
  (unless (tessera-entry-layout-p layout)
    (error "%s must contain a Tessera entry layout" description))
  (unless (memq (tessera-entry-layout-glyph-slots-align layout)
                '(nil left right))
    (error "%s has invalid glyph slot alignment" description))
  (let ((width (tessera-entry-layout-leading-width layout)))
    (unless (or (null width) (natnump width) (functionp width))
      (error "%s has invalid leading width" description)))
  (when (or (and (tessera-entry-layout-main-glyph-slots layout)
                 (tessera-entry-layout-main-leading-segments layout))
            (and (tessera-entry-layout-extra-glyph-slots layout)
                 (tessera-entry-layout-extra-leading-segments
                  layout)))
    (error "%s mixes leading segments and glyph slots" description))
  (let ((slot-lists
         (list (tessera-entry-layout-main-glyph-slots layout)
               (tessera-entry-layout-extra-glyph-slots layout)))
        (segment-lists
         (list (tessera-entry-layout-main-left-segments layout)
               (tessera-entry-layout-main-right-segments layout)
               (tessera-entry-layout-extra-left-segments layout)
               (tessera-entry-layout-extra-right-segments layout)
               (tessera-entry-layout-main-leading-segments layout)
               (tessera-entry-layout-extra-leading-segments layout))))
    (dolist (slots slot-lists)
      (tessera--ensure-list slots description)
      (dolist (slot slots)
        (tessera--validate-glyph-slot-reference
         slot slot-names description)))
    (dolist (segments segment-lists)
      (tessera--ensure-list segments description)
      (dolist (segment segments)
        (if (eq (car-safe segment) :slots)
            (progn
              (tessera--ensure-list segment description)
              (unless (cdr segment)
                (error "%s contains an empty slot group" description))
              (dolist (slot (cdr segment))
                (tessera--validate-glyph-slot-reference
                 slot slot-names description)))
          (tessera--validate-segment-reference
           segment segment-names))))))

(defun tessera--validate-segments (segments)
  "Validate the SEGMENTS provider alist."
  (tessera--ensure-list segments "Segments")
  (dolist (segment segments)
    (unless (and (consp segment)
                 (car segment)
                 (symbolp (car segment))
                 (functionp (cdr segment)))
      (error "Invalid segment provider `%S'" segment)))
  (tessera--ensure-unique (mapcar #'car segments) "Segments"))

(defun tessera--validate-layouts
    (layouts segment-names slot-names)
  "Validate LAYOUTS against SEGMENT-NAMES and SLOT-NAMES."
  (tessera--ensure-list layouts "Layouts")
  (unless layouts
    (error "A backend must register at least one layout"))
  (dolist (entry layouts)
    (unless (and (consp entry)
                 (car entry)
                 (symbolp (car entry)))
      (error "Invalid layout entry `%S'" entry))
    (tessera--validate-layout
     (cdr entry)
     segment-names
     slot-names
     (format "Layout `%s'" (car entry))))
  (tessera--ensure-unique (mapcar #'car layouts) "Layouts"))

(cl-defun tessera-entry-register
    (backend &key context segments glyph-slots layouts thread-layout
             month-date month-unread-p month-glyph
             month-warning-segment month-goto month-entry-start)
  "Register or replace entry BACKEND.

CONTEXT is a function of an object, buffer, and window which returns
a `tessera-entry-context'.  SEGMENTS is an alist mapping segment IDs
to provider functions.  GLYPH-SLOTS is a list of
`tessera-glyph-slot' objects.  LAYOUTS is an alist mapping layout IDs
to `tessera-entry-layout' objects.  Optional THREAD-LAYOUT is a
`tessera-thread-layout' used when CONTEXT supplies thread membership.
MONTH-DATE, MONTH-UNREAD-P, MONTH-GLYPH,
MONTH-WARNING-SEGMENT, and MONTH-GOTO expose native dates, unread
state, status glyphs, the warning segment, and native positioning to
month grouping.  MONTH-GOTO returns non-nil after successful
positioning, or nil to fall back to the rendered entry's position.
Optional MONTH-ENTRY-START receives an entry context and line start,
returning the effective start position for month grouping.

The new definition is installed only after it has been validated.
Return BACKEND."
  (unless (and backend (symbolp backend))
    (error "Backend must be a non-nil symbol"))
  (unless (functionp context)
    (error "Backend `%s' has an invalid context function" backend))
  (dolist (callback
           (list month-date month-unread-p month-glyph
                 month-warning-segment month-goto month-entry-start))
    (unless (or (null callback) (functionp callback))
      (error "Backend `%s' has an invalid month callback" backend)))
  (tessera--validate-segments segments)
  (tessera--ensure-list glyph-slots "Glyph slots")
  (dolist (slot glyph-slots)
    (tessera--validate-glyph-slot slot))
  (let ((segment-names (mapcar #'car segments))
        (slot-names (mapcar #'tessera-glyph-slot-name glyph-slots)))
    (tessera--ensure-unique slot-names "Glyph slots")
    (tessera--validate-layouts layouts segment-names slot-names)
    (when thread-layout
      (unless (tessera-thread-layout-p thread-layout)
        (error "Invalid thread layout for `%s'" backend))
      (dolist (layout (list (tessera-thread-layout-head thread-layout)
                            (tessera-thread-layout-child
                             thread-layout)))
        (tessera--validate-layout
         layout segment-names slot-names "Thread layout")))
    (let ((definition
           (tessera--make-entry-backend
            :name backend
            :context context
            :segments segments
            :glyph-slots glyph-slots
            :layouts layouts
            :thread-layout thread-layout
            :month-date month-date
            :month-unread-p month-unread-p
            :month-glyph month-glyph
            :month-warning-segment month-warning-segment
            :month-goto month-goto
            :month-entry-start month-entry-start)))
      (puthash backend definition tessera--entry-backends)))
  backend)

(defun tessera--find-entry-backend (backend)
  "Return the registered definition for BACKEND."
  (or (gethash backend tessera--entry-backends)
      (error "Unknown Tessera entry backend `%s'" backend)))

(defun tessera--find-entry-layout (definition &optional context)
  "Return the layout for DEFINITION and optional CONTEXT."
  (let ((thread (and context (tessera-entry-context-thread context)))
        (layout (tessera--entry-backend-thread-layout definition)))
    (if (and thread layout)
        (if (tessera-thread-context-first thread)
            (tessera-thread-layout-head layout)
          (tessera-thread-layout-child layout))
      (or (cdr (assq tessera-entry-layout
                     (tessera--entry-backend-layouts definition)))
          (error "Backend `%s' has no layout `%s'"
                 (tessera--entry-backend-name definition)
                 tessera-entry-layout)))))

;;;; Thread contexts and prefixes

(defun tessera-thread-context-path (context)
  "Return CONTEXT's branch path in root-to-child order.
Built contexts share reversed paths.  Materialize the public list
only when requested, rather than copying every ancestor per row.
Treat the returned list as read-only; update this place with `setf'."
  (or (tessera-thread-context-forward-path context)
      (setf (tessera-thread-context-forward-path context)
            (reverse (tessera-thread-context-reverse-path context)))))

(gv-define-setter tessera-thread-context-path (value context)
  `(let ((node ,context)
         (path ,value))
     (setf (tessera-thread-context-forward-path node) path
           (tessera-thread-context-reverse-path node) (reverse path))
     path))

(defun tessera-thread-context-key (context)
  "Return the fields affecting CONTEXT's displayed row, or nil.
Counts affect the head only.  All ancestor branches affect the
displayed tree, including those outside the current window."
  (when context
    (let ((first (tessera-thread-context-first context)))
      (list first (tessera-thread-context-last context)
            (and first (tessera-thread-context-total context))
            (and first (tessera-thread-context-unread context))
            (tessera-thread-context-reverse-path context)))))

(defun tessera-thread-context-key-equal-p (left right &optional cache)
  "Return non-nil when thread keys LEFT and RIGHT describe equal rows.
CACHE, when non-nil, is an `eq' hash table shared by one refresh.
Reuse ancestor comparisons for shared paths.  Discard CACHE before
changing paths or starting another refresh."
  (cond
   ((eq left right) t)
   ((null cache) (equal left right))
   ((or (null left) (null right)) nil)
   (t
    (pcase-let ((`(,l-first ,l-last ,l-total ,l-unread ,old) left)
                (`(,r-first ,r-last ,r-total ,r-unread ,new) right))
      (when (and (eq l-first r-first)
                 (eq l-last r-last)
                 (eql l-total r-total)
                 (eql l-unread r-unread))
        (let ((same t)
              pending)
          (while (and same (not (eq old new)))
            (let ((known (gethash old cache)))
              (cond
               ((and known (eq new (car known)))
                (setq same (cdr known)
                      new old))
               ((and (consp old) (consp new)
                     (eq (car old) (car new)))
                (push (cons old new) pending)
                (setq old (cdr old)
                      new (cdr new)))
               (t (setq same nil)))))
          (dolist (pair pending)
            (puthash (car pair) (cons (cdr pair) same) cache))
          same))))))

(defun tessera-thread-build-contexts (entries)
  "Build shared thread contexts from ordered native ENTRIES.
Each entry is (ID PARENT UNREAD VISIBLE).  IDs are compared with
`equal'; PARENT is nil for a displayed root, or names an earlier
entry.  Backends determine parentage and visibility, including any
visible representative of folded messages.  Return a hash table
from IDs to contexts with counts, branch paths, and boundaries."
  (let ((contexts (make-hash-table :test #'equal))
        (last-child (make-hash-table :test #'equal))
        (totals (make-hash-table :test #'equal))
        (unreads (make-hash-table :test #'equal))
        (last-visible (make-hash-table :test #'equal))
        nodes)
    (dolist (entry entries)
      (pcase-let* ((`(,id ,parent-id ,unread ,visible) entry)
                   (parent (and parent-id
                                (gethash parent-id contexts)))
                   (root (if parent
                             (tessera-thread-context-root parent)
                           id)))
        (when (and parent-id (null parent))
          (error "Thread parent %S must precede child %S"
                 parent-id id))
        (let ((node (make-tessera-thread-context
                     :id id
                     :parent parent-id
                     :root root
                     :first (null parent))))
          (puthash id node contexts)
          (push node nodes))
        (cl-incf (gethash root totals 0))
        (when unread
          (cl-incf (gethash root unreads 0)))
        (when parent (puthash parent-id id last-child))
        (when visible (puthash root id last-visible))))
    (dolist (node (nreverse nodes))
      (let* ((id (tessera-thread-context-id node))
             (root (tessera-thread-context-root node))
             (parent-id (tessera-thread-context-parent node))
             (parent (and parent-id (gethash parent-id contexts))))
        (setf (tessera-thread-context-total node)
              (gethash root totals)
              (tessera-thread-context-unread node)
              (gethash root unreads 0)
              (tessera-thread-context-last node)
              (equal id (gethash root last-visible)))
        (when parent
          (setf (tessera-thread-context-reverse-path node)
                (cons (not (equal id (gethash parent-id last-child)))
                      (tessera-thread-context-reverse-path
                       parent))))))
    contexts))

(defun tessera-thread-count (context &optional face unread-face)
  "Return the unread/total count of the thread in CONTEXT.
Optional FACE and UNREAD-FACE override the read and unread faces."
  (when-let* ((thread (tessera-entry-context-thread context)))
    (propertize
     (format "%d/%d" (tessera-thread-context-unread thread)
             (tessera-thread-context-total thread))
     'face (if (> (tessera-thread-context-unread thread) 0)
               (or unread-face 'tessera-glyph-accent-face)
             (or face 'tessera-glyph-muted-face))
     'help-echo "Unread / total, including folded messages")))

(defun tessera--thread-tree-segment (context overflow-help)
  "Return CONTEXT's bounded thread branches with OVERFLOW-HELP."
  (let* ((window (tessera-entry-context-window context))
         ;; Bound hidden buffers by the selected window's width.
         (width (window-body-width window))
         (text (tessera-thread-prefix context width)))
    (when text
      (propertize text 'tessera--overflow-help overflow-help))))

(defun tessera--thread-overflow-help
    (node contact subject &optional parent-contact)
  "Format overflow hover help for thread NODE.
CONTACT and SUBJECT describe NODE; optional PARENT-CONTACT names its
parent."
  (let ((parent (tessera-thread-context-parent node))
        (subject (if (and (stringp subject)
                          (not (string-empty-p subject)))
                     subject
                   "(no subject)")))
    (format "%s\n%s\nDepth: %d\nReply to: %s"
            contact subject
            (length (tessera-thread-context-reverse-path node))
            (if (and parent parent-contact)
                (format "%s (#%s)" parent-contact parent)
              (or parent "Root")))))

(defun tessera--thread-leading-width
    (threads minimum face unread-face)
  "Measure THREADS' counts in FACE or UNREAD-FACE, at least MINIMUM.
Return frame columns, using this buffer's font remapping and window.
Measure each distinct count once per rebuild."
  (let ((context (make-tessera-entry-context
                  :buffer (current-buffer)
                  :window (get-buffer-window (current-buffer))))
        (seen (make-hash-table :test #'equal))
        (width minimum))
    (maphash
     (lambda (_id thread)
       (when (tessera-thread-context-first thread)
         (let* ((unread (tessera-thread-context-unread thread))
                (total (tessera-thread-context-total thread))
                (key (cons unread total)))
           (unless (gethash key seen)
             (puthash key t seen)
             (setq width
                   (max width
                        (tessera--entry-text-width
                         (propertize (format "%d/%d" unread total)
                                     'face (if (> unread 0)
                                               unread-face face))
                         context)))))))
     threads)
    width))

(defvar tessera--thread-prefix-paths
  (make-hash-table :test #'eq :weakness 'key)
  "Bounded forward paths cached by shared reverse path identity.
Values contain a path limit and its immutable forward prefix.")

(defun tessera--thread-prefix-path (tail limit)
  "Return at most LIMIT root-to-child branches from reverse TAIL.
Reuse cached ancestor prefixes without retaining dead contexts."
  (let ((cache tessera--thread-prefix-paths)
        (cursor tail)
        cached pending)
    (while (and cursor
                (not (and (setq cached (gethash cursor cache))
                          (= limit (car cached)))))
      (push (car cursor) pending)
      (setq cursor (cdr cursor)))
    (let* ((prefix (and cursor (cdr cached)))
           (remaining (- limit (length prefix)))
           (path (if (or (null pending) (<= remaining 0))
                     prefix
                   (append prefix (take remaining pending)))))
      (puthash tail (cons limit path) cache)
      path)))

(defun tessera-thread-prefix (context &optional width)
  "Return the configured tree prefix for native member CONTEXT.
Align each branch with its parent text using the segment gap.
WIDTH, when non-nil, bounds generation to cover that many window
columns, with extra branches for subsequent layout clipping.
Without WIDTH, preserve every ancestor column.  Spaces become
layout overlays; the context always retains its full ancestry."
  (unless (or (null width) (natnump width))
    (error "Thread prefix width must be a nonnegative integer"))
  (when-let* ((thread (tessera-entry-context-thread context))
              (tail (tessera-thread-context-reverse-path thread)))
    (let* ((indent (+ 2 tessera-entry-segment-gap))
           (unit (and width (tessera--entry-char-width context)))
           (vertical
            (when unit
              (tessera-glyph-render
               (tessera-glyph-resolve
                'vertical tessera--thread-glyph-defaults
                tessera-thread-glyphs)
               context)))
           (step
            (when unit
              (max 1
                   (min (tessera--entry-pixel-width
                         (make-string indent ?\s) context)
                        (tessera--entry-pixel-width
                         (concat vertical
                                 (make-string (1- indent) ?\s))
                         context)))))
           (path (if width
                     (tessera--thread-prefix-path
                      tail
                      (if unit
                          (+ 2 (ceiling (* width unit) step))
                        (+ 2 (ceiling width indent))))
                   (reverse tail)))
           (ancestors (butlast path))
           (branch
            (tessera-glyph-render
             (tessera-glyph-resolve
              (if (car (last path)) 'branch 'last)
              tessera--thread-glyph-defaults tessera-thread-glyphs)
             context))
           (vertical
            (or vertical
                (when (memq t ancestors)
                  (tessera-glyph-render
                   (tessera-glyph-resolve
                    'vertical tessera--thread-glyph-defaults
                    tessera-thread-glyphs)
                   context)))))
      (concat
       (mapconcat
        (lambda (continues)
          (concat
           (when continues vertical)
           (propertize
            (make-string (if continues (1- indent) indent) ?\s)
            'tessera--layout-space t)))
        ancestors "")
       branch))))

;;;; Rendering support

(defun tessera--make-entry-context
    (definition object window)
  "Build a context for OBJECT, DEFINITION, and WINDOW."
  (let* ((backend (tessera--entry-backend-name definition))
         (context
          (funcall (tessera--entry-backend-context definition)
                   object
                   (current-buffer)
                   window)))
    (unless (tessera-entry-context-p context)
      (error "Backend `%s' returned an invalid entry context"
             backend))
    (unless (eq (tessera-entry-context-backend context) backend)
      (error "Entry context names backend `%s', expected `%s'"
             (tessera-entry-context-backend context) backend))
    (when-let* ((_ tessera--month-enabled)
                (reader
                 (tessera--entry-backend-month-date definition)))
      (let* ((raw (condition-case nil
                      (funcall reader context)
                    (error nil)))
             (time (tessera--valid-time raw))
             (unread-reader
              (tessera--entry-backend-month-unread-p definition)))
        (setf (tessera-entry-context-month-time context) time
              (tessera-entry-context-month-undated context)
              (null time)
              (tessera-entry-context-month-unread context)
              (and unread-reader
                   (condition-case nil
                       (funcall unread-reader context)
                     (error nil))))))
    context))

(defun tessera--space (width)
  "Return a display space occupying WIDTH columns."
  (if (> width 0)
      (propertize " " 'display `(space :width ,width)
                  'tessera--layout-space t)
    ""))

(defun tessera--align-space (right-offset)
  "Return a display space aligned RIGHT-OFFSET from the right edge.
RIGHT-OFFSET is a column count or a one-element pixel count list."
  (propertize
   " " 'display `(space :align-to (- right ,right-offset))
   'tessera--layout-space t))

(defun tessera--add-default-property (string property value)
  "Add PROPERTY with VALUE where STRING does not already have it."
  (let ((position 0)
        (end (length string)))
    (while (< position end)
      (let ((next
             (next-single-property-change
              position property string end)))
        (unless (get-text-property position property string)
          (put-text-property position next property value string))
        (setq position next))))
  string)

(defun tessera--display-string-width (string)
  "Return STRING's column width, honoring `space' display specs."
  (let ((pos 0)
        (end (length string))
        (width 0))
    (while (< pos end)
      (let* ((next (next-single-property-change
                    pos 'display string end))
             (display (get-text-property pos 'display string))
             (spec (and (eq (car-safe display) 'space)
                        (plist-get (cdr display) :width))))
        (cl-incf width
                 (if (numberp spec)
                     spec
                   (string-width string pos next)))
        (setq pos next)))
    width))

(defun tessera--string-pixel-width (string &optional buffer)
  "Measure STRING in pixels with BUFFER's display properties.
BUFFER defaults to the current buffer.  Use the selected frame.
Keep measurement independent of line prefixes and line numbers."
  (if (string-empty-p string)
      0
    (let* ((source (or buffer (current-buffer)))
           (remapping (buffer-local-value
                       'face-remapping-alist source))
           (aliases (buffer-local-value
                     'char-property-alias-alist source))
           (properties (buffer-local-value
                        'default-text-properties source)))
      (with-current-buffer
          (get-buffer-create " *tessera-pixel-width*" t)
        (let ((face-remapping-alist remapping)
              (char-property-alias-alist aliases)
              (default-text-properties properties)
              (buffer-undo-list t)
              (inhibit-read-only t)
              (inhibit-modification-hooks t)
              (deactivate-mark nil))
          (unwind-protect
              (progn
                (insert string)
                (add-text-properties
                 (point-min) (point-max)
                 '(display-line-numbers-disable t
                                                line-prefix ""
                                                wrap-prefix ""))
                (car (buffer-text-pixel-size nil nil t)))
            (erase-buffer)))))))

(defun tessera--pixel-space (width)
  "Return a decorative space occupying WIDTH pixels."
  (if (> width 0)
      (propertize " " 'display `(space :width (,width))
                  'tessera--layout-space t)
    ""))

(defun tessera--entry-char-width (context)
  "Return graphical frame character width for CONTEXT, or nil."
  (when-let* ((window (and context
                           (tessera-entry-context-window context)))
              ((window-live-p window))
              (frame (window-frame window))
              ((display-graphic-p frame)))
    (frame-char-width frame)))

(defun tessera--entry-pixel-width (text context)
  "Measure TEXT in graphical CONTEXT, or return nil on a terminal."
  (let ((window (tessera-entry-context-window context)))
    (when (and (window-live-p window)
               (display-graphic-p (window-frame window)))
      (with-selected-frame (window-frame window)
        (tessera--string-pixel-width
         text (tessera-entry-context-buffer context))))))

(defun tessera--entry-text-width (text context)
  "Return TEXT's width in frame columns for CONTEXT."
  (if-let* ((pixels (tessera--entry-pixel-width text context)))
      (ceiling pixels (tessera--entry-char-width context))
    (string-width text)))

(defun tessera--combining-char-p (char)
  "Return non-nil when CHAR is a combining or zero-width character."
  (or (zerop (char-width char))
      (memq (get-char-code-property char 'general-category)
            '(Mn Me))))

(defun tessera--fit-ellipsis (text width measure &optional props)
  "Fit ellipsis TEXT within WIDTH using MEASURE and optional PROPS.
Trim TEXT from the right without splitting combining clusters.
Fall back to a period when nothing narrower fits, or to an empty
string if even a period exceeds WIDTH."
  (if (<= width 0)
      ""
    (let* ((base (if props
                     (apply #'propertize text props)
                   (copy-sequence text)))
           (end (length base))
           (ellipsis base))
      (while (and (> end 0) (> (funcall measure ellipsis) width))
        (setq end (1- end))
        (while (and (> end 0)
                    (tessera--combining-char-p (aref base end)))
          (setq end (1- end)))
        (setq ellipsis (substring base 0 end)))
      (if (not (string-empty-p ellipsis))
          ellipsis
        (let ((dot (if props (apply #'propertize "." props) ".")))
          (if (<= (funcall measure dot) width) dot ""))))))

(defun tessera--truncate-string (string width method)
  "Truncate STRING to WIDTH columns according to METHOD."
  (if (memq method '(head middle tail))
      (tessera--truncate-string-pixels
       string width #'string-width nil method)
    string))

(defun tessera--truncate-string-pixels
    (string width &optional measure ending method natural-width)
  "Truncate STRING to fit within WIDTH pixels.
MEASURE measures styled text, defaulting to pixel width.
ENDING, when non-nil, is a suffix inheriting the final retained
character's properties.  Keep at least one character in that case.
Otherwise use `tessera-entry-ellipsis' with STRING's first face.
METHOD is `head', `middle', or `tail' (the default).
ENDING is supported only with tail truncation.
NATURAL-WIDTH is STRING's already measured pixel width, if known."
  (setq measure (or measure #'tessera--string-pixel-width))
  (cond
   ((<= width 0) "")
   ((<= (or natural-width (funcall measure string)) width) string)
   (t
    (let* ((dynamic-ending
            (and ending (not (string-empty-p ending))))
           (len (length string))
           (limit (max 0 (1- len)))
           ellipsis ranges fitted)
      (cond
       (dynamic-ending
        (let ((start 0))
          ;; A smaller suffix font can make a longer prefix fit.
          ;; Search each constant-property span separately, starting
          ;; at the right, to retain the longest fitting prefix.
          (while (< start limit)
            (let ((end (next-property-change start string limit)))
              (push (cons start end) ranges)
              (setq start end)))))
       ((null ending)
        (let ((face
               (when (> len 0)
                 (get-text-property
                  (or (text-property-any
                       0 len 'tessera--month-original t string)
                      0)
                  'face string))))
          (setq ellipsis
                (tessera--fit-ellipsis
                 tessera-entry-ellipsis width measure
                 (and face (list 'face face)))
                fitted ellipsis
                ranges (unless (string-empty-p ellipsis)
                         (list (cons 0 limit))))))
       (t
        (setq ellipsis ""
              fitted ""
              ranges (list (cons 0 limit)))))
      (while ranges
        (let* ((range (pop ranges))
               (span-start (car range))
               (low span-start)
               (high (cdr range))
               (suffix (if dynamic-ending
                           (apply #'propertize ending
                                  (text-properties-at low string))
                         ellipsis))
               match)
          (while (< low high)
            (let* ((middle (/ (+ low high 1) 2))
                   (candidate
                    (pcase method
                      ('head
                       (let ((start (- len middle)))
                         (while (and (< start len)
                                     (tessera--combining-char-p
                                      (aref string start)))
                           (setq start (1+ start)))
                         (concat suffix (substring string start))))
                      ('middle
                       (let ((left (/ (1+ middle) 2))
                             (right (- len (/ middle 2))))
                         (while (and (> left 0) (< left len)
                                     (tessera--combining-char-p
                                      (aref string left)))
                           (setq left (1- left)))
                         (while (and (< right len)
                                     (tessera--combining-char-p
                                      (aref string right)))
                           (setq right (1+ right)))
                         (concat (substring string 0 left)
                                 suffix
                                 (substring string right))))
                      (_
                       (let ((end middle))
                         (while (and (> end 0) (< end len)
                                     (tessera--combining-char-p
                                      (aref string end)))
                           (setq end (1- end)))
                         (unless (and dynamic-ending
                                      (<= end span-start))
                           (concat (substring string 0 end)
                                   suffix)))))))
              (cond
               ((null candidate) (setq low middle))
               ((<= (funcall measure candidate) width)
                (setq low middle match candidate))
               (t (setq high (1- middle))))))
          (when match
            (setq fitted match ranges nil))))
      (or fitted "")))))

(defun tessera--prepare-hover (text)
  "Give each mouse-face span in TEXT a private face value.
Emacs joins adjacent mouse-face regions by identity.  Fresh values
keep elements separate after layout spaces move into overlays.
Unstyled spans, including ellipses, inherit neighboring hover faces
or use `tessera-entry-hover-face'.  Preserve neutral separators."
  (let ((position 0)
        (end (length text))
        previous faces)
    (while (< position end)
      (let ((next
             (min (next-single-property-change
                   position 'mouse-face text end)
                  (next-single-property-change
                   position 'tessera--layout-space text end))))
        (if (get-text-property position 'tessera--layout-space text)
            (setq previous nil
                  faces nil)
          (let* ((explicit
                  (get-text-property position 'mouse-face text))
                 (lookahead
                  (and (null explicit) (null previous) (< next end)
                       (not (get-text-property
                             next 'tessera--layout-space text))
                       (get-text-property next 'mouse-face text)))
                 (face
                  (or explicit
                      previous
                      (and lookahead
                           (not (eq lookahead 'default))
                           (not (equal lookahead '(:inherit nil)))
                           lookahead)
                      'tessera-entry-hover-face))
                 (neutral (or (eq face 'default)
                              (equal face '(:inherit nil))))
                 (private
                  (cond
                   ((eq face 'default) face)
                   (neutral (copy-tree face))
                   (t
                    (with-memoization (alist-get face faces)
                      (if (consp face)
                          (copy-tree face)
                        (list face)))))))
            (put-text-property
             position next 'mouse-face private text)
            (if neutral
                (setq previous nil
                      faces nil)
              (setq previous face))))
        (setq position next))))
  text)

;;;; Glyph rendering

(defvar tessera--glyph-interaction-properties
  '((:mouse-face . mouse-face)
    (:help-echo . help-echo)
    (:keymap . keymap)
    (:pointer . pointer)
    (:follow-link . follow-link))
  "Map glyph variant keys to text properties.")

(defun tessera--glyph-frame (context)
  "Return the frame used to render glyphs for CONTEXT."
  (let ((window (tessera-entry-context-window context)))
    (if (window-live-p window)
        (window-frame window)
      (selected-frame))))

(defun tessera--glyph-string-displayable-p (string frame)
  "Return non-nil when every character in STRING displays on FRAME."
  (with-selected-frame frame
    (cl-every #'char-displayable-p string)))

(defun tessera--unicode-glyph-text (glyph frame)
  "Return GLYPH's Unicode text when it can display on FRAME."
  (let ((text (tessera-glyph-unicode glyph)))
    (when (and text (display-graphic-p frame)
               (tessera--glyph-string-displayable-p text frame))
      text)))

(defun tessera--nerd-icons-available-p ()
  "Return non-nil when the optional Nerd Icons library is available."
  (cond
   ((featurep 'nerd-icons)
    (setq tessera--nerd-icons-availability 'available))
   ((eq tessera--nerd-icons-availability 'unavailable)
    nil)
   ((require 'nerd-icons nil t)
    (setq tessera--nerd-icons-availability 'available))
   (t
    (setq tessera--nerd-icons-availability 'unavailable)
    nil)))

(defun tessera--nerd-icons-glyph-text (glyph frame)
  "Return GLYPH's Nerd Icons text when it can display on FRAME."
  (when (and (tessera-glyph-nerd-icons glyph)
             (display-graphic-p frame)
             (tessera--nerd-icons-available-p))
    (let* ((descriptor (tessera-glyph-nerd-icons glyph))
           (function (plist-get descriptor :function))
           (name (plist-get descriptor :name)))
      (when (fboundp function)
        (condition-case nil
            (let ((text (funcall function name)))
              (when (and (tessera--glyph-string-p text)
                         (tessera--glyph-string-displayable-p
                          text frame))
                text))
          (error nil))))))

(defun tessera--glyph-text-for-frame (glyph frame)
  "Return the preferred representation of GLYPH for FRAME."
  (let ((ascii (tessera-glyph-ascii glyph)))
    (pcase tessera-glyph-style
      ('ascii ascii)
      ('unicode
       (or (tessera--unicode-glyph-text glyph frame)
           ascii))
      ('nerd-icons
       (or (tessera--nerd-icons-glyph-text glyph frame)
           (tessera--unicode-glyph-text glyph frame)
           ascii))
      (_
       (error "Unknown Tessera glyph style `%s'"
              tessera-glyph-style)))))

(defun tessera--glyph-color-face (glyph)
  "Return GLYPH's face under the current color preference."
  (cond
   ((eq tessera-glyph-color t) (tessera-glyph-face glyph))
   ((stringp tessera-glyph-color)
    `(:foreground ,tessera-glyph-color))))

(defun tessera--face-foreground-spec (face frame)
  "Return a foreground-only face spec for FACE on FRAME."
  (if (symbolp face)
      `(:foreground ,(face-attribute face :foreground frame 'default))
    face))

(defun tessera--apply-glyph-color (text glyph context)
  "Apply GLYPH color and metadata to TEXT in CONTEXT."
  (let* ((face (tessera--glyph-color-face glyph))
         (hover-face
          (and face
               (tessera--face-foreground-spec
                face (tessera--glyph-frame context)))))
    (put-text-property 0 (length text) 'tessera-glyph t text)
    (when face
      (add-face-text-property 0 (length text) face t text)
      (put-text-property 0 (length text) 'mouse-face
                         (list hover-face 'tessera-entry-hover-face)
                         text)))
  text)

(defun tessera--apply-glyph-interaction (text properties glyph)
  "Apply variant PROPERTIES for GLYPH to TEXT."
  (when properties
    (let ((color-face (tessera--glyph-color-face glyph)))
      (cl-loop for (keyword value) on properties by #'cddr
               for property = (alist-get
                               keyword
                               tessera--glyph-interaction-properties)
               when property do
               (when (and value (eq property 'mouse-face) color-face)
                 (setq value (list value color-face)))
               (put-text-property
                0 (length text) property value text))))
  text)

(defun tessera-glyph-render (glyph context &optional properties)
  "Render GLYPH for CONTEXT with optional interaction PROPERTIES.

PROPERTIES accepts the keys supported by registered glyph variants.
Color comes from GLYPH and `tessera-glyph-color'.  Hidden glyphs
render as an empty string."
  (tessera--validate-glyph glyph "Glyph")
  (unless (tessera-entry-context-p context)
    (error "Glyph context must be a Tessera entry context"))
  (tessera--ensure-plist-keys properties
                              tessera--glyph-variant-properties
                              "Glyph interaction properties")
  (when (plist-member properties :glyph)
    (error "Glyph interaction properties must not contain :glyph"))
  (tessera--render-glyph glyph context properties))

(defun tessera--render-glyph (glyph context properties)
  "Render validated GLYPH and interaction PROPERTIES in CONTEXT."
  (if (tessera-glyph-hidden glyph)
      ""
    (let ((text (copy-sequence
                 (tessera--glyph-text-for-frame
                  glyph (tessera--glyph-frame context)))))
      (tessera--apply-glyph-color text glyph context)
      (tessera--apply-glyph-interaction text properties glyph)
      (tessera--prepare-hover text))))

(defun tessera--glyph-slot-padding
    (slot content-width &optional target-width)
  "Return SLOT padding for CONTENT-WIDTH and optional TARGET-WIDTH."
  (let* ((width (or target-width (tessera-glyph-slot-width slot)))
         (remaining (max 0 (- width content-width)))
         (left
          (pcase (tessera-glyph-slot-align slot)
            ('left 0)
            ('center (/ remaining 2))
            ('right remaining))))
    (cons left (- remaining left))))

(defun tessera--fit-glyph-width (text width &optional buffer)
  "Fit TEXT within WIDTH pixels, returning its final pixel width.
Shrink only oversized glyphs, preserving their other properties.
TEXT must be a private rendered copy.  Use the selected frame and
BUFFER's display properties, or those of the current buffer."
  (let ((pixels (tessera--string-pixel-width text buffer)))
    ;; Font sizes are discrete, so a proportional step can round up.
    ;; Bound retries for fonts that cannot be scaled.
    (cl-loop repeat 16
             while (> pixels width)
             do (add-face-text-property
                 0 (length text)
                 (list :height (* 0.99 (/ (float width) pixels)))
                 nil text)
             (setq pixels (tessera--string-pixel-width text buffer)))
    (when (> pixels width)
      (error "Glyph cannot fit within %d pixels" width))
    pixels))

(defun tessera--render-glyph-slot (slot context &optional omit-empty)
  "Render glyph SLOT for CONTEXT at its fixed width.
Return nil when the selector returns nil and OMIT-EMPTY is non-nil."
  (let* ((variant-id
          (funcall (tessera-glyph-slot-selector slot) context))
         (variant
          (and variant-id
               (assq variant-id
                     (tessera-glyph-slot-glyphs slot)))))
    (cond
     ((or (null variant-id)
          (and variant
               (tessera-glyph-hidden
                (plist-get (cdr variant) :glyph))))
      (unless omit-empty
        (tessera--space (tessera-glyph-slot-width slot))))
     ((null variant)
      (display-warning
       'tessera
       (format "Glyph slot `%s' selected unknown variant `%s'"
               (tessera-glyph-slot-name slot) variant-id)
       :warning)
      (tessera--space (tessera-glyph-slot-width slot)))
     (t
      (let* ((properties (cdr variant))
             (glyph (plist-get properties :glyph))
             (text (tessera--render-glyph glyph context properties))
             (content-width (string-width text)))
        (when (> content-width
                 (tessera-glyph-slot-width slot))
          (error "Glyph variant `%s' exceeds slot `%s' width"
                 variant-id (tessera-glyph-slot-name slot)))
        (let* ((frame (tessera--glyph-frame context))
               (pixels (display-graphic-p frame))
               (padding
                (if pixels
                    (with-selected-frame frame
                      (let ((width
                             (* (tessera-glyph-slot-width slot)
                                (frame-char-width frame))))
                        (tessera--glyph-slot-padding
                         slot (tessera--fit-glyph-width
                               text width
                               (tessera-entry-context-buffer context))
                         width)))
                  (tessera--glyph-slot-padding slot content-width)))
               (space (if pixels #'tessera--pixel-space
                        #'tessera--space)))
          (concat (funcall space (car padding))
                  text
                  (funcall space (cdr padding)))))))))

(defun tessera--reserve-glyph-slot (slot rendered context)
  "Return a blank occupying RENDERED SLOT's display width in CONTEXT."
  (let ((frame (tessera--glyph-frame context)))
    (if (display-graphic-p frame)
        (with-selected-frame frame
          (tessera--pixel-space
           (tessera--string-pixel-width
            rendered (tessera-entry-context-buffer context))))
      (tessera--space (tessera-glyph-slot-width slot)))))

(defun tessera--render-glyph-slots
    (references definition context &optional align)
  "Render slot REFERENCES using DEFINITION and CONTEXT.
Return (TEXT . WIDTH), or nil if all references are omitted.
ALIGN packs visible icons at the `left' or `right' of the full area.
With nil ALIGN, empty optional slots are omitted and other slots
keep their individual positions.  Each selector runs once."
  (let (visible hidden (width 0))
    (dolist (reference references)
      (let* ((name (tessera--reference-name reference "glyph slot"))
             (slot
              (cl-find name
                       (tessera--entry-backend-glyph-slots definition)
                       :key #'tessera-glyph-slot-name))
             (props (cdr-safe reference))
             (text (tessera--render-glyph-slot
                    slot context
                    (and (null align) (plist-get props :optional)))))
        (when text
          (cl-incf width (tessera-glyph-slot-width slot))
          (when (plist-get props :reserve)
            (setq text (tessera--reserve-glyph-slot
                        slot text context)))
          (if (and align
                   (not (text-property-not-all
                         0 (length text)
                         'tessera-glyph nil text)))
              (push text hidden)
            (push text visible)))))
    (when (or visible hidden)
      (let* ((text (apply #'concat (nreverse visible)))
             (padding (apply #'concat (nreverse hidden)))
             ;; Preserve decorative strings and their pixel widths.
             (rendered (if (eq align 'right)
                           (concat padding text)
                         (concat text padding)))
             (unit (tessera--entry-char-width context)))
        (cons rendered
              (if unit
                  (ceiling
                   (tessera--entry-pixel-width rendered context)
                   unit)
                width))))))

(defun tessera--render-slot-group (references definition context)
  "Render inline slot REFERENCES from DEFINITION in CONTEXT."
  (when-let* ((area (tessera--render-glyph-slots
                     references definition context)))
    (let ((width (cdr area)))
      (tessera--make-rendered-segment
       :string (car area)
       :width width
       :target-width width
       :min-width width
       :max-width width
       :priority 0
       :visible t))))

;;;; Segment rendering

(defun tessera--month-warning-segment-p
    (definition context name)
  "Return non-nil when NAME carries CONTEXT's date warning.
DEFINITION supplies the backend warning selector."
  (when-let* ((selector
               (tessera--entry-backend-month-warning-segment
                definition)))
    (eq name
        (condition-case nil
            (funcall selector context)
          (error nil)))))

(defun tessera--month-warning-prefix (context)
  "Return the inert missing-date warning prefix for CONTEXT."
  (let* ((glyph
          (tessera-glyph-resolve
           'undated tessera--month-glyph-defaults
           tessera-month-glyphs))
         (text (tessera-glyph-render glyph context)))
    (unless (string-empty-p text)
      (remove-text-properties
       0 (length text)
       '(keymap nil follow-link nil pointer nil)
       text)
      (put-text-property
       0 (length text) 'mouse-face (list :inherit nil) text)
      (put-text-property 0 (length text) 'help-echo
                         "Missing or invalid date" text)
      (concat text (tessera--space 1)))))

(defun tessera--render-segment (reference definition context)
  "Render segment REFERENCE using DEFINITION and CONTEXT."
  (if (eq (car-safe reference) :slots)
      (tessera--render-slot-group (cdr reference) definition context)
    (let* ((name (tessera--reference-name reference "segment"))
           (provider
            (cdr (assq name
                       (tessera--entry-backend-segments definition))))
           (value (funcall provider context)))
      (unless (or (null value) (stringp value))
        (error "Segment provider `%s' returned `%S'" name value))
      (when (and value (string-match-p "[\n\r]" value))
        (error "Segment provider `%s' returned multiline text" name))
      (when value
        (setq value (copy-sequence value))
        (when-let* ((_ tessera--month-enabled)
                    (_ (tessera-entry-context-month-undated context))
                    (_ (tessera--month-warning-segment-p
                        definition context name))
                    (warning (tessera--month-warning-prefix context)))
          (unless (string-empty-p value)
            (put-text-property
             0 1 'tessera--month-original t value))
          (setq value (concat warning value)))
        (let* ((properties (cdr-safe reference))
               (maximum (plist-get properties :max-width))
               (truncate (plist-get properties :truncate)))
          (unless (or (string-empty-p value)
                      (and maximum truncate (zerop maximum)))
            (let* ((pixels (tessera--entry-pixel-width value context))
                   (width
                    (if pixels
                        (ceiling
                         pixels (tessera--entry-char-width context))
                      (string-width value))))
              (tessera--make-rendered-segment
               :string value
               :width width
               :pixel-width pixels
               :target-width (if (and maximum truncate)
                                 (min width maximum)
                               width)
               :grow (plist-get properties :grow)
               :min-width (or (plist-get properties :min-width) 0)
               :max-width maximum
               :truncate truncate
               :priority (or (plist-get properties :priority) 0)
               :optional (plist-get properties :optional)
               :point (plist-get properties :point)
               :visible t))))))))

(defun tessera--render-segments (references definition context)
  "Render REFERENCES using DEFINITION and CONTEXT."
  (delq nil
        (mapcar (lambda (reference)
                  (tessera--render-segment
                   reference definition context))
                references)))

(defun tessera--visible-segments (segments)
  "Return the visible members of SEGMENTS."
  (cl-remove-if-not #'tessera--rendered-segment-visible segments))

(defun tessera--segments-width (segments)
  "Return the allocated width of visible SEGMENTS."
  (let ((visible (tessera--visible-segments segments)))
    (+ (cl-loop for segment in visible
                sum (tessera--rendered-segment-target-width segment))
       (* tessera-entry-segment-gap
          (max 0 (1- (length visible)))))))

(defun tessera--single-line-width (left right slot-width)
  "Return the allocated line width for LEFT, RIGHT, and SLOT-WIDTH."
  (+ (* 2 tessera-safe-gap)
     tessera-entry-left-padding
     slot-width
     (if (and (> slot-width 0)
              (cl-some #'tessera--rendered-segment-visible left))
         tessera-entry-segment-gap
       0)
     (tessera--segments-width left)
     tessera-flex-gap-min-width
     (tessera--segments-width right)
     tessera-entry-right-padding))

(defun tessera--segments-by-priority
    (segments predicate &optional reverse)
  "Return SEGMENTS matching PREDICATE sorted by priority.
Order from low to high priority unless REVERSE is non-nil."
  (sort (cl-remove-if-not predicate segments)
        :key #'tessera--rendered-segment-priority
        :lessp #'< :reverse reverse))

(defun tessera--shrink-segments (segments overflow predicate)
  "Shrink SEGMENTS by up to OVERFLOW columns when PREDICATE allows it.
Return the number of columns still overflowing."
  (when (> overflow 0)
    (cl-loop for segment
             in (tessera--segments-by-priority segments predicate)
             while (> overflow 0)
             do
             (let* ((target
                     (tessera--rendered-segment-target-width segment))
                    (minimum (min target
                                  (tessera--rendered-segment-min-width
                                   segment)))
                    (reduction (min overflow (- target minimum))))
               (setf (tessera--rendered-segment-target-width segment)
                     (- target reduction))
               (cl-decf overflow reduction))))
  overflow)

(defun tessera--segment-desired-width (segment)
  "Return SEGMENT's unshrunk target width."
  (let ((natural (tessera--rendered-segment-width segment))
        (maximum (tessera--rendered-segment-max-width segment)))
    (if (and maximum (tessera--rendered-segment-truncate segment))
        (min natural maximum)
      natural)))

(defun tessera--grow-segments (segments spare-width)
  "Give visible growing SEGMENTS up to SPARE-WIDTH columns."
  (when (> spare-width 0)
    (cl-loop for segment in
             (tessera--segments-by-priority
              segments
              (lambda (candidate)
                (and (tessera--rendered-segment-visible candidate)
                     (tessera--rendered-segment-grow candidate)
                     (< (tessera--rendered-segment-target-width
                         candidate)
                        (tessera--segment-desired-width candidate))))
              t)
             while (> spare-width 0)
             do
             (let* ((target
                     (tessera--rendered-segment-target-width segment))
                    (desired (tessera--segment-desired-width segment))
                    (increase (min spare-width (- desired target))))
               (setf (tessera--rendered-segment-target-width segment)
                     (+ target increase))
               (cl-decf spare-width increase))))
  spare-width)

(defun tessera--allocate-segment-widths
    (left right slot-width available-width)
  "Fit LEFT and RIGHT segments beside SLOT-WIDTH in AVAILABLE-WIDTH."
  (let* ((segments (append left right))
         (used (tessera--single-line-width left right slot-width))
         (overflow (max 0 (- used available-width))))
    (when (> overflow 0)
      (cl-labels
          ((hide-empty ()
             (let (hid)
               (dolist (segment segments)
                 (when (and
                        (tessera--rendered-segment-visible segment)
                        (tessera--rendered-segment-truncate segment)
                        (> (tessera--rendered-segment-width segment)
                           0)
                        (zerop
                         (tessera--rendered-segment-target-width
                          segment)))
                   (setf (tessera--rendered-segment-visible segment)
                         nil)
                   (setq hid t)))
               (when hid
                 (setq overflow
                       (max 0
                            (- (tessera--single-line-width
                                left right slot-width)
                               available-width))))
               hid))
           (regrow ()
             (when (= overflow 0)
               (tessera--grow-segments
                segments
                (- available-width
                   (tessera--single-line-width
                    left right slot-width))))))
        (setq overflow
              (tessera--shrink-segments
               segments overflow
               (lambda (segment)
                 (and (tessera--rendered-segment-visible segment)
                      (tessera--rendered-segment-grow segment)
                      (tessera--rendered-segment-truncate segment)))))
        (when (> overflow 0)
          (cl-loop for segment in
                   (tessera--segments-by-priority
                    segments
                    (lambda (candidate)
                      (and (tessera--rendered-segment-visible
                            candidate)
                           (tessera--rendered-segment-optional
                            candidate))))
                   while (> overflow 0)
                   do (setf (tessera--rendered-segment-visible
                             segment)
                            nil)
                   (setq used (tessera--single-line-width
                               left right slot-width)
                         overflow (max 0 (- used available-width)))))
        (regrow)
        (let ((reclaimed (hide-empty)))
          (when (> overflow 0)
            (cl-loop for segment in
                     (tessera--segments-by-priority
                      segments
                      (lambda (candidate)
                        (and (tessera--rendered-segment-visible
                              candidate)
                             (tessera--rendered-segment-truncate
                              candidate))))
                     while (> overflow 0)
                     do (setq overflow
                              (tessera--shrink-segments
                               (list segment) overflow #'identity))
                     (when (hide-empty)
                       (setq reclaimed t))))
          (when reclaimed
            (regrow)))))))

(defun tessera--render-segment-group (segments &optional context)
  "Return visible SEGMENTS as one rendered string.
Graphical CONTEXT supplies pixel measurements for truncation."
  (let ((unit (tessera--entry-char-width context))
        parts)
    (dolist (segment (tessera--visible-segments segments))
      (let* ((method (tessera--rendered-segment-truncate segment))
             (raw (tessera--rendered-segment-string segment))
             (target (tessera--rendered-segment-target-width segment))
             (text
              (copy-sequence
               (cond
                ((and unit method
                      (< target
                         (tessera--rendered-segment-width segment)))
                 (tessera--truncate-string-pixels
                  raw (* unit target)
                  (lambda (value)
                    (tessera--entry-pixel-width value context))
                  nil method
                  (tessera--rendered-segment-pixel-width segment)))
                (unit raw)
                (method
                 (let ((truncated
                        (tessera--truncate-string
                         raw target method)))
                   (setf (tessera--rendered-segment-target-width
                          segment)
                         (tessera--display-string-width truncated))
                   truncated))
                (t raw)))))
        (if (string-empty-p text)
            (setf (tessera--rendered-segment-visible segment) nil)
          (when (tessera--rendered-segment-point segment)
            (let ((position
                   (or (text-property-any
                        0 (length text) 'tessera--month-original t
                        text)
                       0)))
              (put-text-property
               position (1+ position) 'tessera-entry-point t text)))
          (push (tessera--prepare-hover text) parts))))
    (mapconcat #'identity (nreverse parts)
               (tessera--space tessera-entry-segment-gap))))

(defun tessera--segment-group-pixel-width (segments text context)
  "Measure SEGMENTS' TEXT in CONTEXT, reusing natural pixel widths."
  (let* ((visible (tessera--visible-segments segments))
         (single (and (null (cdr visible)) (car visible))))
    (or (and single
             (or (not (tessera--rendered-segment-truncate single))
                 (>= (tessera--rendered-segment-target-width single)
                     (tessera--rendered-segment-width single)))
             (tessera--rendered-segment-pixel-width single))
        (tessera--entry-pixel-width text context))))

;;;; Entry rendering

(defun tessera--layout-has-extra-line-p (layout)
  "Return non-nil when LAYOUT defines an extra visual line."
  (or (tessera-entry-layout-extra-leading-segments layout)
      (tessera-entry-layout-extra-glyph-slots layout)
      (tessera-entry-layout-extra-left-segments layout)
      (tessera-entry-layout-extra-right-segments layout)))

(defun tessera--visual-line-break ()
  "Return a logical space displayed as a visual line break."
  (propertize " " 'display "\n"))

(defun tessera--month-undated-background (context)
  "Return the computed missing-date background for CONTEXT."
  (let* ((frame (tessera--glyph-frame context))
         (warning
          (face-attribute 'warning :foreground frame 'default))
         (background
          (face-attribute 'default :background frame 'default))
         (warning-rgb
          (and (stringp warning) (color-name-to-rgb warning frame)))
         (background-rgb
          (and (stringp background)
               (color-name-to-rgb background frame))))
    (when (and warning-rgb background-rgb)
      (pcase-let ((`(,r ,g ,b)
                   (cl-mapcar (lambda (fg bg)
                                (+ (* fg 0.15) (* bg 0.85)))
                              warning-rgb background-rgb)))
        (color-rgb-to-hex r g b 2)))))

(defun tessera--month-undated-faces (context)
  "Return missing-date faces for CONTEXT.
An explicitly customized background on
`tessera-month-undated-face' takes precedence over the computed
fallback."
  (let* ((frame (tessera--glyph-frame context))
         (background
          (face-attribute
           'tessera-month-undated-face :background frame nil))
         (fallback
          (and (eq background 'unspecified)
               (tessera--month-undated-background context))))
    (if fallback
        (list 'tessera-month-undated-face
              `(:background ,fallback :extend nil))
      'tessera-month-undated-face)))

(defun tessera--clip-thread-content (text width &optional context)
  "Clip thread TEXT on the right to WIDTH columns when necessary.
The tree provider supplies `tessera--overflow-help' for the ellipsis.
Retain original columns and move a hidden navigation anchor onto the
ellipsis.  Keep layout whitespace outside its mouse hover range.
Graphical CONTEXT supplies pixel measurements for clipping."
  (if-let* ((_ (not (string-empty-p text)))
            (help (get-text-property
                   0 'tessera--overflow-help text)))
      (let* ((unit (tessera--entry-char-width context))
             (measure (if unit
                          (lambda (value)
                            (tessera--entry-pixel-width
                             value context))
                        #'tessera--display-string-width))
             (columns (max 1 width))
             (limit (* (or unit 1) columns))
             (natural (funcall measure text)))
        (if (<= natural limit)
            text
          (let* ((props
                  (list 'face 'tessera-glyph-muted-face
                        'mouse-face (list 'tessera-entry-hover-face)
                        'help-echo help))
                 (ellipsis
                  (tessera--fit-ellipsis
                   tessera-entry-ellipsis columns #'string-width
                   (unless unit props)))
                 (ellipsis
                  (if unit
                      (tessera--fit-ellipsis
                       ellipsis limit measure props)
                    ellipsis))
                 (remaining (if (string-empty-p ellipsis)
                                limit
                              (- limit (funcall measure ellipsis))))
                 (prefix (if (string-empty-p ellipsis)
                             ""
                           (tessera--truncate-string-pixels
                            text remaining measure "" nil natural))))
            (when (and (tessera-entry-point text)
                       (not (tessera-entry-point prefix)))
              (when (string-empty-p ellipsis)
                (setq ellipsis
                      (propertize " " 'display '(space :width 0))))
              (put-text-property 0 (length ellipsis)
                                 'tessera-entry-point t ellipsis))
            (concat prefix
                    (funcall (if unit #'tessera--pixel-space
                               #'tessera--space)
                             (- remaining
                                (if (string-empty-p prefix)
                                    0
                                  (funcall measure prefix))))
                    ellipsis))))
    text))

(defun tessera--render-line
    (slot-references left-references right-references
                     definition context &optional glyph-align
                     leading-references leading-width)
  "Render one visual line from SLOT-REFERENCES and segment references.
LEFT-REFERENCES and RIGHT-REFERENCES name segments in DEFINITION.
CONTEXT supplies their entry data and target window.
GLYPH-ALIGN optionally packs prefix icons within their fixed area.
LEADING-REFERENCES replace those icons with segments.
LEADING-WIDTH supplies the shared minimum width of that area."
  (let* ((window (tessera-entry-context-window context))
         (body-width (and (window-live-p window)
                          (window-body-width window)))
         (unit (tessera--entry-char-width context))
         (leading (and leading-references
                       (tessera--render-segments
                        leading-references definition context)))
         (slot-area
          (if leading
              (cons (tessera--render-segment-group leading context)
                    (tessera--segments-width leading))
            (and slot-references
                 (tessera--render-glyph-slots
                  slot-references definition context glyph-align))))
         (minimum (if (functionp leading-width)
                      (funcall leading-width context)
                    (or leading-width 0)))
         (slot-width (max minimum (or (cdr slot-area) 0)))
         (leading-pixels
          (and leading
               (tessera--segment-group-pixel-width
                leading (car slot-area) context)))
         (padding
          (if (and leading-pixels unit)
              (tessera--pixel-space
               (- (* slot-width unit) leading-pixels))
            (tessera--space (- slot-width (or (cdr slot-area) 0)))))
         (slots (if (and (not leading) (eq glyph-align 'left))
                    (concat (car slot-area) padding)
                  (concat padding (car slot-area))))
         (left
          (tessera--render-segments
           left-references definition context))
         (right
          (tessera--render-segments
           right-references definition context)))
    (when body-width
      (tessera--allocate-segment-widths
       left right slot-width body-width))
    (let* ((left-string (tessera--render-segment-group left context))
           (right-string
            (tessera--render-segment-group right context))
           (slot-gap
            (if (and (> slot-width 0) (> (length left-string) 0))
                (tessera--space tessera-entry-segment-gap)
              ""))
           (margin (+ tessera-safe-gap
                      tessera-entry-right-padding))
           (right-offset
            (if unit
                ;; Fallback fonts need not occupy whole columns.
                (list (+ (* margin unit)
                         (tessera--segment-group-pixel-width
                          right right-string context)))
              (+ margin (tessera--segments-width right))))
           (left-string
            (if body-width
                (tessera--clip-thread-content
                 left-string
                 (- body-width
                    tessera-safe-gap tessera-entry-left-padding
                    slot-width (if (string-empty-p slot-gap) 0
                                 tessera-entry-segment-gap)
                    tessera-flex-gap-min-width
                    (if (consp right-offset)
                        (ceiling (car right-offset) unit)
                      right-offset))
                 context)
              left-string))
           (surface
            (concat
             (tessera--space tessera-entry-left-padding)
             slots
             slot-gap
             left-string
             (tessera--space tessera-flex-gap-min-width)
             (tessera--align-space right-offset)
             right-string)))
      (when (and tessera--month-enabled
                 (tessera-entry-context-month-undated context))
        (add-face-text-property
         0 (length surface)
         (tessera--month-undated-faces context) nil surface))
      ;; Right alignment already reserves right padding and safe gap.
      ;; A trailing after-string can wrap the native newline.
      (concat (tessera--space tessera-safe-gap) surface))))

(defun tessera--render-single-line (layout definition context)
  "Render single-line LAYOUT using DEFINITION and CONTEXT."
  (tessera--render-line
   (tessera-entry-layout-main-glyph-slots layout)
   (tessera-entry-layout-main-left-segments layout)
   (tessera-entry-layout-main-right-segments layout)
   definition context
   (tessera-entry-layout-glyph-slots-align layout)
   (tessera-entry-layout-main-leading-segments layout)
   (tessera-entry-layout-leading-width layout)))

(defun tessera--render-two-line (layout definition context)
  "Render two-line LAYOUT using DEFINITION and CONTEXT."
  (let ((main (concat
               (tessera--render-single-line layout definition context)
               (tessera--visual-line-break)))
        (thread (and (tessera--entry-backend-thread-layout definition)
                     (tessera-entry-context-thread context))))
    ;; A thread heading belongs to the group, not its first message.
    (when (and thread (tessera-thread-context-first thread))
      (put-text-property 0 (length main)
                         'tessera--thread-heading t main))
    (concat
     main
     (tessera--render-line
      (tessera-entry-layout-extra-glyph-slots layout)
      (tessera-entry-layout-extra-left-segments layout)
      (tessera-entry-layout-extra-right-segments layout)
      definition context
      (tessera-entry-layout-glyph-slots-align layout)
      (tessera-entry-layout-extra-leading-segments layout)
      (tessera-entry-layout-leading-width layout)))))

(defun tessera--render-entry-lines (layout definition context)
  "Render the visual lines of LAYOUT using DEFINITION and CONTEXT."
  (if (tessera--layout-has-extra-line-p layout)
      (tessera--render-two-line layout definition context)
    (tessera--render-single-line layout definition context)))

(defvar tessera--inert-keymap (make-sparse-keymap)
  "Empty keymap blocking underlying buffer text-property keymaps.")

(defun tessera--inert-layout-string (string)
  "Copy decorative STRING without changing its appearance on hover.
An empty face blocks hover inherited from the underlying buffer.
An empty keymap and `ignore' `follow-link' block keymaps and link
clicks inherited from the underlying buffer.
Keep each face span separate: Emacs paints an entire mouse-face
span using the face of the character under the pointer."
  (let* ((text (tessera--add-default-property
                (copy-sequence string) 'face 'default))
         (position 0)
         (end (length text)))
    (add-text-properties
     0 end
     (list 'keymap tessera--inert-keymap
           'follow-link #'ignore)
     text)
    (while (< position end)
      (let ((next
             (next-single-property-change position 'face text end)))
        (put-text-property position next 'mouse-face
                           (list :inherit nil) text)
        (setq position next)))
    text))

(defun tessera--padding-string (height)
  "Return display-only vertical padding of HEIGHT normal lines."
  (when (> height 0)
    (tessera--inert-layout-string
     (propertize " \n" 'face `((:height ,height) default)
                 'line-height t))))

(defun tessera--entry-content (rendered &optional prefix)
  "Extract RENDERED content and layout after native PREFIX."
  ;; Keep the padding's buffer position outside every content hover
  ;; span.  A before-string containing a newline can otherwise enter
  ;; the first element's mouse-face rectangle, despite its own face.
  ;; A zero-width display keeps this anchor on the content's visual
  ;; line; making it invisible breaks backward visual-line motion.
  (let* ((prefix (tessera--inert-layout-string
                  (if (string-empty-p (or prefix "")) " " prefix)))
         (prefix-length (length prefix))
         (position 0)
         (length (length rendered))
         (content-parts (list prefix))
         (content-length prefix-length)
         (top (tessera--padding-string tessera-entry-top-padding))
         (pending (and top (list top)))
         placements)
    (put-text-property 0 prefix-length 'display
                       '(space :width 0) prefix)
    (while (< position length)
      (let* ((space (get-text-property
                     position 'tessera--layout-space rendered))
             (end (next-single-property-change
                   position 'tessera--layout-space rendered length))
             (part (substring rendered position end)))
        (if space
            (push part pending)
          (when pending
            ;; Leading decoration precedes native control text too.
            ;; Otherwise its newline leaves a hidden visual row.
            (push (list (if (= content-length prefix-length)
                            0
                          content-length)
                        'before-string
                        (apply #'concat (nreverse pending)))
                  placements)
            (setq pending nil))
          (push part content-parts)
          (cl-incf content-length (length part)))
        (setq position end)))
    (when pending
      (let ((text (apply #'concat (nreverse pending))))
        (push (if (= content-length prefix-length)
                  (list 0 'before-string text)
                (list (1- content-length) 'after-string text))
              placements)))
    (let ((content (apply #'concat (nreverse content-parts))))
      (put-text-property
       0 1 'tessera--entry-layout
       (list (nreverse placements) tessera-entry-bottom-padding)
       content)
      content)))

(defun tessera-entry-render
    (backend object &optional window prefix)
  "Render OBJECT registered for BACKEND in WINDOW.

The result contains one logical line of content and layout metadata.
After inserting it and the native terminating newline, call
`tessera-entry-apply-layout' to display padding and alignment.
WINDOW defaults to a window displaying the current buffer.
PREFIX is optional non-displaying native text placed before content;
it does not participate in width allocation.  It also anchors layout
outside content hover ranges.  Without PREFIX, use one zero-width
space for that anchor."
  (when (and window (not (window-live-p window)))
    (error "Cannot render an entry for a dead window"))
  (let* ((definition (tessera--find-entry-backend backend))
         (target-window (or window
                            (get-buffer-window (current-buffer))))
         (context
          (tessera--make-entry-context
           definition object target-window))
         (layout (tessera--find-entry-layout definition context))
         (thread (and (tessera--entry-backend-thread-layout
                       definition)
                      (tessera-entry-context-thread context)))
         (tessera-entry-top-padding
          (if thread
              (if (tessera-thread-context-first thread)
                  tessera-thread-outer-top-padding
                tessera-thread-inner-top-padding)
            tessera-entry-top-padding))
         (tessera-entry-bottom-padding
          (if thread
              (if (tessera-thread-context-last thread)
                  tessera-thread-outer-bottom-padding
                tessera-thread-inner-bottom-padding)
            tessera-entry-bottom-padding)))
    (let ((entry
           (tessera--entry-content
            (tessera--render-entry-lines layout definition context)
            prefix)))
      (put-text-property 0 (length entry)
                         'tessera-entry-context context entry)
      entry)))

;;;; Entry layout overlays

(defvar-local tessera--current-entry nil
  "Current entry's boundary markers, layout, and saved decorations.")

(defun tessera-entry-clear-layout (&optional start end)
  "Remove Tessera layout overlays between START and END.
Omitted bounds select the whole accessible buffer."
  (when (and tessera--current-entry
             (< (or start (point-min))
                (nth 1 tessera--current-entry))
             (> (or end (point-max))
                (nth 0 tessera--current-entry)))
    (tessera-entry-clear-current))
  (remove-overlays start end 'tessera-entry-overlay t))

(defun tessera-entry-layout-applied-p (start)
  "Return non-nil if START's current layout is still attached."
  (let ((layout (get-text-property start 'tessera--entry-layout))
        (overlay (get-text-property start 'tessera--layout-overlay)))
    (and (overlayp overlay) (overlay-buffer overlay)
         (eq layout (overlay-get overlay 'tessera--entry-layout)))))

(defun tessera-entry-apply-layout (start end)
  "Attach rendered entry layout to buffer content from START to END.
END excludes the client's terminating newline, which must already
exist when bottom padding is requested.  Reapplying replaces only
Tessera overlays within this entry.  Native content properties stay
on buffer text, and all decorative spaces live in overlay strings."
  (let* ((layout (get-text-property start 'tessera--entry-layout))
         (bottom (cadr layout))
         (terminator (eq (char-after end) ?\n))
         (limit (if terminator (1+ end) end))
         anchor)
    (when (and bottom (> bottom 0) (not terminator))
      (error "Entry bottom padding needs a terminating newline"))
    (tessera-entry-clear-layout start limit)
    (dolist (placement (car layout))
      (pcase-let* ((`(,offset ,property ,string) placement)
                   (position (+ start offset))
                   (overlay (make-overlay position (1+ position))))
        (unless anchor (setq anchor overlay))
        (overlay-put overlay 'tessera-entry-overlay t)
        (overlay-put overlay 'evaporate t)
        ;; Place entry decoration after native boundary headings.
        (overlay-put overlay 'priority 1)
        (overlay-put
         overlay property
         (tessera--inert-layout-string string))))
    (when (and bottom (> bottom 0))
      (let ((overlay (make-overlay start limit)))
        (unless anchor (setq anchor overlay))
        (overlay-put overlay 'tessera-entry-overlay t)
        (overlay-put overlay 'evaporate t)
        (overlay-put overlay 'after-string
                     (tessera--padding-string bottom))))
    (when anchor
      (overlay-put anchor 'tessera--entry-layout layout)
      (with-silent-modifications
        (put-text-property start (1+ start)
                           'tessera--layout-overlay anchor)))))

;;;; Month grouping

(cl-defstruct (tessera--month-entry
               (:constructor make-tessera--month-entry
                             (&key start (row-start start)
                                   end context)))
  "Record one rendered native entry and its buffer bounds."
  start row-start end context)

(cl-defstruct tessera--month-unit
  "Record one entry or native thread used for month assignment."
  entries key unread total)

(cl-defstruct tessera--month-group
  "Record one contiguous month run in the current buffer."
  key time entries start end unread total)

(defvar-local tessera--month-folds nil
  "Fold states keyed by (YEAR MONTH) in the current buffer.")

(defvar-local tessera--month-groups nil
  "Month groups produced by the most recent synchronization.")

(defvar-local tessera--month-entry-index nil
  "Map rendered line starts to entries in the current month groups.")

(defvar-local tessera--month-overlays nil
  "Overlays owned by month grouping in the current buffer.")

(defvar-local tessera--month-visible-entries []
  "Ordered vector of entries outside folded months.")

(defvar-local tessera--month-windows nil
  "Windows and dimensions used for the installed month headings.")

(defvar-local tessera--month-heading-appearance nil
  "Appearance settings used for the installed month headings.")

(defvar-local tessera--month-order-warning nil
  "Non-nil after warning about incompatible month order.")

(defvar tessera--month-invisibility 'tessera-month-hidden
  "Invisibility symbol used for folded month bodies.")

(defvar-local tessera--month-invisibility-installed nil
  "Non-nil when Tessera added its month invisibility symbol.
Set to `was-t' when `buffer-invisibility-spec' was t beforehand.")

(defvar tessera--month-navigation nil
  "Dynamically non-nil while native month-aware navigation runs.")

(defvar-keymap tessera--month-header-map
  :doc "Mouse-only keymap installed on month heading surfaces."
  "<down-mouse-1>" #'tessera--month-mouse-toggle
  "<mouse-1>" #'tessera--month-mouse-toggle)

;;;; Month display ownership

(defun tessera--month-any-folded-p (&optional buffer)
  "Return non-nil when BUFFER has any folded month group."
  (with-current-buffer (or buffer (current-buffer))
    (and tessera--month-enabled tessera--month-groups
         tessera--month-folds
         (cl-some
          (lambda (group)
            (gethash (tessera--month-group-key group)
                     tessera--month-folds))
          tessera--month-groups))))

(defun tessera--month-overlaps-current-entry-p (start end)
  "Return non-nil when START..END overlaps the current entry."
  (when-let* ((entry tessera--current-entry)
              (entry-start (marker-position (nth 0 entry)))
              (entry-end (marker-position (nth 1 entry))))
    (and (< entry-start end) (< start entry-end))))

(defun tessera--month-clear-display (&optional keep-entries)
  "Remove month overlays and restore decorations they suppressed.
KEEP-ENTRIES retains cached groups, positions and their index."
  (dolist (overlay tessera--month-overlays)
    (let ((clear-current
           (and (overlay-buffer overlay)
                (eq (overlay-get overlay 'tessera-month-overlay)
                    'fold)
                (tessera--month-overlaps-current-entry-p
                 (overlay-start overlay) (overlay-end overlay)))))
      (dolist (saved (overlay-get overlay 'tessera-month-suppressed))
        (pcase-let ((`(,other ,property ,value) saved))
          (when (and (overlay-buffer other)
                     (null (overlay-get other property)))
            (overlay-put other property value)
            (when (tessera--month-overlaps-current-entry-p
                   (overlay-start other) (overlay-end other))
              (setq clear-current t)))))
      (when clear-current
        (tessera-entry-clear-current))
      (delete-overlay overlay)))
  (setq tessera--month-overlays nil)
  (remove-hook 'window-size-change-functions
               #'tessera--month-window-change t)
  (remove-hook 'post-command-hook
               #'tessera--month-window-change t)
  (setq tessera--month-windows nil
        tessera--month-heading-appearance nil)
  (when tessera--month-invisibility-installed
    (when (listp buffer-invisibility-spec)
      (remove-from-invisibility-spec tessera--month-invisibility)
      (when (and (eq tessera--month-invisibility-installed 'was-t)
                 (equal buffer-invisibility-spec '(t)))
        (setq-local buffer-invisibility-spec t)))
    (setq tessera--month-invisibility-installed nil))
  (unless keep-entries
    (setq tessera--month-groups nil
          tessera--month-entry-index nil
          tessera--month-visible-entries [])))

(defun tessera-month-clear (&optional preserve-state)
  "Remove month display from the current buffer.
Clear remembered fold state unless PRESERVE-STATE is non-nil."
  (tessera--month-clear-display)
  (unless preserve-state
    (setq tessera--month-folds nil
          tessera--month-order-warning nil))
  (setq tessera--month-enabled nil
        tessera--month-thread-date nil))

(defun tessera-month-configure (enabled thread-date)
  "Configure current buffer month grouping.
ENABLED controls grouping and warnings.  THREAD-DATE is `latest'
or `root'.  Existing fold state is retained when grouping is only
temporarily disabled."
  (unless (tessera--month-thread-date-p thread-date)
    (error "Invalid month thread date policy: %S" thread-date))
  (setq tessera--month-enabled enabled
        tessera--month-thread-date thread-date)
  (if enabled
      (tessera-month-sync)
    (tessera--month-clear-display)))

;;;; Month entries and group construction

(defun tessera--month-scan-entries ()
  "Return rendered entries in current buffer order."
  (let ((min-start (point-min))
        entries)
    (save-excursion
      (goto-char (point-min))
      (while (< (point) (point-max))
        (let ((start (point))
              (end (pos-eol)))
          (when-let* ((pos (text-property-not-all
                            start end 'tessera-entry-context nil))
                      (context (get-text-property
                                pos 'tessera-entry-context)))
            (let* ((definition
                    (gethash (tessera-entry-context-backend context)
                             tessera--entry-backends))
                   (entry-start
                    (and definition
                         (tessera--entry-backend-month-entry-start
                          definition)))
                   (custom
                    (and entry-start
                         (save-excursion
                           (funcall entry-start context start))))
                   (effective
                    (if (and (integerp custom)
                             (<= min-start custom start))
                        custom
                      start))
                   (entry-end (min (point-max) (1+ end))))
              (push (make-tessera--month-entry
                     :start effective
                     :row-start start
                     :end entry-end
                     :context context)
                    entries)
              (setq min-start entry-end))))
        (forward-line 1)))
    (nreverse entries)))

(defun tessera--month-entry-thread-id (entry)
  "Return ENTRY's native thread ID, or nil."
  (when-let* ((thread
               (tessera-entry-context-thread
                (tessera--month-entry-context entry))))
    (tessera-thread-context-root thread)))

(defun tessera--month-key (time)
  "Return the local (YEAR MONTH) key for TIME."
  (when time
    (let ((decoded (decode-time time)))
      (list (decoded-time-year decoded)
            (decoded-time-month decoded)))))

(defun tessera--month-latest-time (entries)
  "Return the newest valid date among ENTRIES."
  (let (latest)
    (dolist (entry entries)
      (when-let* ((time
                   (tessera-entry-context-month-time
                    (tessera--month-entry-context entry))))
        (when (or (null latest) (time-less-p latest time))
          (setq latest time))))
    latest))

(defun tessera--month-assignment-time (entries)
  "Return the configured assignment date for unit ENTRIES.
Include native members hidden by a folded thread, so folding does not
change the unit's month."
  (if (eq tessera--month-thread-date 'root)
      (tessera-entry-context-month-time
       (tessera--month-entry-context (car entries)))
    (tessera--month-latest-time entries)))

(defun tessera--month-unit-counts (entries)
  "Return (UNREAD TOTAL) for unit ENTRIES."
  (let* ((context
          (tessera--month-entry-context (car entries)))
         (thread (tessera-entry-context-thread context)))
    (if thread
        (list (tessera-thread-context-unread thread)
              (tessera-thread-context-total thread))
      (list (if (tessera-entry-context-month-unread context)
                1 0)
            1))))

(defun tessera--month-make-unit (entries)
  "Return a month unit containing ENTRIES."
  (pcase-let* ((time (tessera--month-assignment-time entries))
               (`(,unread ,total)
                (tessera--month-unit-counts entries)))
    (make-tessera--month-unit
     :entries entries
     :key (tessera--month-key time)
     :unread unread
     :total total)))

(defun tessera--month-build-units (entries)
  "Return native thread-aware month units for ENTRIES."
  (let (units current current-id)
    (dolist (entry entries)
      (let ((id (tessera--month-entry-thread-id entry)))
        (if (and current id (equal id current-id))
            (push entry current)
          (when current
            (push (tessera--month-make-unit
                   (nreverse current))
                  units))
          (setq current (list entry)
                current-id id))))
    (when current
      (push (tessera--month-make-unit
             (nreverse current))
            units))
    (nreverse units)))

(defun tessera--month-absorb-undated (units)
  "Assign undated UNITS to an adjacent dated month.
Prefer the preceding valid month.  Leading undated units use the
first following valid month.  Return non-nil when any date exists."
  (let (previous leading)
    (dolist (unit units)
      (if-let* ((key (tessera--month-unit-key unit)))
          (progn
            (when leading
              (dolist (early leading)
                (setf (tessera--month-unit-key early) key))
              (setq leading nil))
            (setq previous key))
        (if previous
            (setf (tessera--month-unit-key unit) previous)
          (push unit leading))))
    (and previous t)))

(defun tessera--month-compatible-order-p (units)
  "Return non-nil when every month in UNITS is contiguous."
  (let ((seen (make-hash-table :test #'equal))
        previous)
    (cl-loop for unit in units
             for key = (tessera--month-unit-key unit)
             unless (equal key previous) do
             (when (gethash key seen)
               (cl-return nil))
             (puthash key t seen)
             (setq previous key)
             finally return t)))

(defun tessera--month-build-groups (units)
  "Combine adjacent UNITS into month groups."
  (let (groups current key)
    (dolist (unit units)
      (let ((unit-key (tessera--month-unit-key unit)))
        (unless (equal unit-key key)
          (when current (push current groups))
          (setq key unit-key
                current
                (make-tessera--month-group
                 :key key
                 :time (encode-time (list 0 0 0 1
                                          (cadr key) (car key)))
                 :entries nil
                 :unread 0
                 :total 0)))
        (dolist (entry (tessera--month-unit-entries unit))
          (push entry (tessera--month-group-entries current)))
        (cl-incf (tessera--month-group-unread current)
                 (tessera--month-unit-unread unit))
        (cl-incf (tessera--month-group-total current)
                 (tessera--month-unit-total unit))))
    (when current (push current groups))
    (setq groups (nreverse groups))
    (dolist (group groups)
      (let* ((reversed (tessera--month-group-entries group))
             (last-entry (car reversed))
             (entries (nreverse reversed)))
        (setf (tessera--month-group-entries group) entries
              (tessera--month-group-start group)
              (tessera--month-entry-start (car entries))
              (tessera--month-group-end group)
              (tessera--month-entry-end last-entry))))
    groups))

(defun tessera--month-update-entry (start rendered)
  "Update cached month data at START from RENDERED when safe.
Return non-nil only for the same non-threaded entry with unchanged
bounds and date.  Redisplay the retained groups after insertion."
  (when-let* ((group (tessera--month-group-at start))
              (entry (and tessera--month-entry-index
                          (gethash start tessera--month-entry-index)))
              (old (tessera--month-entry-context entry))
              (new (get-text-property
                    0 'tessera-entry-context rendered)))
    (when (and (= (+ start (length rendered) 1)
                  (tessera--month-entry-end entry))
               (eq (tessera-entry-context-object old)
                   (tessera-entry-context-object new))
               (not (tessera-entry-context-thread old))
               (not (tessera-entry-context-thread new))
               (equal (tessera-entry-context-month-time old)
                      (tessera-entry-context-month-time new)))
      (cl-incf (tessera--month-group-unread group)
               (- (if (tessera-entry-context-month-unread new) 1 0)
                  (if (tessera-entry-context-month-unread old) 1 0)))
      (setf (tessera--month-entry-context entry) new)
      t)))

(defun tessera--month-prune-folds (groups)
  "Retain fold states only for current GROUPS."
  (let ((old tessera--month-folds)
        (fresh (make-hash-table :test #'equal)))
    (when old
      (dolist (group groups)
        (let ((key (tessera--month-group-key group)))
          (when (gethash key old)
            (puthash key t fresh)))))
    (setq tessera--month-folds fresh)))

(defun tessera--month-group-contains-p (group position)
  "Return non-nil when month GROUP spans POSITION."
  (and (<= (tessera--month-group-start group) position)
       (< position (tessera--month-group-end group))))

(defun tessera--month-group-at (&optional position groups)
  "Return month group in GROUPS containing POSITION or point."
  (let ((position (or position (point))))
    (cl-find-if
     (lambda (group)
       (tessera--month-group-contains-p group position))
     (or groups tessera--month-groups))))

(defun tessera--month-normalize-folds (groups)
  "Ensure at least one of GROUPS is expanded."
  (when (and groups
             (cl-every
              (lambda (group)
                (gethash (tessera--month-group-key group)
                         tessera--month-folds))
              groups))
    (let ((group (or (tessera--month-group-at (point) groups)
                     (car groups))))
      (puthash (tessera--month-group-key group) nil
               tessera--month-folds))))

;;;; Month heading rendering

(defun tessera--month-count-string (group &optional window)
  "Return collapsed count text for GROUP in optional WINDOW."
  (let* ((entry (car (tessera--month-group-entries group)))
         (context (copy-tessera-entry-context
                   (tessera--month-entry-context entry)))
         (definition (tessera--find-entry-backend
                      (tessera-entry-context-backend context)))
         (provider
          (tessera--entry-backend-month-glyph definition)))
    (when provider
      (when window
        (setf (tessera-entry-context-window context) window))
      (let* ((unread (tessera--month-group-unread group))
             (read (- (tessera--month-group-total group) unread)))
        (mapconcat
         (pcase-lambda (`(,kind . ,count))
           (let* ((glyph (condition-case nil
                             (funcall provider kind context)
                           (error nil)))
                  (icon (if (tessera-glyph-p glyph)
                            (tessera-glyph-render glyph context)
                          "")))
             (concat icon (unless (string-empty-p icon) " ")
                     (number-to-string count))))
         `((unread . ,unread) (read . ,read))
         (tessera--space tessera-month-count-gap))))))

(defun tessera--month-style-text (text face)
  "Return a copy of TEXT styled with month FACE.
Keep existing glyph faces ahead of FACE and the base month face."
  (let ((styled (copy-sequence text)))
    (add-face-text-property
     0 (length styled) face t styled)
    (add-face-text-property
     0 (length styled) 'tessera-month-face t styled)
    styled))

(defun tessera--month-compose-header
    (group collapsed width unit pixelwise &optional window)
  "Compose GROUP's heading within WIDTH display units.
COLLAPSED controls statistics.  UNIT is one column in display
units.  When PIXELWISE is non-nil, WIDTH and UNIT are pixels.
WINDOW, when non-nil, supplies the display context for count glyphs."
  (let* ((title
          (tessera--month-style-text
           (format-time-string
            tessera-month-format
            (tessera--month-group-time group))
           'tessera-month-title-face))
         (statistics
          (and collapsed
               (tessera--month-count-string group window)))
         (statistics
          (and statistics
               (tessera--month-style-text
                statistics 'tessera-month-statistics-face)))
         (measure (if pixelwise
                      #'tessera--string-pixel-width
                    #'tessera--display-string-width))
         (space (if pixelwise
                    #'tessera--pixel-space
                  #'tessera--space))
         (safe-gap
          (min (* tessera-safe-gap unit) (/ width 2)))
         (inner-width (max 0 (- width (* 2 safe-gap))))
         (left-padding
          (min (* tessera-month-left-padding unit) inner-width))
         (right-padding
          (min (* tessera-month-right-padding unit)
               (- inner-width left-padding)))
         (fixed (+ left-padding right-padding))
         (flex-width (* tessera-flex-gap-min-width unit))
         (statistics-width
          (and statistics (funcall measure statistics)))
         (show-statistics
          (and statistics-width
               (>= inner-width
                   (+ fixed unit flex-width statistics-width))))
         (title-width
          (max 0
               (- inner-width fixed
                  (if show-statistics
                      (+ flex-width statistics-width)
                    0))))
         (title
          (if pixelwise
              (tessera--truncate-string-pixels title title-width)
            (tessera--truncate-string title title-width 'tail)))
         (fill
          (max 0
               (- inner-width fixed (funcall measure title)
                  (if show-statistics statistics-width 0))))
         (surface
          (concat
           (funcall space left-padding)
           title
           (funcall space fill)
           (and show-statistics statistics)
           (funcall space right-padding)))
         (help (if collapsed
                   "Click to expand this month"
                 "Click to collapse this month")))
    (tessera--add-default-property
     surface 'face 'tessera-month-face)
    (add-text-properties
     0 (length surface)
     (list 'keymap tessera--month-header-map
           'mouse-face 'tessera-month-hover-face
           'follow-link [mouse-1]
           'pointer 'hand
           'help-echo help
           'tessera-month-key (tessera--month-group-key group))
     surface)
    (concat
     (or (tessera--padding-string tessera-month-top-padding) "")
     (tessera--inert-layout-string
      (funcall space safe-gap))
     surface
     (tessera--inert-layout-string
      (concat (funcall space safe-gap) "\n"))
     (or (tessera--padding-string
          tessera-month-bottom-padding)
         ""))))

(defun tessera--month-header-string (group collapsed window)
  "Return GROUP's heading in COLLAPSED state for WINDOW.
Use a default width when WINDOW is nil and the buffer is hidden."
  (let* ((buffer (current-buffer))
         (frame (and window (window-frame window)))
         (pixelwise (and frame (display-graphic-p frame)))
         (width (if window
                    (window-body-width window pixelwise)
                  80))
         (unit (if pixelwise (frame-char-width frame) 1)))
    (if pixelwise
        (with-selected-frame frame
          (with-current-buffer buffer
            (tessera--month-compose-header
             group collapsed width unit t window)))
      (tessera--month-compose-header
       group collapsed width unit nil window))))

;;;; Month folds and display synchronization

(defun tessera--month-suppress-overlay-strings (start end fold)
  "Hide decorative overlay strings between START and END.
Remember them on FOLD for exact restoration."
  ;; Restore styled strings before a fold suppresses them.  A
  ;; later highlight move cannot restore a suppressed property.
  (when (tessera--month-overlaps-current-entry-p start end)
    (tessera-entry-clear-current))
  (let (saved)
    (dolist (overlay (overlays-in start end))
      (unless (overlay-get overlay 'tessera-month-overlay)
        (dolist (property '(before-string after-string))
          (when-let* ((value (overlay-get overlay property)))
            (push (list overlay property value) saved)
            (overlay-put overlay property nil)))))
    (overlay-put fold 'tessera-month-suppressed saved)))

(defun tessera--month-open-isearch (overlay)
  "Permanently expand the month hidden by OVERLAY for Isearch."
  (when-let* ((key (overlay-get overlay 'tessera-month-key)))
    (puthash key nil tessera--month-folds)
    (tessera--month-redisplay)))

(defun tessera--month-visible-position (start end)
  "Return the first non-invisible position in [START, END), or nil."
  (while (and (< start end) (invisible-p start))
    (setq start (next-single-char-property-change
                 start 'invisible nil end)))
  (when (< start end) start))

(defun tessera--month-group-anchor (group)
  "Return GROUP's first position visible to redisplay, or nil."
  (tessera--month-visible-position
   (tessera--month-group-start group)
   (tessera--month-group-end group)))

(defun tessera--month-install-fold (group)
  "Install a folding overlay for collapsed GROUP."
  (let ((key (tessera--month-group-key group)))
    (when (gethash key tessera--month-folds)
      (let* ((start (tessera--month-group-start group))
             (end (tessera--month-group-end group))
             (fold (make-overlay start end nil nil t)))
        (push fold tessera--month-overlays)
        (overlay-put fold 'tessera-month-overlay 'fold)
        (overlay-put fold 'tessera-month-key key)
        (overlay-put fold 'invisible tessera--month-invisibility)
        (overlay-put fold 'isearch-open-invisible
                     #'tessera--month-open-isearch)
        (overlay-put fold 'isearch-open-invisible-temporary
                     #'ignore)
        (tessera--month-suppress-overlay-strings start end fold)))))

(defun tessera--month-install-headings (groups window)
  "Install heading surfaces for GROUPS in WINDOW."
  (let ((surfaces (make-hash-table :test #'eql))
        (anchor (point-max))
        (next-start (point-max)))
    ;; A reverse pass shares the next visible anchor across folds.
    ;; Prepending headings retains their native buffer order.
    (dolist (group (reverse groups))
      (when-let* ((after (tessera--month-visible-position
                          (tessera--month-group-end group)
                          next-start)))
        (setq anchor after))
      (let* ((key (tessera--month-group-key group))
             (collapsed (gethash key tessera--month-folds))
             (item (tessera--month-header-string
                    group collapsed window)))
        (unless collapsed
          (when-let* ((visible (tessera--month-group-anchor group)))
            (setq anchor visible)))
        (push item (gethash anchor surfaces)))
      (setq next-start (tessera--month-group-start group)))
    (maphash
     (lambda (position items)
       (let ((header (make-overlay position position nil nil t)))
         (push header tessera--month-overlays)
         (overlay-put header 'tessera-month-overlay 'header)
         (overlay-put header 'window window)
         ;; Entry layout overlays use priority 1 so that their
         ;; padding follows boundary headings at the same anchor.
         (overlay-put header 'priority 0)
         (overlay-put header 'before-string (apply #'concat items))))
     surfaces)))

(defun tessera--month-window-state ()
  "Return the current heading windows and their display dimensions."
  (mapcar
   (lambda (window)
     (list window (window-body-width window t)
           (window-body-width window)
           (frame-char-width (window-frame window))))
   (get-buffer-window-list (current-buffer) nil t)))

(defun tessera--month-heading-appearance (&optional copy)
  "Return options affecting only month heading presentation.
Deep-copy `face-remapping-alist' only when COPY is non-nil."
  (nconc (mapcar #'symbol-value tessera--month-heading-options)
         (list (if copy (copy-tree face-remapping-alist)
                 face-remapping-alist))))

(defun tessera--month-refresh-headings (&optional windows)
  "Redraw headings without rebuilding entries or native folds.
Reuse precomputed WINDOWS when supplied."
  (save-restriction
    (widen)
    (setq tessera--month-overlays
          (cl-delete-if
           (lambda (overlay)
             (when (eq (overlay-get overlay 'tessera-month-overlay)
                       'header)
               (delete-overlay overlay)
               t))
           tessera--month-overlays)
          tessera--month-windows
          (or windows (tessera--month-window-state))
          tessera--month-heading-appearance
          (tessera--month-heading-appearance t))
    (dolist (state (or tessera--month-windows '(nil)))
      (tessera--month-install-headings tessera--month-groups
                                       (car state)))))

(defun tessera--month-window-change (&optional _window)
  "Redraw headings after window or heading appearance changes."
  (when tessera--month-groups
    (let ((windows (tessera--month-window-state)))
      (when (or (not (equal tessera--month-windows windows))
                (not (equal tessera--month-heading-appearance
                            (tessera--month-heading-appearance))))
        (tessera--month-refresh-headings windows)))))

(defun tessera--month-display-groups (groups &optional reuse-visible)
  "Display GROUPS and cache the entries outside folded months.
REUSE-VISIBLE retains visible positions when only counts changed."
  (setq tessera--month-groups groups)
  (let ((index (or tessera--month-entry-index
                   (make-hash-table :test #'eql)))
        visible)
    (dolist (group groups)
      (unless tessera--month-entry-index
        (dolist (entry (tessera--month-group-entries group))
          (puthash (tessera--month-entry-row-start entry)
                   entry index)))
      (if (gethash (tessera--month-group-key group)
                   tessera--month-folds)
          (tessera--month-install-fold group)
        (unless reuse-visible
          (dolist (entry (tessera--month-group-entries group))
            (push entry visible)))))
    (setq tessera--month-entry-index index)
    (unless reuse-visible
      (setq tessera--month-visible-entries
            (vconcat (nreverse visible)))))
  (when groups
    (unless (and (listp buffer-invisibility-spec)
                 (or (memq tessera--month-invisibility
                           buffer-invisibility-spec)
                     (assq tessera--month-invisibility
                           buffer-invisibility-spec)))
      (setq tessera--month-invisibility-installed
            (if (eq buffer-invisibility-spec t) 'was-t t))
      (add-to-invisibility-spec tessera--month-invisibility))
    (tessera--month-refresh-headings)
    (add-hook 'window-size-change-functions
              #'tessera--month-window-change nil t)
    (add-hook 'post-command-hook
              #'tessera--month-window-change t t)))

(defun tessera--month-redisplay (&optional reuse-visible)
  "Apply fold state to the already synchronized month groups.
REUSE-VISIBLE retains visible positions when fold states did not
change, as during an update to read counts only."
  (save-restriction
    (widen)
    (tessera--month-clear-display t)
    (tessera--month-display-groups
     tessera--month-groups reuse-visible)))

(defun tessera-month-sync ()
  "Rebuild month headings and folds for the whole current buffer.
Preserve any narrowing while including records outside it."
  (interactive)
  (save-restriction
    (widen)
    (tessera--month-clear-display)
    (when tessera--month-enabled
      (let* ((entries (tessera--month-scan-entries))
             (units (tessera--month-build-units entries))
             (dated (tessera--month-absorb-undated units))
             (compatible (or (not dated)
                             (tessera--month-compatible-order-p
                              units)))
             (groups (and dated compatible
                          (tessera--month-build-groups units))))
        (tessera--month-prune-folds groups)
        (if compatible
            (progn
              (setq tessera--month-order-warning nil)
              (tessera--month-normalize-folds groups)
              (tessera--month-display-groups groups))
          (unless tessera--month-order-warning
            (setq tessera--month-order-warning t)
            (message
             (concat "Tessera month grouping disabled: "
                     "months are not contiguous"))))))))

;;;; Month navigation and interaction

(defun tessera--month-event-key (event)
  "Return the month key stored under mouse EVENT."
  (when-let* ((position (event-start event))
              (string-position (posn-string position)))
    (get-text-property
     (cdr string-position) 'tessera-month-key
     (car string-position))))

(defun tessera--month-entry-accessible-position (entry)
  "Return the first accessible visible position in ENTRY, or nil."
  (tessera--month-visible-position
   (max (point-min) (tessera--month-entry-row-start entry))
   (min (point-max) (tessera--month-entry-end entry))))

(defun tessera--month-group-accessible-p (group)
  "Return non-nil when GROUP has an entry in the accessible region."
  (cl-some #'tessera--month-entry-accessible-position
           (tessera--month-group-entries group)))

(defun tessera--month-expanded-count ()
  "Return the number of accessible, expanded month groups."
  (cl-count-if
   (lambda (group)
     (and (not (gethash (tessera--month-group-key group)
                        tessera--month-folds))
          (tessera--month-group-accessible-p group)))
   tessera--month-groups))

(defun tessera--month-neighbor-entry (group)
  "Return a destination entry outside collapsing GROUP."
  (let ((cursor tessera--month-groups)
        before after)
    (while (and cursor (not (eq (car cursor) group)))
      (push (pop cursor) before))
    (setq after (cdr cursor))
    (cl-labels
        ((pick (candidate from-end)
           (unless (gethash (tessera--month-group-key candidate)
                            tessera--month-folds)
             (cl-find-if #'tessera--month-entry-accessible-position
                         (tessera--month-group-entries candidate)
                         :from-end from-end))))
      (or (cl-loop for candidate in after
                   thereis (pick candidate nil))
          (cl-loop for candidate in before
                   thereis (pick candidate t))))))

(defun tessera--month-goto-entry (entry)
  "Move to ENTRY through its backend when possible."
  (let* ((context (tessera--month-entry-context entry))
         (definition
          (tessera--find-entry-backend
           (tessera-entry-context-backend context)))
         (positioner
          (tessera--entry-backend-month-goto definition)))
    (unless (and positioner (funcall positioner context))
      (goto-char (or (tessera--month-entry-accessible-position entry)
                     (tessera--month-entry-row-start entry)))
      (when-let* ((preferred (tessera-entry-point))
                  ((not (invisible-p preferred))))
        (goto-char preferred)))))

(defun tessera--month-toggle (key)
  "Toggle the month identified by KEY."
  (when-let* ((group
               (cl-find key tessera--month-groups
                        :key #'tessera--month-group-key
                        :test #'equal)))
    (let* ((collapsed (gethash key tessera--month-folds))
           (highlighted tessera--current-entry)
           (selected-start
            (and collapsed
                 (or (tessera--current-entry-start) (pos-bol))))
           (contains-point
            (tessera--month-group-contains-p group (point)))
           (destination
            (and (not collapsed) contains-point
                 (tessera--month-neighbor-entry group))))
      (if (and (not collapsed)
               (or (and contains-point (not destination))
                   (and (tessera--month-group-accessible-p group)
                        (<= (tessera--month-expanded-count) 1))))
          (message "At least one month must remain expanded")
        (puthash key (not collapsed) tessera--month-folds)
        (tessera--month-redisplay)
        (cond
         (destination
          (tessera--month-goto-entry destination))
         ((and selected-start
               (<= (point-min) selected-start (1- (point-max))))
          (goto-char selected-start)
          (if-let* ((preferred (tessera-entry-point))
                    ((not (invisible-p preferred))))
              (goto-char preferred)
            (when-let* ((visible (tessera--month-visible-position
                                  selected-start
                                  (min (point-max) (1+ (pos-eol))))))
              (goto-char visible)))))
        (when (and highlighted (not tessera--current-entry))
          (tessera-entry-highlight-current))))))

(defun tessera--month-click-release-p (window)
  "Return non-nil after a Mouse-1 click release in WINDOW.
Let Emacs distinguish clicks from drags, including repeated clicks."
  (let ((track-mouse t)
        event)
    (while (mouse-movement-p (setq event (read-event))))
    (let* ((modifiers (event-modifiers event))
           (release (and (eq (event-basic-type event) 'mouse-1)
                         (not (memq 'down modifiers)))))
      (unless release
        (push (cons t event) unread-command-events))
      (and release
           (not (memq 'drag modifiers))
           (eq (posn-window (event-start event)) window)))))

(defun tessera--month-mouse-toggle (event)
  "Toggle the month heading activated by mouse EVENT."
  (interactive "e")
  (let* ((position (event-start event))
         (window (posn-window position))
         (modifiers (event-modifiers event))
         (key (tessera--month-event-key event)))
    (when (and (eq (event-basic-type event) 'mouse-1)
               (window-live-p window)
               key
               (if (memq 'down modifiers)
                   (tessera--month-click-release-p window)
                 (not (memq 'drag modifiers))))
      (with-selected-window window
        (deactivate-mark t)
        (setq deactivate-mark t)
        (tessera--month-toggle key)))))

(defun tessera-month-reveal-point ()
  "Expand a folded month when point enters it by another command."
  (unless tessera--month-navigation
    (when-let* ((group (tessera--month-group-at))
                (key (tessera--month-group-key group))
                ((gethash key tessera--month-folds)))
      (puthash key nil tessera--month-folds)
      (tessera--month-redisplay))))

(defun tessera-month-entry-visible-p (position)
  "Return non-nil when the entry at POSITION is month-visible."
  (not (cl-some
        (lambda (overlay)
          (eq (overlay-get overlay 'tessera-month-overlay) 'fold))
        (overlays-at position))))

(defun tessera--month-visible-entry-position (direction count)
  "Return the position COUNT visible entries in DIRECTION away.
DIRECTION is 1 or -1.  Outside a visible entry, the nearest entry in
DIRECTION counts as the first step.  Return nil when the requested
target lies beyond the accessible buffer boundary."
  (let* ((entries tessera--month-visible-entries)
         (low 0)
         (high (length entries))
         current)
    (while (< low high)
      (let* ((middle (/ (+ low high) 2))
             (entry (aref entries middle)))
        (cond
         ((< (point) (tessera--month-entry-start entry))
          (setq high middle))
         ((>= (point) (tessera--month-entry-end entry))
          (setq low (1+ middle)))
         (t (setq current middle high low)))))
    (let* ((origin (or current (if (> direction 0) (1- low) low)))
           (target (+ origin (* direction count))))
      (when (and (<= 0 target) (< target (length entries)))
        (tessera--month-entry-accessible-position
         (aref entries target))))))

;;;; Entry navigation

(defun tessera--navigation-frames
    (buffer &optional related-buffers)
  "Return frames navigation may affect for BUFFER.
RELATED-BUFFERS names native view or control buffers used by the
same navigation command.  Keep the selected frame last so restoring
other frames cannot overwrite its selected window's point."
  (let ((selected (selected-frame))
        frames)
    (dolist (current (cons buffer related-buffers))
      (when (buffer-live-p current)
        (dolist (window (get-buffer-window-list current nil t))
          (let ((frame (window-frame window)))
            (unless (eq frame selected)
              (push frame frames))))))
    (nconc (delete-dups frames) (list selected))))

(defun tessera--navigation-save-restriction ()
  "Return markers for the current buffer restriction.
Return nil when the current buffer is not narrowed."
  (when (buffer-narrowed-p)
    (cons (copy-marker (point-min))
          (copy-marker (point-max)))))

(defun tessera--navigation-restore-restriction (restriction)
  "Restore the current buffer's saved RESTRICTION."
  (widen)
  (when restriction
    (narrow-to-region (car restriction) (cdr restriction))))

(defun tessera--navigation-release-restriction (restriction)
  "Release markers held by navigation RESTRICTION."
  (when restriction
    (set-marker (car restriction) nil)
    (set-marker (cdr restriction) nil)))

(cl-defstruct tessera--navigation-snapshot
  "Saved state for rolling back a failed native navigation command."
  current-buffer buffer point mark active deactivate ring restriction
  related-states selected-frame configurations)

(defun tessera--navigation-save
    (&optional buffer related-buffers)
  "Save navigation state for BUFFER or the current buffer.
The snapshot records the current buffer, point and narrowing in
BUFFER and RELATED-BUFFERS, and the complete window configuration of
the selected frame and frames displaying those buffers.  It also
records BUFFER's local mark state and mark ring.  Release the
snapshot with `tessera--navigation-release'."
  (let* ((caller (current-buffer))
         (buffer (or buffer caller))
         (selected-frame (selected-frame))
         (frames (tessera--navigation-frames buffer related-buffers))
         (configurations
          (with-temp-buffer
            (mapcar
             (lambda (frame)
               (cons frame (current-window-configuration frame)))
             frames))))
    (with-current-buffer buffer
      (make-tessera--navigation-snapshot
       :current-buffer caller
       :buffer buffer
       :point (copy-marker (point))
       :mark (copy-marker (mark-marker))
       :active mark-active
       :deactivate deactivate-mark
       :ring (mapcar #'copy-marker mark-ring)
       :restriction (tessera--navigation-save-restriction)
       :related-states
       (cl-loop for current
                in (cl-remove-duplicates related-buffers :test #'eq)
                when (and (buffer-live-p current)
                          (not (eq current buffer)))
                collect
                (with-current-buffer current
                  (list current
                        (copy-marker (point))
                        (tessera--navigation-save-restriction))))
       :selected-frame selected-frame
       :configurations configurations))))

(defun tessera--navigation-restore (snapshot)
  "Restore point and window configurations from SNAPSHOT."
  (let ((caller
         (tessera--navigation-snapshot-current-buffer snapshot))
        (buffer (tessera--navigation-snapshot-buffer snapshot))
        (point (tessera--navigation-snapshot-point snapshot))
        (mark (tessera--navigation-snapshot-mark snapshot))
        (related (tessera--navigation-snapshot-related-states
                  snapshot))
        (selected-frame
         (tessera--navigation-snapshot-selected-frame snapshot)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (tessera--navigation-restore-restriction
         (tessera--navigation-snapshot-restriction snapshot))
        (set-marker (mark-marker) (marker-position mark) buffer)
        (setq mark-active
              (tessera--navigation-snapshot-active snapshot)
              deactivate-mark
              (tessera--navigation-snapshot-deactivate snapshot))
        (dolist (marker mark-ring)
          (when (markerp marker)
            (set-marker marker nil)))
        (setq mark-ring
              (mapcar #'copy-marker
                      (tessera--navigation-snapshot-ring snapshot)))))
    (pcase-dolist (`(,current ,_point ,current-restriction) related)
      (when (buffer-live-p current)
        (with-current-buffer current
          (tessera--navigation-restore-restriction
           current-restriction))))
    (when (frame-live-p selected-frame)
      (select-frame selected-frame 'norecord))
    (pcase-dolist (`(,frame . ,configuration)
                   (tessera--navigation-snapshot-configurations
                    snapshot))
      (when (frame-live-p frame)
        (set-window-configuration configuration t)))
    (when (buffer-live-p caller)
      (set-buffer caller))
    (when (and (buffer-live-p buffer) (marker-position point))
      (with-current-buffer buffer
        (goto-char point)))
    (pcase-dolist (`(,current ,marker ,_restriction) related)
      (when (and (buffer-live-p current)
                 (marker-position marker))
        (with-current-buffer current
          (goto-char marker))))))

(defun tessera--navigation-release (snapshot)
  "Release all markers held by navigation SNAPSHOT."
  (set-marker (tessera--navigation-snapshot-point snapshot) nil)
  (set-marker (tessera--navigation-snapshot-mark snapshot) nil)
  (dolist (marker (tessera--navigation-snapshot-ring snapshot))
    (set-marker marker nil))
  (tessera--navigation-release-restriction
   (tessera--navigation-snapshot-restriction snapshot))
  (pcase-dolist (`(,_current ,marker ,current-restriction)
                 (tessera--navigation-snapshot-related-states
                  snapshot))
    (set-marker marker nil)
    (tessera--navigation-release-restriction current-restriction)))

(defun tessera--navigation-call
    (buffer function arguments target-p
            &optional commit related-buffers)
  "Call navigation FUNCTION with ARGUMENTS for BUFFER.
TARGET-P receives the native result and returns non-nil when a real
target was selected.  On success, call COMMIT with that result when
non-nil.  Otherwise restore point, narrowing, mark, and the saved
window configurations.
Also roll back on any nonlocal exit from FUNCTION, TARGET-P, or
COMMIT, without replacing that exit if restoration fails.
RELATED-BUFFERS identifies other native buffers whose point,
narrowing, and displayed frames need restoration."
  (let ((snapshot
         (tessera--navigation-save buffer related-buffers))
        (restore-needed t)
        result)
    (unwind-protect
        (progn
          (setq result (apply function arguments))
          (if (funcall target-p result)
              (progn
                (when commit (funcall commit result))
                (setq restore-needed nil))
            (tessera--navigation-restore snapshot)
            (setq restore-needed nil))
          result)
      (unwind-protect
          (when restore-needed
            (condition-case nil
                (tessera--navigation-restore snapshot)
              ((error quit) nil)))
        (tessera--navigation-release snapshot)))))

(defun tessera-entry-point (&optional string)
  "Return the preferred navigation position in STRING or this line.
Return nil when no displayed segment specifies `:point t'."
  (text-property-any
   (if string 0 (pos-bol))
   (if string (length string) (pos-eol))
   'tessera-entry-point t string))

(cl-defstruct tessera--saved-position
  "Saved entry-relative position and identity across redraws."
  origin offset anchor identity end)

(cl-defstruct tessera--positions-snapshot
  "Saved point, mark, window points, and narrowing across redraws."
  identity point window mark active deactivate windows bounds)

(defun tessera-entry-save-positions (&optional identity)
  "Save point, mark, window points and narrowing before a redraw.
IDENTITY, when non-nil, identifies entries across full-buffer
replacement.  It may be a text-property symbol read at each line
start, or a function called with a line-start position before
`point-max' and returning an entry identity (compared with `equal'),
or nil.  Otherwise each entry's line start must survive.
Call `tessera-entry-restore-positions' even if redrawing fails."
  (let ((bounds (when (buffer-narrowed-p)
                  (list (point-min) (point-max))))
        (reader (and (functionp identity) identity)))
    (save-restriction
      (widen)
      (cl-labels
          ((save-position (&optional follow-anchor)
             (let* ((bol (pos-bol))
                    (at-end (= bol (point-max))))
               (make-tessera--saved-position
                :origin (copy-marker bol)
                :offset (- (point) bol)
                :anchor (and follow-anchor
                             (get-text-property
                              (point) 'tessera-entry-point))
                :identity
                (cond
                 (at-end nil)
                 (reader (save-excursion (funcall reader bol)))
                 (identity (get-text-property bol identity)))
                :end (and at-end (not (bobp)))))))
        (make-tessera--positions-snapshot
         :identity identity
         :point (save-position t)
         :window (and (eq (window-buffer (selected-window))
                          (current-buffer))
                      (selected-window))
         :mark (when-let* ((mark-pos (mark t)))
                 (save-excursion
                   (goto-char mark-pos)
                   (save-position t)))
         :active mark-active
         :deactivate deactivate-mark
         :windows
         (mapcar
          (lambda (window)
            (cons window
                  (save-excursion
                    (goto-char (window-point window))
                    (save-position t))))
          (delq (selected-window)
                (get-buffer-window-list nil nil t)))
         :bounds
         (mapcar
          (lambda (position)
            (save-excursion
              (goto-char position)
              ;; Restriction boundaries retain exact offsets.
              (save-position nil)))
          bounds))))))

(defun tessera-entry-restore-positions (snapshot &optional locate)
  "Restore positions and narrowing from SNAPSHOT; release markers.
When SNAPSHOT saved identities via a function, LOCATE receives a
saved identity whose line start no longer matches and returns its
line start, or nil.  When SNAPSHOT used a text property, LOCATE
receives an identity absent after the redraw and returns a fallback
line start, or nil."
  (let* ((identity (tessera--positions-snapshot-identity snapshot))
         (reader (and (functionp identity) identity))
         (point (tessera--positions-snapshot-point snapshot))
         (window (tessera--positions-snapshot-window snapshot))
         (mark (tessera--positions-snapshot-mark snapshot))
         (windows (tessera--positions-snapshot-windows snapshot))
         (bounds (tessera--positions-snapshot-bounds snapshot))
         (selected (selected-window))
         selected-state)
    (widen)
    (cl-labels
        ((matches-p (origin saved)
           (let ((position (marker-position origin)))
             (and position
                  (< position (point-max))
                  (if reader
                      (equal (save-excursion
                               (funcall reader position))
                             saved)
                    (eq (get-text-property position identity)
                        saved)))))
         (find-entry (saved)
           (if reader
               (and locate (funcall locate saved))
             (or (text-property-any
                  (point-min) (point-max) identity saved)
                 (and locate (funcall locate saved)))))
         (restore (state)
           (let ((origin (tessera--saved-position-origin state))
                 (saved (tessera--saved-position-identity state)))
             (cond
              ((tessera--saved-position-end state)
               (set-marker origin (point-max)))
              ((and saved (not (matches-p origin saved)))
               (when-let* ((position (find-entry saved)))
                 (set-marker origin position))))
             (when (marker-position origin)
               (goto-char origin)
               (goto-char
                (or (and (tessera--saved-position-anchor state)
                         (tessera-entry-point))
                    (min (+ (point)
                            (tessera--saved-position-offset state))
                         (pos-eol))))))))
      (unwind-protect
          (progn
            (set-marker
             (mark-marker)
             (when mark
               (save-excursion (restore mark) (point))))
            (pcase-dolist (`(,other . ,state) windows)
              (when (and (window-live-p other)
                         (eq (window-buffer other) (current-buffer)))
                (if (eq other selected)
                    (setq selected-state state)
                  (save-excursion
                    (restore state)
                    (set-window-point other (point))))))
            (restore (or selected-state point))
            (when (and window
                       (not (eq window selected))
                       (window-live-p window)
                       (eq (window-buffer window) (current-buffer)))
              (if selected-state
                  (save-excursion
                    (restore point)
                    (set-window-point window (point)))
                (set-window-point window (point)))))
        (unwind-protect
            (when bounds
              (let ((limits
                     (mapcar
                      (lambda (state)
                        (save-excursion (restore state) (point)))
                      bounds)))
                (narrow-to-region (car limits) (cadr limits))))
          (setq mark-active
                (tessera--positions-snapshot-active snapshot)
                deactivate-mark
                (tessera--positions-snapshot-deactivate snapshot))
          (dolist (state (append (list point mark) bounds
                                 (mapcar #'cdr windows)))
            (when state
              (set-marker
               (tessera--saved-position-origin state) nil))))))))

;;;; Current entry highlighting

(defun tessera--current-entry-start ()
  "Return the current highlighted entry's start, or nil."
  (when tessera--current-entry
    (marker-position (nth 0 tessera--current-entry))))

(defun tessera-entry-clear-current ()
  "Restore the current entry's original faces and decorations."
  (when tessera--current-entry
    (pcase-let ((`(,start ,end ,_layout ,decorations)
                 tessera--current-entry))
      (save-restriction
        (widen)
        (with-silent-modifications
          (let ((position (marker-position start))
                (limit (marker-position end)))
            (while (< position limit)
              (let ((next (next-single-property-change
                           position 'tessera--current-face nil limit))
                    (saved (get-text-property
                            position 'tessera--current-face)))
                (when saved
                  (if (car saved)
                      (progn
                        (put-text-property
                         position next 'face (car saved))
                        (remove-text-properties
                         position next '(tessera--current-face nil)))
                    (remove-text-properties
                     position next
                     '(face nil tessera--current-face nil))))
                (setq position next))))))
      (dolist (decoration decorations)
        (pcase-let ((`(,overlay ,property ,original ,styled)
                     decoration))
          (when (and (overlay-buffer overlay)
                     (eq (overlay-get overlay property) styled))
            (overlay-put overlay property original))))
      (set-marker start nil)
      (set-marker end nil))
    (setq tessera--current-entry nil)))

(defun tessera--current-entry-decorations (start end)
  "Style horizontal layout spaces between START and END.
Return the original and styled overlay strings for restoration."
  (let (decorations)
    (dolist (overlay (overlays-in start end))
      (when (overlay-get overlay 'tessera-entry-overlay)
        (dolist (property '(before-string after-string))
          (when-let* ((original (overlay-get overlay property)))
            (let ((position 0)
                  (limit (length original))
                  styled)
              (while (< position limit)
                (let ((next
                       (min (next-single-property-change
                             position 'tessera--layout-space
                             original limit)
                            (next-single-property-change
                             position 'tessera--thread-heading
                             original limit))))
                  (when (and (get-text-property
                              position 'tessera--layout-space
                              original)
                             (not (get-text-property
                                   position 'tessera--thread-heading
                                   original)))
                    (unless styled
                      (setq styled (copy-sequence original)))
                    (add-face-text-property
                     position next 'tessera-entry-current-face
                     nil styled))
                  (setq position next)))
              (when styled
                (overlay-put overlay property styled)
                (push (list overlay property original styled)
                      decorations)))))))
    decorations))

(defun tessera-entry-highlight-current ()
  "Visually distinguish the entry containing point.
Keep native content faces and mouse interactions, and exclude
vertical padding and virtual thread headings.  Restore the previous
entry before moving the highlight.  This function is suitable for
`post-command-hook'.  Preserve narrowing while styling complete rows."
  (save-restriction
    (widen)
    (let* ((start (pos-bol))
           (end (min (point-max) (1+ (pos-eol))))
           (layout (get-text-property start 'tessera--entry-layout)))
      (unless (and tessera--current-entry
                   (= start (nth 0 tessera--current-entry))
                   (= end (nth 1 tessera--current-entry))
                   (eq layout (nth 2 tessera--current-entry)))
        (tessera-entry-clear-current)
        (when layout
          (with-silent-modifications
            (let ((position start))
              (while (< position end)
                (let ((next
                       (min (next-single-property-change
                             position 'face nil end)
                            (next-single-property-change
                             position 'display nil end)
                            (next-single-property-change
                             position 'tessera--thread-heading
                             nil end))))
                  (unless (get-text-property
                           position 'tessera--thread-heading)
                    (put-text-property
                     position next 'tessera--current-face
                     (list (get-text-property position 'face)))
                    (add-face-text-property
                     position next 'tessera-entry-current-face)
                    (when (equal (get-text-property position 'display)
                                 "\n")
                      (add-face-text-property
                       position next '(:extend t))))
                  (setq position next)))
              (when (eq (char-before end) ?\n)
                (add-face-text-property (1- end) end '(:extend t)))))
          (setq tessera--current-entry
                (list (copy-marker start) (copy-marker end) layout
                      (tessera--current-entry-decorations
                       start end))))))))

;;;; Header line options and faces

(defgroup tessera-header-line nil
  "Shared header lines for native views."
  :group 'tessera)

(defvar tessera--header-line-buffers)

(defun tessera--set-header-line-option (symbol value)
  "Set SYMBOL to VALUE and refresh active header lines.
Continue after errors or quits, then signal the first condition."
  (set-default symbol value)
  (tessera--header-line-prune)
  (let (condition-data)
    (dolist (buffer (copy-sequence tessera--header-line-buffers))
      (when (buffer-live-p buffer)
        (condition-case condition
            (with-current-buffer buffer
              (tessera-header-line-refresh))
          ((error quit)
           (unless condition-data
             (setq condition-data condition))))))
    (when condition-data
      (signal (car condition-data) (cdr condition-data)))))

(defcustom tessera-header-line-enabled t
  "Whether active Tessera views replace the native header line.
This option can be buffer-local.  Disabling it retains entry layouts."
  :type 'boolean
  :initialize #'custom-initialize-default
  :set #'tessera--set-header-line-option
  :group 'tessera-header-line)

(defun tessera--set-header-line-display-option (symbol value)
  "Set header display option SYMBOL to VALUE and redisplay headers."
  (set-default symbol value)
  (tessera--header-line-notify))

(defcustom tessera-header-line-left-padding 0
  "Columns inside the header line's left safe gap."
  :type 'natnum
  :safe #'natnump
  :initialize #'custom-initialize-default
  :set #'tessera--set-header-line-display-option
  :group 'tessera-header-line)

(defcustom tessera-header-line-right-padding 0
  "Columns inside the header line's right safe gap."
  :type 'natnum
  :safe #'natnump
  :initialize #'custom-initialize-default
  :set #'tessera--set-header-line-display-option
  :group 'tessera-header-line)

(defcustom tessera-header-line-update-time 'auto
  "Which update time the default action displays.
The value `auto' prefers a known next update, then the last update.
The value `last' always shows the last update.  The value `next'
shows the next update, or an unknown value when none is available.
This option changes presentation; it never schedules an update."
  :type '(choice (const auto) (const last) (const next))
  :initialize #'custom-initialize-default
  :set #'tessera--set-header-line-display-option
  :group 'tessera-header-line)

(defface tessera-header-line-action-face
  '((t :weight normal))
  "Base face for the action region."
  :group 'tessera-header-line)

(defface tessera-header-line-info-face
  '((t :weight normal))
  "Base face for the query or source region."
  :group 'tessera-header-line)

(defface tessera-header-line-extra-face
  '((t :weight normal))
  "Face for extra information; default color comes from type names."
  :group 'tessera-header-line)

(defface tessera-header-line-statistics-face
  '((t :weight normal))
  "Face for primary counts; default color comes from constants."
  :group 'tessera-header-line)

(defface tessera-header-line-action-label-face
  '((t :weight bold :slant normal))
  "Face for action labels; default color comes from function names."
  :group 'tessera-header-line)

(defface tessera-header-line-action-value-face
  '((t :weight normal))
  "Face for update times; default color comes from constants."
  :group 'tessera-header-line)

(defface tessera-header-line-info-label-face
  '((t :weight bold :slant normal))
  "Face for information labels; default color comes from keywords."
  :group 'tessera-header-line)

(defface tessera-header-line-info-value-face
  '((t :weight normal :slant italic))
  "Face for query conditions; default color comes from strings."
  :group 'tessera-header-line)

(defface tessera-header-line-unread-face
  '((t :weight semibold))
  "Face for unread counts; default color comes from glyph accents."
  :group 'tessera-header-line)

(defface tessera-header-line-secondary-face
  '((t :inherit shadow))
  "Face for denominators and supplementary statistics."
  :group 'tessera-header-line)

(defface tessera-header-line-hover-face
  '((t :inherit tessera-entry-hover-face :extend nil))
  "Face for hovered header text, following entry hover styling."
  :group 'tessera-header-line)

(defvar tessera--header-line-face-colors
  '((tessera-header-line-action-label-face
     . font-lock-function-name-face)
    (tessera-header-line-action-value-face . font-lock-constant-face)
    (tessera-header-line-info-label-face . font-lock-keyword-face)
    (tessera-header-line-info-value-face . font-lock-string-face)
    (tessera-header-line-extra-face . font-lock-type-face)
    (tessera-header-line-statistics-face . font-lock-constant-face)
    (tessera-header-line-unread-face . tessera-glyph-accent-face))
  "Foreground sources used only when header faces leave it unset.")

(defvar tessera--header-line-glyph-defaults
  '((status-unread
     :ascii "Unread:" :unicode "●"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-email")
     :face tessera-glyph-accent-face)
    (total
     :ascii "Shown:" :unicode "≡"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-email_multiple_outline")
     :face tessera-glyph-muted-face)
    (feeds
     :ascii "Feeds:" :unicode "◉"
     :nerd-icons ( :function nerd-icons-mdicon
                   :name "nf-md-rss")
     :face tessera-glyph-informational-face))
  "Default header statistics glyphs.")

(defun tessera--header-line-validate-glyphs (value)
  "Validate header glyph overrides VALUE against defaults."
  (tessera--validate-glyph-overrides
   tessera--header-line-glyph-defaults value 20))

(defun tessera--set-header-line-glyphs (symbol value)
  "Validate header glyph VALUE, set SYMBOL, and redisplay headers."
  (tessera--header-line-validate-glyphs value)
  (tessera--set-header-line-display-option symbol value))

(defcustom tessera-header-line-glyphs nil
  "Overrides for header glyphs: `status-unread', `total', `feeds'.
Native view glyph overrides take precedence for shared IDs."
  :type (tessera--glyph-custom-type
         tessera--header-line-glyph-defaults)
  :initialize #'custom-initialize-default
  :set #'tessera--set-header-line-glyphs
  :group 'tessera-header-line)

;;;; Header line state

(cl-defstruct tessera-header-line-context
  "Describe a header's VIEW, BUFFER, WINDOW, cached STATE and NOW.
STATE is a view-owned plist.  Providers must not modify this context
or its state.  NOW is the current Emacs time value."
  view buffer window state now)

(defvar tessera--header-line-buffers nil
  "Buffers registered for header rendering.")
(defvar tessera--header-line-timer nil
  "Shared timer refreshing relative times in visible headers.")
(defvar tessera--header-line-format
  '(:eval (tessera--header-line-display))
  "Owned mode line construct, returning a literal string variable.")
(defvar-local tessera--header-line-view nil)
(defvar-local tessera--header-line-reader nil)
(defvar-local tessera--header-line-providers nil)
(defvar-local tessera--header-line-native nil)
(defvar-local tessera--header-line-state nil)
(defvar-local tessera--header-line-dirty nil)
(defvar-local tessera--header-line-string nil)
(put 'tessera--header-line-string 'risky-local-variable t)

(defvar-keymap tessera--header-line-action-map
  :doc "Keymap for native header actions."
  "<header-line> <down-mouse-1>" #'ignore
  "<header-line> <mouse-1>" #'tessera--header-line-click)

;;;; Header line fields and providers

(defun tessera-header-line-duration (seconds)
  "Format nonnegative SECONDS as whole minutes, hours, or days."
  (let* ((seconds (max 0 seconds))
         (unit (cond ((>= seconds 86400) '(86400 . "day"))
                     ((>= seconds 3600) '(3600 . "hour"))
                     (t '(60 . "minute"))))
         (count (floor seconds (car unit))))
    (if (< seconds 60) "<1 minute"
      (format "%d %s%s" count (cdr unit)
              (if (= count 1) "" "s")))))

(defun tessera--header-line-face (face context)
  "Return FACE with its theme foreground fallback for CONTEXT."
  (let ((source (alist-get face tessera--header-line-face-colors)))
    (if source
        (list face
              (tessera--face-foreground-spec
               source (window-frame
                       (tessera-header-line-context-window context))))
      (list face))))

(defun tessera-header-line-field
    (context role label value help &optional value-face)
  "Build a labelled field in CONTEXT for ROLE, `action' or `info'.
LABEL may be nil.  VALUE and HELP are strings.  Optional VALUE-FACE
precedes the default value face.  Existing VALUE properties survive."
  (let ((prefix (format "tessera-header-line-%s-" role)))
    (concat
     (when label
       (propertize
        (concat label ": ")
        'face (tessera--header-line-face
               (intern (concat prefix "label-face")) context)
        'help-echo help))
     (let ((text (copy-sequence value)))
       (add-face-text-property
        0 (length text)
        (append (when value-face (list value-face))
                (tessera--header-line-face
                 (intern (concat prefix "value-face")) context))
        t text)
       (put-text-property 0 (length text) 'help-echo help text)
       text))))

(defun tessera--header-line-click (event)
  "Run the command stored on the header text clicked by EVENT."
  (interactive "e")
  (let* ((position (event-start event))
         (string (posn-string position))
         (window (posn-window position))
         (command (and string
                       (get-text-property
                        (cdr string) 'tessera-header-line-command
                        (car string)))))
    (when (and (window-live-p window) (commandp command))
      (with-selected-window window
        (call-interactively command)))))

(defun tessera-header-line-button (text command)
  "Return a copy of TEXT invoking COMMAND on Mouse-1."
  (propertize text
              'keymap tessera--header-line-action-map
              'pointer 'hand
              'tessera-header-line-command command))

(defun tessera-header-line-update
    (context last next running command help &optional failed)
  "Build an update action in CONTEXT invoking COMMAND.
LAST and NEXT are time values or nil.  RUNNING indicates an active
update; FAILED indicates an observed failure.  HELP explains scope."
  (let* ((now (tessera-header-line-context-now context))
         (future (or (eq tessera-header-line-update-time 'next)
                     (and next
                          (eq tessera-header-line-update-time
                              'auto))))
         (time (if future next last))
         (label
          (if (and future (not failed)) "Next Update" "Update"))
         (value
          (cond (running "Updating…")
                (failed "Failed")
                ((null time) "—")
                ((and future (not (time-less-p now time))) "due")
                (future
                 (tessera-header-line-duration
                  (float-time (time-subtract time now))))
                (t (concat
                    (tessera-header-line-duration
                     (float-time (time-subtract now time)))
                    " ago"))))
         (help (concat
                help "\n"
                (if time
                    (concat (if future "Scheduled: " "Last: ")
                            (format-time-string
                             "%Y-%m-%d %H:%M:%S %Z" time))
                  "No recorded time is available.")
                "\nMouse-1: update using the native command.")))
    (tessera-header-line-button
     (tessera-header-line-field
      context 'action (unless running label) value help
      (when (and failed (not running)) 'error))
     command)))

(defun tessera-header-line-glyph (context id)
  "Render statistics glyph ID in CONTEXT using native preferences."
  (let* ((state (tessera-header-line-context-state context))
         (defaults (plist-get state :glyph-defaults))
         (overrides (plist-get state :glyph-overrides))
         (merged
          (tessera--glyph-merge-plist
           id
           (cdr (assq id tessera-header-line-glyphs))
           (and overrides
                (cdr (assq id (symbol-value overrides))))))
         (glyph
          (tessera-glyph-resolve
           id (append (and defaults (symbol-value defaults))
                      tessera--header-line-glyph-defaults)
           (when merged (list (cons id merged)))
           (plist-get
            (cdr (assq id tessera--header-line-glyph-defaults))
            :ascii)))
         (frame (window-frame
                 (tessera-header-line-context-window context))))
    (if (tessera-glyph-hidden glyph) ""
      (let ((text (copy-sequence
                   (tessera--glyph-text-for-frame glyph frame)))
            (face (tessera--glyph-color-face glyph)))
        (when face
          (add-face-text-property 0 (length text) face t text)
          (put-text-property
           0 (length text) 'mouse-face
           (list (tessera--face-foreground-spec face frame)
                 'tessera-header-line-hover-face)
           text))
        text))))

(defun tessera-header-line-statistic
    (context id value help &optional face)
  "Render ID and VALUE in CONTEXT, with HELP and optional FACE."
  (let ((glyph (tessera-header-line-glyph context id)))
    (propertize
     (concat (unless (string-empty-p glyph) (concat glyph " "))
             (propertize
              (format "%s" value)
              'face (when face
                      (tessera--header-line-face face context))))
     'help-echo help)))

(defun tessera-header-line-statistics (context)
  "Render cached unread, shown, matched, loaded and feed counts.
CONTEXT's STATE supplies these keys and a descriptive :scope."
  (let* ((state (tessera-header-line-context-state context))
         (shown (or (plist-get state :shown) 0))
         (matched (plist-get state :matched))
         (loaded (plist-get state :loaded))
         (feeds (plist-get state :feeds))
         (unread (or (plist-get state :unread) 0))
         (gap (propertize " " 'help-echo ""
                          'mouse-face '(:inherit nil)))
         (scope (or (plist-get state :scope) "Displayed entries.")))
    (concat
     (tessera-header-line-statistic
      context 'status-unread unread
      (format "Unread: %d entries in this buffer.\n%s" unread scope)
      'tessera-header-line-unread-face)
     gap
     (tessera-header-line-statistic
      context 'total shown
      (format "Displayed: %d entries in this buffer.\n%s"
              shown scope))
     (when (or matched loaded)
       (concat
        (propertize "/"
                    'face 'tessera-header-line-secondary-face
                    'help-echo "" 'mouse-face '(:inherit nil))
        (propertize
         (number-to-string (or matched loaded))
         'face 'tessera-header-line-secondary-face
         'help-echo
         (if matched
             (format
              (concat "Query results: %d entries; %d displayed.\n"
                      "Includes any count limit in the query.\n"
                      "The display limit may hide remaining results.")
              matched shown)
           (format
            (concat "Loaded article headers: %d; %d displayed.\n"
                    "Not the group total or downloaded bodies.")
            loaded shown)))))
     (when feeds
       (concat gap
               (tessera-header-line-statistic
                context 'feeds feeds
                (format
                 "Feeds: %d.\nDistinct feeds among displayed entries."
                 feeds)))))))

;;;; Header line composition

(defun tessera--header-line-region (role text context)
  "Copy and decorate ROLE's TEXT for CONTEXT; nil hides the region."
  (when (and text (not (equal text "")))
    (unless (and (stringp text) (not (string-match-p "[\n\r]" text)))
      (error "Header provider %s must return single-line text" role))
    (let* ((text (copy-sequence text))
           (face (intern (format "tessera-header-line-%s-face" role)))
           (help (substring-no-properties text)))
      (add-face-text-property
       0 (length text) (tessera--header-line-face face context)
       t text)
      (let ((position 0))
        (while (< position (length text))
          (let ((next (length text)))
            (dolist (property '(face help-echo mouse-face keymap))
              (setq next (next-single-property-change
                          position property text next)))
            (unless (get-text-property position 'help-echo text)
              (put-text-property position next 'help-echo help text))
            (unless (get-text-property position 'mouse-face text)
              ;; Separate face and tooltip spans by identity, as in
              ;; entry rendering, so hovering cannot join fields.
              (put-text-property
               position next 'mouse-face
               (list 'tessera-header-line-hover-face) text))
            (setq position next))))
      text)))

(defun tessera--header-line-width (text)
  "Measure TEXT using the header face and buffer font remapping."
  (if (string-empty-p text) 0
    (let ((text (copy-sequence text)))
      (add-face-text-property 0 (length text) 'header-line t text)
      (tessera--string-pixel-width text))))

(defun tessera--header-line-fit (text width &optional measure)
  "Fit TEXT into pixel WIDTH, preserving properties on the ellipsis.
MEASURE computes pixel widths, defaulting to
`tessera--header-line-width'."
  (when (and text (> width 0))
    (let ((fitted
           (tessera--truncate-string-pixels
            text width
            (or measure #'tessera--header-line-width) "…")))
      (unless (string-empty-p fitted) fitted))))

(defun tessera--header-line-render (window)
  "Compose this buffer's cached header for WINDOW."
  (let (widths)
    (cl-labels
        ((measure (text)
           (with-memoization
               (alist-get text widths nil nil
                          #'equal-including-properties)
             (tessera--header-line-width text))))
      (let* ((context (make-tessera-header-line-context
                       :view tessera--header-line-view
                       :buffer (current-buffer)
                       :window window
                       :state tessera--header-line-state
                       :now (current-time)))
             (parts
              (mapcar
               (lambda (entry)
                 (let ((function (symbol-value (cdr entry))))
                   (when function
                     (tessera--header-line-region
                      (car entry) (funcall function context)
                      context))))
               tessera--header-line-providers))
             (unit (frame-char-width (window-frame window)))
             (left (* unit (+ tessera-safe-gap
                              tessera-header-line-left-padding)))
             (right (* unit (+ tessera-safe-gap
                               tessera-header-line-right-padding)))
             (gap (* unit tessera-flex-gap-min-width))
             (width
              (max 0 (- (window-body-width window t) left right)))
             (field-gap " ")
             (field-gap-width (measure field-gap))
             (action (nth 0 parts))
             (info (nth 1 parts))
             (extra-text (nth 2 parts))
             (stats (tessera--header-line-fit
                     (nth 3 parts) (/ width 2) #'measure))
             (stats-width (measure (or stats ""))))
        ;; Reserve both ends before allocating the remaining fields.
        (setq action
              (tessera--header-line-fit
               action (- width gap stats-width) #'measure))
        (let* ((remaining
                (max 0 (- width gap stats-width
                          (measure (or action "")))))
               (extra-budget (if info (/ remaining 3) remaining)))
          (setq extra-text
                (tessera--header-line-fit
                 extra-text
                 (- extra-budget (if stats field-gap-width 0))
                 #'measure))
          (setq info
                (tessera--header-line-fit
                 info (- remaining
                         (measure (or extra-text ""))
                         (if (and extra-text stats) field-gap-width 0)
                         (if action field-gap-width 0)) #'measure)))
        (let ((lhs (string-join (delq nil (list action info))
                                field-gap))
              (rhs (string-join (delq nil (list extra-text stats))
                                field-gap)))
          (concat
           (when (> left 0)
             (propertize " " 'display `(space :width (,left))))
           lhs
           (propertize
            " " 'display
            `(space :align-to
                    (- right
                       (,(+ right (measure rhs))))))
           rhs
           (when (> right 0)
             (propertize " " 'display `(space :width (,right))))))))))

(defun tessera--header-line-display ()
  "Return a literal header variable for the window being redisplayed."
  (setq tessera--header-line-string
        (condition-case error-data
            (tessera--header-line-render (selected-window))
          (error
           (propertize " Header error"
                       'face 'error
                       'help-echo
                       (error-message-string error-data)))))
  'tessera--header-line-string)

(defun tessera--header-line-prepare (&optional _window)
  "Cache changed data and claim the header before redisplay."
  (when tessera--header-line-view
    (if tessera-header-line-enabled
        (progn
          (unless (eq header-line-format tessera--header-line-format)
            (setq tessera--header-line-native
                  (tessera--save-settings '(header-line-format)))
            (setq-local header-line-format
                        tessera--header-line-format))
          (when tessera--header-line-dirty
            (setq tessera--header-line-state
                  (funcall tessera--header-line-reader)
                  tessera--header-line-dirty nil)))
      (when (eq header-line-format tessera--header-line-format)
        (tessera--restore-settings tessera--header-line-native)))))

;;;; Header line lifecycle

(defun tessera-header-line-refresh ()
  "Recompute the current active view's header data and redisplay it.
Use after changing a custom provider's data or header options."
  (interactive)
  (when tessera--header-line-view
    (setq tessera--header-line-dirty t)
    (tessera--header-line-prepare)
    (force-mode-line-update)))

(defun tessera--header-line-changed (&rest _ignored)
  "Mark cached header data stale after a native buffer change."
  (when tessera--header-line-view
    (setq tessera--header-line-dirty t)))

(defun tessera--header-line-prune ()
  "Drop dead buffers and cancel the header timer when none remain."
  (setq tessera--header-line-buffers
        (cl-delete-if-not #'buffer-live-p
                          tessera--header-line-buffers))
  (unless tessera--header-line-buffers
    (when (timerp tessera--header-line-timer)
      (cancel-timer tessera--header-line-timer))
    (setq tessera--header-line-timer nil)))

(defun tessera--header-line-notify (&optional view visible-only)
  "Request mode-line updates for registered header buffers.
Restrict updates to VIEW when non-nil and visible buffers when
VISIBLE-ONLY is non-nil."
  (tessera--header-line-prune)
  (dolist (buffer tessera--header-line-buffers)
    (when (or (not visible-only) (get-buffer-window buffer t))
      (with-current-buffer buffer
        (when (and tessera-header-line-enabled
                   (or (null view)
                       (eq tessera--header-line-view view)))
          (force-mode-line-update))))))

(defun tessera--header-line-tick ()
  "Refresh relative times in visible registered buffers."
  (tessera--header-line-notify nil t))

(defun tessera--header-line-enable (view reader providers)
  "Attach VIEW's header using READER and PROVIDERS.
READER returns cached data.  PROVIDERS maps the four ordered region
names to option symbols holding functions or nil."
  (unless tessera--header-line-view
    (push (current-buffer) tessera--header-line-buffers)
    (add-hook 'after-change-functions
              #'tessera--header-line-changed nil t)
    (add-hook 'pre-redisplay-functions
              #'tessera--header-line-prepare t t)
    (add-hook 'kill-buffer-hook #'tessera--header-line-disable nil t)
    (add-hook 'change-major-mode-hook
              #'tessera--header-line-disable nil t))
  (setq tessera--header-line-view view
        tessera--header-line-reader reader
        tessera--header-line-providers providers)
  (unless (timerp tessera--header-line-timer)
    (setq tessera--header-line-timer
          (run-at-time t 60 #'tessera--header-line-tick)))
  (tessera-header-line-refresh))

(defun tessera--header-line-disable ()
  "Release this buffer's header and its shared resources."
  (when tessera--header-line-view
    (when (eq header-line-format tessera--header-line-format)
      (tessera--restore-settings tessera--header-line-native))
    (remove-hook 'after-change-functions
                 #'tessera--header-line-changed t)
    (remove-hook 'pre-redisplay-functions
                 #'tessera--header-line-prepare t)
    (remove-hook 'kill-buffer-hook #'tessera--header-line-disable t)
    (remove-hook 'change-major-mode-hook
                 #'tessera--header-line-disable t)
    (setq tessera--header-line-buffers
          (delq (current-buffer) tessera--header-line-buffers)
          tessera--header-line-view nil
          tessera--header-line-reader nil
          tessera--header-line-providers nil
          tessera--header-line-state nil
          tessera--header-line-native nil
          tessera--header-line-dirty nil)
    (tessera--header-line-prune)
    (force-mode-line-update)))

(provide 'tessera)
;;; tessera.el ends here
