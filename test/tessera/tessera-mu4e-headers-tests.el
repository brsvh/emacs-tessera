;;; tessera-mu4e-headers-tests.el --- Native rows -*- lexical-binding: t; -*-

;;; Commentary:

;; Exercise native row identity, mark edits, and reversible layouts.

;;; Code:

(require 'ert)
(require 'tessera-test-support)
(require 'wid-edit)
(require 'mu4e-headers)
(require 'tessera-mu4e)
(require 'tessera-mu4e-headers)

;;;; Fixtures

(defmacro tessera-mu4e-headers-tests--with-buffer (&rest body)
  "Run BODY in a native `mu4e-headers-mode' buffer.
Ensure `tessera-mu4e-headers--disable' runs on exit."
  (declare (indent 0) (debug t))
  (let ((buffer (make-symbol "buffer"))
        (tracked (make-symbol "tracked")))
    `(let ((mu4e-headers-mode-hook nil)
           (mu4e-index-updated-hook
            (copy-sequence mu4e-index-updated-hook))
           (mu4e-headers-fields '((:subject)))
           (mu4e-headers-show-target t)
           (mu4e-search-threads nil)
           (mu4e-search-hide-enabled nil)
           (tessera-mu4e-headers-glyphs nil)
           (tessera--entry-backends
            (copy-hash-table tessera--entry-backends))
           (,tracked
            (memq #'tessera-mu4e-headers--header-line-notify
                  (bound-and-true-p mu4e-update-pre-hook))))
       (with-temp-buffer
         (mu4e-headers-mode)
         (let ((,buffer (current-buffer)))
           (cl-letf (((symbol-function 'mu4e-get-headers-buffer)
                      (lambda (&rest _) ,buffer)))
             (unwind-protect
                 (progn ,@body)
               (unwind-protect
                   (tessera-mu4e-headers--disable)
                 (unless ,tracked
                   (tessera-mu4e-headers--header-line-track
                    nil))))))))))

;;;; Fields and native identity

(ert-deftest tessera-mu4e-undated-rows-keep-native-identity ()
  (dolist (date '(nil invalid (0 0 0) (0 0)))
    (let ((tessera-mu4e-headers-month-grouping t)
          (tessera-glyph-style 'ascii))
      (tessera-mu4e-headers-tests--with-buffer
        (let ((inhibit-read-only t))
          (mu4e~headers-insert-header
           (list :docid 1 :subject "Undated" :date date)
           (point-max)))
        (goto-char (point-min))
        (tessera-mu4e--enable-headers)
        (should (= (mu4e~headers-docid-at-point) 1))
        (let* ((start (tessera-mu4e-headers--body-start))
               (context (get-text-property
                         start 'tessera-entry-context))
               (valid (equal date '(0 0))))
          (should
           (eq (tessera-entry-context-month-undated context)
               (not valid)))
          (if valid
              (should tessera--month-groups)
            (should-not tessera--month-groups)
            (should (string-match-p "None" (buffer-string))))
          (should (equal (plist-get (mu4e-message-at-point) :date)
                         date))
          (let ((tessera--month-enabled nil))
            (unless valid
              (should
               (equal
                (substring-no-properties
                 (tessera-mu4e-headers--field 'date context))
                "None")))))))))

(ert-deftest tessera-mu4e-semantic-slots-retain-coexisting-states ()
  (let* ((tessera-glyph-style 'ascii)
         (tessera-glyph-color t)
         (tessera-mu4e-headers-glyphs nil)
         (mu4e-headers-visible-flags
          '(draft trashed flagged replied passed personal list
                  attach signed encrypted calendar))
         (mu4e--mark-map (make-hash-table))
         (message '( :docid 42
                     :priority high
                     :flags (new unread draft trashed flagged
                                 replied passed personal list
                                 attach signed encrypted
                                 calendar)))
         (original (copy-tree message))
         (context (tessera-mu4e-headers--context message nil nil)))
    (puthash 42 '(move . "/archive") mu4e--mark-map)
    (with-temp-buffer
      (insert (propertize "Message" 'msg message))
      (dolist (spec
               '((status ?T tessera-glyph-negative-face
                         ("Trashed" "Draft" "New" "Unread"))
                 (priority ?H tessera-glyph-warning-face
                           ("High priority" "Flagged"))
                 (secondary ?R tessera-glyph-positive-face
                            ("Replied" "Forwarded" "Personal"
                             "Mailing list"))
                 (operation ?m tessera-glyph-attention-face
                            ("Move: /archive"))))
        (let* ((slot (tessera-mu4e-headers--slot (car spec)))
               (text (tessera--render-glyph-slot slot context t))
               (position (text-property-not-all
                          0 (length text)
                          'tessera-glyph nil text))
               (help (get-text-property position 'help-echo text)))
          (should (= (aref text position) (nth 1 spec)))
          (should (equal (get-text-property position 'face text)
                         (nth 2 spec)))
          (should (eq (get-text-property position 'tessera-glyph text)
                      t))
          (should (equal (funcall help nil (current-buffer) 1)
                         (string-join (nth 3 spec) "; ")))))
      (dolist (slot '(attach signed encrypted calendar))
        (should (eq slot (tessera-mu4e-headers--state slot context))))
      (let ((mu4e-headers-visible-flags nil))
        (should (eq 'new (tessera-mu4e-headers--state
                          'status context)))
        (should (eq 'high (tessera-mu4e-headers--state
                           'priority context)))
        (should-not (tessera-mu4e-headers--state 'secondary context))
        (should-not (tessera-mu4e-headers--state 'attach context))
        (should (equal (tessera-mu4e-headers--help
                        'status "New" nil (current-buffer) 1)
                       "New; Unread")))
      ;; Destructive pending marks must stand out from a normal move.
      (dolist (action '(trash delete))
        (puthash 42 (list action) mu4e--mark-map)
        (let* ((slot (tessera-mu4e-headers--slot 'operation))
               (text (tessera--render-glyph-slot slot context t))
               (position (text-property-not-all
                          0 (length text)
                          'tessera-glyph nil text)))
          (should (eq (get-text-property position 'tessera-glyph text)
                      t))
          (should
           (eq (get-text-property position 'face text)
               'tessera-glyph-negative-face))))
      (puthash 42 '(unread) mu4e--mark-map)
      (should (eq 'mark-unread (tessera-mu4e-headers--state
                                'operation context)))
      ;; Non-string action targets must sanitize control characters.
      (let ((mu4e-headers-show-target t)
            (tessera--entry-backends (make-hash-table :test #'eq)))
        (tessera-mu4e-headers--register)
        (dolist (target
                 (list 'custom-action
                       (lambda (_docid _msg) "Run\naction" nil)))
          (puthash 42 (cons 'action target) mu4e--mark-map)
          (let ((text (tessera-mu4e-headers--field 'target context))
                (rendered
                 (tessera-entry-render 'mu4e-headers message)))
            (should (stringp text))
            (should-not (string-match-p "[[:cntrl:]]" text))
            (should (string-prefix-p
                     "action: " (get-text-property
                                 (1- (length text)) 'help-echo text)))
            (should-not (string-match-p "\n" rendered)))))
      (remhash 42 mu4e--mark-map)
      (should-not (tessera-mu4e-headers--state 'operation context))
      (should (equal original message)))))

(ert-deftest tessera-mu4e-semantic-slots-select-fallbacks ()
  (let ((mu4e-headers-visible-flags
         '(draft trashed flagged replied passed personal list)))
    (dolist (spec '(((:flags (unread draft)) (draft nil nil))
                    ((:flags (unread)) (unread nil nil))
                    ((:flags (seen flagged) :priority low)
                     (seen flagged nil))
                    ((:flags (seen passed personal list))
                     (seen nil passed))
                    ((:flags (seen personal list))
                     (seen nil personal))
                    ((:flags (seen list)) (seen nil list))
                    ((:flags (seen) :priority low) (seen low nil))))
      (let ((context
             (tessera-mu4e-headers--context (car spec) nil nil)))
        (should
         (equal (mapcar
                 (lambda (slot)
                   (tessera-mu4e-headers--state slot context))
                 '(status priority secondary))
                (cadr spec)))))))

(ert-deftest tessera-mu4e-contacts-use-names-with-address-fallback ()
  (let ((mu4e-headers-from-or-to-prefix '("From: " . "To: ")))
    (cl-letf (((symbol-function 'mu4e-server-properties)
               (lambda () '(:personal-addresses
                            ("self@example.test")))))
      (dolist (spec
               '(((:name "Alex Jr." :email "alex@example.test")
                  nil "Alex Jr."
                  "From: Alex Jr. <alex@example.test>")
                 ((:email "alex@example.test")
                  nil "alex@example.test"
                  "From: alex@example.test")
                 ((:name "" :email "alex@example.test")
                  nil "alex@example.test"
                  "From: alex@example.test")
                 ((:name "Self" :email "self@example.test")
                  ((:name "李明" :email "li@example.test")
                   (:name "José" :email "jose@example.test"))
                  "Self"
                  "From: Self <self@example.test>\n\
To: 李明 <li@example.test>, José <jose@example.test>")
                 ((:name "Self" :email "self@example.test")
                  ((:email "li@example.test")) "Self"
                  "From: Self <self@example.test>\n\
To: li@example.test")
                 ((:name "Self" :email "self@example.test")
                  nil "Self"
                  "From: Self <self@example.test>")
                 ((:email "self@example.test")
                  ((:email "li@example.test")) "self@example.test"
                  "From: self@example.test\nTo: li@example.test")))
        (let* ((message (list :from (list (car spec))
                              :to (cadr spec)
                              :flags '(unread)))
               (context
                (tessera-mu4e-headers--context message nil nil))
               (text (tessera-mu4e-headers--field 'contact context)))
          (should (equal text (nth 2 spec)))
          (should (equal (get-text-property 0 'face text)
                         'tessera-mu4e-headers-unread-contact-face))
          (should (equal (get-text-property 0 'help-echo text)
                         (nth 3 spec)))
          (should-not (get-text-property 0 'mouse-face text))))
      (should (equal mu4e-headers-from-or-to-prefix
                     '("From: " . "To: "))))))

(ert-deftest tessera-mu4e-empty-and-non-string-contacts-keep-anchor ()
  (dolist (from '(((:name nil :email ""))
                  ((:name 42 :email ""))
                  ((:name invalid :email nil))))
    (let* ((message (list :docid 1 :subject "Subject" :from from))
           (context (tessera-mu4e-headers--context message nil nil)))
      (should (equal (tessera-mu4e-headers--contact message) "?"))
      (should (equal (tessera-mu4e-headers--field 'contact context)
                     "?"))
      (should (equal (tessera-mu4e-headers--contact-help message)
                     "From: ?"))))
  (let ((message '(:from ((:name 42 :email "alex@example.test")))))
    (should (equal (tessera-mu4e-headers--contact message)
                   "alex@example.test"))
    (should (equal (tessera-mu4e-headers--contact-help message)
                   "From: alex@example.test")))
  (tessera-mu4e-headers-tests--with-buffer
    (let ((mu4e-search-threads t)
          (tessera-glyph-style 'ascii))
      (let ((inhibit-read-only t))
        (mu4e~headers-insert-header
         '( :docid 1
            :subject "Empty contact"
            :from ((:name nil :email ""))
            :date (27000 0)
            :flags (seen)
            :meta (:level 0 :root t))
         (point-max))
        (mu4e~headers-insert-header
         '( :docid 2
            :subject "Non-string contact"
            :from ((:name 42 :email ""))
            :date (27000 0)
            :flags (seen)
            :meta (:level 0 :root t))
         (point-max)))
      (goto-char (point-min))
      (tessera-mu4e--enable-headers)
      (dolist (docid '(1 2))
        (mu4e~headers-goto-docid docid)
        (let ((anchor (tessera-entry-point)))
          (should anchor)
          (goto-char anchor)
          (should (looking-at "\\?")))))))

(ert-deftest tessera-mu4e-raw-fields-omit-hardcoded-mouse-face ()
  (let* ((tessera-glyph-style 'ascii)
         (tessera-mu4e-headers-glyphs nil)
         (mu4e-headers-show-target t)
         (mu4e--mark-map (make-hash-table))
         (message '( :docid 42
                     :subject "Subject"
                     :from (( :name "Sender"
                              :email "a@example.test"))
                     :date (27000 0)
                     :flags (unread)
                     :labels ("foo" "bar")))
         (context (tessera-mu4e-headers--context message nil nil)))
    (setf (tessera-entry-context-thread context)
          (make-tessera-thread-context :first t :total 2 :unread 1))
    (puthash 42 '(move . "/archive") mu4e--mark-map)
    (dolist (role '(contact subject date thread-count))
      (let ((text (tessera-mu4e-headers--field role context)))
        (should (stringp text))
        (should-not (text-property-not-all
                     0 (length text) 'mouse-face nil text))))
    (let ((labels (tessera-mu4e-headers--field 'labels context)))
      (should-not (get-text-property 0 'mouse-face labels))
      (should (eq (get-text-property 3 'mouse-face labels) 'default))
      (should-not (get-text-property 4 'mouse-face labels)))
    (let* ((target (tessera-mu4e-headers--field 'target context))
           (space (string-match " " target))
           (destination (string-match "/archive" target)))
      (should space)
      (should destination)
      (should (eq (get-text-property space 'mouse-face target)
                  'default))
      (should-not (text-property-not-all
                   destination (length target)
                   'mouse-face nil target)))))

(ert-deftest tessera-mu4e-headers-preserve-native-operations ()
  (let ((tessera-glyph-style 'ascii)
        (message '( :docid 42
                    :subject "Native subject"
                    :from (( :name "Sender"
                             :email "a@example.test"))
                    :date (27000 0)
                    :flags (unread attach)
                    :priority high
                    :tags ("foo" "bar"))))
    (tessera-mu4e-headers-tests--with-buffer
      (let ((inhibit-read-only t))
        (mu4e~headers-insert-header message (point-min)))
      (goto-char (point-min))
      (mu4e-mark-at-point 'unmark nil)
      (let ((native (buffer-string)))
        (tessera-mu4e--enable-headers)
        (dolist (layout '(single-line two-line))
          (setq-local tessera-entry-layout layout)
          (tessera-mu4e-headers--refresh)
          (should (= 1 (count-lines (point-min) (point-max))))
          (should (mu4e~headers-goto-docid 42))
          (should (equal message (mu4e-message-at-point)))
          (should (get-text-property
                   (tessera-mu4e-headers--body-start)
                   'tessera-mu4e-native)))
        (mu4e-mark-at-point 'move "/archive")
        (tessera-mu4e-headers--refresh)
        (should (equal (gethash 42 mu4e--mark-map)
                       '(move . "/archive")))
        (should (string-match-p "> /archive" (buffer-string)))
        (tessera-mu4e-headers--disable)
        (should (cl-some (lambda (overlay)
                           (overlay-get overlay 'mu4e-mark))
                         (overlays-in (point-min) (point-max))))
        (mu4e-mark-at-point 'unmark nil)
        (should (equal-including-properties
                 native (buffer-string)))
        (tessera-mu4e--enable-headers)
        (let ((mu4e-search-threads t))
          (tessera-mu4e-headers--refresh)
          (should (string-match-p "1/1Native subject"
                                  (buffer-string))))
        (tessera-mu4e-headers--refresh)
        (mu4e~headers-remove-header 42)
        (setq message (plist-put (copy-sequence message)
                                 :flags '(seen)))
        (let ((inhibit-read-only t))
          (mu4e~headers-insert-header message (point-min)))
        (goto-char (point-min))
        (tessera-mu4e-headers--refresh)
        (should (equal message (mu4e-message-at-point)))
        (tessera-mu4e-headers--disable)
        (dolist (overlay (overlays-in (point-min) (point-max)))
          (should (eq (overlay-get overlay 'face)
                      hl-line-face)))))))

(ert-deftest tessera-mu4e-marks-keep-layout-out-of-native-prefix ()
  (dolist (settings '((nil single-line) (nil two-line) (t two-line)
                      (nil single-line (flagged draft))
                      (t two-line (flagged draft))))
    (tessera-mu4e-headers-tests--with-buffer
      (let ((mu4e-search-threads (car settings))
            (mu4e-headers-visible-flags '(flagged draft))
            (mu4e-headers-show-target t)
            width untouched)
        (let ((inhibit-read-only t))
          (dotimes (index 4)
            (mu4e~headers-insert-header
             (list :docid (1+ index)
                   :subject "Subject"
                   :from '((:name "Sender" :email "a@example.test"))
                   :date '(27000 0)
                   :flags (cons 'unread (nth 2 settings))
                   :meta '(:level 0 :root t))
             (point-max))))
        (goto-char (point-min))
        (tessera-mu4e--enable-headers)
        (setq-local tessera-entry-layout (cadr settings))
        (tessera-mu4e-headers--refresh)
        (setq width tessera-mu4e-headers--leading-width
              untouched
              (save-excursion
                (mu4e~headers-goto-docid 4)
                (get-text-property
                 (tessera-mu4e-headers--body-start)
                 'tessera--layout-overlay)))
        (dolist (mark '((move . "/archive")
                        (move . "/archive")
                        (move . "/other")
                        (unmark) (unmark)))
          (dotimes (index 3)
            (mu4e~headers-goto-docid (1+ index))
            (mu4e-mark-at-point (car mark) (cdr mark))
            (tessera-mu4e-headers--refresh)
            (should (= width tessera-mu4e-headers--leading-width))
            ;; Mark edits must not redraw the whole column.
            (should (overlay-buffer untouched))
            (save-excursion
              (goto-char (point-min))
              (dotimes (row 4)
                (should (= (1+ row) (mu4e~headers-docid-at-point)))
                (let ((body (tessera-mu4e-headers--body-start)))
                  (should-not
                   (cl-some
                    (lambda (overlay)
                      (overlay-get overlay 'tessera-entry-overlay))
                    (overlays-in (line-beginning-position) body)))
                  (dotimes (offset mu4e--mark-fringe-len)
                    (should
                     (equal (get-text-property
                             (- body 1 offset) 'display) ""))))
                (forward-line 1)))))))))

(ert-deftest tessera-mu4e-headers-labels-keep-neutral-separators ()
  (let* ((mu4e--mark-map (make-hash-table))
         (message '( :flags (seen)
                     :labels ("foo" "bar")
                     :tags ("bar" "baz")))
         (context (tessera-mu4e-headers--context message nil nil))
         (text (tessera-mu4e-headers--field 'labels context)))
    (should (equal text "foo,bar,baz"))
    (should (equal (get-text-property 4 'help-echo text)
                   "bar (label, tag)"))
    (dolist (position '(3 7))
      (should (eq (get-text-property position 'mouse-face text)
                  'default))
      (should (eq (get-text-property position 'face text) 'default)))
    (should (equal (plist-get message :labels) '("foo" "bar")))
    (should-not
     (tessera-mu4e-headers--field
      'labels
      (tessera-mu4e-headers--context '(:flags (seen)) nil nil)))))

;;;; Month grouping

(ert-deftest tessera-mu4e-month-thread-date-is-latest-only ()
  (should
   (eq (eval (car (get 'tessera-mu4e-headers-month-thread-date
                       'standard-value))
             t)
       'latest))
  (let ((widget
         (widget-convert
          (get 'tessera-mu4e-headers-month-thread-date
               'custom-type))))
    (should (widget-apply widget :match 'inherit))
    (should (widget-apply widget :match 'latest))
    (should-not (widget-apply widget :match 'root)))
  (let ((tessera-month-thread-date 'root)
        (tessera-mu4e-headers-month-thread-date 'inherit))
    (should (eq (tessera-mu4e-headers--month-thread-date) 'latest)))
  (let ((tessera-mu4e-headers-month-thread-date 'root))
    (should-error
     (tessera-mu4e-headers--month-thread-date))))

;;;; Native navigation

(ert-deftest tessera-mu4e-headers-navigate-logical-entries ()
  (let ((mu4e-headers-open-after-move nil))
    (tessera-mu4e-headers-tests--with-buffer
      (let ((inhibit-read-only t))
        (dotimes (index 3)
          (mu4e~headers-insert-header
           (list :docid (1+ index)
                 :subject "Subject"
                 :from '((:name "Author" :email "a@example.test"))
                 :date '(27000 0)
                 :flags '(seen))
           (point-max))))
      (dolist (local '(nil t))
        (when local
          (setq-local line-move-ignore-invisible t))
        (let ((before line-move-ignore-invisible))
          (tessera-mu4e--enable-headers)
          (dolist (tessera-entry-layout '(single-line two-line))
            (tessera-mu4e-headers--refresh)
            (mu4e~headers-goto-docid 1)
            (tessera-mu4e-headers--position-point)
            (let ((point (point)))
              (should-not (call-interactively (key-binding "p")))
              (should (= (point) point))
              (should (= 1 (mu4e~headers-docid-at-point))))
            (mu4e~headers-goto-docid 3)
            (tessera-mu4e-headers--position-point)
            (let ((point (point)))
              (should-not (call-interactively (key-binding "n")))
              (should (= (point) point))
              (should (= 3 (mu4e~headers-docid-at-point))))
            (mu4e~headers-goto-docid 2)
            (should (= 1 (call-interactively (key-binding "p"))))
            (should (looking-at "Subject"))
            (should (= 2 (call-interactively (key-binding "n"))))
            (should (looking-at "Subject"))
            (should (= 3 (mu4e-headers-next)))
            (should (looking-at "Subject"))
            (should (= 1 (mu4e-headers-prev 2)))
            (should (looking-at "Subject"))
            (let* ((message (copy-sequence (mu4e-message-at-point)))
                   (flags (if (memq 'seen
                                    (plist-get message :flags))
                              '(unread replied flagged)
                            '(seen))))
              (mu4e~headers-update-handler
               (plist-put message :flags flags) nil nil)
              (should (= 1 (mu4e~headers-docid-at-point)))
              (should (looking-at "Subject"))
              (should (= (point) (tessera-entry-point)))))
          (tessera-mu4e-headers--disable)
          (should (= 2 (mu4e-headers-next)))
          (should (= 2 (current-column)))
          (should (eq before line-move-ignore-invisible))
          (should (eq local (local-variable-p
                             'line-move-ignore-invisible))))))))

(ert-deftest tessera-mu4e-headers-navigation-skips-folded-months ()
  (let ((mu4e-headers-open-after-move nil)
        (tessera-month-grouping t)
        (tessera-mu4e-headers-month-grouping 'inherit))
    (tessera-mu4e-headers-tests--with-buffer
      (let ((inhibit-read-only t))
        (cl-loop
         for docid from 1
         for month in '(9 8 7)
         do
         (mu4e~headers-insert-header
          (list :docid docid
                :message-id (format "message-%d" docid)
                :subject "Subject"
                :from '((:name "Author" :email "a@example.test"))
                :date (encode-time 0 0 12 1 month 2026)
                :flags '(unread))
          (point-max))))
      (tessera-mu4e--enable-headers)
      (should (= (length tessera--month-groups) 3))
      (puthash '(2026 8) t tessera--month-folds)
      (tessera-month-sync)
      (mu4e~headers-goto-docid 1)
      (should (= (mu4e-headers-next) 3))
      (should (= (mu4e~headers-docid-at-point) 3))
      (should (= (mu4e-headers-prev) 1))
      (should (= (mu4e~headers-docid-at-point) 1))
      (should (mu4e-headers-next-unread))
      (should (= (mu4e~headers-docid-at-point) 3))
      (should (mu4e-headers-prev-unread))
      (should (= (mu4e~headers-docid-at-point) 1))
      (let ((origin (point)))
        (should-not (mu4e-headers-goto-message-id "missing"))
        (should (= (point) origin))
        (should (gethash '(2026 8) tessera--month-folds)))
      (should (mu4e-headers-goto-message-id "message-2"))
      (should (= (mu4e~headers-docid-at-point) 2))
      (should (= (point) (tessera-entry-point)))
      (should-not (gethash '(2026 8) tessera--month-folds))
      ;; Finding the current record is still a success.
      (beginning-of-line)
      (should (mu4e-headers-goto-message-id "message-2"))
      (should (= (point) (tessera-entry-point)))
      ;; Nested message-id lookup inside active month navigation still
      ;; reaches a folded month.
      (mu4e~headers-goto-docid 1)
      (puthash '(2026 8) t tessera--month-folds)
      (tessera-month-sync)
      (let ((tessera-mu4e-headers--moving t)
            (tessera--month-navigation t))
        (should (mu4e-headers-goto-message-id "message-2"))
        (should (= (mu4e~headers-docid-at-point) 2))))))

;;;; Appearance synchronization

(ert-deftest tessera-mu4e-refreshes-after-appearance-changes ()
  (dolist (narrowed '(nil t))
    (dolist (active '(nil t))
      (let ((tessera-month-grouping nil)
            (tessera-glyph-style 'ascii)
            (tessera-glyph-color t)
            (tessera--entry-backends
             (copy-hash-table tessera--entry-backends)))
        (tessera-mu4e-headers-tests--with-buffer
          (let ((buffer (current-buffer))
                (sync (symbol-function 'tessera-mu4e-headers--sync))
                (syncs 0))
            (let ((inhibit-read-only t))
              (dotimes (index 3)
                (mu4e~headers-insert-header
                 (list :docid (1+ index) :subject "A native message"
                       :date (encode-time 0 0 12 1 9 2026))
                 (point-max))))
            (tessera-mu4e--enable-headers)
            (goto-char (+ (point-min) 20))
            (set-mark (point))
            (setq mark-active active)
            (forward-line 1)
            (forward-char 10)
            (when narrowed
              (narrow-to-region
               (+ (point-min) 10)
               (save-excursion
                 (goto-char (point-max))
                 (forward-line -1)
                 (+ (point) 25))))
            (tessera-tests--with-mode-buffers
             (list buffer)
             (cl-letf (((symbol-function 'tessera-mu4e-headers--sync)
                        (lambda (native force)
                          (should-not native)
                          (should force)
                          (cl-incf syncs)
                          (funcall sync native force))))
               (tessera-mu4e-headers--refresh)
               (should (zerop syncs))
               (tessera-tests--check-redraw-positions
                'docid
                (lambda ()
                  (setq-local face-remapping-alist
                              (copy-tree '((default (:height 2.0)))))
                  (tessera-mu4e-headers--refresh)
                  (should (= syncs 1))
                  (setf (plist-get (cadar face-remapping-alist)
                                   :height) 1.5)
                  (tessera-mu4e-headers--refresh)
                  (tessera-mu4e-headers--refresh)
                  (should (= syncs 2))
                  (setq tessera-glyph-color nil)
                  (tessera-mu4e-headers--glyphs-changed
                   'tessera-glyph-color)
                  (tessera-mu4e-headers--refresh)))
               (should (= syncs 3))))))))))

;;;; Buffer lifecycle

(ert-deftest tessera-mu4e-restores-native-line-highlighting ()
  (dolist (enabled '(nil t))
    (tessera-mu4e-headers-tests--with-buffer
      (hl-line-mode (if enabled 1 -1))
      (tessera-mu4e--enable-headers)
      (should-not hl-line-mode)
      ;; Repeated activation must not replace the saved state.
      (tessera-mu4e--enable-headers)
      (should-not hl-line-mode)
      (tessera-mu4e-headers--disable)
      (should (eq hl-line-mode enabled))
      (tessera-mu4e-headers--disable)
      (should (eq hl-line-mode enabled)))))

(ert-deftest tessera-mu4e-major-mode-change-leaves-no-overlays ()
  (dolist (narrowed '(nil t))
    (tessera-mu4e-headers-tests--with-buffer
      (let ((inhibit-read-only t))
        (dotimes (index 3)
          (mu4e~headers-insert-header
           (list :docid (1+ index)
                 :subject (format "Subject %d" (1+ index))
                 :from '((:name "Sender" :email "a@example.test"))
                 :date (encode-time 0 0 12 1 (- 9 index) 2026)
                 :flags '(unread))
           (point-max)))
        (insert (propertize mu4e~end-of-results
                            'face 'mu4e-system-face)))
      (goto-char (point-min))
      (hl-line-mode 1)
      (tessera-mu4e--enable-headers)
      (goto-char (tessera-entry-point))
      (tessera-entry-highlight-current)
      (when narrowed
        (forward-line 1)
        (narrow-to-region (line-beginning-position)
                          (line-end-position)))
      (fundamental-mode)
      (should-not tessera-mu4e-headers--active)
      (should-not hl-line-mode)
      (should-not (memq (current-buffer)
                        tessera-mu4e-headers--navigation-users))
      (widen)
      (should-not (overlays-in (point-min) (point-max))))))

(ert-deftest tessera-mu4e-enable-failure-restores-state ()
  (dolist (function '(tessera--save-settings
                      tessera-mu4e-headers--refresh))
    (let ((tessera-entry-layout 'single-line)
          (line-move-ignore-invisible t)
          native-sync)
      (tessera-mu4e-headers-tests--with-buffer
        (cl-letf (((symbol-function function)
                   (lambda (&rest _) (error "Enable failed")))
                  ((symbol-function 'tessera-mu4e-headers--sync)
                   (lambda (native &optional _force)
                     (when native (setq native-sync t)))))
          (should (equal (should-error (tessera-mu4e-headers--enable)
                                       :type 'error)
                         '(error "Enable failed"))))
        (should (eq native-sync
                    (eq function 'tessera-mu4e-headers--refresh)))
        (should-not tessera-mu4e-headers--active)
        (should-not tessera-mu4e-headers--saved-settings)
        (should hl-line-mode)
        (should-not (local-variable-p 'tessera-entry-layout))
        (should-not (local-variable-p 'line-move-ignore-invisible))
        (should-not (memq #'tessera-mu4e-headers--refresh
                          post-command-hook))))))

(ert-deftest tessera-mu4e-disable-restores-after-nonlocal-exit ()
  (dolist (exit '(error throw))
    (let ((tessera-entry-layout 'single-line)
          (line-move-ignore-invisible t)
          (sync-count 0))
      (tessera-mu4e-headers-tests--with-buffer
        (cl-letf (((symbol-function 'tessera-mu4e-headers--sync)
                   (lambda (native &optional _force)
                     (cl-incf sync-count)
                     (when (and native (= sync-count 2))
                       (if (eq exit 'error)
                           (error "Sync failed")
                         (throw 'stopped :stopped))))))
          (tessera-mu4e-headers--enable)
          (if (eq exit 'error)
              (should (equal (should-error
                              (tessera-mu4e-headers--disable)
                              :type 'error)
                             '(error "Sync failed")))
            (should (eq (catch 'stopped
                          (tessera-mu4e-headers--disable))
                        :stopped))))
        (should (= sync-count 2))
        (should-not tessera-mu4e-headers--active)
        (should-not tessera-mu4e-headers--saved-settings)
        (should hl-line-mode)
        (should-not (local-variable-p 'tessera-entry-layout))
        (should-not (local-variable-p 'line-move-ignore-invisible))
        (should-not (memq #'tessera-mu4e-headers--refresh
                          post-command-hook))))))

(ert-deftest tessera-mu4e-mode-bulk-disable-scans-buffers-once ()
  (tessera-tests--with-buffers
   ((first " *tessera-mu4e-bulk-1*")
    (second " *tessera-mu4e-bulk-2*"))
   (let ((global-minor-modes (copy-sequence global-minor-modes))
         (tessera-mu4e-mode t)
         (tessera-mu4e-mode-hook nil)
         (tessera-mu4e--installed t)
         (tessera-mu4e-headers--navigation-users (list first second))
         (mu4e-headers-mode-hook nil)
         (mu4e-update-pre-hook nil)
         (mu4e-index-updated-hook nil)
         (mu4e-context-changed-hook nil)
         (mu4e-message-changed-hook nil)
         (mu4e-headers-found-hook nil)
         (tessera--glyph-change-functions nil)
         (tessera--month-change-functions nil)
         (scans 0)
         navigation-calls)
     (dolist (buffer (list first second))
       (with-current-buffer buffer
         (setq major-mode 'mu4e-headers-mode
               tessera-mu4e-headers--active t)))
     (cl-letf (((symbol-function 'buffer-list)
                (lambda ()
                  (setq scans (1+ scans))
                  (list first second)))
               ((symbol-function 'tessera-mu4e-headers--sync)
                #'ignore)
               ((symbol-function 'tessera-mu4e-headers--navigation)
                (lambda (enable)
                  (push enable navigation-calls))))
       (tessera-mu4e-mode -1))
     (should (= scans 1))
     (should (equal navigation-calls '(nil)))
     (should-not tessera-mu4e-headers--navigation-users)
     (dolist (buffer (list first second))
       (with-current-buffer buffer
         (should-not tessera-mu4e-headers--active))))))

(provide 'tessera-mu4e-headers-tests)
;;; tessera-mu4e-headers-tests.el ends here
