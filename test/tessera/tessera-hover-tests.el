;;; tessera-hover-tests.el --- Element hover boundaries -*- lexical-binding: t; -*-

;;; Commentary:

;; Check element boundaries after decorative spaces leave buffer text.

;;; Code:

(require 'ert)
(require 'gnus-sum)
(require 'tessera-gnus-summary)
(require 'elfeed-search)
(require 'tessera-elfeed-search)
(require 'mu4e-headers)
(require 'tessera-mu4e-headers)

(defun tessera-hover-tests--elements
    (text elements &optional expected)
  "Check that ELEMENTS in TEXT have distinct, uniform hover regions.
When EXPECTED is non-nil, require each element's `mouse-face' to
equal EXPECTED."
  (let ((case-fold-search nil))
    (dolist (element elements)
      (let* ((start (string-match (regexp-quote element) text))
             (face (and start
                        (get-text-property start 'mouse-face text))))
        (should start)
        (should face)
        (should-not (eq face 'default))
        (when expected
          (should (equal face expected)))
        (should-not
         (text-property-not-all start (+ start (length element))
                                'mouse-face face text))
        (should (= (or (next-single-property-change
                        start 'mouse-face text) (length text))
                   (+ start (length element))))))))

(ert-deftest tessera-hover-elfeed-elements-and-tag-separators ()
  (let* ((entry (elfeed-entry--create
                 :id '("feed" . "entry")
                 :feed-id "feed"
                 :title "TITLE"
                 :link "https://entry.invalid"
                 :date 0
                 :tags '(unread foo bar)
                 :enclosures '(("file" "text/plain" 1))))
         (elfeed-db '(:version 4))
         (elfeed-db-feeds (make-hash-table :test #'equal))
         (tessera--entry-backends (make-hash-table :test #'eq))
         (tessera-elfeed-search-glyphs nil)
         (tessera-glyph-style 'ascii)
         (tessera-glyph-color nil))
    (puthash "feed" (elfeed-feed--create :id "feed" :title "FEED")
             elfeed-db-feeds)
    (tessera-elfeed-search--register)
    (cl-letf (((symbol-function 'elfeed-search-format-date)
               (lambda (_) "DATE")))
      (dolist (tessera-entry-layout '(single-line two-line))
        (let ((text (tessera-entry-render 'elfeed-search entry)))
          (tessera-hover-tests--elements
           text '("*" "TITLE" "DATE") '(tessera-entry-hover-face))
          (when (eq tessera-entry-layout 'two-line)
            (tessera-hover-tests--elements
             text '("FEED" "https://entry.invalid" "@" "foo" "bar")
             '(tessera-entry-hover-face))
            (dolist (delimiter '("(" "," ")"))
              (let ((p (string-match (regexp-quote delimiter) text)))
                (should (eq (get-text-property p 'mouse-face text)
                            'default))
                (should (eq (get-text-property p 'face text)
                            'default))))
            (let ((p (string-match "bar" text)))
              (should (eq (get-text-property
                           p 'elfeed-tag text) 'bar))
              (should (equal (get-text-property p 'follow-link text)
                             [elfeed-tag])))))))))

(ert-deftest tessera-hover-gnus-elements-in-all-layouts ()
  (let* ((header (make-full-mail-header
                  1 "SUBJECT" "AUTHOR" "DATE" "<id@test.invalid>"))
         (metadata (list :author "AUTHOR"
                         :marks
                         (string gnus-unread-mark gnus-replied-mark
                                 gnus-downloaded-mark
                                 gnus-score-over-mark)))
         (tessera--entry-backends (make-hash-table :test #'eq))
         (tessera-gnus-summary-glyphs nil)
         (tessera-glyph-style 'ascii)
         (tessera-glyph-color nil)
         (tessera-entry-segment-gap 0))
    (tessera-gnus-summary--register)
    (cl-letf (((symbol-function 'tessera-gnus-summary-label-data)
               (lambda (_) '(("foo" "test") ("bar" "test"))))
              ((symbol-function 'tessera-gnus-summary--content-data)
               (lambda (_) '( :attachment present
                              :signature present
                              :encryption present)))
              ((symbol-function 'gnus-user-date)
               (lambda (_) "DATE")))
      (dolist (kind '(single-line two-line head child))
        (let* ((tessera-entry-layout
                (if (memq kind '(head child)) 'two-line kind))
               (node (when (memq kind '(head child))
                       (make-tessera-thread-context
                        :first (eq kind 'head)
                        :last t
                        :total 2
                        :unread 1
                        :path (when (eq kind 'child) '(nil)))))
               (text
                (cl-letf (((symbol-function
                            'tessera-gnus-summary--thread-context)
                           (lambda (_) node)))
                  (tessera-gnus-summary--render header metadata))))
          (tessera-hover-tests--elements
           text '("AUTHOR" "foo" "bar" "DATE")
           '(tessera-entry-hover-face))
          (let ((start (string-match "aSE" text)))
            (should start)
            (tessera-hover-tests--elements
             (substring text start (+ start 3)) '("a" "S" "E")
             '(tessera-entry-hover-face)))
          (unless (eq kind 'child)
            (tessera-hover-tests--elements
             text '("SUBJECT") '(tessera-entry-hover-face)))
          (when (eq kind 'head)
            (tessera-hover-tests--elements
             text '("1/2") '(tessera-entry-hover-face)))
          (let ((p (string-match "," text)))
            (should (eq (get-text-property p 'mouse-face text)
                        'default))))))))

(ert-deftest tessera-hover-ellipsis-stays-with-its-element ()
  (dolist (method '(head middle tail))
    (let* ((source (propertize "Long Title" 'mouse-face 'highlight))
           (text (tessera--render-segment-group
                  (list (tessera--make-rendered-segment
                         :string source
                         :target-width 6
                         :truncate method
                         :visible t)))))
      (tessera-hover-tests--elements
       text (list (substring-no-properties text)) '(highlight))
      (should (equal (get-text-property 0 'mouse-face text)
                     '(highlight)))
      (should (eq (get-text-property 0 'mouse-face source)
                  'highlight)))))

(ert-deftest tessera-hover-mu4e-elements-and-target-separator ()
  (let* ((mu4e-headers-show-target t)
         (mu4e--mark-map (make-hash-table))
         (message '( :docid 42
                     :subject "SUBJECT"
                     :from (( :name "SENDER"
                              :email "sender@example.test"))
                     :date (27000 0)
                     :flags (unread attach)
                     :labels ("foo" "bar")))
         (tessera--entry-backends (make-hash-table :test #'eq))
         (tessera-mu4e-headers-glyphs nil)
         (tessera-glyph-style 'ascii)
         (tessera-glyph-color nil))
    (puthash 42 '(move . "/archive") mu4e--mark-map)
    (tessera-mu4e-headers--register)
    (cl-letf (((symbol-function 'mu4e~headers-human-date)
               (lambda (_) "DATE")))
      (dolist (tessera-entry-layout '(single-line two-line))
        (let* ((text (tessera-entry-render 'mu4e-headers message))
               (target (string-match "> /archive" text))
               (space (and target (1+ target)))
               (destination (and target (+ target 2)))
               (comma (string-match "," text)))
          (tessera-hover-tests--elements
           text '("SUBJECT" "SENDER" "DATE" "foo" "bar" ">"
                  "/archive")
           '(tessera-entry-hover-face))
          (should target)
          (should (eq (get-text-property space 'mouse-face text)
                      'default))
          (should (eq (get-text-property space 'face text) 'default))
          (should-not
           (eq (get-text-property target 'mouse-face text)
               (get-text-property destination 'mouse-face text)))
          (should (eq (get-text-property comma 'mouse-face text)
                      'default)))))))

(ert-deftest tessera-hover-thread-prefix-separates-connectors ()
  (let ((backend 'tessera-hover-tests)
        (tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'single-line)
        (tessera-thread-glyphs nil))
    (tessera-entry-register
     backend
     :context
     (lambda (object buffer window)
       (make-tessera-entry-context
        :backend backend
        :object object
        :buffer buffer
        :window window
        :thread (plist-get object :thread)))
     :segments
     `((tree . ,(lambda (context) (tessera-thread-prefix context)))
       (title . ,(lambda (context)
                   (plist-get (tessera-entry-context-object context)
                              :title))))
     :glyph-slots nil
     :layouts
     `((single-line
        . ,(make-tessera-entry-layout
            :main-left-segments '(tree title)))))
    (cl-letf (((symbol-function 'display-graphic-p)
               (lambda (&optional _frame) t))
              ((symbol-function 'char-displayable-p)
               (lambda (_char) t)))
      (pcase-dolist (`(,tessera-glyph-style ,expected)
                     '((ascii "||`-") (unicode "││└─")))
        (let* ((node (make-tessera-thread-context :path '(t t nil)))
               (text (tessera-entry-render
                      backend (list :thread node :title "Body")))
               (pos (string-match (regexp-quote expected) text))
               (first (and pos (get-text-property
                                pos 'mouse-face text)))
               (second (and pos (get-text-property
                                 (1+ pos) 'mouse-face text)))
               (branch (and pos (get-text-property
                                 (+ pos 2) 'mouse-face text))))
          (should pos)
          (should first)
          (should second)
          (should branch)
          (should-not (eq first second))
          (should-not (eq second branch))
          (should-not (eq first branch))
          (should (eq branch (get-text-property
                              (+ pos 3) 'mouse-face text))))))))

(ert-deftest tessera-hover-undated-warning-stays-inert ()
  (let ((backend 'tessera-hover-tests)
        (tessera--entry-backends (make-hash-table :test #'eq))
        (tessera-entry-layout 'single-line)
        (tessera-glyph-style 'ascii)
        (tessera-glyph-color t)
        (tessera-month-glyphs nil))
    (tessera-entry-register
     backend
     :context
     (lambda (object buffer window)
       (make-tessera-entry-context
        :backend backend
        :object object
        :buffer buffer
        :window window))
     :month-date (lambda (_context) nil)
     :month-warning-segment (lambda (_context) 'title)
     :segments
     `((title . ,(lambda (context)
                   (plist-get (tessera-entry-context-object context)
                              :title))))
     :glyph-slots nil
     :layouts
     `((single-line
        . ,(make-tessera-entry-layout
            :main-left-segments '(title)))))
    (with-temp-buffer
      (setq-local tessera--month-enabled t)
      (let* ((text (tessera-entry-render
                    backend '(:title "No date")))
             (warn (string-match "!" text))
             (title (string-match "No date" text))
             (warn-hover (and warn (get-text-property
                                    warn 'mouse-face text)))
             (title-hover (and title (get-text-property
                                      title 'mouse-face text))))
        (should warn)
        (should (= title (1+ warn)))
        (should (equal warn-hover '(:inherit nil)))
        (should (memq 'tessera-glyph-warning-face
                      (ensure-list
                       (get-text-property warn 'face text))))
        (should (equal (get-text-property warn 'help-echo text)
                       "Missing or invalid date"))
        (tessera-hover-tests--elements
         text '("No date") '(tessera-entry-hover-face))
        (should-not (eq warn-hover title-hover))
        (should-not (equal warn-hover title-hover))))))

(provide 'tessera-hover-tests)
;;; tessera-hover-tests.el ends here
