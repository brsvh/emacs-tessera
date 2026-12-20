;;; tessera-elfeed-face-tests.el --- Elfeed face states -*- lexical-binding: t; -*-

;;; Commentary:

;; Check native colors and independent unread emphasis.

;;; Code:

(require 'ert)
(require 'elfeed-search)
(require 'tessera-elfeed-search)
(require 'tessera-test-support)

(ert-deftest tessera-elfeed-faces-inherit-emphasis-fontsets ()
  (tessera-tests--check-emphasis-fontsets
   '(tessera-elfeed-search-feed-face tessera-elfeed-search-url-face)
   '(tessera-elfeed-search-unread-feed-face
     tessera-elfeed-search-unread-url-face)))

(ert-deftest tessera-elfeed-faces-feed-and-date-follow-unread ()
  (let* ((feed (elfeed-feed--create :id "test-feed" :title "Feed"))
         (elfeed-db '(:version 4))
         (elfeed-db-feeds (make-hash-table :test #'equal))
         (entry (elfeed-entry--create
                 :feed-id "test-feed"
                 :date 0
                 :link "https://example.invalid/entry"))
         (context (make-tessera-entry-context :object entry)))
    (puthash "test-feed" feed elfeed-db-feeds)
    (dolist (tags '(nil (foo) (unread) (unread foo)))
      (setf (elfeed-entry-tags entry) tags)
      (let* ((unread (memq 'unread tags))
             (title-text (tessera-elfeed-search--title context))
             (feed-text (tessera-elfeed-search--feed context))
             (date-text (tessera-elfeed-search--date context))
             (url-text (tessera-elfeed-search--url context))
             (tags-text (tessera-elfeed-search--tags context))
             (url-face (get-text-property 0 'face url-text))
             (feed-face (get-text-property 0 'face feed-text))
             (date-face (get-text-property 0 'face date-text)))
        (should (eq feed-face
                    (if unread 'tessera-elfeed-search-unread-feed-face
                      'tessera-elfeed-search-feed-face)))
        (should (eq date-face
                    (if unread 'tessera-elfeed-search-unread-date-face
                      'tessera-elfeed-search-date-face)))
        (should (eq url-face
                    (if unread 'tessera-elfeed-search-unread-url-face
                      'tessera-elfeed-search-url-face)))
        (should (eq (face-attribute url-face :slant nil t) 'italic))
        (should-not (face-attribute url-face :underline nil t))
        (should (equal (get-text-property 0 'follow-link url-text)
                       [elfeed-entry]))
        (dolist (face (list feed-face date-face url-face))
          (should (eq (face-attribute face :weight nil t)
                      (if unread 'bold 'normal))))
        (should (eq (face-attribute feed-face :slant nil t) 'italic))
        (should (eq (face-attribute date-face :slant nil t) 'normal))
        (dolist (text (list title-text feed-text date-text url-text))
          (should-not (get-text-property 0 'mouse-face text)))
        (when tags-text
          (should-not (get-text-property 1 'mouse-face tags-text)))
        (should (equal (get-text-property 0 'follow-link date-text)
                       [elfeed-date]))))))

(ert-deftest tessera-elfeed-faces-inherit-native-colors ()
  (let ((frame (selected-frame)))
    (tessera-tests--with-face-attributes
     '((bold :foreground unspecified)
       (italic :foreground unspecified)
       (bold-italic :foreground unspecified)
       (elfeed-search-title-face :foreground "red")
       (elfeed-search-unread-title-face :foreground "blue")
       (elfeed-search-date-face :foreground "green")
       (elfeed-search-feed-face :foreground "purple"))
     (dolist (spec '((tessera-elfeed-search-date-face . "red")
                     (tessera-elfeed-search-unread-date-face
                      . "blue")
                     (tessera-elfeed-search-url-face . "red")
                     (tessera-elfeed-search-unread-url-face
                      . "blue")
                     (tessera-elfeed-search-feed-face . "purple")
                     (tessera-elfeed-search-unread-feed-face
                      . "purple")))
       (should (equal
                (face-attribute (car spec) :foreground frame t)
                (cdr spec))))
     ;; An unread face without a color uses the normal title.
     (tessera-tests--with-face-attributes
      '((elfeed-search-unread-title-face
         :foreground unspecified
         :inherit nil))
      (should (equal
               (face-attribute
                'tessera-elfeed-search-unread-date-face
                :foreground frame t)
               "red"))))))

(provide 'tessera-elfeed-face-tests)
;;; tessera-elfeed-face-tests.el ends here
