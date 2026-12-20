;;; tessera-mu4e.el --- Tessera UI for mu4e  -*- lexical-binding: t; -*-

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

;; The mu4e group and `tessera-mu4e-mode' live here.
;; Rendering and folding follow `mu4e-headers' and `mu4e-thread'.

;;; Code:

(require 'tessera)

(declare-function tessera-mu4e-headers--enable "tessera-mu4e-headers")
(declare-function tessera-mu4e-headers--disable
                  "tessera-mu4e-headers")
(declare-function tessera-mu4e-headers--header-line-track
                  "tessera-mu4e-headers")

(declare-function tessera-mu4e-headers--register
                  "tessera-mu4e-headers")
(declare-function tessera-mu4e-headers--release-all-navigation
                  "tessera-mu4e-headers")
(declare-function tessera-mu4e-headers--glyphs-changed
                  "tessera-mu4e-headers")
(declare-function tessera-mu4e-headers--months-changed
                  "tessera-mu4e-headers")

(defgroup tessera-mu4e nil
  "Tessera interfaces for mu4e."
  :group 'tessera
  :prefix "tessera-mu4e-")

;;;; Adapter lifecycle

(defvar tessera-mu4e--installed nil
  "Whether the global mu4e integration is fully installed.")

(defun tessera-mu4e--enable-headers ()
  "Enable Tessera in the current mu4e headers buffer."
  (require 'mu4e-headers)
  (require 'tessera-mu4e-headers)
  (tessera-mu4e-headers--register)
  (tessera-mu4e-headers--header-line-track t)
  (tessera-mu4e-headers--enable))

(defun tessera-mu4e--glyphs-changed (option)
  "Forward changed glyph OPTION to an already loaded adapter."
  (when (featurep 'tessera-mu4e-headers)
    (tessera-mu4e-headers--glyphs-changed option)))

(defun tessera-mu4e--months-changed (option)
  "Forward changed month OPTION to an already loaded adapter."
  (when (featurep 'tessera-mu4e-headers)
    (tessera-mu4e-headers--months-changed option)))

(defun tessera-mu4e--activate ()
  "Install mu4e hooks and enable existing headers buffers."
  (add-hook 'tessera--glyph-change-functions
            #'tessera-mu4e--glyphs-changed)
  (add-hook 'tessera--month-change-functions
            #'tessera-mu4e--months-changed)
  (add-hook 'mu4e-headers-mode-hook
            #'tessera-mu4e--enable-headers)
  (tessera--map-mode-buffers
   'mu4e-headers-mode #'tessera-mu4e--enable-headers))

(defun tessera-mu4e--deactivate ()
  "Remove mu4e hooks and disable every active headers adapter."
  (remove-hook 'tessera--glyph-change-functions
               #'tessera-mu4e--glyphs-changed)
  (remove-hook 'tessera--month-change-functions
               #'tessera-mu4e--months-changed)
  (remove-hook 'mu4e-headers-mode-hook
               #'tessera-mu4e--enable-headers)
  (when (featurep 'tessera-mu4e-headers)
    (tessera-mu4e-headers--header-line-track nil)
    (unwind-protect
        (tessera--map-mode-buffers
         'mu4e-headers-mode #'tessera-mu4e-headers--disable)
      (tessera-mu4e-headers--release-all-navigation))))

;;;###autoload
(define-minor-mode tessera-mu4e-mode
  "Toggle Tessera layouts in mu4e headers.
Non-thread results use `tessera-entry-layout'.  Native threading
automatically selects the shared thread layout."
  :global t
  :group 'tessera-mu4e
  (tessera--adapter-toggle
   'tessera-mu4e-mode 'tessera-mu4e--installed
   #'tessera-mu4e--activate #'tessera-mu4e--deactivate))

(provide 'tessera-mu4e)
;;; tessera-mu4e.el ends here
