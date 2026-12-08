;;; tblnotes.el --- AUCTeX style for `tblnotes.sty' (v1.1d)  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Arash Esbati <arash@gnu.org>
;; Maintainer: auctex-devel@gnu.org
;; Created: 2026-12-08
;; Keywords: tex

;; This file is part of AUCTeX.

;; AUCTeX is free software; you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by the
;; Free Software Foundation; either version 3, or (at your option) any
;; later version.

;; AUCTeX is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or
;; FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public License
;; for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; This file adds support for `tblnotes.sty' (v1.1d) from 2026-12-06.
;; `tblnotes.sty' is part of TeXLive.

;;; Code:

(require 'tex)
(require 'latex)

;; Silence the compiler:
(declare-function font-latex-add-keywords "font-latex" (keywords class))

(TeX-add-style-hook
 "tblnotes"
 (lambda ()
   (TeX-add-symbols
    '("tblnotessetup"
      (TeX-arg-key-val (LaTeX-tblnotes-package-options-list))
      t))

   ;; Fontification
   (when (and (featurep 'font-latex)
              (eq TeX-install-font-lock 'font-latex-setup))
     (font-latex-add-keywords '(("tblnotessetup" "{"))
                              'function)))
 TeX-dialect)

(defun LaTeX-tblnotes-package-options-list ()
  "Return an alist of package options for tblnotes package."
  (let ((cnts (mapcar #'car (LaTeX-counter-list)))
        (lens (mapcar (lambda (x) (concat TeX-esc (car x)))
                      (LaTeX-length-list)))
        (bool '("true" "false")))
    `(("mode"    ("table" "page" "off"))
      ("counter" ,cnts)
      ("reset"   ,bool)
      ("rule"    ,bool)
      ("width"   ,lens)
      ("skip"    ,lens))))

(defun LaTeX-tblnotes-package-options ()
  "Read the tblnotes package options from the user."
  (TeX-read-key-val t (LaTeX-tblnotes-package-options-list)))

;;; tblnotes.el ends here
