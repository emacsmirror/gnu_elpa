;;; changepage.el --- AUCTeX style for `changepage.sty' v2.0c   -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Arash Esbati <arash@gnu.org>
;; Maintainer: auctex-devel@gnu.org
;; Created: 2026-12-28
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

;; This file adds support for `changepage.sty' (v2.0c) from 2026-12-13.

;;; Code:

(require 'tex)
(require 'latex)

;; Silence the compiler:
(declare-function font-latex-add-keywords "font-latex" (keywords class))

(TeX-add-style-hook
 "changepage"
 (lambda ()

   (TeX-add-symbols
    ;; 1 Detecting odd or even pages
    "checkoddpage"
    "cplabel"

    '("ifoddpage"
      TeX-arg-space TeX-arg-set-exit-mark (TeX-arg-literal "\\else\\fi"))

    "strictpagecheck"
    "easypagecheck"

    ;; 4 Changing the text block
    ;; Both macros accept empty arguments, so we leave point after the
    ;; last closing brace and don't jump back:
    '("changetext"
      (TeX-arg-length "Text height")
      (TeX-arg-length "Text width")
      (TeX-arg-length "Even-side margin")
      (TeX-arg-length "Odd-side margin")
      (TeX-arg-length "Column sep.")
      TeX-arg-set-exit-mark)

    ;; 5 Changing the entire page design
    '("changepage"
      (TeX-arg-length "Text height")
      (TeX-arg-length "Text width")
      (TeX-arg-length "Even-side margin")
      (TeX-arg-length "Odd-side margin")
      (TeX-arg-length "Column sep.")
      (TeX-arg-length "Top margin")
      (TeX-arg-length "Head height")
      (TeX-arg-length "Head sep.")
      (TeX-arg-length "Foot skip")
      TeX-arg-set-exit-mark))

   (LaTeX-add-environments
    ;; 2 Adjusting the margins
    '("adjustwidth" LaTeX-env-args
      (TeX-arg-length "Left margin")
      (TeX-arg-length "Right margin"))
    '("adjustwidth*" LaTeX-env-args
      (TeX-arg-length "Left margin")
      (TeX-arg-length "Right margin")))

   ;; Fontification
   (when (and (featurep 'font-latex)
              (eq TeX-install-font-lock 'font-latex-setup))
     (font-latex-add-keywords '(("changetext" "{{{{{")
                                ("changepage" "{{{{{{{{{"))
                              'function)
     (font-latex-add-keywords '("checkoddpage"
                                "strictpagecheck"
                                "easypagecheck")
                              'function-noarg)))
 TeX-dialect)

(defvar LaTeX-changepage-package-options '("strict")
  "Package options for the changepage package.")
