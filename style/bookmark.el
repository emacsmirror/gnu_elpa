;;; bookmark.el --- AUCTeX style for `bookmark.sty' v1.33   -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Free Software Foundation, Inc.

;; Author: Arash Esbati <arash@gnu.org>
;; Maintainer: auctex-devel@gnu.org
;; Created: 2026-12-20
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

;; This file adds support for `bookmark.sty' (v1.33) from 2026-10-17.

;;; Code:

(require 'tex)
(require 'latex)

;; Silence the compiler:
(declare-function font-latex-add-keywords "font-latex" (keywords class))
(declare-function LaTeX-color-definecolor-list "color" ())
(declare-function LaTeX-xcolor-definecolor-list "xcolor" ())

(defun LaTeX-bookmark-package-options-list ()
  "Return an alist with package options for the bookmark package."
  (append
   (LaTeX-bookmark-key-val-options)
   '(("draft")
     ("final")
     ("atend"))))

(defun LaTeX-bookmark-key-val-options ()
  "Return key=val options for macros from bookmark package."
  (let ((cols (cond ((member "xcolor" (TeX-style-list))
                     (mapcar #'car (LaTeX-xcolor-definecolor-list)))
                    ((member "color" TeX-active-styles)
                     (mapcar #'car (LaTeX-color-definecolor-list)))
                    (t nil))))
    `(("bold" ("true" "false"))
      ("italic" ("true" "false"))
      ("color" ,cols)
      ;; 1.2.4 Action options
      ("dest")
      ("page")
      ("view" ("{FitB}" "{FitH}" "{XYZ}"))
      ("named" ("FirstPage" "LastPage" "NextPage" "PrevPage"))
      ("gotor")
      ("uri")
      ("rawaction")
      ;; 1.2.5 Level options
      ("level")
      ("rellevel")
      ("keeplevel")
      ("startatroot")
      ;; 1.2.6 Style definitions
      ("style")
      ;; 1.2.7 Hook support
      ("addtohook")
      ("depth")
      ("numbered")
      ("open")
      ("openlevel")
      ("srcline")
      ("srcfile"))))

(TeX-add-style-hook
 "bookmark"
 (lambda ()

   (TeX-run-style-hooks "hyperref")

   (TeX-add-symbols
    '("bookmarksetup"
      (TeX-arg-key-val (LaTeX-bookmark-key-val-options)))
    '("bookmarksetupnext"
      (TeX-arg-key-val (LaTeX-bookmark-key-val-options)))
    '("bookmark"
      [TeX-arg-key-val (LaTeX-bookmark-key-val-options)]
      t)

    ;; 1.2.6 Style definitions
    '("bookmarkdefinestyle" "Name"
      (TeX-arg-key-val (LaTeX-bookmark-key-val-options)))

    ;; 1.2.7 Hook support
    '("bookmarkget"
      (TeX-arg-completing-read ("bold" "italic" "open"
                                "depth" "dest" "color" "gotor" "level" "named"
                                "openlevel" "page" "rawaction" "uri" "view"
                                "text")))
    ;; 1.4 Adding bookmarks at the end
    '("BookmarkAtEnd" t))

   ;; Fontification
   (when (and (featurep 'font-latex)
              (eq TeX-install-font-lock 'font-latex-setup))
     (font-latex-add-keywords '(("bookmark" "[{"))
                              'reference)
     (font-latex-add-keywords '(("bookmarksetup"       "{")
                                ("bookmarksetupnext"   "{")
                                ("bookmarkdefinestyle" "{{"))
                              'function)
     (font-latex-add-keywords '("BookmarkAtEnd")
                              'function-noarg)))
 TeX-dialect)

(defun LaTeX-bookmark-package-options ()
  "Read the bookmark package options from the user."
  (TeX-read-key-val t (LaTeX-bookmark-package-options-list)))
