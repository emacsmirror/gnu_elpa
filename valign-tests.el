;;; valign-tests.el --- Render measurement regressions -*- lexical-binding: t; -*-

;; Copyright (C) 2019-2020 Free Software Foundation, Inc.

;; This file is part of GNU Emacs.

;; GNU Emacs is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; GNU Emacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <https://www.gnu.org/licenses/>.

(require 'ert)
(require 'cl-lib)
(require 'valign)

(defun valign-test--align (text)
  "Align TEXT with deterministic mocked geometry and count pixel calls.
This checks measurement selection, not real GUI font geometry."
  (with-temp-buffer
    (insert text)
    (setq major-mode 'org-mode)
    (goto-char (point-min))
    (let ((calls 0))
      (cl-letf (((symbol-function 'window-text-pixel-size)
                 (lambda (_window from to &rest _)
                   (cl-incf calls)
                   (cons (string-width
                          (buffer-substring-no-properties from to)) 1)))
                ((symbol-function 'line-number-display-width)
                 (lambda (&rest _) 0))
                ((symbol-function 'valign--glyph-width-of)
                 (lambda (&rest _) 1)))
        (valign-table-1))
      (list calls (length (overlays-in (point-min) (point-max)))))))

(ert-deftest valign-test-left-render-skips-unused-width ()
  ;; Four discovery widths (8 calls) plus two row origins; no render widths.
  (should (= 10 (car (valign-test--align "| aaa | bbb |\n| ccc | ddd |\n")))))

(ert-deftest valign-test-right-render-retains-width ()
  ;; Four discovery AND four render widths, plus two row origins.
  (should (= 18 (car (valign-test--align "|  1 |  2 |\n|  3 |  4 |\n")))))

(ert-deftest valign-test-mixed-render-measures-only-right ()
  (should (= 14 (car (valign-test--align "| aaa |  2 |\n| ccc |  4 |\n")))))

(ert-deftest valign-test-left-render-preserves-overlays ()
  (should (> (cadr (valign-test--align "| aaa | bbb |\n| ccc | ddd |\n")) 0)))

(provide 'valign-tests)
;;; valign-tests.el ends here
