;;; key-game-example.el --- Example key-based tutorial games -*- lexical-binding: t -*-

;; Copyright (C) 2021-2026 Free Software Foundation, Inc.

;; Author: Amy Pillow <amypillow@lavache.com>
;; Version: 1.1.5
;; Keywords: games
;; URL: https://codeberg.org/strawburster/key-game.git

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; An example tutorial game based on key-game.el

;;; Code:

;;;; Requirements

(require 'key-game)

;;;###autoload
(key-game key-game-example
  "An example key-based tutorial game."
  :title "Example Key Game"
  :message "Welcome to the example game!")

;;;; Level 1

(key-game-example-level level-1
  "Level 1: Intro."
  :random t
  (intro
   :read-only t
   "\n\nThis is an example game created with key-game.el."))

;;;; Level 2

(key-game-example-level level-2
  "Level 2: Challenges."
  :random t
  (intro
   :read-only t
   "

Here are two example frames which use keys and commands to
validate frames.")
  (frame
   :read-only t
   :commands (backward-word previous-line)
   "\n\nMove backward one word and\nthen up one line.\n"
   (goto-char (1- (point-max))))
  (frame
   :keys ("h" "e" "l" "l" "o")
   "\n\nType the word \"hello\": "
   (goto-char (point-max))
   (open-line 1)))

(key-game-example-level level-3
  "Level 3: Custom hints."
  (frame
   :keys ("I" "SPC" "l" "o" "v" "e" "SPC" "k" "e" "y" "-" "g" "a" "m" "e")
   :hints ((1 . "Your one true love")
           (2 . "The one you rely on.")
           (3 . answer))
   "\n\nWhat is the secret?"))

(provide 'key-game-example)

;;; key-game-example.el ends here
