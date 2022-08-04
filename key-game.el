;;; key-game.el --- Create key-based tutorial games -*- lexical-binding: t -*-

;; Copyright (C) 2021 Free Software Foundation, Inc.

;; Author: Tyler Grinn <tylergrinn@gmail.com>
;; Version: 0.0.1
;; Package-Requires: ((emacs "25.1"))
;; File: key-game.el
;; Keywords: games
;; URL: https://gitlab.com/tygrdev/key-game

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

;; Create a tutorial game for your Emacs package.

;;; Code:

;;;; Requirements

(require 'cl-lib)

;;;; Types:

;; Fix compiler warnings about unknown slots
(eval-when-compile
  (defclass key-game--slots ()
    ((completed) (commands) (keys) (attempts) (condition) (name))))

(cl-defstruct key-game-level
  "Current level state in the key game."
  name next frames completed)

(cl-defstruct key-game-frame
  "Current frame state in the key game."
  name no-stats commands keys condition completed (attempts 0))

;;;; Variables:

(defvar-local key-game--title "Key-based Tutorial Game"
  "Title for the key game.")

(defvar-local key-game--current-frame nil
  "Current frame being displayed.")

(defvar-local key-game--current-level nil
  "Current level being played.")

(defvar-local key-game--continue nil
  "Function to continue to the next frame/level.")

(defvar-local key-game--menu nil
  "Function to return to the main menu.")

(defvar-local key-game--skip-command nil
  "Whether to skip evaluating frame for next command.")

(defvar-local key-game--overlay nil
  "Overlay for messages in the key game.")

;;;; Header line:

(defun key-game-header--stats ()
  "Statistics about the current level."
  (if (and key-game--current-level key-game--current-frame
           (not (key-game-frame-no-stats key-game--current-frame)))
      (concat (mapconcat (lambda (frame)
                           (if frame
                               (if (<= (key-game-frame-attempts frame) 0)
                                   "."
                                 "x")))
                         (reverse (key-game-level-completed key-game--current-level)))
              (if (member (key-game-frame-name key-game--current-frame)
                          (key-game-level-frames key-game--current-level))
                  (if (= 0 (key-game-frame-attempts key-game--current-frame))
                      "o"
                    "x"))
              (make-string (max 0 (1- (length (key-game-level-frames key-game--current-level)))) ?-))))

(defun key-game-header--center ()
  "Centered text for the key game header."
  (concat (propertize " "
                      'display `(space :align-to (- center ,(/ (length key-game--title) 2))))
          key-game--title))

(defun key-game-header--right ()
  "Right-aligned text for the key game header."
  (let ((text (or (and key-game--current-level
                       (documentation (key-game-level-name key-game--current-level))))))
    (concat (propertize " "
                        'display `(space :align-to (- right ,(length text))))
            text)))

;;;; Key game mode:

(defun key-game-continue ()
  "Continue to the next level."
  (interactive)
  (if key-game--continue
      (funcall key-game--continue)))

(defun key-game-menu ()
  "Return to the main menu."
  (interactive)
  (if key-game--menu
      (funcall key-game--menu)))

(defun key-game-restart ()
  "Restart the current level."
  (interactive)
  (if key-game--current-level
      (funcall (key-game-level-name key-game--current-level))))

(defun key-game--post-command-function ()
  "React to the current win state of the current frame."
  (when key-game--current-frame
    (if key-game--skip-command
        (setq key-game--skip-command nil)
      (with-slots (commands keys completed attempts) key-game--current-frame
        (when (and (not completed) (or commands keys))
          (pcase (key-game--check-frame)
            ('partial)
            ('t
             (setq completed t)
             (key-game--success))
            ('nil
             (setq completed t)
             (cl-incf attempts)
             (key-game--failure))))))))

(defvar-keymap key-game-mode-map
  :doc "Keymap for the key game."
  "C-c q" #'quit-window
  "C-c C-q" #'quit-window
  "C-c C-c" #'key-game-continue
  "C-c C-r" #'key-game-restart
  "C-c r" #'key-game-restart
  "C-c C-a" #'key-game-menu
  "C-c a" #'key-game-menu)

(defvar key-game-mode-syntax-table (make-syntax-table emacs-lisp-mode-syntax-table)
  "Syntax table for the key game.")

(define-derived-mode key-game-mode fundamental-mode "Key game"
  "Major mode for *Key game* buffers."
  (add-hook 'post-command-hook #'key-game--post-command-function nil t)
  (setq header-line-format
        '(""
          (:eval (key-game-header--stats))
          (:eval (key-game-header--center))
          (:eval (key-game-header--right)))))

;;;; Macros:

(defmacro key-game-frame (name &rest init)
  "Create a frame of the key game named NAME.

The second argument is treated as a doc-string if it is a string.

Accepted keys: commands, keys, read-only, no-stats.

The rest of the arguments INIT are evaluated with a blank buffer."
  (declare (indent 1) (doc-string 2))
  (let ((doc-string (and (stringp (car init)) (pop init)))
        (commands (prog1 (plist-get init :commands) (cl-remf init :commands)))
        (keys (prog1 (plist-get init :keys) (cl-remf init :keys)))
        (condition (prog1 (plist-get init :condition) (cl-remf init :condition)))
        (read-only (prog1 (plist-get init :read-only) (cl-remf init :read-only)))
        (no-stats (prog1 (plist-get init :no-stats) (cl-remf init :no-stats))))
    `(defun ,name ()
       ,doc-string
       (read-only-mode ,(if read-only 1 -1))
       (if (and key-game--current-frame
                (eq ',name (key-game-frame-name key-game--current-frame)))
           (setf (key-game-frame-completed key-game--current-frame) nil)
         (setq key-game--current-frame
               (make-key-game-frame :name ',name
                                    :no-stats ,no-stats
                                    :keys ',keys
                                    :commands ',commands
                                    :condition ,(if condition `(lambda () ,condition)))))
       (remove-overlays)
       (setq key-game--overlay (make-overlay 0 0))
       (setq key-game--continue nil)
       (setq key-game--skip-command t)
       (let ((inhibit-read-only t))
         (erase-buffer)
         ,@init))))

(defmacro key-game-level (name &rest frames)
  "Create a level for the key game named NAME.

The second argument is treated as a doc-string if it is a string.

Accepted keys: next, intro.

The rest of the arguments FRAMES should be `key-game-frame'
symbols which will be displayed in a random order."
  (declare (indent 1) (doc-string 2))
  (let ((doc-string (and (stringp (car frames)) (pop frames)))
        (next (prog1 (plist-get frames :next) (cl-remf frames :next)))
        (intro (prog1 (plist-get frames :intro) (cl-remf frames :intro))))
    `(defun ,name ()
       ,doc-string
       (setq key-game--current-level
             (make-key-game-level
              :name ',name
              :next ',next
              :frames (copy-sequence ',frames)))
       ,(if intro
            `(progn
               (,intro)
               (setq key-game--continue 'key-game--next-frame))
          '(key-game--next-frame)))))

(defmacro key-game (name &rest levels)
  "Create a new key game NAME.

The second argument is treated as a doc-string if it is a string.

Accepted keys: title, message.

The rest of the arguments LEVELS should be `key-game-level'
symbols which will be displayed as a menu."
  (declare (indent 1) (doc-string 2))
  (let ((doc-string (and (stringp (car levels)) (pop levels)))
        (title (prog1 (plist-get levels :title) (cl-remf levels :title)))
        (message (prog1 (plist-get levels :message) (cl-remf levels :message)))
        (init (prog1 (plist-get levels :init) (cl-remf levels :init))))
    `(defun ,name ()
       ,doc-string
       (interactive)
       (switch-to-buffer (get-buffer-create "*Key game*"))
       (key-game-mode)
       (setq key-game--title ,title)
       (setq key-game--menu ',name)
       (let ((inhibit-read-only t))
         (erase-buffer)
         (newline 2)
         (insert ,message)
         (dolist (level ',levels)
           (newline 2)
           (insert-button (documentation level) 'action `(lambda (_) (,level))))
         (newline 2)
         (insert (substitute-command-keys "At any time, press \\[key-game-restart] to restart the current level"))
         (newline 2)
         (insert (substitute-command-keys "You can also press \\[key-game-menu] to return to this menu at any time.")))
       (goto-char (point-min))
       ,init
       (read-only-mode 1))))

;;;; Utility expressions:

(defun key-game--get-keys (n)
  "Get N latest keys."
  (mapcar
   #'key-description
   (seq-subseq
    (seq-reduce
     (lambda (keys e)
       (if (listp e)
           (if (atom (cdr e))
               (push nil keys))
         (if (> (length keys) 0)
             (push e (car keys))))
       keys)
     (reverse (recent-keys t))
     nil)
    (- n))))

(defun key-game--get-commands (n)
  "Get N latest commands."
  (seq-subseq
   (seq-reduce
    (lambda (commands e)
      (if (and (listp e) (atom (cdr e)))
          (push (cdr e) commands))
      commands)
    (reverse (recent-keys t))
    nil)
   (- n)))

(defun key-game--eq (test correct)
  "Check if TEST list is equal to specification CORRECT.

CORRECT is a list equal in length to TEST.  Each element may
either be an atom, which will be compared directly, or a list
starting with `or', in which case check if TEST element is a
member of the list."
  (when (= (length test) (length correct))
    (catch 'mismatch
      (dotimes (i (length test))
        (if (listp (nth i correct))
            (unless (member (nth i test) (cdr (nth i correct)))
              (throw 'mismatch nil))
          (unless (equal (nth i test) (nth i correct))
            (throw 'mismatch nil))))
      t)))

(defun key-game--check-frame ()
  "Check `key-game--current-frame' for completion.

If the frame is complete, return t.  If partially complete,
return `partial'.  Otherwise, return nil"
  (catch 'result
    (with-slots (commands keys condition) key-game--current-frame
      (let* ((n (if commands (length commands) (length keys)))
             (lossage (if commands
                          (key-game--get-commands n)
                        (key-game--get-keys n))))
        (if (key-game--eq lossage (or commands keys))
            (throw 'result (or (not condition) (funcall condition))))
        (setq n (1- n))
        (while (> n 0)
          (if (key-game--eq
               (seq-subseq lossage (- n))
               (seq-subseq (or commands keys) 0 n))
              (throw 'result 'partial))
          (setq n (1- n)))))
    nil))

(defun key-game--success ()
  "Create a success message and allow \\<key-game-mode-map>\\[key-game-continue]."
  (move-overlay key-game--overlay (point-max) (point-max))
  (overlay-put key-game--overlay 'after-string
               (substitute-command-keys
                "\n\n\nGreat job! Press \\[key-game-continue] to continue."))
  (setq key-game--continue 'key-game--next-frame))

(defun key-game--failure ()
  "Create a failure message and allow \\<key-game-mode-map>\\[key-game-continue]."
  (with-slots (attempts name) key-game--current-frame
    (move-overlay key-game--overlay (point-max) (point-max))
    (overlay-put key-game--overlay 'after-string
                 (concat
                  (substitute-command-keys
                   "\n\n\nNot quite. Press \\[key-game-continue] to try again.")
                  (if (> attempts 2)
                      (key-game--hint))))
    (setq key-game--continue name)))

(defun key-game--hint ()
  "Get a hint for the current frame."
  (with-slots (commands keys) key-game--current-frame
    (concat "\n\nHint: "
            (mapconcat
             (lambda (c)
               (propertize (format "%s" c) 'font-lock-face 'help-key-binding))
             (or keys commands)
             ", "))))

(defun key-game--next-frame ()
  "Call the next frame in the current level.

Calls the next level if no more frames exist."
  (let ((current-frame (and key-game--current-frame
                            (key-game-frame-name key-game--current-frame)))
        (level-frames (key-game-level-frames key-game--current-level)))
    (when (member current-frame level-frames)
      (setq level-frames (delq current-frame level-frames))
      (setf (key-game-level-frames key-game--current-level) level-frames)
      (push key-game--current-frame (key-game-level-completed key-game--current-level)))
    (if level-frames
        (funcall (nth (random (length level-frames)) level-frames))
      (key-game--level-completed))))

(key-game-frame key-game--level-completed
  "Level completed message."
  :read-only t
  (insert "\n\nCongratulations!\n\nYou've completed "
          (documentation (key-game-level-name key-game--current-level))
          (substitute-command-keys "\n\nPress \\[key-game-continue] to "))
  (if-let ((next (key-game-level-next key-game--current-level)))
      (progn
        (setq key-game--continue next)
        (insert "continue to the next level."))
    (setq key-game--continue 'key-game-menu)
    (insert "return to the main menu"))
  (insert (substitute-command-keys "\n\nPress \\[key-game-restart] to restart this level.")
          (substitute-command-keys "\n\nPress \\[key-game-menu] to return to the main menu."))
  (goto-char (point-min)))

(provide 'key-game)

;;; key-game.el ends here
