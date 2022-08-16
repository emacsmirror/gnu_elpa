;;; key-game.el --- Create key-based tutorial games -*- lexical-binding: t -*-

;; Copyright (C) 2021 Free Software Foundation, Inc.

;; Author: Tyler Grinn <tylergrinn@gmail.com>
;; Version: 0.1.1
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
(require 'easy-mmode)
(require 'eieio)

;;;; Types:

(defclass key-game--level ()
  ((name
    :initarg :name
    :type symbol
    :documentation "The symbol corresponding to the current level.")
   (next
    :initarg :next
    :type symbol
    :documentation "The symbol corresponding to the next level.")
   (frames
    :initarg :frames
    :type list
    :initform nil
    :documentation "A list of symbols corresponding to frames within the current
level.")
   (completed
    :initarg :completed
    :initform nil
    :type list
    :documentation "A list of `key-game-frame's representing completed frames."))
  "A representation of a level in the key game.")

(defclass key-game--frame ()
  ((name
    :initarg :name
    :type symbol
    :documentation "A symbol corresponding to the current frame.")
   (no-stats
    :initarg :no-stats
    :type boolean
    :documentation "Whether to show stats in the header-line")
   (commands
    :initarg :commands
    :type list
    :documentation "A list of commands a user must enter.")
   (keys
    :initarg :keys
    :type list
    :documentation "A list of keys a user must enter.")
   (condition
    :initarg :condition
    :documentation "A condition that must return t after the
 commands or keys for this frame are satisfied.")
   (completed
    :initarg :completed
    :initform nil
    :type boolean
    :documentation "Whether this frame is completed.")
   (attempts
    :initarg :attempts
    :initform 0
    :type integer
    :documentation "The number of failed attempts for this frame."))
  "A representation of a frame in the key game.")
   
;;;; Variables:

(defvar-local key-game-prefix "C-c"
  "Prefix key for key game commands.")
(put 'key-game-prefix 'permanent-local t)

(defvar-local key-game-title "Key-based Tutorial Game"
  "Title for the key game.")
(put 'key-game-title 'permanent-local t)

(defvar-local key-game-default-mode 'fundamental-mode
  "Default mode for key game frames.

Can be overridden for individual frames with the :mode option.")
(put 'key-game-default-mode 'permanent-local t)

(defvar-local key-game-setup nil
  "Setup function for every frame.")
(put 'key-game-setup 'permanent-local t)

(defvar-local key-game--current-frame nil
  "Current frame being displayed.")
(put 'key-game--current-frame 'permanent-local t)

(defvar-local key-game--current-level nil
  "Current level being played.")
(put 'key-game--current-level 'permanent-local t)

(defvar-local key-game--menu nil
  "Function to return to the main menu.")
(put 'key-game--menu 'permanent-local t)

(defvar-local key-game--overlay nil
  "Overlay for messages in the key game.")
(put 'key-game--overlay 'permanent-local t)

(defvar-local key-game--skip-command nil
  "Whether to skip evaluating frame for next command.")

(defvar-local key-game--continue nil
  "Function to continue to the next frame/level.")

;;;; Header line:


(defun key-game-header--stats ()
  "Statistics about the current level."
  (if (and key-game--current-level key-game--current-frame
           (not (oref key-game--current-frame no-stats)))
      (with-slots ((completed-frames completed)
                   (outstanding-frames frames))
          key-game--current-level
        (with-slots ((current-frame name)
                     (current-attempts attempts)
                     (current-frame-completed completed))
            key-game--current-frame
          (concat (mapconcat (lambda (frame)
                               (if frame
                                   (if (<= (oref frame attempts) 0)
                                       "."
                                     "x")))
                             (reverse completed-frames)
                             "")
                  (if (member current-frame outstanding-frames)
                      (if (= 0 current-attempts)
                          (if current-frame-completed
                              "."
                            "o")
                        "x")
                    (if outstanding-frames
                        "-"))
                  (make-string (max 0 (1- (length outstanding-frames))) ?-))))))

(defun key-game-header--center ()
  "Centered text for the key game header."
  (concat (propertize " "
                      'display `(space :align-to (- center ,(/ (length key-game-title) 2))))
          key-game-title))

(defun key-game-header--right ()
  "Right-aligned text for the key game header."
  (let ((text (or (and key-game--current-level
                       (documentation (oref key-game--current-level name))))))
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
      (funcall (oref key-game--current-level name))))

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

(defvar key-game-mode-map (make-sparse-keymap)
  "Keymap for key games.")

(defvar key-game-command-map
  (easy-mmode-define-keymap
   (mapcar (lambda (k) (cons (kbd (car k)) (cdr k)))
           '(("q" . quit-window)
             ("C-q" . quit-window)
             ("C-c" . key-game-continue)
             ("C-r" . key-game-restart)
             ("r" . key-game-restart)
             ("a" . key-game-menu)
             ("C-a" . key-game-menu))))
  "Command keymap for key games.")

(define-minor-mode key-game-mode
  "Key game minor mode."
  :lighter " Key game"
  :keymap key-game-mode-map
  (if key-game-mode
      (progn
        (setcdr key-game-mode-map nil) ;; Remove previous prefix binding
        (define-key key-game-mode-map (kbd key-game-prefix) key-game-command-map)
        (add-hook 'post-command-hook #'key-game--post-command-function nil t)
        (setq header-line-format
              '(""
                (:eval (key-game-header--stats))
                (:eval (key-game-header--center))
                (:eval (key-game-header--right)))))
    (remove-hook 'post-command-hook #'key-game--post-command-function t)
    (setq header-line-format nil)))

;;;; Macros:

(defmacro key-game-frame (name &rest init)
  "Create a frame of the key game named NAME.

The second argument is treated as a doc-string if it is a string.

Accepted keys: mode, commands, keys, read-only, no-stats.

The rest of the arguments INIT are evaluated with a blank buffer."
  (declare (indent 1) (doc-string 2))
  (let ((doc-string (and (stringp (car init)) (pop init)))
        (mode (prog1 (plist-get init :mode) (cl-remf init :mode)))
        (commands (prog1 (plist-get init :commands) (cl-remf init :commands)))
        (keys (prog1 (plist-get init :keys) (cl-remf init :keys)))
        (condition (prog1 (plist-get init :condition) (cl-remf init :condition)))
        (read-only (prog1 (plist-get init :read-only) (cl-remf init :read-only)))
        (no-stats (prog1 (plist-get init :no-stats) (cl-remf init :no-stats))))
    `(defun ,name ()
       ,doc-string
       (funcall (or ',mode key-game-default-mode 'fundamental-mode))
       (read-only-mode ,(if read-only 1 -1))
       (key-game-mode 1)
       (if key-game-setup (funcall key-game-setup))
       (if (and key-game--current-frame
                (eq ',name (oref key-game--current-frame name)))
           (oset key-game--current-frame completed nil)
         (setq key-game--current-frame
               (key-game--frame
                :name ',name
                :no-stats ,no-stats
                :keys ',keys
                :commands ',commands
                :condition ,(if condition `(lambda () ,condition)))))
       (overlay-put key-game--overlay 'after-string nil)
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
             (key-game--level
              :name ',name
              :next ',next
              :frames (copy-sequence ',frames)))
       ,(if intro
            `(progn
               (,intro)
               (setq key-game--continue 'key-game--next-frame)
               (move-overlay key-game--overlay (point-max) (point-max))
               (overlay-put key-game--overlay 'after-string
                            (substitute-command-keys
                             "\n\n\nPress \\[key-game-continue] to continue.")))
          '(key-game--next-frame)))))

(defmacro key-game (name &rest levels)
  "Create a new key game NAME.

The second argument is treated as a doc-string if it is a string.

Accepted keys: title, message, prefix, mode, setup.

The rest of the arguments LEVELS should be `key-game-level'
symbols which will be displayed as a menu."
  (declare (indent 1) (doc-string 2))
  (let ((doc-string (and (stringp (car levels)) (pop levels)))
        (title (prog1 (plist-get levels :title) (cl-remf levels :title)))
        (message (prog1 (plist-get levels :message) (cl-remf levels :message)))
        (prefix (prog1 (plist-get levels :prefix) (cl-remf levels :prefix)))
        (mode (prog1 (plist-get levels :mode) (cl-remf levels :mode)))
        (setup (prog1 (plist-get levels :setup) (cl-remf levels :setup))))
    `(defun ,name ()
       ,doc-string
       (interactive)
       (switch-to-buffer (get-buffer-create ,(format "*%s*" title)))
       (setq key-game-title ,title)
       (setq key-game--menu ',name)
       (setq key-game-prefix ,(or prefix "C-c"))
       (setq key-game-default-mode ',mode)
       (setq key-game--current-frame nil)
       (setq key-game--current-level nil)
       (fundamental-mode)
       (key-game-mode 1)
       (read-only-mode 1)
       (remove-overlays)
       (setq key-game--overlay (make-overlay 0 0))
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
         (insert (substitute-command-keys "You can also press \\[key-game-menu] to return to this menu at any time."))
         (goto-char (point-min))
         ,@(if setup
               `((setq key-game-setup (lambda () ,setup))
                 ,setup))))))

       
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
                            (oref key-game--current-frame name)))
        (level-frames (oref key-game--current-level frames)))
    (when (member current-frame level-frames)
      (setq level-frames (delq current-frame level-frames))
      (oset key-game--current-level frames level-frames)
      (object-add-to-list key-game--current-level :completed key-game--current-frame))
    (if level-frames
        (funcall (nth (random (length level-frames)) level-frames))
      (key-game--level-completed))))

(key-game-frame key-game--level-completed
  "Level completed message."
  :read-only t
  (insert "\n\nCongratulations!\n\nYou've completed "
          (documentation (oref key-game--current-level name))
          (substitute-command-keys "\n\nPress \\[key-game-continue] to "))
  (if (oref key-game--current-level next)
      (progn
        (setq key-game--continue (oref key-game--current-level next))
        (insert "continue to the next level."))
    (setq key-game--continue 'key-game-menu)
    (insert "return to the main menu"))
  (insert (substitute-command-keys "\n\nPress \\[key-game-restart] to restart this level.")
          (substitute-command-keys "\n\nPress \\[key-game-menu] to return to the main menu."))
  (goto-char (point-min)))

(provide 'key-game)

;;; key-game.el ends here
