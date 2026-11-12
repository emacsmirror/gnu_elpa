;;; key-game.el --- Create key-based tutorial games -*- lexical-binding: t -*-

;; Copyright (C) 2021-2026 Free Software Foundation, Inc.

;; Author: Amy Pillow <amypillow@lavache.com>
;; Version: 1.1.4
;; Package-Requires: ((emacs "25.1") (compat "29"))
;; File: key-game.el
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

;; Create a tutorial game for your Emacs package.  Start by defining a
;; game with the `key-game' macro.  The DOC-STRING and TITLE keyword
;; are required parameters.  This will define a `NAME-level' macro,
;; where NAME is the name of the `key-game'.  Use this macro to define
;; levels for the game.
;;
;; For example, for a `key-game' named "example":
;;
;;   (key-game example
;;     "An example game."
;;     :title "example")
;;
;; The macro to define levels for this game will be named
;; `example-level':
;;
;;   (example-level level-1
;;     "Level 1: intro")
;;
;; Within the level creation macro, define `frame's and, optionally,
;; an `intro':
;;
;;   (example-level level-1
;;     "Level 1: intro"
;;     (intro
;;      "This is an intro.")
;;     (frame
;;      :keys ("x")
;;      "Press the `x' key: "
;;      (goto-char (point-max)))
;;     (frame
;;      :commands (next-line)
;;      "Go to the next line\n"))
;;
;; See the documentation for `key-game-frame' for all options for
;; both `intro's and `frame's.

;;; Code:

;;;; Requirements

(require 'cl-lib)
(require 'eieio)
(require 'compat)

;;;; Types:

(cl-defstruct key-game-frame
  "A representation of a frame in a level."
  (no-stats nil :type boolean :documentation
            "Whether to show stats in the header-line")
  (mode nil :type symbol :documentation
        "Override default major mode for the key-game in this level.")
  (commands nil :type list :documentation
            "A list of commands a user must enter.")
  (keys nil :type list :documentation
        "A list of keys a user must enter.")
  (condition nil :documentation
             "A condition that must return t after the commands or keys for this frame
are satisfied.")
  (message nil :type string :documentation
           "Message to display at the beginning of the frame.")
  (read-only t :type boolean :documentation
             "Whether to enable `read-only-mode' for this frame")
  (init nil :type list :documentation
        "S-expression to run at the beginning of the frame.")
  (success-message "" :type string :documentation
                   "Message to display at the bottom after completing this frame.")
  (failure-message "" :type string :documentation
                   "Message to display at the bottom after failing this frame.")
  (hints nil :type list :documentation
         "A association list of (min-attempts . hint) where min-attempts is a
number and hint is either a string or the symbol `answer' to display the
answer."))

(cl-defstruct key-game-level
  "A representation of a level in the key game."
  (name nil :type symbol :documentation
        "The function symbol used to play this level.")
  (description "" :type string :documentation
               "Description of the current level")
  (random nil :type boolean :documentation
          "Whether or not to display frames in a random order.")
  (default-mode 'fundamental-mode :type symbol :documentation
                "Default major mode for frames.")
  (setup nil :documentation
         "Setup to evaluate before each frame.

If the expression evaluates to nil, the setup for the entire key-game,
if defined, will be ignored.")
  (intro nil :type key-game-frame :documentation
         "The intro frame for this level.")
  (frames nil :type list :documentation
          "List of frames for the current level.")
  (next nil :type symbol :documentation
        "The next level.")
  (score nil :type cons :documentation
         "A pair of numbers representing the last successful score and the high
score."))

(cl-defstruct key-game
  "Static properties of a key-game."
  (title "" :type string :documentation
         "Title of the key game.")
  (message "" :type string :documentation
           "The message displayed before the main menu.")
  (prefix "C-c" :type string :documentation
          "Keymap prefix for key-game commands")
  (max-attempts 3 :type number :documentation
                "Maximum number of attempts before showing a hint.")
  (success-message "Great job!" :type string :documentation
                   "Message to display at the bottom after completing a frame.")
  (failure-message "Not quite." :type string :documentation
                   "Message to display at the bottom after failing a frame.")
  (first-level nil :type key-game-level :documentation
               "First level of the game."))

(cl-defstruct key-game-state
  "Dynamic properties of a key-game."
  (level nil :documentation
         "Current level being played.")
  (frame nil :documentation
         "Current frame being played.")
  (frame-complete nil :type boolean :documentation
                  "Whether the current frame is complete.")
  (frame-cleared nil :type boolean :documentation
                 "Whether the current frame was cleared successfully.")
  (attempts nil :type list :documentation
            "A list of `(frame . attempts)' representing attempts for each frame.")
  (overlay nil :documentation
           "Overlay to hold the success/failure message.")
  (suspended nil :type boolean :documentation
             "Whether the main menu was accessed in the middle of a frame.")
  (skip-command nil :type boolean :documentation
                "Skip processing the next command entered by the user for frame
completness."))

(defun key-game--clear-state (state)
  "Clear all properties from STATE struct."
  (with-slots (level frame frame-complete frame-cleared attempts
                     overlay suspended skip-command)
      state
    (setf level nil
          frame nil
          frame-complete nil
          frame-cleared nil
          attempts nil
          overlay nil
          suspended nil
          skip-command nil)))

;;;; Variables:

(defvar key-game nil
  "The current key game being played.")

(defun key-game-state (&optional game)
  "Get the value of the current state of GAME or `key-game'."
  (symbol-value (intern (format "%s-state" (or game key-game)))))

(defconst key-game--level-complete-frame
  (make-key-game-frame
   :mode 'fundamental
   :read-only t
   :init '(with-slots (description next) (key-game-state-level (key-game-state))
            (insert "\n\nCongratulations!\n\nYou've completed " description
                    (substitute-command-keys "\n\nPress \\[key-game-continue] to "))
            (if next
                (insert "continue to the next level.")
              (insert "return to the main menu"))
            (insert (substitute-command-keys "\n\nPress \\[key-game-start-level] to restart this level.")
                    (substitute-command-keys "\n\nPress \\[key-game-menu] to return to the main menu."))
            (goto-char (point-min))))
  "Frame to show after a level has been completed.")

;;;; Font lock

;;;###autoload
(defun key-game-font-lock-keywords (bound)
  "Syntax highlighting within level definitions for `key-game's.

BOUND is the limit of the search for keywords."
  (when (re-search-forward "\\_<\\(?:frame\\|intro\\)\\_>" bound t)
    (let ((data (match-data))
          (container (ignore-errors
                       (save-excursion (up-list -2) (forward-char)
                                       (intern (thing-at-point 'symbol))))))
      (when (and container (function-get container 'key-game))
        (set-match-data data)
        t))))

;;;###autoload
(font-lock-add-keywords 'emacs-lisp-mode '(key-game-font-lock-keywords))

;;;; Header line:

(defun key-game-header--stats ()
  "Statistics about the current level."
  (with-slots (suspended level frame frame-cleared attempts) (key-game-state)
    (unless (or suspended (key-game-frame-no-stats frame))
      (concat
       (mapconcat
        (lambda (attempts) (if (> attempts 1) "x" "."))
        (reverse (mapcar 'cdr (if (eq frame key-game--level-complete-frame)
                                  attempts
                                (cdr attempts)))))
       (let ((latest (cdar attempts)))
         (cond
          ((memq frame (list (key-game-level-intro level)
                             key-game--level-complete-frame))
           "")
          ((eq latest 0) "o")
          ((and (eq latest 1) frame-cleared "."))
          (t "x")))
       (with-slots (frames) level
         (make-string (- (length frames) (length attempts)) ?-))))))

(defun key-game-header--center ()
  "Centered text for the key game header."
  (with-slots (title) (symbol-value key-game)
    (concat (propertize " " 'display `(space :align-to (- center ,(/ (length title) 2))))
            title)))

(defun key-game-header--right ()
  "Right-aligned text for the key game header."
  (with-slots (level suspended) (key-game-state)
    (when (not suspended)
      (let ((desc (key-game-level-description level)))
        (concat (propertize " " 'display `(space :align-to (- right ,(length desc))))
                desc)))))

;;;; Key game mode:

(defun key-game-continue ()
  "Retry the current level or move to the next."
  (interactive)
  (with-slots (level suspended attempts frame
                     frame-complete frame-cleared overlay)
      (key-game-state)
    (with-slots (frames random) level
      (cond
       (suspended
        (when frame
          (setf suspended nil)
          (key-game--draw-frame)
          (key-game--neutral)))
       ((eq frame key-game--level-complete-frame)
        (let ((next (key-game-level-next level)))
          (key-game--clear-state (key-game-state))
          (if next
              (funcall (key-game-level-name next))
            (key-game-menu))))
       ((or (not frame-complete) (not frame-cleared))
        (setf frame-complete nil)
        (key-game--draw-frame))
       ((eq (length attempts) (length frames))
        (setf frame key-game--level-complete-frame)
        (key-game--draw-frame))
       (t
        (setf frame (key-game--next-frame frames attempts random)
              frame-complete nil
              frame-cleared nil)
        (push (cons frame 0) attempts)
        (key-game--draw-frame))))))

(defun key-game-menu (&optional game)
  "Draw the main menu for GAME, or the current key game."
  (interactive)
  (key-game--clear-buffer game)
  (with-slots (suspended frame) (key-game-state (or game key-game))
    (setf suspended t)
    (with-slots (title prefix message first-level)
        (if game (symbol-value game)
          (symbol-value key-game))
      (let ((inhibit-read-only t))
        (newline 2)
        (if message (insert message))
        (when frame
          (newline 2)
          (insert (substitute-command-keys
                   "Press \\[key-game-continue] to continue your saved game.")))
        (let ((level first-level))
          (while level
            (with-slots (description next name score frames) level
              (newline 2)
              (insert-button description 'action
                             `(lambda (_btn) (,name)))
              (when score
                (newline)
                (insert (format "High score: %d%% (latest: %d%%)"
                                (/ (* 100 (cdr score)) (length frames))
                                (/ (* 100 (car score)) (length frames)))))
              (setq level (key-game-level-next level)))))
        (newline 2)
        (insert (substitute-command-keys
                 "At any time, press \\[key-game-start-level] to restart the current level"))
        (newline 2)
        (insert (substitute-command-keys
                 "You can also press \\[key-game-menu] to return to this menu at any time."))
        (goto-char (point-min))))))

(defun key-game-start-level (&optional level)
  "Start the specificied LEVEL, or restart the current one."
  (interactive)
  (with-slots ((current level) frame frame-complete frame-cleared
               attempts overlay suspended)
      (key-game-state)
    (overlay-put overlay 'after-string nil)
    (when level (setf current level))
    (setf frame-complete nil
          frame-cleared nil
          attempts nil
          suspended nil)
    (if-let* ((intro (key-game-level-intro current)))
        (setf frame intro)
      (with-slots (frames random) current
        (setf frame (key-game--next-frame
                     frames attempts random)))
      (push (cons frame 0) attempts))
    (key-game--draw-frame)))

(defvar key-game-mode-map (make-sparse-keymap)
  "Keymap for key games.")

(defvar key-game-command-map
  (define-keymap
    "q" 'quit-window
    "C-q" 'quit-window
    "C-c" 'key-game-continue
    "C-r" 'key-game-start-level
    "r" 'key-game-start-level
    "a" 'key-game-menu
    "C-a" 'key-game-menu))

(define-minor-mode key-game-mode
  "Key game minor mode."
  :lighter " Key game"
  :keymap key-game-mode-map
  (if key-game-mode
      (progn
        (setcdr key-game-mode-map nil) ;; Remove previous prefix binding
        (let ((prefix (key-game-prefix (symbol-value key-game))))
          (cond
           ((null prefix)
            (define-key key-game-mode-map
                        (kbd "C-c")
                        key-game-command-map))
           ((string= prefix "")
            (setcdr key-game-mode-map (cdr key-game-command-map)))
           (t
            (define-key key-game-mode-map
                        (kbd prefix)
                        key-game-command-map))))
        (add-hook 'post-command-hook 'key-game--post-command-function nil t)
        (setq header-line-format
              '(""
                (:eval (key-game-header--stats))
                (:eval (key-game-header--center))
                (:eval (key-game-header--right)))))
    (remove-hook 'post-command-hook 'key-game--post-command-function t)
    (setq header-line-format nil)))

;;;; Macros

(defun key-game--get-major-mode (name)
  "Get the symbol for the major mode from NAME."
  (when name
    (if (string-match-p "-mode$" (symbol-name name))
        name
      (intern (format "%s-mode" name)))))

(cl-defmacro key-game (name doc-string
                            &key title message
                            (prefix "C-c")
                            mode setup
                            (max-attempts 3)
                            (success-message "Great job!")
                            (failure-message "Not quite."))
  "Create a new key game named NAME.

DOC-STRING is a string description of the game.

TITLE is required and is the name of the buffer and the center of
the header line.

MESSAGE will be displayed before the main menu.

PREFIX is a key prefix string which will launch
`key-game-command-map'.  Use an empty string to set the command
map as the current keymap.

MODE is the default major mode to use for each frame, excluding
the main menu.  Individually, each frame can specify a different
mode.  Appending \"-mode\" to this parameter is optional.

SETUP is an s-expression which will be evaluated for each frame.

MAX-ATTEMPTS is the maximum number of attempts for each frame before
showing the answer.

SUCCESS-MESSAGE is a message to be displayed after each frame is
completed, and FAILURE-MESSAGE is displayed on a frame failure.

This macro defines an interactive function NAME which will launch
the key game.  Additionally, it defines a macro NAME-level to add
levels to the game.

Evaluating a `key-game' form will clear all levels from the game."
  (declare (indent 1) (doc-string 2) (autoload-macro expand))
  (let ((state (intern (format "%s-state" name)))
        (game (make-key-game :title title :prefix prefix
                             :message message :max-attempts max-attempts
                             :success-message success-message
                             :failure-message failure-message))
        (make-level (intern (format "%s-level" name))))
    `(prog1
         (defun ,name ()
           ,doc-string
           (interactive)
           (key-game-menu ',name))
       :autoload-end
       (function-put ',make-level 'key-game t) ; Used for `font-lock-mode'
       (defconst ,name ,game
         ,(concat "Definition of " title "."))
       (defconst ,state ,(make-key-game-state)
         ,(concat "The current state of " title "."))
       (let ((last-level (gensym ,(symbol-name name))))
         (cl-defmacro ,make-level (name doc-string &rest frames
                                        &key next random mode setup
                                        &allow-other-keys)
           ,(concat "Create a new level for `" (symbol-name name) "' named NAME.

DOC-STRING will be used to create the menu entry.

NEXT is ignored.

If RANDOM is non-nil, display all specified FRAMES in a random
order.

MODE is the default major mode to use for each frame.  Individually,
each frame can specify a different mode.  Appending \"-mode\" to this
parameter is optional.

SETUP can be an expression run before each frame. If the expression
evaluates to nil, the setup expression for the entire key-game, if
defined, will be ignored.

The rest of the arguments FRAMES should be either `intro' or
`frame' macro calls.  See the documentation for `key-game-frame'
for available options.  One `intro' can be specified and will
always be displayed first.  Each `frame' specified will be
displayed in the order they are defined unless RANDOM is non-nil.")
           (declare (indent 1) (doc-string 2) (autoload-macro expand))
           (ignore next)
           (dolist (k '(:next :random :mode :setup))
             (cl-remf frames k))
           (setq mode (or (key-game--get-major-mode mode) ;; level spec
                          ',(key-game--get-major-mode mode) ;; game spec
                          'fundamental-mode))
           (unless setup (setq setup ',setup))
           (let* ((level-cmd (intern (format "%s-%s" ',name name)))
                  (level (make-key-game-level :description doc-string
                                              :name level-cmd
                                              :random random
                                              :setup setup
                                              :default-mode mode)))
             (setf (key-game-level-frames level)
                   (reverse (mapcan
                             (lambda (f)
                               (let ((type (pop f))
                                     (frame (apply 'key-game-frame f)))
                                 (pcase type
                                   ('intro
                                    (setf (key-game-level-intro level) frame)
                                    nil)
                                   ('frame (list frame))
                                   (_ (user-error (format
                                                   "Only `frame' or `intro' forms are allowed inside %s"
                                                   ',make-level))))))
                             frames)))
             `(prog1
                  (defun ,level-cmd ()
                    ,doc-string
                    (interactive)
                    (key-game--clear-buffer ',',name ',mode)
                    (key-game-start-level ,level))
                :autoload-end
                (if (bound-and-true-p ,last-level)
                    (setf (key-game-level-next ,last-level) ,level)
                  (setf (key-game-first-level ,',name) ,level))
                (setq ,last-level ,level))))))))


(cl-defun key-game-frame (&rest init
                                &key mode commands keys condition
                                read-only no-stats hints
                                success-message failure-message
                                &allow-other-keys)
  "Create a frame for a key game.

MODE is the major mode for this frame, overriding the game's
default mode if it is set.  Appending \"-mode\" to this is
optional.

Either COMMANDS or KEYS can be specified for the frame.
Otherwise, a continue message will be displayed immediately.

COMMANDS are a list of command symbols or lists which should be
entered by the player in the order they are defined.  If it is a
list, the first symbol should be `or' and the rest of the list
are all valid commands for the player to enter.  For example:

:commands (next-line (or backward-word backward-sexp))

Will allow the user to navigate to the next line and either
backward a single word or backward a single s-expression in order
to complete this frame.

KEYS are a list of strings or lists which should be entered by
the player in the order they are defined.  If it is a list, the
first symbol should be `or' and the rest of the list are all
valid keys for the player to enter.  For example:

:keys ((or \"a\" \"b\") \"c\")

Will allow the user to type either `a' or `b' then finally `c' to
complete this frame.

CONDITION is an s-expression which will be evaluated after
COMMANDS or KEYS are satisfied.  If it returns a non-nil value,
the frame is considered complete, otherwise it is considered
failed.

If READ-ONLY is non-nil, the buffer will be placed in
`read-only-mode'.

If NO-STATS is non-nil, the statistics will be hidden from the
header line.

HINTS is an association list of (min-attempts . hint), where
min-attempts is a number and hint is either a string to show or the
symbol `answer' to display the answer.

SUCCESS-MESSAGE is a message to be displayed after the frame is
completed, and FAILURE-MESSAGE is displayed on frame failure.

The rest of the arguments INIT are evaluated with a blank buffer.
If the first element is a string, that string will be printed to
the buffer with command names substituted with key descriptions
via `substitute-command-keys'.

For example, an intro might look like this:

\(intro
 :read-only t
 \"This is an intro message.\")

Or a challenge frame might look like this:

\(frame
 :keys (\"o\")
 \"Type the letter `o': \"
 (goto-char (point-max)))"
  (dolist (k '(:mode :commands :keys :condition :read-only :no-stats
                     :hints :success-message :failure-message))
    (cl-remf init k))
  (setq mode (key-game--get-major-mode mode))
  (if (stringp (car init))
      (push `(save-excursion
               (insert (substitute-command-keys ,(pop init))))
            init))
  (make-key-game-frame
   :no-stats no-stats
   :keys keys
   :commands commands
   :condition condition
   :init (cons 'progn init)
   :read-only read-only
   :mode mode
   :hints hints
   :success-message success-message
   :failure-message failure-message))

;;;; Utility expressions:

(defun key-game--post-command-function ()
  "React to the current win state of the current frame."
  (when key-game-mode
    (with-slots (suspended frame frame-complete frame-cleared attempts
                           skip-command level)
        (key-game-state)
      (unless (or suspended (not frame) frame-complete)
        (with-slots (commands keys) frame
          (cond
           ((not (or commands keys))
            (setf frame-complete t
                  frame-cleared t)
            (unless (eq frame key-game--level-complete-frame)
              (key-game--neutral)))
           (skip-command (setf skip-command nil))
           (t
            (pcase (key-game--check-frame frame)
              ('partial) ;; noop
              ('t
               (setf frame-complete t
                     frame-cleared t)
               (key-game--log-attempt)
               (when (eq (length (key-game-level-frames level))
                         (length attempts))
                 (key-game--log-score level attempts))
               (key-game--success))
              ('nil
               (setf frame-complete t)
               (key-game--log-attempt)
               (key-game--failure))))))))))

(defun key-game--log-attempt ()
  "Log a frame attempt."
  (with-slots (level frame attempts) (key-game-state)
    (if (eq frame (caar attempts))
        (incf (cdar attempts))
      (push (cons frame 1) attempts))))

(defun key-game--log-score (level attempts)
  "Log score for LEVEL based on ATTEMPTS."
  (with-slots (score) level
    (let ((latest (seq-count
                   (lambda (attempt) (= (cdr attempt) 1))
                   attempts)))
      (if score
          (if (> latest (cdr score))
              (setf score (cons latest latest))
            (setcar score latest))
        (when (> latest 0)
          (setf score (cons latest latest)))))))

(defun key-game--next-frame (frames attempts &optional random)
  "Get the next frame in FRAMES based based on previous ATTEMPTS.

If RANDOM is non-nil, choose randomly from unattempted frames."
  (if-let* ((random)
            (remaining (seq-filter
                        (lambda (f) (not (alist-get f attempts)))
                        frames)))
      (nth (random (length remaining)) remaining)
    (if attempts
        (cadr (memq (caar attempts) frames))
      (car frames))))

(defun key-game--clear-buffer (&optional game mode)
  "Setup a cleared buffer for GAME with major mode MODE."
  (setq game (or game key-game))
  (let ((title (key-game-title (eval game t)))
        (state (intern (format "%s-state" game)))
        (inhibit-read-only t))
    (switch-to-buffer (get-buffer-create (format "*%s*" title)))
    (unless (key-game-state-p (symbol-value state))
      (set state (make-key-game-state)))
    (erase-buffer)
    (funcall (or mode 'fundamental-mode))
    (setq key-game game)
    (key-game-mode 1)
    (read-only-mode 1)
    (remove-overlays)
    (setf (key-game-state-overlay (key-game-state game))
          (make-overlay 0 0))))

(defun key-game--draw-frame ()
  "Draw the current frame to the buffer."
  (with-slots (level frame skip-command)
      (key-game-state)
    (with-slots (default-mode setup) level
      (with-slots (mode read-only init commands keys) frame
        (key-game--clear-buffer key-game (or (key-game--get-major-mode mode)
                                             default-mode))
        (setq-local buffer-read-only read-only)
        (setf skip-command t)
        (let ((inhibit-read-only t))
          (eval setup t)
          (eval init t))))))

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

(defun key-game--check-frame (frame)
  "Check FRAME for completion.

If the frame is complete, return t.  If partially complete,
return `partial'.  Otherwise, return nil"
  (catch 'result
    (with-slots (commands keys condition) frame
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

(defun key-game--neutral ()
  "Create a success message and allow \\<key-game-mode-map>\\[key-game-continue]."
  (with-slots (overlay) (key-game-state)
    (move-overlay overlay (point-max) (point-max))
    (overlay-put overlay 'after-string
                 (substitute-command-keys
                  "\n\n\nPress \\[key-game-continue] to continue."))))

(defun key-game--success ()
  "Create a success message and allow \\<key-game-mode-map>\\[key-game-continue]."
  (with-slots (overlay frame) (key-game-state)
    (let ((message (or (key-game-frame-success-message frame)
                       (key-game-success-message (symbol-value key-game)))))
      (move-overlay overlay (point-max) (point-max))
      (overlay-put overlay 'after-string
                   (substitute-command-keys
                    (concat "\n\n\n" message
                            " Press \\[key-game-continue] to continue."))))))

(defun key-game--failure ()
  "Create a failure message and allow \\<key-game-mode-map>\\[key-game-continue]."
  (with-slots (attempts overlay frame) (key-game-state)
    (with-slots ((default-failure-message failure-message) max-attempts)
        (symbol-value key-game)
      (let ((message (or (key-game-frame-failure-message frame)
                         default-failure-message)))
        (move-overlay overlay (point-max) (point-max))
        (overlay-put overlay 'after-string
                     (concat
                      (substitute-command-keys
                       (concat "\n\n\n" message
                               " Press \\[key-game-continue] to try again."))
                      (key-game--hint frame attempts max-attempts)))))))

(defun key-game--hint (frame attempts max-attempts)
  "Get hints for FRAME using ATTEMPTS.

MAX-ATTEMPTS is the number of failed attempts for the frame before
showing the answer."
  (with-slots (commands keys hints) frame
    (let ((answer (concat "\n\nAnswer: "
                          (mapconcat
                           (lambda (c)
                             (propertize (format "%s" c) 'font-lock-face 'help-key-binding))
                           (or keys commands)
                           ", ")))
          (num-attempts (cdar attempts)))
      (if hints
          (when-let* ((messages
                       (mapcar
                        (lambda (hint)
                          (if (eq 'answer (cdr hint))
                              answer
                            (substitute-command-keys (cdr hint))))
                        (seq-filter
                         (lambda (hint) (>= num-attempts (car hint)))
                         hints))))
            (concat "\n\n" (string-join messages "\n")))
        (when (>= num-attempts max-attempts)
          answer)))))

(provide 'key-game)
;;; key-game.el ends here
