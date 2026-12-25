;;; key-game.el --- Create key-based tutorial games -*- lexical-binding: t -*-

;; Copyright (C) 2021-2026 Free Software Foundation, Inc.

;; Maintainer: Amy Pillow <amypillow@lavache.com>
;; Author: Amy Pillow <amypillow@lavache.com>
;;         Stefan Monnier <monnier@iro.umontreal.ca>
;; Version: 1.2.1
;; Package-Requires: ((emacs "25.1") (compat "29"))
;; File: key-game.el
;; Keywords: games
;; URL: https://codeberg.org/strawburster/key-game.git

;; This program is free software; you can redistribute it and/or
;; modify it under the terms of the GNU General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.

;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see
;; <https://www.gnu.org/licenses/>.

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
;; an `intro' or `outro':
;;
;;   (example-level level-1
;;     "Level 1: intro"
;;     (intro
;;      "This is an intro.")
;;     (frame
;;      :sequence ("x")
;;      "Press the `x' key: "
;;      (goto-char (point-max)))
;;     (frame
;;      :sequence (next-line)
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
        "Major mode for the frame.")
  (sequence nil :type list :documentation
            "A list of commands or keys a user must enter.")
  (condition nil :documentation
             "A condition that must return t after the commands or keys for this frame
are satisfied.")
  (read-only nil :type boolean :documentation
             "Whether to enable `read-only-mode' for this frame")
  (init nil :type function :documentation
        "Thunk to run at the beginning of the frame.")
  (success-message nil :type string :documentation
                   "Message to display at the bottom after completing this frame.")
  (failure-message nil :type string :documentation
                   "Message to display at the bottom after failing this frame.")
  (max-attempts nil :type number :documentation
                "Maximum number of attempts before the answer is shown.")
  (hints nil :type list :documentation
         "A association list of (MIN-ATTEMPTS . HINT) where min-attempts is a
number and hint is either a string or the symbol `answer' to display the
answer."))

(cl-defstruct key-game-level
  "A representation of a level in the key game."
  (description nil :type string :documentation
               "Description of the current level")
  (random nil :type boolean :documentation
          "Whether or not to display frames in a random order.")
  (intro nil :type key-game-frame :documentation
         "The intro frame for this level.")
  (outro nil :type key-game-frame :documentation
         "The outro frame for this level.")
  (frames nil :type list :documentation
          "List of frames for the current level.")
  (score nil :type cons :documentation
         "A pair of numbers representing the last successful score and the high
score."))

(cl-defstruct key-game
  "Static properties of a key-game."
  (title nil :type string :documentation
         "Title of the key game.")
  (message nil :type string :documentation
           "The message displayed before the main menu.")
  (prefix nil :type string :documentation
          "Keymap prefix for key-game commands")
  (levels nil :type list :documentation
          "Levels of the game."))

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

;;;; Variables:

(defvar-local key-game nil
  "The current key game being played.")
(put 'key-game 'permanent-local t)

;;;; Font lock

(defun key-game-font-lock-keywords (bound)
  "Syntax highlighting within level definitions for `key-game's.

BOUND is the limit of the search for keywords."
  (when (re-search-forward "\\_<\\(?:frame\\|intro\\|outro\\)\\_>" bound t)
    (let ((data (match-data))
          (container (ignore-errors
                       (save-excursion (up-list -2) (forward-char)
                                       (intern (thing-at-point 'symbol))))))
      (when (and container (function-get container 'key-game))
        (set-match-data data)
        t))))

(font-lock-add-keywords 'emacs-lisp-mode '(key-game-font-lock-keywords))

;;;; Key game mode:

;; Header line:

(defvar-local key-game-header--cache
  '((last-attempt) (level) (desc))
  "Cache holding header text.")

(defun key-game-header--stats ()
  "Statistics about the current level."
  (with-slots (suspended level frame frame-cleared attempts)
      (key-game-state)
    (unless (or suspended (key-game-frame-no-stats frame))
      (if (and (car attempts)
               (equal (car attempts)
                      (car (alist-get 'last-attempt key-game-header--cache))))
          (cdr (alist-get 'last-attempt key-game-header--cache)) ;; cache hit!
        (cdr
         (setf (alist-get 'last-attempt key-game-header--cache)
               (cons (cons (caar attempts) (cdar attempts)) ;; copy list
                     (concat
                      (mapconcat
                       (lambda (attempts) (if (> attempts 1) "x" "."))
                       (reverse (mapcar
                                 #'cdr
                                 (if (eq frame (key-game-level-outro level))
                                     attempts
                                   (cdr attempts)))))
                      (let ((latest (cdar attempts)))
                        (cond
                         ((memq frame (list (key-game-level-intro level)
                                            (key-game-level-outro level)))
                          "")
                         ((eq latest 0) "o")
                         ((and (eq latest 1) frame-cleared "."))
                         (t "x")))
                      (make-string (- (length (key-game-level-frames level))
                                      (length attempts))
                                   ?-)))))))))

(defun key-game-header--center ()
  "Centered text for the key game header."
  (with-slots (title) (symbol-value key-game)
    (if (equal title (car (alist-get 'title key-game-header--cache)))
        (cdr (alist-get 'title key-game-header--cache))
      (cdr
       (setf (alist-get 'title key-game-header--cache)
             (cons
              title
              (concat (propertize " " 'display `(space :align-to (- center ,(/ (length title) 2))))
                      title)))))))

(defun key-game-header--right ()
  "Right-aligned text for the key game header."
  (with-slots (level suspended) (key-game-state)
    (when (not suspended)
      (let ((desc (key-game-level-description level)))
        (if (equal desc (car (alist-get 'level key-game-header--cache)))
            (cdr (alist-get 'level key-game-header--cache))
          (cdr
           (setf (alist-get 'level key-game-header--cache)
                 (cons
                  desc
                  (concat (propertize " " 'display `(space :align-to (- right ,(length desc))))
                          desc)))))))))

;; Commands

(defun key-game-continue ()
  "Retry the current level or move to the next."
  (interactive)
  (with-slots (level suspended attempts frame
                     frame-complete frame-cleared overlay)
      (key-game-state)
    (with-slots (frames outro random) level
      (cond
       (suspended
        (when frame
          (setf suspended nil)
          (key-game--draw-frame)
          (key-game--set-overlay 'neutral)))
       ((eq frame outro)
        (funcall key-game (key-game--next-level level)))
       ((or (not frame-complete) (not frame-cleared))
        (setf frame-complete nil)
        (key-game--draw-frame))
       ((eq (length attempts) (length frames))
        (setf frame outro)
        (key-game--draw-frame)
        (key-game--set-overlay 'level-complete))
       (t
        (setf frame (key-game--next-frame frames attempts random)
              frame-complete nil
              frame-cleared nil)
        (push (cons frame 0) attempts)
        (key-game--draw-frame))))))

(defun key-game-menu ()
  "Draw the main menu for the current key game."
  (interactive)
  (key-game--clear-buffer)
  (with-slots (suspended frame) (key-game-state)
    (setf suspended t)
    (with-slots (title prefix message levels) (symbol-value key-game)
      (let ((inhibit-read-only t))
        (newline 2)
        (if message (insert message))
        (when frame
          (newline 2)
          (insert (substitute-command-keys
                   "Press \\[key-game-continue] to continue your saved game.")))
        (dolist (level (reverse levels))
          (with-slots (description score frames) level
            (newline 2)
            (insert-button description 'action
                           `(lambda (_btn) (,key-game ,level)))
            (when score
              (newline)
              (insert (format "High score: %d%% (latest: %d%%)"
                              (/ (* 100 (cdr score)) (length frames))
                              (/ (* 100 (car score)) (length frames)))))))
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
               attempts suspended)
      (key-game-state)
    (when (not (or level current))
      (user-error "No level in progress"))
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
      (push (cons frame 0) attempts)))
  (key-game--draw-frame))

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

;; key-game-mode

(define-minor-mode key-game-mode
  "Key game minor mode."
  :lighter " Key game"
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
        (add-hook 'post-command-hook #'key-game--post-command-function nil t)
        (setq header-line-format
              '(""
                (:eval (key-game-header--stats))
                (:eval (key-game-header--center))
                (:eval (key-game-header--right)))))
    (remove-hook 'post-command-hook #'key-game--post-command-function t)
    (setq header-line-format nil)))

;; Helper commands

(defun key-game-capture (n)
  "Capture the latest N events and display them."
  (interactive "Nn: ")
  (letrec ((key-game--capture-hook
            (let ((i -1))
              (lambda ()
                (when (= (cl-incf i) n)
                  (remove-hook 'post-command-hook key-game--capture-hook t)
                  (pp (key-game--lossage n)))))))
    (add-hook 'post-command-hook key-game--capture-hook nil t)))

;;;; Macros

(cl-defmacro key-game (name doc-string
                            &key title message setup read-only
                            (prefix "C-c")
                            (mode 'fundamental-mode)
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

READ-ONLY is a boolean whether to turn on `read-only-mode' by default.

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
        (game (make-key-game :title title
                             :message message))
        (make-level (intern (format "%s-level" name))))
    (when prefix
      (setf (key-game-prefix game) prefix))
    `(progn
       (defconst ,name ,game
         ,(concat "Definition of " title "."))
       (defconst ,state ,(make-key-game-state)
         ,(concat "The current state of " title "."))
       (defun ,name (&optional level)
         ,doc-string
         (interactive
          (when current-prefix-arg
            (list
             (if (numberp current-prefix-arg)
                 (key-game--get-level current-prefix-arg ,name)
               (key-game--choose-level ,name)))))
         (switch-to-buffer
          (get-buffer-create ,(format "*%s*" title)))
         (setq-local key-game ',name)
         (if level
             (key-game-start-level level)
           (key-game-menu)))
       :autoload-end
       (function-put ',make-level 'key-game t) ; Used for `font-lock-mode'
       (cl-defmacro ,make-level (name doc-string &rest frames
                                      &key next random
                                      (mode ',mode)
                                      (read-only ,read-only)
                                      (setup ',setup)
                                      (max-attempts ,max-attempts)
                                      (success-message ,success-message)
                                      (failure-message ,failure-message)
                                      &allow-other-keys)
         ,(key-game--level-macro-docs name)
         (declare (indent 1) (doc-string 2) (autoload-macro expand))
         (ignore next)
         (let* ((level-sym (intern (format "%s-%s" ',name name)))
                (level (make-key-game-level
                        :description doc-string
                        :random random)))
           (apply #'key-game--level-add-frames level
                  :mode mode
                  :read-only read-only
                  :setup setup
                  :max-attempts max-attempts
                  :success-message success-message
                  :failure-message failure-message
                  frames)
           `(progn
              (defconst ,level-sym ,level)
              (with-slots (levels) ,',name
                (if (memq ,level-sym levels)
                    (setcar (memq ,level-sym levels)
                            ,level)
                  (push ,level levels)))
              (defun ,level-sym ()
                     ,doc-string
                     (interactive)
                     (,',name ,level-sym))))))))

;;;; Utility expressions:

(defun key-game-state ()
  "Get the value of the current state of `key-game'."
  (symbol-value (intern (format "%s-state" key-game))))

(defun key-game--level-macro-docs (name)
  "Create docs for the level creation macro NAME."
  (format "Create a new level for `%s' named NAME.

DOC-STRING will be used to create the menu entry.

NEXT is ignored.

If RANDOM is non-nil, display all specified FRAMES in a random
order.

READ-ONLY is a boolean whether to turn on `read-only-mode' by default in
this level.

MODE is the default major mode to use for each frame.  Appending
\"-mode\" to this parameter is optional.

SETUP can be an expression run before each frame.

MAX-ATTEMPTS is the maximum number of attempts for each frame before
showing the answer.

SUCCESS-MESSAGE is a message to be displayed after each frame is
completed, and FAILURE-MESSAGE is displayed on a frame failure.

The rest of the arguments FRAMES should be either `intro', `outro' or
`frame' macro calls.  One `intro' can be specified and will always be
displayed first, and similarly for `outro'.  If an `outro' is not
specified, a default outro frame will display the score for the level
after it is completed.

Each `frame' specified will be displayed in the order they are defined
unless RANDOM is non-nil.

  (frame &rest init
    &key sequence command keys condition no-stats hints
         mode read-only success-message failure-message max-attempts
    &allow-other-keys)

    Register a challenge frame for the current level.  Completed frames
    will contribute to a level's overall score.

    A SEQUENCE can be specified for the frame.  Otherwise, a continue
    message will be displayed immediately.

    SEQUENCE is a list of command symbols or key strings which should be
    entered by the player in the order they are defined.  If a member is
    itself a list, the first symbol should be `or' and the rest of the
    list are all valid commands or keys for the player to enter.  For
    example:

      :sequence (\"a\" \"b\" \"c\"
                 next-line
                 (or backward-word backward-sexp))

    Means the user should type \"abc\", navigate to the next line, and
    then either move backward a single word or backward a single
    s-expression in order to complete this frame.  COMMANDS or KEYS are
    deprecated aliases for SEQUENCE.

    CONDITION is an s-expression which will be evaluated after SEQUENCE
    is satisfied.  If it returns a non-nil value, the frame is
    considered complete, otherwise it is considered failed.

    If NO-STATS is non-nil, the statistics will be hidden from the
    header line.

    HINTS is an association list of (MIN-ATTEMPTS . HINT), where
    MIN-ATTEMPTS is a number and HINT is either a string to show or the
    symbol `answer' to display the answer.

    READ-ONLY is a boolean whether to turn on `read-only-mode' by
    default in this level.

    MODE is the default major mode to use for each frame.  Appending
    \"-mode\" to this parameter is optional.

    MAX-ATTEMPTS is the maximum number of attempts for the frame before
    showing the answer, if HINTS are not provided.

    SUCCESS-MESSAGE is a message to be displayed after each frame is
    completed, and FAILURE-MESSAGE is displayed on a frame failure.

    The rest of the arguments INIT are evaluated with a blank buffer.
    If the first element is a string, that string will be printed to the
    buffer with command names substituted with key descriptions via
    `substitute-command-keys'.

    For example:

      (frame
       :sequence (\"o\" \"h\")
       \"Type the letter `o', then `h': \")

  (intro ...)

    Create an intro frame for the current level.  Intro frames won't
    contribute to a level's overall score.  The arguments are the same
    as for (frame ...)

  (outro ...)

    Create an level-completion frame for the current level.  Outro
    frames won't contribute to a level's overall score.  The arguments
    are the same as for (frame ...)"
          name))

(defun key-game--level-add-frames (level &rest frames)
  "Create and register a FRAMES with LEVEL."
  (declare (indent 1))
  (let (level-options)
    (while (keywordp (car frames))
      (if (memq (car frames) '(:next :random))
          (setq frames (cddr frames))
        (push (pop frames) level-options)
        (push (pop frames) level-options)))
    (setq level-options (reverse level-options))
    (cl-labels ((frame* (&rest init)
                  (let (frame-options sequence)
                    (while (keywordp (car init))
                      (if (memq (car init) '(:sequence :commands :keys))
                          (setq sequence (cadr init)
                                init (cddr init))
                        (push (pop init) frame-options)
                        (push (pop init) frame-options)))
                    (setq frame-options (reverse frame-options))
                    (when (stringp (car init))
                      (push `(save-excursion
                               (insert (substitute-command-keys
                                        ,(pop init))))
                            init))
                    (let ((mode (or (plist-get level-options :mode)
                                    (plist-get frame-options :mode)
                                    'fundamental-mode)))
                      (unless (string-suffix-p "-mode" (symbol-name mode))
                        (setq mode (intern (format "%s-mode" mode))))
                      (apply #'make-key-game-frame
                             :mode mode
                             :sequence sequence
                             :init `(lambda ()
                                      ,(prog1 (plist-get level-options :setup)
                                         (cl-remf level-options :setup))
                                      ,@init)
                             (append frame-options level-options))))))
      (mapc
       (lambda (f)
         (pcase (pop f)
           ('frame (push (apply #'frame* f) (key-game-level-frames level)))
           ('intro (setf (key-game-level-intro level) (apply #'frame* f)))
           ('outro (setf (key-game-level-outro level) (apply #'frame* f)))))
       frames)
      (unless (key-game-level-outro level)
        (setf (key-game-level-outro level)
              (frame* :mode 'fundamental-mode
                      :read-only t
                      '(with-slots (description frames)
                           (key-game-state-level (key-game-state))
                         (insert "\n\nCongratulations!\n\nYou've completed "
                                 description)
                         (goto-char (point-min)))))))))

(defun key-game--post-command-function ()
  "React to the current win state of the current frame."
  (when key-game-mode
    (with-slots (suspended frame frame-complete frame-cleared attempts
                           skip-command level)
        (key-game-state)
      (unless (or suspended (not frame) frame-complete)
        (cond
         ((not (key-game-frame-sequence frame))
          (setf frame-complete t
                frame-cleared t)
          (unless (eq frame (key-game-level-outro level))
            (key-game--set-overlay 'neutral)))
         (skip-command (setf skip-command nil))
         (t
          (pcase (key-game--check-frame frame)
            ('partial) ;; noop
            ('t
             (setf frame-complete t
                   frame-cleared t)
             (key-game--log-attempt frame attempts)
             (when (eq (length (key-game-level-frames level))
                       (length attempts))
               (key-game--log-score level attempts))
             (key-game--set-overlay 'success))
            ('nil
             (setf frame-complete t)
             (key-game--log-attempt frame attempts)
             (key-game--set-overlay 'failure)))))))))

(defun key-game--log-attempt (frame attempts)
  "Log an attempt for FRAME in ATTEMPTS."
  (if (eq frame (caar attempts))
      (incf (cdar attempts))
    (push (cons frame 1) attempts)))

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

(defun key-game--get-level (n &optional game)
  "Get the Nth level from GAME or the current `key-game'."
  (nth (1- n) (reverse (key-game-levels (or game key-game)))))

(defun key-game--choose-level (&optional game)
  "Choose a level for the key-game GAME or the current `key-game'."
  (let* ((levels (key-game-levels (or game key-game)))
         (choices (mapcar
                   (lambda (l)
                     (cons (key-game-level-description l) l))
                   levels)))
    (cdr (assoc (completing-read "Level: " choices nil 'confirm)
                choices))))

(defun key-game--next-level (level)
  "Get the next level in the key game after LEVEL, if it exists."
  (cadr (memq level (reverse (key-game-levels
                              (symbol-value key-game))))))

(defun key-game--next-frame (frames attempts &optional random)
  "Get the next frame in FRAMES based based on previous ATTEMPTS.

If RANDOM is non-nil, choose randomly from unattempted frames."
  (if random
      (let ((remaining (seq-filter
                        (lambda (f) (not (alist-get f attempts)))
                        frames)))
        (nth (random (length remaining)) remaining))
    (if attempts
        (cadr (memq (caar attempts) frames))
      (car frames))))

(defun key-game--clear-buffer (&optional mode)
  "Setup a cleared key-game buffer with major mode MODE."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (funcall (or mode 'fundamental-mode))
    (key-game-mode)
    (read-only-mode)
    (remove-overlays)
    (setf (key-game-state-overlay (key-game-state))
          (make-overlay 0 0))))

(defun key-game--draw-frame ()
  "Draw the current frame to the buffer."
  (with-slots (level frame skip-command) (key-game-state)
    (with-slots (mode read-only init) frame
      (key-game--clear-buffer mode)
      (unless read-only (read-only-mode -1))
      (setf skip-command t)
      (let ((inhibit-read-only t))
        (funcall init)))))

(defun key-game--lossage (n)
  "Get the N latest keys and commands."
  (let ((lossage (seq-into (reverse (recent-keys t)) 'list))
        result)
    (while-let (((<= (length result) n))
                (test (pop lossage)))
      (if (atom test)
          (push test (caar result))
        (when (caar result)
          (setf (caar result) (key-description (caar result))))
        (push (cons nil (cdr test)) result)))
    (cdr result)))

(defun key-game--eq (test correct)
  "Check if TEST list is equal to specification CORRECT.

CORRECT is a list equal in length to TEST.  Each element may
either be an atom, which will be compared directly, or a list
starting with `or', in which case check if TEST element is a
member of the list."
  (not
   (catch 'mismatch
     (while-let (((and test correct))
                 (p (pop test))
                 (c (pop correct)))
       (if (atom c)
           (unless (or (equal (car p) c)
                       (equal (cdr p) c))
             (throw 'mismatch t))
         (pop c) ;; `or' keyword
         (unless (or (member (car p) c)
                     (member (cdr p) c))
           (throw 'mismatch t)))))))

(defun key-game--check-frame (frame)
  "Check FRAME for completion.

If the frame is complete, return t.  If partially complete,
return `partial'.  Otherwise, return nil"
  (catch 'result
    (with-slots (sequence condition) frame
      (let ((seq (copy-sequence sequence))
            (loss (key-game--lossage (length sequence))))
        (while seq
          (if (key-game--eq loss seq)
              (throw 'result
                     (if (= (length seq) (length sequence))
                         (or (not condition) (funcall condition))
                       'partial))
            (pop loss)
            (setq seq (butlast seq))))))
    nil))

(defun key-game--set-overlay (state)
  "Set the overlay to STATE.

STATE can be one of the following: `neutral', `success', `failure', or
`level-complete', to display relevant commands for each state in the
overlay.  Any other value for STATE will reset the overlay to show
nothing."
  (with-slots (level attempts overlay frame) (key-game-state)
    (move-overlay overlay (point-max) (point-max))
    (overlay-put
     overlay 'after-string
     (substitute-command-keys
      (pcase state
        ('neutral
         "\n\n\nPress \\[key-game-continue] to continue.")
        ('success
         (concat "\n\n\n" (key-game-frame-success-message frame)
                 " Press \\[key-game-continue] to continue."))
        ('failure
         (concat "\n\n\n" (key-game-frame-failure-message frame)
                 " Press \\[key-game-continue] to try again."
                 (key-game--hint frame attempts
                                 (key-game-frame-max-attempts frame))))
        ('level-complete
         (concat
          (with-slots (score frames) level
            (if score
                (format "\n\n\nScore: %d%%" (/ (* 100 (car score))
                                               (length frames)))
              ""))
          "\n\n\nPress \\[key-game-continue] to "
          (if (key-game--next-level level)
              "continue to the next level."
            "return to the main menu")
          "\n\nPress \\[key-game-start-level] to restart this level."
          "\n\nPress \\[key-game-menu] to return to the main menu.")))))))

(defun key-game--hint (frame attempts max-attempts)
  "Get hints for FRAME using ATTEMPTS.

MAX-ATTEMPTS is the number of failed attempts for the frame before
showing the answer."
  (with-slots (sequence hints) frame
    (let ((answer (concat "\n\nAnswer: "
                          (mapconcat
                           (lambda (c)
                             (propertize (format "%s" c) 'font-lock-face 'help-key-binding))
                           sequence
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
