;;; key-game-tests.el --- Tests for key-game -*- lexical-binding: t; -*-

(require 'key-game)

(key-game test
  "A test game."
  :title "Test"
  :message "Welcome."
  :init (message "Init")
  test-level-1
  test-level-2)

;;;; Level 1:

(key-game-level test-level-1
  "Level 1: Test"
  :intro test-level-1-intro
  :next test-level-2)

(key-game-frame test-level-1-intro
  :read-only t
  (insert "Test introduction."))

;;;; Level 2:

(key-game-level test-level-2
  "Level 2: More tests"
  test-level-2-1)

(key-game-frame test-level-2-1
  :read-only t
  :commands (forward-word)
  (insert (substitute-command-keys "Press \\[forward-word].")))
