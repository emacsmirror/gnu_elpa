;;; org-yaa-test-smoke.el --- Smoke tests for org-yaa -*- lexical-binding: t -*-

(require 'org-yaap)

(ert-deftest org-yaap-smoke-add ()
  "Adds two numbers together."
  (should (= 17 (org-yaap-add 9 8))))
