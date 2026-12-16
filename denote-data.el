;;; denote-data.el --- In-memory cache for Denote -*- lexical-binding: t -*-

;; Copyright (C) 2026  Free Software Foundation, Inc.

;; Author: Protesilaos <info@protesilaos.com>
;; Maintainer: Protesilaos <info@protesilaos.com>
;; URL: https://github.com/protesilaos/denote-data
;; Version: 0.0.0
;; Package-Requires: ((emacs "28.1") (denote "4.3.0"))

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; An optional, in-memory cache that can speed up all sorts of Denote
;; operations, such as for retrieving backlinks and finding the path
;; to a given Denote identifier.  Enable `denote-data-mode' and the
;; rest will happen in the background.  Re-enable the mode if you ever
;; need to rebuild the cache.
;;
;; If you are happy with your current use of Denote, you do not need
;; `denote-data'.
;;
;; This package can open up new possibilities for package developers.
;; Its data can be used to display a graph or other visuals, to
;; perform `completion-at-point-functions', and more.

;;; Code:

(require 'denote)
(eval-when-compile (require 'cl-lib))

(defgroup denote-data nil
  "In-memory cache for Denote."
  :group 'denote)

(defcustom denote-data-asynchronous-build-variables-extra nil
  "List of variables to consider in the asynchronous build of `denote-data'.
The value is a list of symbols, each of which is related to the
configuration of Denote, like `denote-data-asynchronous-build-variables-core'.

Users that want to affect what `denote-data' accounts for should add to
this variable's value before `denote-data' is created or updated, such
as before `denote-data-mode' is enabled or `denote-data-write-all' is
called."
  :type '(repeat variable)
  :package-version '(denote-data . "0.1.0"))

;;;; The cache with `denote-data'

;; TODO 2026-10-12: Maybe we can leverage the `file-attribute-modification-time'
;; to do this sort of thing: check files for newer modified time and
;; only then update the cache.
(cl-defstruct (denote-data-entry (:constructor denote-data-entry-create))
  "Data structure of a Denote file."
  (identifier nil :documentation "The file IDENTIFIER." :type string)
  (signature nil :documentation "The file SIGNATURE." :type string)
  (title nil :documentation "The file TITLE." :type string)
  (keywords nil :documentation "The file KEYWORDS as a string." :type string)
  (path nil :documentation "The file PATH." :type string)
  (links nil :documentation "The LINKS as a list of identifiers (strings)." :type list))

(defvar denote-data (make-hash-table :test #'equal)
  "Hash table of `denote-directories' hash tables.")

(defun denote-data--get-current-table (&optional build)
  "Return the `denote-data' hash table for `denote-directories'.
If no hash table exists and BUILD is non-nil, build it synchronously."
  (let ((key (denote-directories)))
    (or (gethash key denote-data)
        (when build
          (denote-data-write-all)
          (gethash key denote-data)))))

;;;;; Prepare the cache

(defvar denote-data--content-fns
  '((title . denote-data--get-contents-title)
    (links . denote-data--get-contents-links))
  "List of entries to read data from a file for `denote-data--get-contents'.
Each element is a cons cell of the form (SYMBOL . FUNCTION), where
SYMBOL corresponds to a slot in `denote-data-entry' and thus describes
what FUNCTION is about.")

(defun denote-data--get-contents-title (file-supported-p _identifer file-type)
  "Return title of FILE-TYPE for `denote-data--get-contents'.
Do it when FILE-SUPPORTED-P is non-nil."
  (when file-supported-p
    (goto-char (point-min))
    (when-let* ((regexp (denote--title-key-regexp file-type))
                (value-fn (denote--title-value-reverse-function file-type))
                (_ (re-search-forward regexp nil t 1)))
      (funcall value-fn (buffer-substring-no-properties (point) (line-end-position))))))

(defun denote-data--get-contents-links (file-supported-p _identifier file-type)
  "Return denote: links of FILE-TYPE for `denote-data--get-contents'.
Do it when FILE-SUPPORTED-P is non-nil."
  (when-let* ((_ file-supported-p)
              (regexp (denote--link-in-context-regexp file-type)))
    (denote-link--collect-identifiers regexp)))

(defun denote-data--get-contents (file)
  "Read FILE contents and return relevant `denote-data'.
Do not read FILE contents if FILE has
`denote-encryption-file-extensions' or does not conform with
`denote-file-is-writable-and-supported-p'.

Do so by using the `denote-data--content-fns'."
  (let ((file-supported-p (denote-file-is-writable-and-supported-p file))
        (identifier (denote-retrieve-filename-identifier file))
        (file-type (denote-filetype-heuristics file))
        (data nil))
    (with-temp-buffer
      (cond
       ;; NOTE 2026-10-21: Maybe we need a more general approach to
       ;; how we `insert-file-contents' when dealing with encrypted
       ;; files, but this is the only case I am aware of right now
       ;; where we can run into problems.
       ((when-let* ((extension (file-name-extension file :period))
                    (_ (member extension denote-encryption-file-extensions)))
          (setq file-supported-p nil)
          t))
       (file-supported-p
        (insert-file-contents file)))
      (pcase-dolist (`(,slot . ,fn) denote-data--content-fns)
        (when-let* ((return (funcall fn file-supported-p identifier file-type)))
          (push (cons slot return) data))))
    data))

(defun denote-data--for-cache-p (file)
  "Return non-nil if FILE should be cached."
  (and (file-exists-p file)
       (denote-file-has-denoted-filename-p file)
       (denote-file-is-in-denote-directory-p file)))

(defun denote-data-write-entry (file)
  "Write data about FILE to `denote-data' and return the new entry.
Return nil if FILE does not satisfy `denote-data--for-cache-p'."
  (when-let* ((_ (denote-data--for-cache-p file))
              (identifier (denote-retrieve-filename-identifier file)))
    (let* ((title (denote-retrieve-filename-title file))
           (signature (denote-retrieve-filename-signature file))
           (keywords (denote-retrieve-filename-keywords file))
           (data (denote-data--get-contents file))
           (contents-title (alist-get 'title data))
           (links (alist-get 'links data))
           (slots (list :identifier identifier
                        :title (or contents-title title)
                        :signature signature
                        :keywords keywords
                        :path file
                        :links links))
           (entry (apply 'denote-data-entry-create slots)))
      (when-let* ((table (denote-data--get-current-table)))
        (puthash identifier entry table)))))

;; NOTE 2026-10-27: If I do `clrhash', then I get confusing output
;; from `hash-table-keys' and `hash-table-size'.  The former returns
;; nil, which is what I expect, but the latter returns the length that
;; the hash-table had.  Indeed, if I check the Help buffer it still
;; shows #<hash-table equal 0/N...>.  I guess this is normal, so I
;; will keep it this way for now.
(defun denote-data-clear (&optional all)
  "Clear `denote-data' for the current `denote-directories'.
With optional ALL, clear all of `denote-data' which may include the hash
tables of individual silos (a silo is a directory-local value of the
variable `denote-directory')."
  (if all
      (setq denote-data (clrhash denote-data))
    (remhash (denote-directories) denote-data)))

(defvar denote-data-after-change-functions nil
  "Abnormal hook called after `denote-data' changes.
Each function is called with one argument: the identifier whose entry
was written or removed, or nil if all of `denote-data' changed.")

;; FIXME 2026-10-05: I just realised that in `denote-get-path-by-id'
;; we actually check if there are multiple files with the same
;; identifier (`denote--get-path-by-id-pick-likely-authoritative-file').
;; But here we will not have that flexibility because there will be
;; only one entry in the hash-table.  Maybe that logic should be built
;; into how we build up the cache in `denote-data-write-all'?  Or
;; maybe that goes even deeper into `denote--directory-get-files'?

(defun denote-data-write-all (&optional force)
  "Write all files in the variable `denote-directory' to `denote-data'.
Only write files that satisfy `denote-file-has-denoted-filename-p'.

With optional FORCE build up the cache again even if this function was
already called for the current `denote-directories'."
  (let ((key (denote-directories)))
    (if (or force (null (gethash key denote-data)))
        (prog2 (remhash key denote-data)
            (if-let* ((files (denote--directory-get-files)))
                (progn
                  (puthash key (make-hash-table :test #'equal) denote-data)
                  (dolist-with-progress-reporter (file files) "`denote-data' processing files..."
                    (denote-data-write-entry file))
                  t)
              (denote-data-mode--off)
              (message "No files; nothing to add to `denote-data'")
              nil)
          (run-hook-with-args 'denote-data-after-change-functions nil))
      (message "Data already exists; call `denote-data-write-all' with FORCE if needed")
      nil)))

;;;;; Operate on a single `denote-data' entry

(defun denote-data-get (identifier)
  "Get data about IDENTIFIER in `denote-data'."
  (when-let* ((table (denote-data--get-current-table :build)))
    (gethash identifier table)))

(defun denote-data-update ()
  "Call `denote-data-write-entry' with variable `buffer-file-name'.
Use this as part of `after-save-hook' or related.  Otherwise use
`denote-data-write-entry'."
  (when-let* ((entry (denote-data-write-entry buffer-file-name))
              (identifier (denote-data-entry-identifier entry)))
    (run-hook-with-args 'denote-data-after-change-functions identifier)
    entry))

(defun denote-data-remove-file (file)
  "Remove FILE from `denote-data' and return its identifier.
FILE may be a file path or the identifier.  Return nil if FILE is not in
`denote-data'."
  (when-let* ((table (denote-data--get-current-table))
              (id (denote-retrieve-filename-identifier file))
              (_ (gethash id table)))
    (remhash id table)
    (message "Removed file with identifier `%s' from `denote-data'" id)
    (run-hook-with-args 'denote-data-after-change-functions id)
    id))

(defun denote-data-post-rename-update (old-identifier identifier title keywords signature new-name)
  "Function to add to `denote-after-rename-functions'.
The arguments OLD-IDENTIFIER, IDENTIFIER, TITLE, KEYWORDS, SIGNATURE,
NEW-NAME have the meaning of that hook.

Return the new entry in `denote-data', or nil if NEW-NAME does not
satisfy `denote-data--for-cache-p'."
  (when-let* ((_ (denote-data--for-cache-p new-name))
              (table (denote-data--get-current-table)))
    (remhash old-identifier table)
    (let* ((data (denote-data--get-contents new-name))
           (links (alist-get 'links data))
           (slots (list :identifier identifier
                        :title title
                        :signature signature
                        :keywords (denote-keywords-combine keywords)
                        :path new-name
                        :links links))
           (entry (apply 'denote-data-entry-create slots)))
      (puthash identifier entry table)
      (unless (equal old-identifier identifier)
        (run-hook-with-args 'denote-data-after-change-functions old-identifier))
      (run-hook-with-args 'denote-data-after-change-functions identifier)
      entry)))

;;;;; The asynchronous call to build the `denote-data'

(defvar denote-data-write-all-asynchronous-process nil
  "Process object of `denote-data--write-all-asynchronous'.")

(defun denote-data--cancel-asynchronous ()
  "Cancel the asynchronous write process."
  (when (and denote-data-write-all-asynchronous-process
             (process-live-p denote-data-write-all-asynchronous-process))
    (kill-process denote-data-write-all-asynchronous-process)
    (setq denote-data-write-all-asynchronous-process nil)))

(defvar denote-data-mode)

(defun denote-data--write-all-asynchronous-sentinel-done (data)
  "Set the `denote-data' to DATA as part of the process sentinel."
  (when denote-data-mode
    (denote-data-mode--enable))
  (maphash
   (lambda (key table)
     (puthash key table denote-data))
   data)
  (run-hook-with-args 'denote-data-after-change-functions nil))

(defun denote-data-mode--off ()
  "Switch off the `denote-data-mode'."
  (when denote-data-mode
    (denote-data-mode--disable)
    (denote-data-mode -1)))

(defun denote-data--write-all-asynchronous-sentinel-fail ()
  "Handle case where `denote-data' failed."
  (denote-data-mode--off)
  (message "Could not generate `denote-data' asynchronously"))

(defun denote-data--write-all-asynchronous-sentinel (process event)
  "Process sentinel for `denote-data--write-all-asynchronous'.
PROCESS and EVENT are the arguments described in Info node `(elisp) Sentinels'."
  (cond
   ((string= event "finished\n")
    (when-let* ((buffer-process (process-buffer process)))
      (with-current-buffer buffer-process
        (goto-char (point-min))
        (let ((data (read (current-buffer))))
          (cond
           ((not (hash-table-p data))
            (denote-data--write-all-asynchronous-sentinel-fail)
            (message "Could not get hash-table"))
           ((zerop (hash-table-count data))
            (denote-data-mode--off)
            (message "No files; nothing to add to `denote-data'"))
           (t
            (denote-data--write-all-asynchronous-sentinel-done data)))))))
   ((string-match-p "\\(exited abnormally\\|failed with code\\)" event)
    (denote-data--write-all-asynchronous-sentinel-fail))))

(defun denote-data--write-all-asynchronous-progress-pipe-filter (process string)
  "Process filter for `make-pipe-process' of `denote-data--write-all-asynchronous'.
PROCESS and STRING are the arguments described in Info node `(elisp)
Filter Functions'."
  ;; I learnt about `message-log-max' from `progress-reporter--pulse-characters'.
  (let ((message-log-max nil))
    (message "%s" (string-trim string))
    (when-let* ((buffer-pipe (process-buffer process)))
      (with-current-buffer buffer-pipe
        (save-excursion
          (goto-char (point-max))
          (insert string))))))

(defun denote-data--write-all-asynchronous-get-buffer (name)
  "Return buffer with NAME for `denote-data--write-all-asynchronous'."
  (let ((buffer (get-buffer-create name)))
    (with-current-buffer buffer
      (erase-buffer))
    buffer))

(defvar denote-data-asynchronous-build-variables-core
  '( denote-directory denote-file-type denote-file-types
     denote-file-name-components-order denote-excluded-directories-regexp
     denote-keywords-to-not-infer-regexp denote-excluded-files-regexp
     denote-file-name-slug-functions)
  "List of variables to consider in the asynchronous build of `denote-data'.
These are combined with `denote-data-asynchronous-build-variables-extra'.")

(defun denote-data--get-user-configuration ()
  "Return user configuration for `denote-data--write-all-asynchronous'."
  (let ((all-variables (append denote-data-asynchronous-build-variables-core denote-data-asynchronous-build-variables-extra)))
    (prin1-to-string
     `(setq ,@(mapcan
               (lambda (sym) (list sym (macroexp-quote (symbol-value sym))))
               all-variables)))))

(defun denote-data--write-all-asynchronous (&optional force)
  "Call `denote-data-write-all' in a separate process.
With optional FORCE run the process again even if it was already called
before."
  (when (or force (null (gethash (denote-directories) denote-data)))
    (let* ((buffer-output (denote-data--write-all-asynchronous-get-buffer " *denote-data*"))
           (buffer-error (denote-data--write-all-asynchronous-get-buffer " *denote-data-error*"))
           (denote-source-file (or (locate-library "denote")
                                   (error "File denote.el is not in the `load-path'")))
           (denote-data-source-file (or (locate-library "denote-data")
                                        (error "File denote-data.el is not in the `load-path'")))
           (progress-pipe (make-pipe-process
                           :name "denote-data-progress-pipe"
                           :buffer buffer-error
                           :filter #'denote-data--write-all-asynchronous-progress-pipe-filter))
           (emacs-binary (expand-file-name invocation-name invocation-directory))
           (user-options (denote-data--get-user-configuration))
           (command (list emacs-binary "--batch" "-Q" "-l" denote-source-file "-l" denote-data-source-file
                          "--eval" (format "(progn %s (denote-data-write-all) (prin1 denote-data))" user-options)))
           (process (make-process
                     :name "denote-data"
                     :buffer buffer-output
                     :stderr progress-pipe
                     :command command
                     :sentinel #'denote-data--write-all-asynchronous-sentinel)))
      (setq denote-data-write-all-asynchronous-process process))))

;;;;; The `denote-data-mode'

(defun denote-data-get-identifiers ()
  "Return all identifiers as a hash-table.
Include `denote-get-buffer-file-names'."
  (let* ((table (make-hash-table :test #'equal))
         (buffer-file-names (denote-get-buffer-file-names))
         (buffer-identifiers (mapcar #'denote-retrieve-filename-identifier buffer-file-names))
         (cached-identifiers (hash-table-keys denote-data))
         (all-identifiers nil))
    (setq all-identifiers (seq-uniq (append buffer-identifiers cached-identifiers)))
    (dolist (identifier all-identifiers)
      (puthash identifier t table))
    table))

(defun denote-data-get-files ()
  "Return list of files in `denote-data'."
  (let ((files nil))
    (when-let* ((table (denote-data--get-current-table :build)))
      (maphash
       (lambda (_key value)
         (when-let* ((path (denote-data-entry-path value)))
           (push path files)))
       table))
    files))

(defun denote-data-get-keywords-all (&optional files-matching-regexp)
  "Return keywords found in files, optionally FILES-MATCHING-REGEXP.
Respect `denote-keywords-to-not-infer-regexp' and do not remove any duplicates."
  (let ((keywords nil))
    (when-let* ((table (denote-data--get-current-table :build)))
      (maphash
       (lambda (_key value)
         (when-let* ((path (denote-data-entry-path value))
                     (relative-path (denote--get-file-name-relative-to-directories path (denote-directories)))
                     (file-keywords (denote-data-entry-keywords value))
                     (file-keywords-list (split-string file-keywords "_" :omit-nulls))
                     (final-keywords (denote--infer-keywords-from-files-filter file-keywords-list)))
           (if files-matching-regexp
               (when (string-match-p files-matching-regexp relative-path)
                 (push final-keywords keywords))
             (push final-keywords keywords))))
       table))
    (flatten-list keywords)))

;; TODO 2026-10-05: We need to deal with the scenario where one
;; identifier is shared by multiple files.  This can happen, for
;; example, if the Org file is exported to an HTML file which is
;; stored in the same directory.  The exported file has the same name
;; as the original except for a different file type extension.
(defun denote-data-get-path (identifier)
  "Return file path of IDENTIFIER."
  (when-let* ((entry (denote-data-get identifier))
              (path (denote-data-entry-path entry)))
    path))

;; This is because the original function is called with a FILE
;; argument, as in `denote-get-backlinks-as-files-function'.  Maybe
;; long-term we should change everything to expect an IDENTIFIER
;; instead.
(defun denote-data--resolve-file-identifier (arg)
  "Return ARG identifier if it is a file, else return ARG."
  (if (denote-data--for-cache-p (expand-file-name arg))
      (denote-retrieve-filename-identifier arg)
    arg))

(defun denote-data-get-backlinks-files-only (identifier)
  "Return list of FILES that link to file with IDENTIFIER.
Also see `denote-data-get-backlinks'."
  (let ((id (denote-data--resolve-file-identifier identifier))
        (files nil))
    (when-let* ((table (denote-data--get-current-table :build)))
      (maphash
       (lambda (_key value)
         (when-let* ((path (denote-data-entry-path value))
                     (links (denote-data-entry-links value))
                     (_ (member id links)))
           (push path files)))
       table))
    files))

(defun denote-data-get-title (identifier)
  "Return title of file with IDENTIFIER."
  (when-let* ((id (denote-data--resolve-file-identifier identifier))
              (entry (denote-data-get id)))
    (denote-data-entry-title entry)))

(defun denote-data-get-signature (identifier)
  "Return signature of file with IDENTIFIER."
  (when-let* ((id (denote-data--resolve-file-identifier identifier))
              (entry (denote-data-get id)))
    (denote-data-entry-signature entry)))

(defun denote-data-get-keywords (identifier)
  "Return keywords of file with IDENTIFIER as a string."
  (when-let* ((id (denote-data--resolve-file-identifier identifier))
              (entry (denote-data-get id)))
    (denote-data-entry-keywords entry)))

(defun denote-data-get-backlinks (identifier)
  "Return an xref alist of backlinks for IDENTIFIER.
Also see `denote-data-get-backlinks-files-only'."
  (when-let* ((backlinks (denote-data-get-backlinks-files-only identifier)))
    (let ((backlinks-by-file-type (denote--get-files-by-file-type backlinks)))
      (denote--make-xref-alist identifier backlinks-by-file-type))))

;;;;; Support for `denote-sequence'

(defvar denote-sequence-get-all-files-function)
(defvar denote-sequence-get-path-function)
(defvar denote-sequence-hierarchy-get-title-function)

(declare-function denote-sequence-p "denote-sequence" (sequence))

(defun denote-data-sequence-get-all-files (&optional files as-sequence-path-pairs)
  "Return all `denote-data' file paths with a sequence per `denote-sequence-p'.
With optional FILES consider only those.  With optional
AS-SEQUENCE-PATH-PAIRS return a list of cons cells in the form
of (SEQUENCE . PATH)."
  (let ((pairs nil))
    (if files
        (dolist (file files)
          (when-let* ((signature (denote-data-get-signature file))
                      (sequence (denote-sequence-p signature)))
            (push (cons sequence file) pairs)))
      (when-let* ((table (denote-data--get-current-table :build)))
        (maphash
         (lambda (_key value)
           (when-let* ((path (denote-data-entry-path value))
                       (signature (denote-data-entry-signature value))
                       (sequence (denote-sequence-p signature)))
             (push (cons sequence path) pairs)))
         table)))
    (if as-sequence-path-pairs
        pairs
      (mapcar #'cdr pairs))))

(defun denote-data-sequence-get-path (sequence &optional files)
  "Return SEQUENCE file path from `denote-data'.
With optional FILES consider only those."
  (when-let* ((pairs (denote-data-sequence-get-all-files files :as-sequence-path-pairs)))
    (alist-get sequence pairs nil nil #'equal)))

(defun denote-data-sequence-get-title (file &rest _)
  "Return FILE title and ignore all other arguments."
  (denote-data-get-title file))

(defvar denote-sequence-get-all-files-function--original nil)
(defvar denote-sequence-get-path-function--original nil)
(defvar denote-sequence-hierarchy-get-title-function--original nil)

(defvar denote-data--sequence-enabled-p nil
  "Non-nil when `denote-sequence' reads from `denote-data'.")

(defun denote-data--sequence-enable ()
  "Make `denote-sequence' read from `denote-data'.
Do it only if `denote-data-mode' is enabled and `denote-sequence'
defines the variables for it.  Return non-nil if so, else nil."
  (when (and denote-data-mode
             (not denote-data--sequence-enabled-p)
             (boundp 'denote-sequence-get-all-files-function))
    (setq denote-sequence-get-all-files-function--original denote-sequence-get-all-files-function)
    (setq denote-sequence-get-path-function--original denote-sequence-get-path-function)
    (setq denote-sequence-hierarchy-get-title-function--original denote-sequence-hierarchy-get-title-function)

    (setq denote-sequence-get-all-files-function #'denote-data-sequence-get-all-files)
    (setq denote-sequence-get-path-function #'denote-data-sequence-get-path)
    (setq denote-sequence-hierarchy-get-title-function #'denote-data-sequence-get-title)
    (setq denote-data--sequence-enabled-p t)))

(defun denote-data--sequence-disable ()
  "Undo `denote-data--sequence-enable'.
Return non-nil if undone, else nil."
  (when denote-data--sequence-enabled-p
    (setq denote-sequence-get-all-files-function denote-sequence-get-all-files-function--original)
    (setq denote-sequence-get-path-function denote-sequence-get-path-function--original)
    (setq denote-sequence-hierarchy-get-title-function denote-sequence-hierarchy-get-title-function--original)
    (setq denote-data--sequence-enabled-p nil)
    t))

(defvar denote-directory-files-get-function--original nil)
(defvar denote-file-has-backlinks-function--original nil)
(defvar denote-get-backlinks-as-files-function--original nil)
(defvar denote-get-identifiers-function--original nil)
(defvar denote-get-keywords-function--original nil)
(defvar denote-get-path-by-id-function--original nil)
(defvar denote-get-signature-function--original nil)
(defvar denote-get-title-function--original nil)
(defvar denote-infer-keywords-from-files-function--original nil)
(defvar denote-retrieve-xref-alist-for-backlinks-function--original nil)

(defvar denote-data--enabled-p nil
  "Non-nil when Denote reads from `denote-data'.")

(defvar denote-data--sequence-p nil
  "Non-nil if `denote-sequence' is loaded.")

(with-eval-after-load 'denote-sequence
  (setq denote-data--sequence-p t))

(defun denote-data-mode--enable ()
  "Change the state when `denote-data-mode' is enabled."
  (unless denote-data--enabled-p
    (setq denote-directory-files-get-function--original denote-directory-files-get-function)
    (setq denote-file-has-backlinks-function--original denote-file-has-backlinks-function)
    (setq denote-get-backlinks-as-files-function--original denote-get-backlinks-as-files-function)
    (setq denote-get-identifiers-function--original denote-get-identifiers-function)
    (setq denote-get-keywords-function--original denote-get-keywords-function)
    (setq denote-get-path-by-id-function--original denote-get-path-by-id-function)
    (setq denote-get-signature-function--original denote-get-signature-function)
    (setq denote-get-title-function--original denote-get-title-function)
    (setq denote-infer-keywords-from-files-function--original denote-infer-keywords-from-files-function)
    (setq denote-retrieve-xref-alist-for-backlinks-function--original denote-retrieve-xref-alist-for-backlinks-function)

    (setq denote-directory-files-get-function #'denote-data-get-files)
    (setq denote-file-has-backlinks-function #'denote-data-get-backlinks-files-only)
    (setq denote-get-backlinks-as-files-function #'denote-data-get-backlinks-files-only)
    (setq denote-get-identifiers-function #'denote-data-get-identifiers)
    (setq denote-get-keywords-function #'denote-data-get-keywords)
    (setq denote-get-path-by-id-function #'denote-data-get-path)
    (setq denote-get-signature-function #'denote-data-get-signature)
    (setq denote-get-title-function #'denote-data-get-title)
    (setq denote-infer-keywords-from-files-function #'denote-data-get-keywords-all)
    (setq denote-retrieve-xref-alist-for-backlinks-function #'denote-data-get-backlinks)
    (setq denote-data--enabled-p t))

  (add-hook 'after-save-hook #'denote-data-update)
  (add-hook 'denote-link-file-no-exist-functions #'denote-data-remove-file)
  (add-hook 'denote-after-rename-functions #'denote-data-post-rename-update)

  (when denote-data--sequence-p
    (denote-data--sequence-enable)))

(defun denote-data-mode--disable ()
  "Undo changes made by `denote-data-mode'."
  (when denote-data--enabled-p
    (setq denote-directory-files-get-function denote-directory-files-get-function--original)
    (setq denote-file-has-backlinks-function denote-file-has-backlinks-function--original)
    (setq denote-get-backlinks-as-files-function denote-get-backlinks-as-files-function--original)
    (setq denote-get-identifiers-function denote-get-identifiers-function--original)
    (setq denote-get-keywords-function denote-get-keywords-function--original)
    (setq denote-get-path-by-id-function denote-get-path-by-id-function--original)
    (setq denote-get-signature-function denote-get-signature-function--original)
    (setq denote-get-title-function denote-get-title-function--original)
    (setq denote-infer-keywords-from-files-function denote-infer-keywords-from-files-function--original)
    (setq denote-retrieve-xref-alist-for-backlinks-function denote-retrieve-xref-alist-for-backlinks-function--original)
    (setq denote-data--enabled-p nil))
  (denote-data--sequence-disable)

  (denote-data-clear :all)
  (run-hook-with-args 'denote-data-after-change-functions nil)
  (remove-hook 'after-save-hook #'denote-data-update)
  (remove-hook 'denote-link-file-no-exist-functions #'denote-data-remove-file)
  (remove-hook 'denote-after-rename-functions #'denote-data-post-rename-update))

;;;###autoload
(define-minor-mode denote-data-mode
  "When enabled, store all Denote file data in `denote-data' and use it.
If `denote-data' fails to build, this mode is automatically disabled."
  :global t
  :init-value nil
  (denote-data--cancel-asynchronous)
  (cond
   ((not denote-data-mode)
    (denote-data-mode--disable))
   ((gethash (denote-directories) denote-data)
    (denote-data-mode--enable))
   (t
    (denote-data--write-all-asynchronous))))

(provide 'denote-data)
;;; denote-data.el ends here
