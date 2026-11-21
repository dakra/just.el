;;; just.el --- Utilities for working with just -*- lexical-binding: t -*-

;; Copyright (c) 2026 Daniel Kraus <daniel@kraus.my>

;; Author: Daniel Kraus <daniel@kraus.my>
;; URL: https://github.com/dakra/just.el
;; Keywords: convenience, tools, processes, just
;; Version: 0.2
;; Package-Requires: ((emacs "29.1") (transient "0.4.1"))
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is NOT part of GNU Emacs.

;;; License:

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; `just.el' provides utilities for working with the `just' command
;; runner (https://github.com/casey/just).
;;
;; `just-run' reads a recipe and, when the recipe takes parameters,
;; its arguments, then runs it in a compilation buffer.
;; `just-dispatch' is a transient menu that adds `just' options such
;; as --dry-run or --set to a run, and inspects the justfile.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'transient)


;;; Customization

(defgroup just nil
  "Utilities for just."
  :prefix "just-"
  :group 'tools)

(defcustom just-executable "just"
  "Path to the `just' executable."
  :type 'string
  :safe #'stringp)

(defcustom just-default-recipe nil
  "Default recipe suggestion for `just-run'."
  :type 'string
  :safe #'stringp)
;;;###autoload(put 'just-default-recipe 'safe-local-variable #'stringp)

(defcustom just-project-root nil
  "Root of the just project.
When NIL it uses the path that contains the justfile."
  :type 'directory
  :safe #'directory-name-p)
;;;###autoload
(put 'just-project-root 'safe-local-variable #'directory-name-p)

(defconst just--project-files '("justfile" "Justfile" ".justfile")
  "Filenames that mark a just project root.")


;;; Variables

(defvar just-run-history nil
  "Completion history for `just-run'.")

(defvar just-arguments-history nil
  "Alist of ((ROOT . RECIPE) . HISTORY) for recipe arguments.")

(defvar just--arguments-history nil
  "History of the argument prompt that is currently active.")

(defvar just--last-runs nil
  "Alist of (ROOT DIRECTORY COMMAND COMINT NAME) for `just-rerun'.")


;;; Private helper functions

(defun just--project-root ()
  "Return the project root, or signal an error if there is none."
  (or just-project-root
      (seq-some (lambda (name)
                  (locate-dominating-file default-directory name))
                just--project-files)
      (user-error "No justfile found")))

(defun just--project-file ()
  "Return the path to the justfile in the project root, or nil."
  (let ((root (just--project-root)))
    (seq-some (lambda (name)
                (let ((path (expand-file-name name root)))
                  (and (file-exists-p path) path)))
              just--project-files)))

(defun just--buffer-name (name)
  "Return the name of the buffer for NAME in the current project."
  (format "*just %s: %s*"
          (file-name-nondirectory (directory-file-name (just--project-root)))
          name))

(defun just--dump-json ()
  "Run `just --json' in the project root and return parsed output."
  (let* ((default-directory (just--project-root))
         (output (with-output-to-string
                   (with-current-buffer standard-output
                     (let ((exit (process-file just-executable nil t nil "--json")))
                       (unless (zerop exit)
                         (error "`%s --json' failed with exit %s:\n%s"
                                just-executable exit (buffer-string))))))))
    (json-parse-string output :object-type 'alist
                       :null-object nil :false-object nil)))

(defun just--recipes (&optional module)
  "Return an alist of (NAMEPATH . RECIPE) for MODULE and its submodules.
MODULE defaults to the justfile of the current project.  The alist
includes private recipes."
  (let ((module (or module (just--dump-json))))
    (append (mapcar (lambda (entry)
                      (cons (or (alist-get 'namepath (cdr entry))
                                (symbol-name (car entry)))
                            (cdr entry)))
                    (alist-get 'recipes module))
            (mapcan (lambda (entry) (just--recipes (cdr entry)))
                    (alist-get 'modules module)))))

(defun just--read-recipe (prompt recipes)
  "Read the name of a public recipe in RECIPES with PROMPT."
  (let* ((public (seq-remove (lambda (entry) (alist-get 'private (cdr entry)))
                             recipes))
         (annotate (lambda (name)
                     (when-let* ((doc (alist-get 'doc (cdr (assoc name public)))))
                       (concat "  " (propertize doc 'face 'completions-annotations)))))
         (completion-extra-properties (list :annotation-function annotate)))
    (completing-read (format-prompt prompt just-default-recipe)
                     public nil t nil 'just-run-history just-default-recipe)))

(defun just--attribute-p (recipe name)
  "Return non-nil if RECIPE has the attribute NAME, a string."
  (seq-some (lambda (attribute)
              (if (stringp attribute)
                  (string= attribute name)
                (assq (intern name) attribute)))
            (alist-get 'attributes recipe)))

(defun just--confirm-p (name recipes &optional no-deps)
  "Return non-nil if running the recipe NAME asks for confirmation.
RECIPES is an alist of (NAMEPATH . RECIPE).  With NO-DEPS, ignore
the dependencies of NAME."
  (when-let* ((recipe (cdr (assoc name recipes))))
    (or (just--attribute-p recipe "confirm")
        (and (not no-deps)
             ;; Dependencies are named relative to the module of NAME.
             (let ((module (replace-regexp-in-string "[^:]*\\'" "" name)))
               (seq-some (lambda (dependency)
                           (just--confirm-p
                            (concat module (alist-get 'recipe dependency))
                            recipes))
                         (alist-get 'dependencies recipe)))))))

(defun just--parameter-usage (parameter)
  "Return a usage string for the recipe PARAMETER."
  (let-alist parameter
    (let* ((switch (or .value .flag))
           (usage
            (if (or .long .short)
                (concat (string-join (delq nil (list (and .short (concat "-" .short))
                                                     (and .long (concat "--" .long))))
                                     "|")
                        (unless switch (concat " " (upcase .name))))
              (concat .name
                      (and (stringp .default) (concat "=" .default))
                      (and (member .kind '("star" "plus")) "...")))))
      (if (or .default switch (equal .kind "star"))
          (format "[%s]" usage)
        usage))))

(defun just--read-arguments (recipe parameters)
  "Read the arguments for RECIPE, which takes PARAMETERS.
Return nil if PARAMETERS is empty."
  (unless (seq-empty-p parameters)
    (let* ((key (cons (just--project-root) recipe))
           (option-p (lambda (parameter)
                       (or (alist-get 'long parameter) (alist-get 'short parameter))))
           (usage (mapconcat #'just--parameter-usage
                             (append (seq-filter option-p parameters)
                                     (seq-remove option-p parameters))
                             " "))
           (just--arguments-history
            (alist-get key just-arguments-history nil nil #'equal))
           (args (read-string (format "just %s %s: " recipe usage)
                              nil 'just--arguments-history)))
      (setf (alist-get key just-arguments-history nil nil #'equal)
            just--arguments-history)
      args)))

(defun just--dispatch-arguments ()
  "Return (INTERACTIVE . OPTIONS) from the arguments of `just-dispatch'.
Return nil unless the current command was invoked from it."
  (when (eq transient-current-command 'just-dispatch)
    (let (interactive options)
      (dolist (arg (transient-args 'just-dispatch))
        (cond
         ((equal arg "--interactive")
          (setq interactive t))
         ((string-prefix-p "--set=" arg)
          (dolist (assignment (split-string-shell-command (substring arg 6)))
            (unless (string-match "\\`\\([^=]+\\)=\\(.*\\)\\'" assignment)
              (user-error "Expected VAR=VALUE, got `%s'" assignment))
            (setq options (append options
                                  (list "--set"
                                        (match-string 1 assignment)
                                        (match-string 2 assignment))))))
         (t
          (setq options (append options (list arg))))))
      (cons interactive options))))

(defun just--compile (command comint name)
  "Run shell COMMAND in a compilation buffer for NAME.
With COMINT non-nil, make the buffer interactive."
  (let ((buffer-name (just--buffer-name name)))
    (setf (alist-get (just--project-root) just--last-runs nil nil #'equal)
          (list default-directory command comint name))
    (compilation-start command comint (lambda (_mode) buffer-name))))

(defun just--display (name &rest arguments)
  "Show the output of `just' with ARGUMENTS in a buffer for NAME."
  (let ((default-directory (just--project-root))
        (buffer (get-buffer-create (just--buffer-name name))))
    (with-current-buffer buffer
      (special-mode)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (apply #'process-file just-executable nil t nil arguments))
      (goto-char (point-min)))
    (display-buffer buffer)))


;;; Public functions

;;;###autoload
(defun just-run (recipe &optional args comint options)
  "Run the just RECIPE with the argument string ARGS.
Interactively, read ARGS when RECIPE takes parameters.  OPTIONS is
a list of `just' options such as \"--dry-run\".  With a prefix
argument, or if RECIPE is nil, open `just-dispatch' instead.

If COMINT is non-nil, the buffer is interactive.  It is also
interactive when RECIPE or one of its dependencies asks for
confirmation, unless OPTIONS contains \"--yes\".

Recipes with the `no-cd' attribute run in `default-directory'
instead of the project root."
  (interactive
   (if (and current-prefix-arg
            (not (eq transient-current-command 'just-dispatch)))
       (list nil)
     (let* ((recipes (just--recipes))
            (recipe (just--read-recipe "Run just recipe" recipes))
            (dispatch (just--dispatch-arguments)))
       (list recipe
             (just--read-arguments
              recipe (alist-get 'parameters (cdr (assoc recipe recipes))))
             (car dispatch)
             (cdr dispatch)))))
  (if (null recipe)
      (just-dispatch)
    (let* ((root (just--project-root))
           (recipes (just--recipes))
           (no-cd (just--attribute-p (cdr (assoc recipe recipes)) "no-cd"))
           (default-directory (if no-cd default-directory root))
           (options (if (and no-cd (not (file-equal-p default-directory root)))
                        (append (list "--justfile"
                                      (file-relative-name (just--project-file)))
                                options)
                      options))
           (comint (and (or comint
                            (and (not (member "--yes" options))
                                 (just--confirm-p recipe recipes
                                                  (member "--no-deps" options))))
                        t))
           (command (concat (mapconcat #'shell-quote-argument
                                       (append (list just-executable)
                                               options
                                               (list recipe))
                                       " ")
                            (and args (not (string-empty-p args))
                                 (concat " " args)))))
      (just--compile command comint recipe))))

;;;###autoload
(defun just-rerun ()
  "Rerun the last recipe that ran in the current project."
  (interactive)
  (pcase-let ((`(,directory ,command ,comint ,name)
               (or (alist-get (just--project-root) just--last-runs nil nil #'equal)
                   (user-error "No recipe has run in this project yet"))))
    (let ((default-directory directory))
      (just--compile command comint name))))

;;;###autoload
(defun just-list ()
  "List the recipes of the current project."
  (interactive)
  (just--display "list" "--list" "--list-submodules"))

;;;###autoload
(defun just-usage (recipe)
  "Show the usage of RECIPE."
  (interactive (list (just--read-recipe "Usage of recipe" (just--recipes))))
  (just--display (concat "usage " recipe) "--usage" recipe))

;;;###autoload
(defun just-show (recipe)
  "Show the source of RECIPE."
  (interactive (list (just--read-recipe "Show recipe" (just--recipes))))
  (just--display (concat "show " recipe) "--show" recipe))

;;;###autoload
(defun just-format ()
  "Format the justfile of the current project with `just --fmt'.
Revert a buffer visiting the justfile afterwards."
  (interactive)
  (let* ((file (or (just--project-file) (user-error "No justfile found")))
         (buffer (find-buffer-visiting file))
         (default-directory (file-name-directory file)))
    (when (and buffer (buffer-modified-p buffer))
      (user-error "Save %s first" (buffer-name buffer)))
    (with-temp-buffer
      (unless (zerop (process-file just-executable nil t nil
                                   "--fmt" "--justfile" (file-local-name file)))
        (user-error "%s" (string-trim (buffer-string)))))
    (when buffer
      (with-current-buffer buffer
        (revert-buffer t t t)))
    (message "Formatted %s" (abbreviate-file-name file))))

;;;###autoload
(defun just-find-project-file ()
  "Open the justfile for the current project."
  (interactive)
  (if-let* ((file (just--project-file)))
      (find-file file)
    (user-error "No justfile found")))

;;;###autoload
(defun just-find-project-file-other-window ()
  "Open the justfile for the current project in other window."
  (interactive)
  (if-let* ((file (just--project-file)))
      (find-file-other-window file)
    (user-error "No justfile found")))


;;; Transient

;;;###autoload (autoload 'just-dispatch "just" nil t)
(transient-define-prefix just-dispatch ()
  "Run just recipes and inspect the justfile."
  ["Arguments"
   ("-n" "Dry run" "--dry-run")
   ("-y" "Confirm all recipes" "--yes")
   ("-d" "Skip dependencies" "--no-deps")
   ("-v" "Verbose" "--verbose")
   ("-t" "Print execution time" "--time")
   ("-e" "Explain recipes" "--explain")
   ("-s" "Set variables" "--set=" :prompt "Set (VAR=VALUE ...): ")
   ("-i" "Interactive buffer" "--interactive")]
  [["Run"
    ("r" "Recipe" just-run)
    ("g" "Rerun last" just-rerun)]
   ["Inspect"
    ("l" "List recipes" just-list)
    ("u" "Recipe usage" just-usage)
    ("s" "Show recipe" just-show)]
   ["Justfile"
    ("p" "Find justfile" just-find-project-file)
    ("f" "Format" just-format)]])


;;; Keymap

(defvar-keymap just-command-map
  :doc "Keymap for just commands."
  "m" #'just-dispatch
  "r" #'just-run
  "g" #'just-rerun
  "l" #'just-list
  "f" #'just-format
  "p" #'just-find-project-file
  "4 p" #'just-find-project-file-other-window)

(provide 'just)
;;; just.el ends here
