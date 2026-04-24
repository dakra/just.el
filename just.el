;;; just.el --- Utilities for working with just -*- lexical-binding: t -*-

;; Copyright (c) 2026 Daniel Kraus <daniel@kraus.my>

;; Author: Daniel Kraus <daniel@kraus.my>
;; URL: https://github.com/dakra/just.el
;; Keywords: convenience, tools, processes, just
;; Version: 0.1
;; Package-Requires: ((emacs "27.1"))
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

;;; Code:


;;; Customization

(defgroup just nil
  "Utilities for just."
  :prefix "just-"
  :group 'tools)

(defcustom just-keymap-prefix (kbd "C-c '")
  "Just keymap prefix."
  :type 'key-sequence)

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


;;; Private helper functions

(defun just--project-root ()
  "Calculate project root."
  (or just-project-root
      (seq-some (lambda (name)
                  (locate-dominating-file default-directory name))
                just--project-files)))

(defun just--project-file ()
  "Return the path to the justfile in the project root, or nil."
  (when-let* ((root (just--project-root)))
    (seq-some (lambda (name)
                (let ((path (expand-file-name name root)))
                  (and (file-exists-p path) path)))
              just--project-files)))

(defun just--dump-json ()
  "Run `just --json' in the project root and return parsed output."
  (let* ((default-directory (just--project-root))
         (output (with-output-to-string
                   (with-current-buffer standard-output
                     (let ((exit (call-process just-executable nil t nil "--json")))
                       (unless (zerop exit)
                         (error "`%s --json' failed with exit %s:\n%s"
                                just-executable exit (buffer-string))))))))
    (json-parse-string output :object-type 'alist :null-object nil)))

(defun just--recipes ()
  "Return an alist of (NAME . DOC) for non-private recipes."
  (let ((recipes (alist-get 'recipes (just--dump-json))))
    (seq-keep (lambda (entry)
                (let ((recipe (cdr entry)))
                  (unless (eq t (alist-get 'private recipe))
                    (cons (symbol-name (car entry))
                          (alist-get 'doc recipe)))))
              recipes)))

(defun just--read-recipe ()
  "Prompt user for a recipe."
  (let* ((recipes (just--recipes))
         (annotate (lambda (name)
                     (when-let* ((doc (cdr (assoc name recipes))))
                       (concat "  " (propertize doc 'face 'completions-annotations)))))
         (completion-extra-properties (list :annotation-function annotate)))
    (completing-read "Run just recipe: "
                     recipes
                     nil t
                     just-default-recipe
                     'just-run-history)))


;;; Public functions

;;;###autoload
(defun just-run (recipe &optional args comint)
  "Run a just RECIPE with command line ARGS.
If called with a prefix argument, read ARGS from minibuffer.  If
optional third arg COMINT is t, or if the command was invoked
with 2 prefix arguments (C-u C-u), the buffer will be in Comint
mode with `compilation-shell-minor-mode'."
  (interactive
   (list
    (just--read-recipe)
    (if current-prefix-arg
        (read-from-minibuffer "Recipe arguments: ")
      "")
    (equal current-prefix-arg '(16))))
  (let ((default-directory (just--project-root))
        (cmd (concat (shell-quote-argument just-executable)
                     " " (shell-quote-argument recipe)
                     " " args)))
    (compilation-start cmd comint (lambda (_mode) (format "*just recipe: %s*" recipe)))))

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


;;; just-mode

(defvar just-command-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "r") 'just-run)
    (define-key map (kbd "p") 'just-find-project-file)
    (define-key map (kbd "4 p") 'just-find-project-file-other-window)
    map))

(defvar just-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map just-keymap-prefix just-command-map)
    map))

(easy-menu-define just-mode-menu just-mode-map
  "Menu for working with just projects."
  '("Just"
    ["Run recipe" just-run
     :help "Run a just recipe"]
    ["Find project file" just-find-project-file
     :help "Find project file (justfile)."]))

;;;###autoload
(define-minor-mode just-mode
  "Minor mode to interact with just projects.

\\{just-mode-map}"
  :lighter " just"
  :keymap just-mode-map)

;;;###autoload
(define-globalized-minor-mode global-just-mode just-mode
  (lambda ()
    (ignore-errors
      (when (just--project-root)
        (just-mode))))
  :require 'just)

(provide 'just)
;;; just.el ends here
