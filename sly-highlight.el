;;; sly-highlight.el --- Dynamic syntax highlighting for Sly -*- lexical-binding: t; -*-

;; Copyright (C) 2025

;; Author: ralii
;; URL: https://github.com/ralii/sly-highlight
;; Version: 0.1.0
;; Package-Requires: ((emacs "25.1") (sly "1.0.0"))
;; Keywords: languages, lisp, tools

;; This file is not part of GNU Emacs.

;;; License:
;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:
;; Provides dynamic syntax highlighting for Common Lisp buffers using Sly.
;; Classifies symbols as functions, macros, or variables and highlights them
;; accordingly by querying the connected Lisp image.
;;
;; Usage:
;;   (require 'sly-highlight)
;;   M-x sly-highlight-buffer-symbols
;;
;; Highlighting refreshes automatically on compilation and buffer switches.

;;; Code:

(require 'sly)

;; Dynamic highlighting for symbols known to Sly
(defvar-local sly-highlight-symbols nil
  "Alist of (type . symbols) for highlighting.")

(defun sly-extract-let-bindings ()
  "Extract variable names from let/let*/multiple-value-bind/destructuring-bind forms."
  (let ((vars '()))
    (save-excursion
      (goto-char (point-min))
      ;; Match let, let*, flet, labels, multiple-value-bind, destructuring-bind
      (while (re-search-forward "(\\(let\\*?\\|multiple-value-bind\\|destructuring-bind\\)[ \t\n]+(" nil t)
        (backward-char) ;; back to opening paren of bindings
        (condition-case nil
            (let ((bindings-start (point)))
              (forward-char) ;; skip opening paren
              ;; Parse each binding form at this level only
              (while (and (< (point) (save-excursion (goto-char bindings-start) (forward-sexp) (point)))
                          (re-search-forward "(" (save-excursion (goto-char bindings-start) (forward-sexp) (point)) t))
                (backward-char)
                (let ((binding-start (point)))
                  (condition-case nil
                      (progn
                        (forward-char)
                        ;; Get just the first symbol (the variable name)
                        (when (looking-at "\\([a-zA-Z_][a-zA-Z0-9_*+-]*\\)")
                          (push (downcase (match-string 1)) vars))
                        ;; Skip rest of this binding
                        (goto-char binding-start)
                        (forward-sexp))
                    (error (goto-char (1+ binding-start)))))))
          (error nil))))
    (delete-dups vars)))

(defun sly-extract-loop-vars ()
  "Extract variable names from loop forms (for, with, into, etc)."
  (let ((vars '()))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "(loop\\b" nil t)
        (condition-case nil
            (let ((loop-end (save-excursion (backward-char 5) (forward-sexp) (point))))
              ;; for x, for (x y), with x, into x, etc
              (while (re-search-forward "\\b\\(for\\|with\\|into\\|as\\)\\s-+\\(?:(\\([^)]+\\)\\|\\([a-zA-Z_][a-zA-Z0-9_*+-]*\\)\\)" loop-end t)
                (if (match-string 2)
                    ;; Destructuring: (x y z)
                    (dolist (v (split-string (match-string 2) "[ \t\n]+"))
                      (when (string-match "^[a-zA-Z_][a-zA-Z0-9_*+-]*$" v)
                        (push (downcase v) vars)))
                  ;; Single var
                  (when (match-string 3)
                    (push (downcase (match-string 3)) vars)))))
          (error nil))))
    (delete-dups vars)))

(defun sly-extract-do-vars ()
  "Extract variable names from do/do*/dolist/dotimes forms."
  (let ((vars '()))
    (save-excursion
      (goto-char (point-min))
      ;; dolist, dotimes: (dolist (x list) ...)
      (while (re-search-forward "(\\(dolist\\|dotimes\\)\\s-+(\\([a-zA-Z_][a-zA-Z0-9_*+-]*\\)" nil t)
        (push (downcase (match-string 2)) vars))
      (goto-char (point-min))
      ;; do/do*: (do ((x init step) ...) ...)
      (while (re-search-forward "(do\\*?\\s-+((" nil t)
        (backward-char 2)
        (condition-case nil
            (let ((bindings-start (point)))
              (forward-sexp)
              (let ((bindings-str (buffer-substring-no-properties bindings-start (point))))
                (with-temp-buffer
                  (insert bindings-str)
                  (goto-char (point-min))
                  (while (re-search-forward "(\\([a-zA-Z_][a-zA-Z0-9_*+-]*\\)" nil t)
                    (push (downcase (match-string 1)) vars)))))
          (error nil))))
    (delete-dups vars)))

(defun sly-extract-with-vars ()
  "Extract variable names from with-* macros."
  (let ((vars '()))
    (save-excursion
      (goto-char (point-min))
      ;; with-open-file, with-open-stream, with-input-from-string, etc
      (while (re-search-forward "(with-[a-z-]+\\s-+(\\([a-zA-Z_][a-zA-Z0-9_*+-]*\\)" nil t)
        (push (downcase (match-string 1)) vars)))
    (delete-dups vars)))

(defun sly-extract-defvar-symbols ()
  "Extract variable names from defvar/defparameter/defconstant in buffer."
  (let ((vars '()))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "(def\\(var\\|parameter\\|constant\\)\\s-+\\([a-zA-Z_*][a-zA-Z0-9_*+-]*\\)" nil t)
        (push (downcase (match-string 2)) vars)))
    (delete-dups vars)))

(defun sly-extract-defun-params ()
  "Extract parameter names from defun/defmacro/defmethod lambda lists."
  (let ((params '()))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "(def\\(un\\|macro\\|method\\|generic\\)\\s-+[^ \t\n(]+\\s-+(" nil t)
        (backward-char)
        (condition-case nil
            (let ((params-start (point)))
              (forward-sexp)
              (let ((params-str (buffer-substring-no-properties (1+ params-start) (1- (point)))))
                ;; Extract symbols, skip lambda-list keywords
                (dolist (token (split-string params-str "[ \t\n()]+"))
                  (when (and (> (length token) 0)
                             (not (string-prefix-p "&" token))
                             (string-match "^[a-zA-Z_][a-zA-Z0-9_*+-]*$" token))
                    (push (downcase token) params)))))
          (error nil))))
    (delete-dups params)))

(defun sly-extract-lambda-params ()
  "Extract parameter names from lambda forms."
  (let ((params '()))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "(lambda\\s-+(" nil t)
        (backward-char)
        (condition-case nil
            (let ((params-start (point)))
              (forward-sexp)
              (let ((params-str (buffer-substring-no-properties (1+ params-start) (1- (point)))))
                (dolist (token (split-string params-str "[ \t\n()]+"))
                  (when (and (> (length token) 0)
                             (not (string-prefix-p "&" token))
                             (string-match "^[a-zA-Z_][a-zA-Z0-9_*+-]*$" token))
                    (push (downcase token) params)))))
          (error nil))))
    (delete-dups params)))

(defun sly-extract-local-vars ()
  "Extract all local variables (let bindings, loop vars, defun params, lambda params, defvars, etc)."
  (delete-dups
   (append (sly-extract-let-bindings)
           (sly-extract-loop-vars)
           (sly-extract-do-vars)
           (sly-extract-with-vars)
           (sly-extract-defvar-symbols)
           (sly-extract-defun-params)
           (sly-extract-lambda-params))))

(defun sly-buffer-symbols ()
  "Extract unique symbol names from buffer."
  (let ((symbols (make-hash-table :test 'equal)))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "\\_<\\([a-zA-Z%$&][a-zA-Z0-9*+/<>=!?%$&-]*\\)\\_>" nil t)
        (puthash (downcase (match-string 1)) t symbols)))
    (hash-table-keys symbols)))

(defun sly-debug-symbol-check (symbol-name)
  "Check if SYMBOL-NAME is known to Sly."
  (interactive "sSymbol name: ")
  (let* ((form (format
                "(let ((sym (block found
                              (do-all-symbols (s)
                                (when (string-equal (symbol-name s) (string-upcase \"%s\"))
                                  (return-from found s))))))
                   (when sym
                     (list :symbol sym
                           :package (package-name (symbol-package sym))
                           :fboundp (fboundp sym)
                           :macro-function (not (null (macro-function sym)))
                           :boundp (boundp sym))))"
                symbol-name))
         (result (sly-eval `(slynk:eval-and-grab-output ,form))))
    (message "Result: %s" (cadr result))))

(defun sly-strip-package-prefix (pkg)
  "Strip #: or : prefix from package name."
  (replace-regexp-in-string "^#?:" "" pkg))

(defun sly-classify-symbols (symbols)
  "Query Sly to classify SYMBOLS as functions, macros, or variables.
Separates CL core symbols from user-defined ones."
  (when (and (bound-and-true-p sly-mode) (sly-connected-p) symbols)
    (let* ((symbols-str (mapconcat (lambda (s) (format "\"%s\"" s)) symbols " "))
           (form (format
                  "(let ((result '()))
                     (dolist (name (list %s))
                       ;; Prefer CL symbol, fallback to any symbol
                       (let* ((cl-sym (find-symbol (string-upcase name) :cl))
                              (any-sym (block found
                                         (do-all-symbols (s)
                                           (when (string-equal (symbol-name s) (string-upcase name))
                                             (return-from found s)))))
                              (sym (or cl-sym any-sym)))
                         (when sym
                           (let ((is-core (and (symbol-package sym)
                                               (member (package-name (symbol-package sym))
                                                       '(\"COMMON-LISP\" \"CL\")))))
                             (cond
                               ((and (macro-function sym) is-core)
                                (push (cons \"core-macro\" (string-downcase name)) result))
                               ((macro-function sym)
                                (push (cons \"macro\" (string-downcase name)) result))
                               ((and (fboundp sym) is-core)
                                (push (cons \"core-function\" (string-downcase name)) result))
                               ((fboundp sym)
                                (push (cons \"function\" (string-downcase name)) result))
                               ((boundp sym)
                                (push (cons \"variable\" (string-downcase name)) result)))))))
                     result)"
                  symbols-str))
           (result (ignore-errors
                     (sly-eval `(slynk:eval-and-grab-output ,form)))))
      (when result
        (car (read-from-string (cadr result)))))))

(defface sly-package-prefix-face
  '((t :foreground "#e5c07b"))  ;; gold
  "Face for package prefix in qualified symbols like pkg:sym."
  :group 'sly)

(defun sly-match-outside-strings (regex)
  "Return a matcher function for REGEX that skips matches inside strings."
  (lambda (limit)
    (let ((found nil))
      (while (and (not found) (re-search-forward regex limit t))
        (unless (nth 3 (syntax-ppss))  ;; nth 3 is non-nil if inside string
          (setq found t)))
      found)))

(defun sly-highlight-buffer-symbols ()
  "Highlight all symbols in buffer that Sly knows about."
  (interactive)
  (when (and (bound-and-true-p sly-mode) (sly-connected-p))
    (let* ((buf-symbols (sly-buffer-symbols))
           (classified (sly-classify-symbols buf-symbols))
           ;; User-defined (from Sly)
           (functions (cl-loop for (type . name) in classified
                               when (equal type "function") collect name))
           (macros (cl-loop for (type . name) in classified
                            when (equal type "macro") collect name))
           (global-vars (cl-loop for (type . name) in classified
                                 when (equal type "variable") collect name))
           ;; CL core
           (core-functions (cl-loop for (type . name) in classified
                                    when (equal type "core-function") collect name))
           (core-macros (cl-loop for (type . name) in classified
                                 when (equal type "core-macro") collect name))
           ;; Local variables (let bindings + defun params + defvars)
           (local-vars (sly-extract-local-vars))
           (all-vars (delete-dups (append local-vars global-vars)))
           (user-callables (append functions macros))
           (core-callables (append core-functions core-macros))
           ;; Remove local vars from callables to avoid conflicts
           (user-callables (cl-remove-if (lambda (s) (member s all-vars)) user-callables))
           (core-callables (cl-remove-if (lambda (s) (member s all-vars)) core-callables)))
      (setq sly-highlight-symbols classified)
      ;; Remove old keywords
      (font-lock-remove-keywords nil (get 'sly-dynamic-keywords 'keywords))
      ;; Add new keywords:
      ;; - Package-qualified symbols (pkg:sym) -> gold prefix, white symbol
      ;; - User functions/macros -> white (font-lock-function-name-face)
      ;; - CL core functions/macros -> violet (font-lock-keyword-face)
      ;; - Variables (local + global) -> blue (font-lock-variable-name-face)
      (let ((keywords
             `(;; Package-qualified symbols: pkg:sym or pkg::sym
               (,(sly-match-outside-strings "\\_<\\([a-zA-Z][a-zA-Z0-9_-]*\\):\\{1,2\\}\\([a-zA-Z*_][a-zA-Z0-9*+_><=!?/-]*\\)\\_>")
                (1 'sly-package-prefix-face)
                (2 'font-lock-function-name-face))
               ,@(when core-callables
                   `((,(sly-match-outside-strings (regexp-opt core-callables 'symbols)) 0 'font-lock-keyword-face)))
               ,@(when user-callables
                   `((,(sly-match-outside-strings (regexp-opt user-callables 'symbols)) 0 'font-lock-function-name-face)))
               ;; Variables last with prepend to ensure they show
               ,@(when all-vars
                   `((,(sly-match-outside-strings (regexp-opt all-vars 'symbols)) 0 'font-lock-variable-name-face prepend))))))
        (put 'sly-dynamic-keywords 'keywords keywords)
        (font-lock-add-keywords nil keywords 'append))
      (font-lock-flush)
      (message "Highlighted %d user fns, %d core, %d vars"
               (length user-callables) (length core-callables) (length all-vars)))))

;; Refresh on compile
(add-hook 'sly-compilation-finished-hook
          (lambda (_notes)
            (sly-highlight-buffer-symbols)))

;; Refresh when buffer becomes active
(defun sly-highlight-on-buffer-switch (frame)
  "Highlight symbols when switching to a Lisp buffer."
  (when (and (derived-mode-p 'lisp-mode)
             (bound-and-true-p sly-mode)
             (sly-connected-p))
    (sly-highlight-buffer-symbols)))

(add-hook 'window-buffer-change-functions #'sly-highlight-on-buffer-switch)

(provide 'sly-highlight)
;;; sly-highlight.el ends here
