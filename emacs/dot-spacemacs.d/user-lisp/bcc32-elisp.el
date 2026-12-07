;;; bcc32-elisp.el --- Miscellaneous commands for Elisp development  -*- lexical-binding: t; -*-

;; Copyright (C) 2024  Aaron Zeng

;; Author: Aaron Zeng <z@bcc32.com>
;; Keywords: lisp, tools
;; Version: 0
;; Package-Requires: ((emacs "25.1"))
;; Homepage: https://github.com/bcc32/dotfiles

;;; Commentary:

;; Some miscellaneous utility commands for Elisp development.

;;; Code:

(require 'cus-edit)

(defun bcc32-custom-variable-mismatch-p (var)
  "Return non-nil if VAR's default value does not match its customization type."
  (when-let* (((custom-variable-p var))
              (type (custom-variable-type var)))
    (let ((inhibit-message t))
      (custom-load-symbol var))
    (let (conv value)
      (or (condition-case nil
              (ignore (setq conv (widget-convert type)))
            (error 'invalid-type))
          (condition-case nil
              (ignore (setq value (default-value var)))
            (error 'error-evaluating-default-value))
          (condition-case nil
              (ignore (widget-apply conv :match value))
            (error 'mismatch))))))

;;;###autoload
(defun bcc32-report-bad-custom-variables ()
  "Display a report of custom variables with bad custom types."
  (interactive)
  (let* ((buf (generate-new-buffer "*bad custom variables*"))
         had-results
         (obarray-size (cl-loop for _ being the symbols count t))
         (progress (make-progress-reporter "Scanning obarray... " 0 obarray-size))
         (i 0))
    (with-current-buffer buf
      (setq buffer-read-only t)
      (cl-loop for sym being the symbols
               do (cl-incf i)
               do (progress-reporter-update progress i)
               for result = (bcc32-custom-variable-mismatch-p sym)
               unless (string-prefix-p "lsp-" (symbol-name sym))
               when result
               do
               (with-silent-modifications
                 (print `(,sym ,result) (current-buffer)))
               (setq had-results t)))
    (progress-reporter-done progress)
    (if had-results
        (display-buffer buf)
      (kill-buffer buf))))

;;;###autoload
(defun bcc32-declare-function (function)
  "Add a `declare-function' form for FUNCTION.

Interactively, prompt for a defined function, defaulting to the symbol
at point."
  (interactive
   (list
    (intern (completing-read "Function: " obarray #'fboundp t nil nil (thing-at-point 'symbol)))))
  (let ((declaration (pp-to-string `(declare-function ,function
                                                      ,(file-name-base (symbol-file function 'defun))
                                                      ,(help-function-arglist function 'preserve-names)))))
    (save-excursion
      (goto-char (point-min))
      (while (pcase (read (current-buffer)) (`(require . ,_) t)))
      (backward-sexp)
      (message "%s" declaration)
      (insert declaration)
      (recursive-edit))))

;;;###autoload
(defun bcc32-hard-disable-command ()
  "Raise an error and educate the user not to press those keys.

The error message contains whatever keys were used to invoke the
current command, so you can simply bind a key to this command and
it will display the right message, e.g.:

\(bind-key \"<f1>\" #\\='bcc32-hard-disable-command)"
  (interactive)
  (user-error "Do not use %s" (key-description (this-command-keys))))

(provide 'bcc32-elisp)
;;; bcc32-elisp.el ends here
