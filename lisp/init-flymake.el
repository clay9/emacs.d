;;; init-flymake.el --- Configure Flymake global behaviour -*- lexical-binding: t -*-
;;; Commentary:
;;  Global Flymake setup with Google cpplint backend.
;;; Code:

(use-package flymake
  :config
  (setq flymake-no-changes-timeout 0.5
        flymake-start-on-flymake-mode t
        flymake-start-on-save-buffer t
        flymake-fringe-indicator-position nil)
  ;; Make Flymake's Emacs Lisp backend aware of the current load-path
  (setq elisp-flymake-byte-compile-load-path load-path))

(provide 'init-flymake)
;;; init-flymake.el ends here
