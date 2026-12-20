;;; init-for-script.el ---   -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

;; Produce backtraces when errors occur: can be helpful to diagnose startup issues
(setq debug-on-error t)

(add-to-list 'load-path (expand-file-name "script" user-emacs-directory))

(require 'init-package)
(require 'init-ox-hugo)
(require 'export-to-hugo-book-md)
(require 'export-to-papermod-md)

(let ((arg (car command-line-args-left)))
  (pcase arg
    ("papermod" (papermod/export-all (expand-file-name ".")))
    ("hugo-book" (hugo-book/export-all (expand-file-name ".")))
    (_ (error "Unknown theme: %s" arg))))

;;; init-for-script.el ends here
