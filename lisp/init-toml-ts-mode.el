;;; init-toml-ts-mode.el --- Toml Tree-sitter mode setup -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

;; ------------------------------------------------------------
;;; Association
;; ------------------------------------------------------------
(add-to-list 'auto-mode-alist
             '("\\.toml\\'" . toml-ts-mode))

(provide 'init-toml-ts-mode)
;;; init-toml-ts-mode.el ends here
