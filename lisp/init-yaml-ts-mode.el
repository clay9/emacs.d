;;; init-yaml-ts-mode.el --- YAML Tree-sitter mode setup -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

;; ------------------------------------------------------------
;;; Association
;; ------------------------------------------------------------
(add-to-list 'auto-mode-alist
             '("\\.ya?ml\\'" . yaml-ts-mode))

(provide 'init-yaml-ts-mode)
;;; init-yaml-ts-mode.el ends here
