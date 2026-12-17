;;; init-dockerfile-ts-mode.el --- Dockerfile Tree-sitter mode setup -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

;; ------------------------------------------------------------
;;; Association
;; ------------------------------------------------------------
(add-to-list 'auto-mode-alist
             '("\\(?:Dockerfile\\(?:\\..*\\)?\\|\\.[Dd]ockerfile\\)\\'"
               . dockerfile-ts-mode))

(provide 'init-dockerfile-ts-mode)
;;; init-dockerfile-ts-mode.el ends here
