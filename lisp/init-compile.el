;;; init-compile.el --- Settings -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(use-package compile
  :commands compile
  :bind (:map compilation-mode-map
              ("n" . compilation-next-error)
              ("p" . compilation-previous-error)
              ("TAB" . compilation-display-error)
              ("RET" . compile-goto-error))
  :config
  (setq compilation-read-command t))

(provide 'init-compile)
;;; init-compile.el ends here
