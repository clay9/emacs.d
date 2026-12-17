;;; init-mermaid-mode.el --- Mermaid diagram editing -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(use-package mermaid-mode
  :ensure t
  :mode "\\.mmd\\'"
  :init
  (with-eval-after-load 'org-src
    (add-to-list 'org-src-lang-modes '("mermaid" . mermaid))))

(provide 'init-mermaid-mode)
;;; init-mermaid-mode.el ends here
