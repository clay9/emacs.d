;;; init-text-fold.el ---  -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(require 'sub-text-fold-treesit)
(require 'sub-text-fold-hs)

(add-hook 'prog-mode-hook
          (lambda ()
            (unless (treesit-parser-list)
              (hs-minor-mode))))

(defun text/fold ()
  "Context-aware Shift-TAB for folding."
  (interactive)
  (cond ((bound-and-true-p treesit-fold-mode)
         (text/treesit-fold-cycle))
        ((bound-and-true-p hs-minor-mode)
         (text/hs-cycle))))

(provide 'init-text-fold)
;;; init-text-fold.el ends here
