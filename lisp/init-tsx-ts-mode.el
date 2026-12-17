;;; init-tsx-ts-mode.el ---  -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

;; ------------------------------------------------------------
;;; Association
;; ------------------------------------------------------------
(add-to-list 'auto-mode-alist '("\\.tsx\\'" . tsx-ts-mode))

;; ------------------------------------------------------------
;;; Org Mode 中的 TSX 代码块
;; ------------------------------------------------------------
(with-eval-after-load 'org
  (add-to-list 'org-src-lang-modes '("tsx" . tsx-ts)))

(provide 'init-tsx-ts-mode)
;;; init-tsx-ts-mode.el ends here
