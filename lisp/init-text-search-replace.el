;;; init-text-search-replace.el ---  -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

;; =====================
;;; Search
;; =====================
;; command: 'consult-line', 'consult-ripgrep'
(use-package consult
  :ensure t
  :bind (("C-s" . isearch-forward)
         ("C-r" . isearch-backward)
         :map isearch-mode-map
         ("C-o" . consult-line)))

;; =====================
;;; Replace
;; =====================
;; Flow:
;; 1. 'consult-ripgrep' 匹配候选项
;; 2. embark-export 输出minibuffer候选到普通buffer中
;; 3. 使用grep-edit-mode(hotkey: e)编辑grep-like buffer

(provide 'init-text-search-replace)
;;; init-text-search-replace.el ends here
