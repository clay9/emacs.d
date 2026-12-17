;;; init-completion.el ---  -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

;; ------------------------------------------------------------
;;; Minibuffer Completion UI
;; ------------------------------------------------------------
(use-package vertico
  :hook (after-init . vertico-mode)
  :config
  (require 'vertico-multiform)
  (setq vertico-multiform-categories
        '((file (vertico-sort-function . vertico-sort-alpha))))
  (vertico-multiform-mode 1))

;; ------------------------------------------------------------
;;; Buffer Completion UI
;; ------------------------------------------------------------
(use-package corfu
  :custom
  (corfu-auto t)
  :init
  (global-corfu-mode))

(use-package corfu-terminal
  :ensure nil
  :if (not (display-graphic-p))
  :config
  (corfu-terminal-mode +1))

;; ------------------------------------------------------------
;;; 匹配、过滤候选项
;; ------------------------------------------------------------
(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-overrides '((file (styles basic partial-completion)))))

;; ------------------------------------------------------------
;;; Annotation
;; ------------------------------------------------------------
(use-package marginalia
  :hook (after-init . marginalia-mode))

;; ------------------------------------------------------------
;;; Minibuffer Completing-read 增强
;; ------------------------------------------------------------
(use-package consult
  :config
  (setq xref-show-xrefs-function #'consult-xref)
  (setq consult-buffer-filter
        '("\\` "                  ;; 空格开头的缓冲区
          "\\magit:*"
          "\\`\\*.*\\*"           ;; 隐藏 * 开头
          "\\.jd\\'"              ;; 隐藏.jd 日记文件
          "inbox.org" "task.org" "archive.org"  ;; 隐藏gtd buffers
          "emacs.org" "qygame.org" ))

  ;; 隐藏Hidden buff中的部分buff
  (setq consult-source-hidden-buffer
        (plist-put consult-source-hidden-buffer
                   :items
                   (lambda ()
                     (seq-remove
                      (lambda (pair)
                        (let ((name (car pair)))
                          (or (string-prefix-p " " name)
                              (member name '("*Messages*" "*scratch*" "*Org Agenda*" "inbox.org" "task.org" "archive.org"))
                              (string-prefix-p "magit:" name))))
                      (consult--buffer-query
                       :sort 'alpha  ;; change sort by alpha
                       :filter 'invert
                       :as #'consult--buffer-pair
                       :buffer-list t))))))

;; ------------------------------------------------------------
;;; Embark: Actions for candidates
;; ------------------------------------------------------------
(use-package embark
  :config
  ;; 清空并重建 identifier keymap
  (setcdr embark-identifier-map nil)
  (define-keymap
    :keymap embark-identifier-map
    ;; 导航相关
    "n" #'embark-next-symbol
    "p" #'embark-previous-symbol
    "d" #'xref-find-definitions
    "r" #'xref-find-references
    ;; 编辑相关
    "R" (lambda ()
          (interactive)
          (call-interactively 'eglot-rename))
    "t" #'replace-string
    ";" #'comment-dwim
    ;; 搜索 / 高亮
    "s" #'consult-line
    "h" #'embark-toggle-highlight
    ;; 复制
    "w" #'embark-copy-as-kill))

;; 与 consult 集成
(use-package embark-consult
  :after (embark consult)
  :hook (embark-collect-mode . consult-preview-at-point-mode))

(provide 'init-completion)
;;; init-completion.el ends here
