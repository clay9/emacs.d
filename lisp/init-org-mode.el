;;; init-org-mode.el --- Org-mode configuration -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(require 'init-org-link)
(require 'sub-org-mode-keybindings)

(use-package org
  :config
  ;;----------------------------------------
  ;;; Display
  ;;----------------------------------------
  (setq
   ;; Edit settings
   org-catch-invisible-edits 'error
   org-insert-heading-respect-content t
   org-adapt-indentation t
   org-blank-before-new-entry '((heading . nil) (plain-list-item . nil))
   ;; Subscripts and Superscripts ::  a_b not, a_{b} is
   org-use-sub-superscripts '{}

   ;; Org styling, hide markup etc.
   org-hide-emphasis-markers t
   org-pretty-entities t
   org-startup-folded 'fold)

  (add-hook 'after-save-hook
            (lambda ()
              (when (derived-mode-p 'org-mode)
                (let ((issues (org-lint)))
                  (message "Org lint: %d issues\n%s"
                           (length issues)
                           (mapconcat (lambda (issue) (format "%s" issue))
                                      issues "\n"))))))

  ;; TODO wcq 2025/11/11
  ;; 1. 不推荐对buffer 使用indent
  ;; 2. 这个会删除heading 下的"---". 本来"---"应该是水平线
  ;; 每次保存Org文件前自动缩进heading
  ;; (add-hook 'before-save-hook
  ;;           (lambda ()
  ;;             (when (eq major-mode 'org-mode)
  ;;               (save-excursion
  ;;                 (goto-char (point-min))
  ;;                 (while (outline-next-heading)
  ;;                   (org-indent-region (point) (org-end-of-subtree t)))))))

  ;; '----'四个及以上- 会被表示为horizontal line
  (require 'sub-org-mode-horizontal-line)

  ;;----------------------------------------
  ;;; Structure Templates
  ;;----------------------------------------
  (setq org-structure-template-alist
        '(("c"  . "center")
          ("e"  . "example")
          ("q"  . "quote")
          ;; src templates start with 's' key in our usage above
          ("sa" . "artist")
          ("sc" . "C++")
          ("se" . "emacs-lisp")
          ("ss" . "shell")
          ("st" . "tsx")
          ("sm" . "mermaid :file result.png")
          ;; Hugo shortcodes
          ("hh" . "hint")
          ("hq" . "qr")
          ("hv" . "vimeo")
          ("hy" . "youtube")
          ;; Hugo Book shortcodes
          ("bb" . "badge")
          ("bc" . "columns")
          ("bd" . "details")
          ("bs" . "steps")
          ("bt" . "tabs")))

  ;;----------------------------------------
  ;;; Babel: execution behavior
  ;;----------------------------------------
  (setq
   ;; 不提示是否执行代码块
   org-confirm-babel-evaluate nil
   ;; 执行代码块时, 不新建窗口
   org-src-window-setup 'current-window)

  ;; 执行代码块后, 刷新图片
  (add-hook 'org-babel-after-execute-hook
            (lambda()
              (org-display-inline-images t t)))

  ;;----------------------------------------
  ;;; Misc: persistence, ctags fix, performance
  ;;----------------------------------------
  (with-eval-after-load 'org-persist
    (setq org-persist-directory (expand-file-name "cache/org-persist/" my/config-dir)))

  ;; fix org-ctags bug: https://emacs.stackexchange.com/questions/76351/how-to-follow-an-internal-link-in-recent-org-mode
  (with-eval-after-load 'org-ctags
    (setq org-open-link-functions nil)))

(provide 'init-org-mode)
;;; init-org-mode.el ends here
