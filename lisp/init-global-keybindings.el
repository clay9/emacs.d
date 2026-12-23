;;; init-global-keybindings.el --- Global keybindings -*- lexical-binding: t -*-
;;; Commentary:
;; Defines global keybindings for windows, buffers, files, text operations,
;; embark, org-mode, rproject commands, tools, and transient prefixes.
;;; Code:

;; =====================
;; Unset Default Keys
;; =====================
(dolist (key '("M-<backspace>" "M-DEL"
               "s-p" "s-n" "s-x" "s-k"
               "C-j" "C-z"
               "C-x C-x"))
  (global-unset-key (kbd key)))

;; =====================
;;; Window
;; =====================
(global-set-key (kbd "C-x o") 'win/switch-window)
(global-set-key (kbd "C-x 1") 'win/toggle-delete-other-windows)
(global-set-key (kbd "C-x 2") (win/split-window-with-other-buffer 'split-window-vertically))
(global-set-key (kbd "C-x 3") (win/split-window-with-other-buffer 'split-window-horizontally))
(global-set-key (kbd "C-x t") 'win/toggle-current-window-dedication)

;; =====================
;;; Buffer
;; =====================
(global-set-key (kbd "C-x b") 'consult-buffer)
(global-set-key (kbd "C-x a") 'beginning-of-buffer)
(global-set-key (kbd "C-x e") 'end-of-buffer)
(global-set-key (kbd "M-k") 'kill-current-buffer)

(global-set-key (kbd "C-h s") 'scratch-buffer)
(global-set-key (kbd "C-x C-h") 'mark-whole-buffer)

;; =====================
;;; File
;; =====================
(global-set-key (kbd "C-x f") 'find-file)

;; =====================
;;; Project
;; =====================
(global-set-key (kbd "C-x C-b") 'consult-project-buffer)
(global-set-key (kbd "C-x C-f") 'project-find-file)
(global-set-key (kbd "C-x p C-s") 'consult-ripgrep)

;; =====================
;;; Text
;; =====================
(global-set-key (kbd "C-<backspace>") 'text/delete)
(global-set-key (kbd "C-k") 'text/delete)
(global-set-key (kbd "C-w") 'text/kill)
(global-set-key (kbd "M-w") 'text/kill-save)
(global-set-key (kbd "C-y") 'text/yank-pop)
(global-set-key (kbd "C-=") 'er/expand-region)
(global-set-key (kbd "C--") 'er/contract-region)
(global-set-key (kbd "<backtab>") 'text/fold)
(global-set-key (kbd "C-t") 'transpose-words)

;; =====================
;;; Embark
;; =====================
(global-set-key (kbd "C-.") 'embark-act)

;; =====================
;;; Org Agenda
;; =====================
(global-set-key (kbd "C-c C-c") #'org-capture)
(global-set-key (kbd "C-c C-l") #'org-store-link)
(global-set-key (kbd "C-c C-j") #'org-journal-new-entry)
(global-set-key (kbd "C-c C-SPC") #'org-agenda-clock-out)
(global-set-key (kbd "C-\\") #'my/org-agenda-a)

;; =====================
;;; API Document
;; =====================
(defun devdocs/lookup ()
  (interactive)
  (devdocs-lookup nil (thing-at-point 'word t)))
(global-set-key (kbd "C-h h") #'devdocs/lookup)

(provide 'init-global-keybindings)
;;; init-global-keybindings.el ends here
