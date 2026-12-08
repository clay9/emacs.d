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
               "C-j" "C-t" "C-z" "C-q"
               "C-x C-x" "C-x C-e" "C-x C-h"))
  (global-unset-key (kbd key)))

;; =====================
;;; Window Shortcuts
;; =====================
(global-set-key (kbd "C-x o") 'win/switch-window)
(global-set-key (kbd "C-x 1") 'win/toggle-delete-other-windows)
(global-set-key (kbd "C-x 2") (win/split-window-with-other-buffer 'split-window-vertically))
(global-set-key (kbd "C-x 3") (win/split-window-with-other-buffer 'split-window-horizontally))
(global-set-key (kbd "C-x t") 'win/toggle-current-window-dedication)

;; =====================
;;; Buffer Shortcuts
;; =====================
(global-set-key (kbd "C-x b") 'consult-buffer)
(global-set-key (kbd "C-x C-b") 'consult-project-buffer)
(global-set-key (kbd "C-x a") 'beginning-of-buffer)
(global-set-key (kbd "C-x e") 'end-of-buffer)
(global-set-key (kbd "C-x s") 'save-buffer)
(global-set-key (kbd "M-k") 'kill-current-buffer)

(global-set-key (kbd "C-h s") 'scratch-buffer)
(global-set-key (kbd "C-x h") 'mark-whole-buffer)
(global-set-key (kbd "C-x C-h") 'mark-whole-buffer)

;; =====================
;;; File Shortcuts
;; =====================
(global-set-key (kbd "C-x f") 'find-file)
(global-set-key (kbd "C-x C-f") 'project-find-file)

;; =====================
;;; Text Operations
;; =====================
(global-set-key (kbd "C-<backspace>") 'text/delete)
(global-set-key (kbd "C-k") 'text/delete)
(global-set-key (kbd "C-w") 'text/kill)
(global-set-key (kbd "M-w") 'text/kill-save)
(global-set-key (kbd "C-y") 'text/yank-pop)
(global-set-key (kbd "C-=") 'er/expand-region)
(global-set-key (kbd "C--") 'er/contract-region)
(global-set-key (kbd "<backtab>") 'text/fold)

(global-set-key (kbd "C-q C-l") 'text/quoted-insert-l)

;; =====================
;;; C-.: Embark
;; =====================
(global-set-key (kbd "C-.") 'embark-act)

;; =====================
;;; C-\: Org Agenda Toggle
;; =====================
(global-set-key (kbd "C-\\") #'my/org-agenda-toggle)

;; =====================
;;; C-s: Common Commands
;; =====================
(transient-define-prefix transient/c-s ()
  [[:class transient-column "Search"
           ("s" "Search" consult-line)
           ("t" "Replace" replace-regexp)]
   [:class transient-column
           :if (lambda () (buffer-file-name))
           "File"
           ("C-d" "Delete" my/delete-current-file)]
   [:class transient-column "Navigation"
           ("o" "Navigation" text/navigation)
           ("m" "Imenu" consult-imenu)
           ("g" "Goto line" consult-goto-line)]])

(global-set-key (kbd "C-s") 'transient/c-s)

;; =====================
;;; C-d: Project Commands
;; =====================
(transient-define-prefix transient/c-d ()
  [[:class transient-column "Search"
           ("s" "Search" consult-ripgrep)]
   [:class transient-column "Buffer"
           ("k" "Kill" project-kill-buffers)]
   [:class transient-column "Compile"
           ("c" "Compile" project-compile)]
   [:class transient-column
           :if (lambda () (bound-and-true-p flymake-mode))
           "Flymake"
           ;;("p" "previous" flymake-goto-prev-error :transient t)
           ;;("n" "next" flymake-goto-next-error :transient t)
           ("l" "Show line error"
            (lambda ()
              (interactive)
              (consult--forbid-minibuffer)
              (consult--read
               (consult-flymake--candidates
                (flymake-diagnostics (line-beginning-position) (line-end-position)))
               :prompt "Flymake diagnostic: "
               :category 'consult-flymake-error
               :history t
               :require-match t
               :sort nil
               :group (consult--type-group consult-flymake--narrow)
               :narrow (consult--type-narrow consult-flymake--narrow)
               :lookup #'consult--lookup-candidate
               :state (consult--jump-state))))
           ("b" "Show buff error" consult-flymake)
           ("p" "Show project error" (lambda () (interactive) (consult-flymake t)))]
   [:class transient-column "Magit"
           ("m" "Status" magit-status)]])
(global-set-key (kbd "C-d") 'transient/c-d)


;; =====================
;;; C-r: Tools
;; =====================
(transient-define-prefix transient/c-r ()
  [[:class transient-column "Capture"
           ("t" "capture" org-capture)
           ("j" "journal" org-journal-new-entry)
           ("w" "store link" org-store-link)]
   [:class transient-column
           :if (lambda () (marker-buffer org-clock-marker))
           "Clock"
           ("SPC" "clock out" org-agenda-clock-out)]
   [:class transient-column "Window"
           ("m" "save" win/save-window-configuration)
           ("C-m" "restore" win/restore-window-configuration
            :if win/window-configuration-stack)]
   [:class transient-column "Snippet"
           ("v" "visit" yas-visit-snippet-file)
           ("i" "insert" yas-new-snippet)]
   [:class transient-column "api document"
           ("l" "lookup" (lambda ()
                           (interactive)
                           (devdocs-lookup nil (thing-at-point 'word t))))]])

(global-set-key (kbd "C-r") 'transient/c-r)


(provide 'init-global-keybindings)
;;; init-global-keybindings.el ends here
