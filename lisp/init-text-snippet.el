;;; init-text-snippet.el ---  -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(use-package yasnippet
  :ensure t
  :bind (:map yas-minor-mode-map
              ("C-c y n" . yas-new-snippet)
              ("C-c y i" . yas-insert-snippet)
              ("C-c y v" . yas-visit-snippet-file)
              ("C-c & C-n" . nil)
              ("C-c & C-s" . nil)
              ("C-c & C-v" . nil))
  :config
  (when-let* ((cell (assq 'yas-minor-mode minor-mode-alist)))
    (setcdr cell '("")))
  (setq yas-snippet-dirs (list (expand-file-name ".yasnippet" user-emacs-directory)))
  (yas-global-mode t))

(provide 'init-text-snippet)
;;; init-text-snippet.el ends here
