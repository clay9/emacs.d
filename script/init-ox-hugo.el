;;; init-ox-hugo.el ---  -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(use-package ox-hugo)

;;; ox-hugo 使用org-export
(require 'org)
;; when export, do not raise an error on broken links
(setq org-export-with-broken-links t)
;; set org-babel exports only code
(setq org-babel-default-header-args
      '((:session . "none")
	(:results . "replace")
	(:exports . "code")
	(:cache . "no")
	(:noweb . "no")
	(:hlines . "no")
	(:tangle . "no")))
;; no confirm eval
(setq org-confirm-babel-evaluate nil)
;; line breaks when exporting
(setq org-export-preserve-breaks t)
;; Subscripts and Superscripts ::  a_b not, a_{b} is
(setq org-export-with-sub-superscripts '{})

(provide 'init-ox-hugo)
;;; init-ox-hugo.el ends here
