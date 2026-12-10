;;; export-org-to-md.el ---   -*- lexical-binding: t -*-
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


(defconst my/hugo-formatter
  (concat
   "#+hugo_section: %s\n"
   "#+hugo_bundle: %s\n"
   "#+export_file_name: %s\n"
   "#+hugo_weight: %s\n"
   "#+hugo_draft: %s\n"
   ;; 是否展开目录, true=展开, false=不展开
   "#+hugo_custom_front_matter: :bookCollapseSection %s\n"
   "#+hugo_paired_shortcodes: qr %%columns %%details mermaid %%steps tabs tab\n")
  "Hugo Org header format for root index file.")

(defconst my/hugo-bookicon
  (concat
   "#+hugo_front_matter_format: yaml\n"
   "#+begin_src yaml :front_matter_extra t\n"
   "  params:\n"
   "    bookFlatSection: true\n"
   "    bookIcon: %s\n"
   "#+end_src\n"))

(defun my/get-data ()
  (format-time-string "%Y-%m-%d %H:%M:%S"))

(defun my/get-hugo-weight (name)
  "Get numeric weight from directory or file NAME, default to 0."
  (if (string-match "\\`\\([0-9]+\\)_" name)
      (match-string 1 name)
    "0"))

(defun my/get-hugo-bookCollapseSection (file hugo-icon)
  ;; 如果file base-name 不是 _index, 则返回"false"
  ;; 如果同目录下 org文件数 + 目录数(排除. ..) <= 1, 则返回false
  ;; 如果file 内容(还是属性? 还是fomatter) 存在设置了#+hugo_icon 则设置为false
  ;; 否则返回true
  (let* ((base-name (file-name-base file))
         (dir (file-name-directory file))
         (entries (directory-files dir t "^[^.].*"))
         (org-count (length (seq-filter (lambda (f) (and (file-regular-p f) (string-match-p "\\.org\\'" f))) entries)))
         (dir-count (length (seq-filter #'file-directory-p entries))))
    (if (and (string= base-name "_index")
             (> (+ org-count dir-count) 1)
             (not hugo-icon))
        "true"
      "false")))

(defun my/get-hugo-draft (file)
  (with-temp-buffer
    (insert-file-contents file)
    (if (re-search-forward "^#\\+hugo_draft:[ \t]*true[ \t]*$" nil t)
        "true"
      "false")))

(defun my/hugo-generate-root-index-header (file root-dir)
  "Generate Hugo Org header for FILE relative to ROOT-DIR."
  (format my/hugo-formatter
          "/"
          "."
          "_index"
          "1"
          "false"
          "false"))

(defun my/hugo-generate-header (file root-dir)
  "Generate Hugo Org header for FILE relative to ROOT-DIR."
  (let* ((file-name (file-name-nondirectory file))
         (base-name (file-name-sans-extension file-name))
         (parent-dir (file-name-directory file))
         (org-dir (expand-file-name "org" root-dir))
         (relative-dir (directory-file-name (file-relative-name parent-dir org-dir)))
         (is-index (string= base-name "_index"))
         (bundle (if is-index relative-dir (concat relative-dir "/" base-name)))
         (export-name (if is-index "_index" "index"))
         (weight (my/get-hugo-weight (if is-index (file-name-nondirectory (directory-file-name parent-dir)) base-name)))
         (hugo-icon
          (with-temp-buffer
            (insert-file-contents file)
            (when (re-search-forward "^#\\+hugo_icon:[ \t]*\\(.+\\)[ \t]*$" nil t)
              (string-trim (match-string-no-properties 1)))))
         (hugo-formatter (format my/hugo-formatter
                                 "docs"
                                 bundle
                                 export-name
                                 weight
                                 (my/get-hugo-draft file)
                                 (my/get-hugo-bookCollapseSection file hugo-icon))))
    (if hugo-icon
        (format "%s%s"
                hugo-formatter
                (format my/hugo-bookicon hugo-icon))
      hugo-formatter)))

(defun my/insert-horizontal-line-before-headline ()
  "Insert a horizontal line \"-----\" before every headline except the first.
The first headline is left untouched; lines are inserted before the 2nd,
3rd, ... headlines.  Returns the number of lines inserted."
  (let* ((headlines (org-element-map (org-element-parse-buffer) 'headline
                      (lambda (hl) (org-element-property :begin hl))))
         (targets (cdr headlines))   ; 去掉第一个 headline
         (count 0))
    (save-excursion
      ;; 从后往前插，避免插入后位置偏移
      (dolist (pos (reverse targets))
        (goto-char pos)
        (insert "-----\n")
        (setq count (1+ count))))
    count))

(defun my/hugo-export-file (file root-dir)
  "Export FILE to Markdown."
  (with-current-buffer (find-file-noselect file)
    (let* ((org-export-use-babel nil)
           (is-root-index (string= (expand-file-name file)
                                   (expand-file-name "org/_index.org" root-dir)))
           (header (if is-root-index
                       (my/hugo-generate-root-index-header file root-dir)
                     (my/hugo-generate-header file root-dir))))
      (goto-char (point-min))
      (message "%s" header)
      (insert header)
      (my/insert-horizontal-line-before-headline)
      (save-buffer)
      (org-hugo-export-to-md))))

(defun my/hugo-export-all (root-dir)
  "Export all Org files under ROOT-DIR."
  (interactive "DProject root directory: ")
  (setq org-hugo-base-dir root-dir)
  (dolist (file (directory-files-recursively
                 (expand-file-name "org" root-dir)
                 "\\.org\\'"))
    (message "\n\n=====Exporting: %s==========" file)
    (my/hugo-export-file file root-dir)))

(provide 'export-org-to-md)
;;; export-org-to-md.el ends here
