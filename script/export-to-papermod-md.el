;;; export-to-papermod-md.el ---  -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(defconst papermod/hugo-formatter
  (concat
   "#+hugo_section: %s\n"
   "#+hugo_bundle: %s\n"
   "#+export_file_name: %s\n"
   "#+hugo_paired_shortcodes: qr\n")
  "Hugo Org header format for root index file.")

(defun papermod/get-hugo-section (file root-dir)
  (if (member (expand-file-name file)
              (mapcar (lambda (name) (expand-file-name name root-dir))
                      '("_index.org" "archives.org" "search.org")))
      "/"
    "post"))

(defun papermod/hugo-generate-header (file root-dir)
  "Generate Hugo Org header for FILE relative to ROOT-DIR."
  (let* ((base-name (file-name-sans-extension (file-name-nondirectory file)))
         (parent-dir (file-name-directory file))
         (relative-dir (directory-file-name (file-relative-name parent-dir root-dir)))
         (is-index (string= base-name "_index"))
         (bundle (if is-index relative-dir (concat relative-dir "/" base-name)))
         (export-name (if is-index "_index" "index")))
    (format papermod/hugo-formatter
            (papermod/get-hugo-section file root-dir)
            bundle
            export-name)))

(defun papermod/insert-horizontal-line-before-headline ()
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

(defun papermod/hugo-export-file (file root-dir)
  "Export FILE to Markdown."
  (with-current-buffer (find-file-noselect file)
    (let* ((org-export-use-babel nil)
           (header (papermod/hugo-generate-header file root-dir)))
      (goto-char (point-min))
      (message "%s" header)
      (insert header)
      (papermod/insert-horizontal-line-before-headline)
      (save-buffer)
      (org-hugo-export-to-md))))

(defun papermod/generate-archives-org-file (root-dir)
  (with-temp-file (expand-file-name "archives.org" root-dir)
    (insert "#+title: Archive\n#+hugo_layout: archives\n")))

(defun papermod/generate-search-org-file (root-dir)
  (with-temp-file (expand-file-name "search.org" root-dir)
    (insert "#+title: Search\n#+hugo_layout: search\n")))

(defun papermod/export-all (root-dir)
  "Export all Org files under ROOT-DIR."
  (interactive "DProject root directory: ")
  (papermod/generate-archives-org-file root-dir)
  (papermod/generate-search-org-file root-dir)
  (setq org-hugo-base-dir root-dir)
  (dolist (file (directory-files-recursively
                 root-dir
                 "\\.org\\'"))
    (message "\n\n=====Exporting: %s==========" file)
    (papermod/hugo-export-file file root-dir)))

(provide 'export-to-papermod-md)
;;; export-to-papermod-md.el ends here
