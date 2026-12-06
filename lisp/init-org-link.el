;;; init-org-link.el ---  -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

(require 'org)
(require 'project)
(defun my/org-link-file-path (filename)
  "Use relative paths within the same project, absolute paths otherwise."
  (let* ((target (expand-file-name filename))
         (source (or (buffer-file-name) default-directory))
         (source-dir (if (file-directory-p source) source (file-name-directory source)))
         (source-project (project-current nil source-dir))
         (target-project (project-current nil (file-name-directory target))))
    (if (and source-project target-project
             (equal (file-truename (project-root source-project))
                    (file-truename (project-root target-project))))
        (file-relative-name target source-dir)
      (abbreviate-file-name target))))
(setq org-link-file-path-type #'my/org-link-file-path)

(provide 'init-org-link)
;;; init-org-link.el ends here
