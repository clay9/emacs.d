;;; init-cmake-ts-mode.el --- Cmake ts mode -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

;; ------------------------------------------------------------
;;; Association
;; ------------------------------------------------------------
(add-to-list 'auto-mode-alist
             '("\\(CMakeLists\\.txt\\|\\.cmake\\)\\'" . cmake-ts-mode))

(provide 'init-cmake-ts-mode)
;;; init-cmake-ts-mode.el ends here
