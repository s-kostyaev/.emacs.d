;;; early-init.el --- early init                     -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(tool-bar-mode -1)
(menu-bar-mode -1)
(scroll-bar-mode -1)

(setq gc-cons-threshold (* 80 1024 1024))
(setq gc-cons-percentage 0.5)

(defun my-reset-gc-settings ()
  "Reset gc settings."
  (setq gc-cons-threshold (* 8 1024 1024)
        gc-cons-percentage 0.1))

(add-hook 'after-init-hook #'my-reset-gc-settings)
(setopt load-prefer-newer t)
(setopt package-load-list '((ellama nil) (elisa nil) all))
(setopt package-quickstart t)

(provide 'early-init)

;;; early-init.el ends here
