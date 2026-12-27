;;; -*- lexical-binding: t; -*-
;; ==================================================
;; pdf-tools.el
;;
;; PDF Tools support
;;
;; Part of Knavemacs configuration
;;==================================================
(use-package pdf-tools
  :if knavemacs/BFlags--pdf
  :ensure t
  :magic ("%PDF" . pdf-view-mode)
  :config
  (pdf-tools-install :no-query))
