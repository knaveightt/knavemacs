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
  :after multistate
  :hook (pdf-view-mode . multistate-motion-state)
  :magic ("%PDF" . pdf-view-mode)
  :config
  (pdf-tools-install :no-query)
  (setq pdf-view-resize-factor 1.1)
  (setq-default pdf-view-display-size 'fit-height))

