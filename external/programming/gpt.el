;;; -*- lexical-binding: t; -*-
;; ==================================================
;; gpt.el
;;
;; LLM Support via gptel
;;
;; Part of Knavemacs configuration
;;==================================================
(use-package gptel
  :if knavemacs/BFlags--gpt
  :ensure t
  :init
  (setq auth-sources '("~/.authinfo"))
  :config
  (setq gptel-api-key #'gptel-api-key-from-auth-source)
  (setq gptel-backend
        (gptel-make-openai "ChatGPT"
          :stream t
          :key #'gptel-api-key-from-auth-source)))
