(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(doom-gruvbox-light-brighter-comments nil)
 '(doom-gruvbox-light-brighter-modeline nil)
 '(doom-gruvbox-light-variant "\"hard\"")
 '(eldoc-echo-area-prefer-doc-buffer t)
 '(eldoc-echo-area-use-multiline-p 4)
 '(haskell-process-type 'stack-ghci)
 '(ignored-local-variable-values
   '((elisp-lint-indent-specs
      (describe . 1)
      (it . 1)
      (thread-first . 0)
      (cl-flet . 1)
      (cl-flet* . 1)
      (org-element-map . defun)
      (org-roam-dolist-with-progress . 2)
      (org-roam-with-temp-buffer . 1)
      (org-with-point-at . 1)
      (magit-insert-section . defun)
      (magit-section-case . 0)
      (org-roam-with-file . 2))
     (elisp-lint-ignored-validators "byte-compile" "package-lint")))
 '(lsp-lens-place-position 'end-of-line)
 '(lsp-pylsp-plugins-flake8-select ["F" "E"])
 '(org-directory "~/Notes")
 '(safe-local-variable-values
   '((ssh-deploy-on-explicit-save . t)
     (git-commit-major-mode . git-commit-elisp-text-mode)))
 '(warning-suppress-types
   '((org-element-cache)
     (auto-save)))
 '(which-key-idle-delay 0.5))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(org-block ((t (:background nil))))
 '(org-block-begin-line ((t (:background nil))))
 '(org-block-end-line ((t (:background nil))))
 '(org-quote ((t (:background nil))))
 '(ts-fold-replacement-face ((t (:foreground nil :box nil :inherit font-lock-comment-face :weight light)))))
