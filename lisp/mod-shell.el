;;; mod-shell.el --- Shells & terminals -*- lexical-binding: t; -*-

(use-package ansi-color
  :straight nil
  :hook
  (compilation-filter . ansi-color-compilation-filter)
  :custom
  (ansi-color-for-compilation-mode t)
  )

(use-package tramp
  :straight nil
  :defer t
  :config
  (add-to-list 'tramp-remote-path 'tramp-own-remote-path)
  )

;; Use `frame-title-format' for xterm-compatible terminal titles too.
(setq xterm-set-window-title t)

(provide 'mod-shell)
;;; mod-shell.el ends here
