;; -*- lexical-binding: t; -*-

(require 'eglot-clice)

(keymap-set clice-mode-map "C-c v" clice-command-map)

(setq eglot-clice-command '("clice" "serve"))
(eglot-clice-setup)

(dolist (hook '(c-mode-hook c++-mode-hook c-ts-mode-hook c++-ts-mode-hook objc-mode-hook))
  (remove-hook hook #'eglot-ensure))

(with-eval-after-load 'cc-mode
  (keymap-set c-mode-base-map "RET" #'c-context-line-break)
  (keymap-unset c++-mode-map ":")
  (keymap-unset c++-mode-map ","))

(provide 'init-lsp)
;;; init-lsp.el ends here
