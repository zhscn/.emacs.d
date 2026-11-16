;;; -*- lexical-binding: t; -*-

(with-eval-after-load "meow"
  (add-to-list 'meow-mode-state-list '(coq-mode . normal)))

(autoload #'proof-assert-next-command-interactive "proof-general" nil t)
(setq pg-init--script-full-path "~/.emacs.d/elpaca/repos/PG/proof-general.el"
      pg-init--pg-root (file-name-directory pg-init--script-full-path)
      proof-splash-enable nil
      proof-three-window-enable t
      coq-project-filename #'coq--default-project-find-file
      proof-three-window-mode-policy 'hybrid)

(add-hook 'coq-mode-hook #'company-coq-mode)
(setq company-coq-features/prettify-symbols-in-terminals nil)

(require 'face-remap)

(defvar-local +coq-comment-font-remap-cookies nil)

(defun +coq-comments-use-serif-font ()
  "Use a serif font for comments in the current Coq buffer."
  (mapc #'face-remap-remove-relative +coq-comment-font-remap-cookies)
  (setq +coq-comment-font-remap-cookies
        (mapcar (lambda (face)
                  (face-remap-add-relative face :family "Bitstream Charter" :height 1.1))
                '(font-lock-comment-face
                  font-lock-comment-delimiter-face
                  font-lock-doc-face))))

(add-hook 'coq-mode-hook #'+coq-comments-use-serif-font)

(defun +coq-light-proof-locked-face (&optional theme)
  "Increase processed proof contrast in the Standard Light theme."
  (when (or (eq theme 'standard-light)
            (memq 'standard-light custom-enabled-themes))
    (custom-theme-set-faces
     'standard-light
     '(proof-locked-face ((t (:background "#d5e4ed" :extend t)))))))

(add-hook 'enable-theme-functions #'+coq-light-proof-locked-face)
(+coq-light-proof-locked-face)

(provide 'init-coq)
