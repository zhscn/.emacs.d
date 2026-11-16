;;; -*- lexical-binding: t -*-

(setq column-number-mode t)

(add-hook 'after-init-hook #'minions-mode)
(add-hook 'after-init-hook #'global-hl-todo-mode)

(defconst +maple-mono-font-family "Maple Mono NF CN")
(defconst +cjk-font-charsets '(kana han symbol cjk-misc bopomofo))

(defun +set-cjk-font (&optional frame)
  (when (display-graphic-p frame)
    (let ((font (font-spec :family +maple-mono-font-family)))
      (dolist (charset +cjk-font-charsets)
        (set-fontset-font nil charset font frame)
        (set-fontset-font t charset font)))))

(when window-system
  (global-page-break-lines-mode)
  (set-fontset-font t 'emoji (font-spec :family (if *is-mac* "Apple Color Emoji" "Noto Color Emoji")))
  (set-face-attribute
   'default nil :font (font-spec :family "MonoLisaCode" :size 18))
  (+set-cjk-font))

(add-hook 'after-make-frame-functions #'+set-cjk-font)

(defvar-local +maple-mono-font-remap-cookies nil)

(defun +text-mode-use-maple-mono-font ()
  (when (display-graphic-p)
    (+set-cjk-font)
    (mapc #'face-remap-remove-relative +maple-mono-font-remap-cookies)
    (setq +maple-mono-font-remap-cookies
          (mapcar (lambda (face)
                    (face-remap-add-relative face :family +maple-mono-font-family))
                  '(default fixed-pitch variable-pitch)))))

(add-hook 'org-mode-hook #'+text-mode-use-maple-mono-font)
(add-hook 'markdown-mode-hook #'+text-mode-use-maple-mono-font)
(add-hook 'text-mode-hook #'+text-mode-use-maple-mono-font)

;; (with-eval-after-load "persp-mode"
;;   (defun +persp-name ()
;;     (when (length> persp-names-cache 1)
;;       (format "#%.5s " (safe-persp-name (get-current-persp)))))
;;   (add-to-list 'mode-line-format '((:eval (+persp-name)))))

;; (setq modus-themes-slanted-constructs t)
;; (load-theme 'modus-vivendi t)
;; (load-theme 'catppuccin t)
(require 'standard-themes)

(setq standard-light-palette-overrides
      '((bg-main     "#f5f3ec")
        (bg-dim      "#ebe9e2")
        (bg-alt      "#dddad1")
        (bg-active   "#c1bdb3")
        (bg-inactive "#f0eee7")
        (bg-popup    "#f3f1ea")
        (border      "#bcb8ae")
        (bg-mode-line-active       "#b5b1a8")
        (bg-mode-line-inactive     "#e7e5dd")
        (border-mode-line-active   "#5a5a5a")
        (border-mode-line-inactive "#bcb8ae")))

(require 'solar)

;; Beijing.  Change these values if Emacs is normally used elsewhere.
(setq calendar-location-name "Beijing"
      calendar-latitude 39.9042
      calendar-longitude 116.4074
      calendar-time-zone 480)

(defun +theme-today-at (decimal-hour)
  "Return a time today at DECIMAL-HOUR."
  (pcase-let ((`(,month ,day ,year) (calendar-current-date))
              (seconds (round (* decimal-hour 3600))))
    (encode-time 0 (% (/ seconds 60) 60) (/ seconds 3600)
                 day month year)))

(defun +theme-use-dark-p ()
  "Return non-nil when the current time is outside today's daylight hours."
  (pcase-let ((`(,sunrise ,sunset . ,_)
               (solar-sunrise-sunset (calendar-current-date))))
    (let ((now (current-time)))
      (or (null sunrise)
          (null sunset)
          (time-less-p now (+theme-today-at (car sunrise)))
          (not (time-less-p now (+theme-today-at (car sunset))))))))

(defun +theme-switch-by-sun ()
  "Select a theme appropriate for the current daylight."
  (let ((theme (if (+theme-use-dark-p) 'modus-vivendi 'standard-light)))
    (unless (memq theme custom-enabled-themes)
      (mapc #'disable-theme custom-enabled-themes)
      (load-theme theme t))))

(defvar +theme-sun-timer nil)

(when window-system
  (+theme-switch-by-sun)
  (when (timerp +theme-sun-timer)
    (cancel-timer +theme-sun-timer))
  (setq +theme-sun-timer
        (run-at-time (* 5 60) (* 5 60) #'+theme-switch-by-sun))
  (dolist (face '(mode-line mode-line-active mode-line-inactive))
    (set-face-attribute face nil :family "MonoLisaText"))
  (dolist (face '(font-lock-comment-face font-lock-comment-delimiter-face))
    (set-face-attribute face nil :slant 'italic)))

(provide 'init-theme)
