;;; parity-host.el --- Safe desk-like settings for private parity host -*- lexical-binding: t -*-

(dolist (package '("vertico" "orderless" "marginalia" "consult" "corfu"
                   "cyberpunk-theme" "magit" "markdown-mode"))
  (let ((directory (expand-file-name package
                                     "/home/joe/.emacs-graph/straight/build/")))
    (when (file-directory-p directory) (add-to-list 'load-path directory))))
(require 'vertico)
(require 'orderless)
(require 'marginalia)
(require 'consult)
(require 'corfu)
(require 'cyberpunk-theme)
(require 'markdown-mode)
(setq completion-styles '(orderless basic)
      completion-category-defaults nil
      completion-category-overrides '((file (styles partial-completion))))
(vertico-mode 1)
(marginalia-mode 1)
(global-corfu-mode 1)
(load-theme 'cyberpunk t)
(setq-default display-line-numbers-width 1
              display-line-numbers-grow-only nil)
(setq display-line-numbers-width-start t)
(global-display-line-numbers-mode 1)
(show-paren-mode 1)
(global-hl-line-mode 1)
(set-face-attribute 'line-number nil :foreground "green")
(set-face-attribute 'line-number-current-line nil :foreground "hot pink")
(set-face-attribute 'mode-line nil :background "#111111" :foreground "#00ff9c")
(set-face-attribute 'mode-line-inactive nil :background "#050505" :foreground "#6a6a6a")
(setq tt-mirror-emu-parity-host t)

(provide 'parity-host)
