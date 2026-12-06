;;; package -- deviantfero's evil.el -*- lexical-binding: t; -*-
;;; Commentary:
;;; File to configure EVIL packages related
;;; features
;;; Code:
(defun my/toggle-window-size-fixed ()
  "Toggle the `window-size-locked' variable between nil and t."
  (interactive)
  (setq window-size-fixed (if window-size-fixed nil t))
  (message "Window size is now %s" (if window-size-fixed "fixed" "flexible")))

;; `evil-leader' must be enabled before `evil-mode' or it won't attach to
;; initial buffers like *scratch*/*Messages* (per evil-leader's own docs).
;; It `require's `evil' as a side effect, so `evil-want-keybinding' has to
;; be set here in its :init, before that happens.
(use-package evil-leader
  :demand t
  :init
  (setq evil-want-keybinding nil)
  :config
  (global-evil-leader-mode)
  (evil-leader/set-leader "<SPC>")
  (setq evil-leader/in-all-states t)

  ;; Top Level
  (evil-leader/set-key
    "b" 'switch-to-buffer
    "r" 'reload-wpgtk
    "k" 'kill-buffer
    "'" 'counsel-evil-marks
    "t" 'counsel-vterm
    "l" 'magit-log-buffer-file
    "s" 'string-inflection-cycle)

  ;; Window Operations
  (evil-leader/set-key
    "g t" 'other-frame
    "w e" 'web-mode-set-engine
    "w s" 'evil-window-split
    "w v" 'evil-window-vsplit
    "w l" 'my/toggle-window-size-fixed)

  ;; Git operations
  (evil-leader/set-key
    "g s" 'magit-status
    "g l" 'magit-log-buffer-file
    "g b" 'magit-blame
    "g f" 'magit-find-file)

  ;; Application launches
  (evil-leader/set-key
    "a t" 'vterm
    "a d" 'dired)

  ;; Project operations
  (evil-leader/set-key
    "p p" 'projectile-switch-project
    "p f" 'projectile-find-file
    "p g" 'counsel-projectile-rg
    "p t" 'projectile-run-vterm
    "p r" 'projectile-replace
    "p c" 'projectile-compile-project
    "p l" 'projectile-llm-shell
    "p a" 'agent-shell-new-shell))

(use-package evil
  :after evil-leader
  :config
  (evil-mode 1)
  (evil-set-undo-system 'undo-tree)
  (define-key evil-emacs-state-map (kbd "C-c ;") 'evil-normal-state)
  (define-key evil-emacs-state-map (kbd "M-;") 'evil-normal-state)
  (define-key evil-normal-state-map (kbd "<f5>") 'compile)
  (define-key evil-normal-state-map (kbd "-") 'dired-jump)
  (define-key evil-normal-state-map (kbd "ga") 'align-regexp)
  (define-key evil-normal-state-map (kbd "gt") 'other-frame)
  (define-key evil-normal-state-map (kbd "C-w n") 'make-frame-command)
  (define-key evil-normal-state-map (kbd "C-w C-r") 'jump-to-register)
  (define-key evil-normal-state-map (kbd "C-l") 'evil-window-right)
  (define-key evil-normal-state-map (kbd "C-k") 'evil-window-up)
  (define-key evil-normal-state-map (kbd "C-h") 'evil-window-left)
  (define-key evil-normal-state-map (kbd "C-j") 'evil-window-down)
  (define-key evil-normal-state-map (kbd "M-u") 'winner-undo)
  (define-key evil-normal-state-map (kbd "M-r") 'winner-redo)
  (evil-define-key 'normal lsp-mode-map (kbd "K") 'lsp-describe-thing-at-point)
  (evil-define-key 'normal lsp-mode-map (kbd "\\") lsp-command-map))

(use-package evil-collection
  :custom
  (evil-collection-setup-minibuffer t)
  :config
  (evil-collection-init))

(use-package evil-org
  :hook
  (org-mode . evil-org-mode)
  (evil-org-mode . (lambda () (evil-org-set-key-theme)))
  :config
  (require 'evil-org-agenda)
  (evil-org-agenda-set-keys))

(use-package evil-surround
  :after evil
  :config (global-evil-surround-mode 1))

(use-package evil-commentary
  :after evil
  :config (evil-commentary-mode 1))

(use-package evil-matchit
  :after evil
  :config (global-evil-matchit-mode 1))

(use-package evil-visualstar
  :after evil
  :config (global-evil-visualstar-mode))

;;; evil.el ends here
