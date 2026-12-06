;;; package -- deviantfero's ai.el -*- lexical-binding: t; -*-
;;; Commentary:
;;; File to configure lsp related packages without a specific language
;;; Code:

(use-package llm-shell
  :load-path "~/.emacs.d/packages"
  :commands (llm-shell projectile-llm-shell)
  :hook
  (vterm-copy-mode . (lambda ()
                       (when (and llm-shell-mode (not vterm-copy-mode))
                         (evil-emacs-state)))))

(use-package agent-shell
  :hook
  (agent-shell-mode . my/evil-prefer-emacs-state)
  :config
  (setq agent-shell-anthropic-default-session-mode-id "default"
        agent-shell-confirm-interrupt nil
        agent-shell-anthropic-authentication
        (agent-shell-anthropic-make-authentication :login t))
  :bind
  (:map agent-shell-mode-map
        ("C-c C-k" . agent-shell-interrupt)
   :map agent-shell-diff-mode-map
        ("C-c C-c" . agent-shell-diff-accept-all)))

(use-package gptel
  :after
  evil
  :config
  (setq gptel-default-mode 'org-mode
        gptel-model 'qwen3-coder:30b
        gptel-backend (gptel-make-ollama "Ollama"
                        :host "localhost:11434"
                        :models '(qwen3-coder:30b)
                        :stream t))
  :bind
  (:map global-map
        ("C-c g" . gptel-send)))
;;; ai.el ends here
