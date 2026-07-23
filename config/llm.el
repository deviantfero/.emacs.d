;;; package -- deviantfero's ai.el -*- lexical-binding: t; -*-
;;; Commentary:
;;; File to configure lsp related packages without a specific language
;;; Code:

(use-package projectile-llm-sessions
  :load-path "~/.emacs.d/packages"
  :commands (projectile-llm-sessions-claude projectile-llm-sessions-pi))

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
