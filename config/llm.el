;;; package -- deviantfero's ai.el -*- lexical-binding: t; -*-
;;; Commentary:
;;; File to configure lsp related packages without a specific language
;;; Code:

(use-package llm-shell-mode
  :load-path "~/.emacs.d/packages"
  :commands (projectile-llm-shell-claude projectile-llm-shell-pi))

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
