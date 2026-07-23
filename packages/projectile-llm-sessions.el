;;; projectile-llm-sessions.el --- Open vterm LLM sessions for projectile projects -*- lexical-binding: t; -*-

;; Author: deviantfero
;; Version: 0.1.0
;; Keywords: projectile, vterm, claude, pi

;;; Commentary:

;; Opens dedicated vterm buffers running claude-code or pi sessions
;; rooted at the current projectile project directory.

;;; Code:

(require 'vterm)
(require 'projectile)

(defgroup projectile-llm-sessions nil
  "Vterm LLM sessions for projectile projects."
  :group 'projectile)

(defcustom projectile-llm-sessions-claude-command "claude"
  "Command to launch a Claude Code session."
  :type 'string
  :group 'projectile-llm-sessions)

(defcustom projectile-llm-sessions-pi-command "pi"
  "Command to launch a pi session."
  :type 'string
  :group 'projectile-llm-sessions)

(defun projectile-llm-sessions--unique-name (base)
  "Return BASE if no live buffer has that name, otherwise BASE<N> for the next free N."
  (if (not (get-buffer base))
      base
    (let ((n 2))
      (while (get-buffer (format "%s<%d>" base n))
        (setq n (1+ n)))
      (format "%s<%d>" base n))))

(defun projectile-llm-sessions--open (tool command)
  "Open a vterm buffer running COMMAND as the process for TOOL in the current project root."
  (let* ((root (projectile-project-root))
         (project-name (projectile-project-name))
         (base-name (format "*%s: %s*" tool project-name))
         (buf-name (projectile-llm-sessions--unique-name base-name)))
    (let ((default-directory root)
          (vterm-shell command))
      (vterm buf-name)
      (setq-local vterm-buffer-name-string nil)
      (evil-emacs-state))))


;;;###autoload
(defun projectile-llm-sessions-claude ()
  "Open a Claude Code vterm session for the current projectile project."
  (interactive)
  (projectile-llm-sessions--open "claude" projectile-llm-sessions-claude-command))

;;;###autoload
(defun projectile-llm-sessions-pi ()
  "Open a pi vterm session for the current projectile project."
  (interactive)
  (projectile-llm-sessions--open "pi" projectile-llm-sessions-pi-command))

(provide 'projectile-llm-sessions)

;;; projectile-llm-sessions.el ends here
