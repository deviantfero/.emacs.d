;;; llm-shell-mode.el --- Open vterm LLM shell sessions for projectile projects -*- lexical-binding: t; -*-

;; Author: deviantfero
;; Version: 0.1.0
;; Keywords: projectile, vterm, claude, pi

;;; Commentary:

;; Opens dedicated vterm buffers running claude-code or pi sessions
;; rooted at the current projectile project directory.

;;; Code:

(require 'vterm)
(require 'projectile)

(defgroup projectile-llm-shell nil
  "Vterm LLM shell sessions for projectile projects."
  :group 'projectile)

(defcustom projectile-llm-shell-claude-command "claude"
  "Command to launch a Claude Code session."
  :type 'string
  :group 'projectile-llm-shell)

(defcustom projectile-llm-shell-pi-command "pi"
  "Command to launch a pi session."
  :type 'string
  :group 'projectile-llm-shell)

(defun projectile-llm-shell--unique-name (base)
  "Return BASE if no live buffer has that name, otherwise BASE<N> for the next free N."
  (if (not (get-buffer base))
      base
    (let ((n 2))
      (while (get-buffer (format "%s<%d>" base n))
        (setq n (1+ n)))
      (format "%s<%d>" base n))))

(define-minor-mode llm-shell-mode
  "Minor mode marking a buffer as an LLM shell session."
  :lighter " LLM"
  :keymap nil)

(defun projectile-llm-shell--open (tool command)
  "Open a vterm buffer running COMMAND as the process for TOOL in the current project root."
  (let* ((root (or (projectile-project-p)
                   (projectile-completing-read "Switch to project: " projectile-known-projects)))
         (root (expand-file-name root))
         (project-name (file-name-nondirectory (directory-file-name root)))
         (base-name (format "*%s: %s*" tool project-name))
         (buf-name (projectile-llm-shell--unique-name base-name)))
    (let ((default-directory root)
          (vterm-shell command))
      (vterm buf-name)
      (setq-local vterm-buffer-name-string nil)
      (llm-shell-mode 1)
      (evil-emacs-state))))

;;;###autoload
(defun projectile-llm-shell-claude ()
  "Open a Claude Code vterm session for the current projectile project."
  (interactive)
  (projectile-llm-shell--open "claude" projectile-llm-shell-claude-command))

;;;###autoload
(defun projectile-llm-shell-pi ()
  "Open a pi vterm session for the current projectile project."
  (interactive)
  (projectile-llm-shell--open "pi" projectile-llm-shell-pi-command))

(provide 'llm-shell-mode)

;;; llm-shell-mode.el ends here
