;;; llm-shell-mode.el --- Open vterm LLM shell sessions for projectile projects -*- lexical-binding: t; -*-

;; Author: deviantfero
;; Version: 0.3.0
;; Keywords: projectile, vterm, claude, pi

;;; Commentary:

;; Opens dedicated vterm buffers running LLM CLI tools rooted at the
;; current projectile project directory.

;;; Code:

(require 'vterm)
(require 'projectile)

(defgroup projectile-llm-shell nil
  "Vterm LLM shell sessions for projectile projects."
  :group 'projectile)

(defcustom projectile-llm-shell-tools
  '((claude . "claude")
    (pi     . "pi"))
  "Alist mapping tool symbols to their CLI commands."
  :type '(alist :key-type symbol :value-type string)
  :group 'projectile-llm-shell)

(defcustom projectile-llm-shell-display-other-window t
  "When non-nil, open the LLM shell in another window instead of the current one."
  :type 'boolean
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
         (buf-name (projectile-llm-shell--unique-name base-name))
         (buf (let ((default-directory root)
                    (vterm-shell command))
                (save-window-excursion
                  (vterm buf-name)
                  (setq-local vterm-buffer-name-string nil)
                  (llm-shell-mode 1)
                  (evil-emacs-state)
                  (current-buffer)))))
    (if projectile-llm-shell-display-other-window
        (switch-to-buffer-other-window buf)
      (switch-to-buffer buf))))

;;;###autoload
(defun projectile-llm-shell (tool)
  "Open a vterm LLM shell session for TOOL in the current projectile project.
TOOL is a symbol from `projectile-llm-shell-tools', e.g. \\='claude or \\='pi.
When called interactively, prompts for the tool."
  (interactive
   (list (intern (completing-read "Tool: "
                                  (mapcar #'car projectile-llm-shell-tools)
                                  nil t))))
  (let ((command (alist-get tool projectile-llm-shell-tools)))
    (unless command
      (user-error "Unknown LLM tool: %s" tool))
    (projectile-llm-shell--open (symbol-name tool) command)))

(provide 'llm-shell-mode)

;;; llm-shell-mode.el ends here
