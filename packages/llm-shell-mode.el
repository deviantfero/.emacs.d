;;; llm-shell-mode.el --- Open vterm LLM shell sessions -*- lexical-binding: t; -*-

;; Author: deviantfero
;; Version: 0.4.0
;; Keywords: projectile, vterm, claude, pi

;;; Commentary:

;; Opens dedicated vterm buffers running LLM CLI tools, optionally
;; rooted at the current projectile project directory.

;;; Code:

(require 'vterm)
(require 'projectile)

(defvar llm-shell-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-z") #'ignore)
    map))

(define-minor-mode llm-shell-mode
  "Minor mode marking a buffer as an LLM shell session."
  :lighter " LLM"
  :keymap llm-shell-mode-map)

(defgroup llm-shell nil
  "Vterm LLM shell sessions."
  :group 'tools)

(defcustom llm-shell-tools
  '((claude . "claude")
    (pi     . "pi"))
  "Alist mapping tool symbols to their CLI commands."
  :type '(alist :key-type symbol :value-type string)
  :group 'llm-shell)

(defcustom llm-shell-display-other-window t
  "When non-nil, open the LLM shell in another window instead of the current one."
  :type 'boolean
  :group 'llm-shell)

(defun llm-shell--unique-name (base)
  "Return BASE if no live buffer has that name, otherwise BASE<N> for the next free N."
  (if (not (get-buffer base))
      base
    (let ((n 2))
      (while (get-buffer (format "%s<%d>" base n))
        (setq n (1+ n)))
      (format "%s<%d>" base n))))

(defun llm-shell--open (tool command dir buf-name)
  "Open a vterm buffer named BUF-NAME running COMMAND as TOOL rooted at DIR."
  (let* ((unique-name (llm-shell--unique-name buf-name))
         (buf (let ((default-directory dir)
                    (vterm-shell command))
                (save-window-excursion
                  (vterm unique-name)
                  (setq-local vterm-buffer-name-string nil)
                  (llm-shell-mode 1)
                  (evil-emacs-state)
                  (current-buffer)))))
    (if llm-shell-display-other-window
        (switch-to-buffer-other-window buf)
      (switch-to-buffer buf))))

;;;###autoload
(defun llm-shell (tool)
  "Open a vterm LLM shell session for TOOL rooted at the current directory.
TOOL is a symbol from `llm-shell-tools', e.g. \\='claude or \\='pi.
When called interactively, prompts for the tool."
  (interactive
   (list (intern (completing-read "Tool: "
                                  (mapcar #'car llm-shell-tools)
                                  nil t))))
  (let ((command (alist-get tool llm-shell-tools))
        (dir (expand-file-name default-directory)))
    (unless command
      (user-error "Unknown LLM tool: %s" tool))
    (llm-shell--open (symbol-name tool)
                     command
                     dir
                     (format "*%s: %s*" tool (abbreviate-file-name dir)))))

(defun projectile-llm-shell--open (tool command)
  "Open a vterm LLM shell for TOOL and COMMAND rooted at the current project root."
  (let* ((root (or (projectile-project-p)
                   (projectile-completing-read "Switch to project: " projectile-known-projects)))
         (root (expand-file-name root))
         (project-name (file-name-nondirectory (directory-file-name root))))
    (llm-shell--open tool
                     command
                     root
                     (format "*%s: %s*" tool project-name))))

;;;###autoload
(defun projectile-llm-shell (tool)
  "Open a vterm LLM shell session for TOOL in the current projectile project.
TOOL is a symbol from `llm-shell-tools', e.g. \\='claude or \\='pi.
When called interactively, prompts for the tool."
  (interactive
   (list (intern (completing-read "Tool: "
                                  (mapcar #'car llm-shell-tools)
                                  nil t))))
  (let ((command (alist-get tool llm-shell-tools)))
    (unless command
      (user-error "Unknown LLM tool: %s" tool))
    (projectile-llm-shell--open (symbol-name tool) command)))

(provide 'llm-shell-mode)

;;; llm-shell-mode.el ends here
