;;; package -- deviantfero's ivy.el -*- lexical-binding: t; -*-
;;; Commentary:
;;; File to configure ivy related packages
;;; features
;;; Code:

(defun counsel-vterm--buffers (pred)
  "Return names of vterm buffers matching PRED."
  (mapcar #'buffer-name
          (cl-remove-if-not
           (lambda (buf)
             (and (with-current-buffer buf (eq major-mode 'vterm-mode))
                  (funcall pred (buffer-name buf))))
           (buffer-list))))

(defun counsel-vterm-sources (str pred _)
  "Provides vterm buffers STR and PRED used by ivy."
  (counsel-vterm--buffers
   (lambda (name)
     (string-match-p "^\\(\\*vterm\\|vterm:\\)" name))))

(defun counsel-vterm ()
  "Switch buffer to a terminal buffer."
  (interactive)
  (ivy-read "Switch to Buffer: "
            #'counsel-vterm-sources
            :action 'switch-to-buffer))

(defun llm-shell-sources (_str _pred _)
  "Provides `llm-shell-mode' buffer names used by ivy."
  (mapcar #'buffer-name
          (cl-remove-if-not
           (lambda (buf)
             (and (boundp 'llm-shell-mode)
                  (buffer-local-value 'llm-shell-mode buf)))
           (buffer-list))))

(defun agent-shell-sources (_str _pred _)
  "Provides `agent-shell-mode' buffer names used by ivy."
  (mapcar #'buffer-name
          (cl-remove-if-not
           (lambda (buf)
             (provided-mode-derived-p
              (buffer-local-value 'major-mode buf)
              'agent-shell-mode))
           (buffer-list))))

(defun counsel-llm ()
  "Switch buffer to an LLM shell or agent-shell session buffer."
  (interactive)
  (ivy-read "Switch to LLM session: "
            (lambda (str pred _)
              (append (llm-shell-sources str pred nil)
                      (agent-shell-sources str pred nil)))
            :action 'switch-to-buffer))

(use-package ivy
  :config
  (setq ivy-use-virtual-buffers t)
  (setq enable-recursive-minibuffers t)
  :init
  (ivy-mode 1))

(use-package counsel
  :after evil
  :config (counsel-mode 1)
  :bind
  (:map evil-normal-state-map
        ("C-f" . counsel-find-file))
  (:map global-map
        ("M-x" . counsel-M-x)
        ("C-f" . counsel-find-file)
        ("C-x C-f" . counsel-find-file)
        ("C-x t" . counsel-vterm)
        ("C-x l" . counsel-llm)
        ("C-g" . counsel-projectile-find-file)
        ("C-x /" . counsel-projectile-rg)
        ("C-x B" . ivy-switch-buffer-other-window)))

(use-package counsel-projectile
  :after ivy)

(use-package counsel-edit-mode
  :after ivy counsel-projectile
  :config
  (counsel-edit-mode-setup-ivy))

(use-package ivy-rich
  :after ivy counsel-projectile
  :custom
  (ivy-rich-mode 1)
  (ivy-virtual-abbreviate 'full
                          ivy-rich-switch-buffer-align-virtual-buffer t
                          ivy-rich-path-style 'abbrev))

;; (global-set-key (kbd "<f1> f") 'counsel-describe-function)
;; (global-set-key (kbd "<f1> v") 'counsel-describe-variable)
;; (global-set-key (kbd "<f1> o") 'counsel-describe-symbol)
;; (global-set-key (kbd "<f1> l") 'counsel-find-library)
;; (global-set-key (kbd "<f2> i") 'counsel-info-lookup-symbol)
;; (global-set-key (kbd "<f2> u") 'counsel-unicode-char)
;; (global-set-key (kbd "C-c g") 'counsel-git)
;; (global-set-key (kbd "C-c j") 'counsel-git-grep)
;; (global-set-key (kbd "C-c k") 'counsel-ag)
;; (global-set-key (kbd "C-x l") 'counsel-locate)
;; (global-set-key (kbd "C-S-o") 'counsel-rhythmbox))

;;; ivy.el ends here
