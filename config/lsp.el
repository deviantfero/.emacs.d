;;; package -- deviantfero's lsp.el -*- lexical-binding: t; -*-
;;; Commentary:
;;; File to configure lsp related packages without a specific language
;;; Code:

(use-package lsp-mode
  :commands lsp
  :config
  (setq lsp-headerline-breadcrumb-enable nil)
  ;; pylsp is used for navigation only; ruff is the sole linter.
  (setq lsp-pylsp-plugins-flake8-enabled nil
        lsp-pylsp-plugins-pycodestyle-enabled nil
        lsp-pylsp-plugins-pyflakes-enabled nil
        lsp-pylsp-plugins-pydocstyle-enabled nil
        lsp-pylsp-plugins-mccabe-enabled nil
        lsp-pylsp-plugins-pylint-enabled nil
        lsp-pylsp-plugins-autopep8-enabled nil
        lsp-pylsp-plugins-yapf-enabled nil)
  (add-to-list 'lsp-disabled-clients '(python-mode . ty-ls)))

(use-package lsp-ui
  :hook
  (lsp-mode . lsp-ui-mode)
  :config
  (setq lsp-ui-doc-enable nil)
  (setq lsp-ui-sideline-enable nil))

(use-package dap-mode
  :after lsp-mode
  :hook
  (lsp-diagnostics-mode . (lambda () (setq-default lsp-diagnostics-attributes nil)))
  :config (dap-auto-configure-mode))

;;; lsp.el ends here
