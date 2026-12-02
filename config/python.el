;;; package -- deviantfero's python.el -*- lexical-binding: t; -*-
;;; Commentary:
;;; File to configure Python related packages
;;; features
;;; Code:

;;; Python
(use-package pyvenv)

(use-package pyvenv-auto
  :hook (python-mode . pyvenv-auto-run))

(use-package python-mode
  :hook
  (python-mode . lsp)
  (python-mode . tree-sitter-hl-mode)
  :config
  (outline-minor-mode 0))

;;; python.el ends here
