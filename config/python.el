;;; package -- deviantfero's python.el -*- lexical-binding: t; -*-
;;; Commentary:
;;; File to configure Python related packages
;;; features
;;; Code:

;;; Python
(use-package python-mode
  :hook
  ;; activate the venv before lsp starts so servers see the right env
  (python-mode . pyvenv-auto-run)
  (python-mode . lsp)
  (python-mode . tree-sitter-hl-mode)
  :config
  (outline-minor-mode 0))

(use-package pyvenv)

(use-package pyvenv-auto
  :commands pyvenv-auto-run)

;;; python.el ends here
