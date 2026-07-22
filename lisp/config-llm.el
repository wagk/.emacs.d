;; -*- lexical-binding: nil; -*-

(use-package emacs-opencode
  :ensure (:host github :repo "jdormit/emacs-opencode" :branch "master")
  :custom
  (opencode-ready-timeout 15))

(use-package minuet
  :ensure (:host github :repo "milanglacier/minuet-ai.el" :branch "main"))

(provide 'config-llm)
