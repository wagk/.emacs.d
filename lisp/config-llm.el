;; -*- lexical-binding: nil; -*-

(use-package emacs-opencode
  :ensure (:host github :repo "jdormit/emacs-opencode" :branch "master")
  :custom
  (opencode-ready-timeout 15))

(provide 'config-llm)
