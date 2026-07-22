;; -*- lexical-binding: nil; -*-

(use-package emacs-opencode
  :ensure (:host github :repo "jdormit/emacs-opencode" :branch "master")
  :custom
  (opencode-ready-timeout 15))

(use-package minuet
  :ensure (:host github :repo "milanglacier/minuet-ai.el" :branch "main")
  :general
  (minuet-active-mode-map
   "M-RET" #'minuet-accept-suggestion
   "M-p" #'minuet-next-suggestion
   "M-n" #'minuet-previous-suggestion
   "M-q" #'minuet-dismiss-suggestion)
  :custom
  (minuet-default-prompt
   (string-join
    '("You are an AI code completion engine. "
      "Provide contextually appropriate completions: "
      "- Code completions in code context"
      "- Comment/documentation text in comments"
      "- String content in string literals"
      "- Prose in markdown/documentation files"
      "- AND NOTHING ELSE"
      "Input markers:"
      "- `<contextAfterCursor>`: Context after cursor"
      "- `<cursorPosition>`: Current cursor location"
      "- `<contextBeforeCursor>`: Context before cursor"
      "Note that the user input will be provided in **reverse** order: first the context after cursor, followed by the context before cursor.")
    "\n"))
  :init
  (evil-ex-define-cmd "mi" #'minuet-auto-suggestion-mode))

(provide 'config-llm)
