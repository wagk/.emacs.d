;; -*- lexical-binding: nil; -*-

(defvar evil-ex-bang)

(use-package gptel
  :after (general evil config-evil-helpers)
  :custom
  ;; prompts are under `gptel-directives'
  ;; (gptel-model "gpt-4-1106-preview")
  (gptel-display-buffer-action '(display-buffer-same-window))
  (gptel-confirm-tool-calls t)
  (gptel-prompt-prefix-alist
   '((markdown-mode . "# ") (org-mode . "* ") (text-mode . "# ")))
  (gptel-use-context 'user)
  :general
  (gptel-mode-map
   :keymaps 'gptel-mode-map
   "C-c C-c" #'(lambda () (interactive)
                 (goto-char (point-max))
                 (gptel-send)))
  (gptel-mode-map
   :states 'insert
   "RET" #'gptel-send)
  (gptel-mode-map
   :states 'normal
   "q" #'quit-window)
  :hook
  (gptel-mode-hook . visual-line-mode)
  ;; (gptel-mode-hook . (lambda ()
  ;;                      (require 'visual-fill-column)
  ;;                      (visual-line-fill-column-mode 1)))
  :init
  (--evil-define-splits "us" 'gptel)
  (--evil-define-splits "uu" #'gptel-menu) ;; trial
  (evil-ex-define-cmd "ud" #'gptel-context-remove-all)
  (evil-ex-define-cmd "ua" #'gptel-add)
  (evil-ex-define-cmd "uf" #'gptel-add-file)
  :config
  (setq gptel-expert-commands t)
  (defun --update-gptel-position (start end)
    (goto-char start)
    (forward-line -2)
    (recenter 0)
    (end-of-line))
  (add-to-list 'gptel-post-response-functions #'--update-gptel-position))

;; :config
;; (define-advice gptel (:filter-args (args) --lint-dynamic-buffer-name)
;;   "Refer to `gptel' for argument list."
;;   (require 's)
;;   (pcase-let ((`(,name ,a ,b ,c) args))
;;     (unless (s-contains-p (format "<")))
;;     (setq name (format "*<%s>%s*" gptel-model name))
;;     (list name a b c))))

(use-package ob-gptel
  :ensure (:host github :repo "jwiegley/ob-gptel" :branch "main")
  :after (org gptel)
  :hook
  (org-mode-hook . (lambda ()
                     (add-hook 'completion-at-point-functions 'ob-gptel-capf nil t))))

(use-package gptel-autocomplete
  :ensure (:host github :repo "JDNdeveloper/gptel-autocomplete" :branch "main")
  :after gptel
  :commands (gptel-complete
             gptel-accept-completion))

(use-package gptel-watch
  :after gptel
  :ensure (:host github :repo "ISouthRain/gptel-watch" :branch "master")
  :custom
  (gptel-watch-trigger-patterns '("use llm" "use ai"))
  :config
  (gptel-watch-global-mode))

(use-package gptel-context
  :ensure nil
  :no-require t
  :after (gptel config-theme)
  :defer t
  :custom-face
  (gptel-context-deletion-face
   ((default . (:foreground unspecified
                :underline unspecified))))
  (gptel-context-highlight-face
   ((default . (:foreground unspecified
                :underline unspecified)))))

(use-package gptel-rewrite
  :ensure nil
  :no-require t
  :after (gptel config-theme evil-ex)
  :defer t
  :commands gptel-rewrite
  :init
  (evil-ex-define-cmd "ur" #'gptel-rewrite)
  :custom
  (gptel-rewrite-default-action 'accept)
  :custom-face
  (gptel-rewrite-highlight-face
   ((default . (:foreground ,sol-yellow))
    (((type tty)) . (:foreground ,sol-termcol-yellow)))))

(use-package gptel-quick
  :after (evil gptel)
  :ensure (:host github :repo "karthink/gptel-quick" :branch "master")
  :custom
  (gptel-quick-display nil)
  (gptel-quick-word-count 23)
  :commands gptel-quick
  :init
  (evil-ex-define-cmd "uq" #'gptel-quick))

;; (use-package aidermacs
;;   :ensure (:host github :repo "MatthewZMD/aidermacs" :branch "main")
;;   :commands (aidermacs-transient-menu aidermacs-run)
;;   :after config-evil
;;   :custom
;;   (aidermacs-program "aider") ;; default seems to be `aider-ce'?
;;   (aidermacs-default-chat-mode 'ask)
;;   :init
;;   (evil-ex-define-cmd "ui" #'aidermacs-transient-menu))
;; ;; (evil-ex-define-cmd "aider" #'aidermacs-transient-menu))

;; (use-package claude-code
;;   :after config-evil-helpers
;;   :ensure (:host github :repo "stevemolitor/claude-code.el" :branch "main")
;;   :custom
;;   (claude-code-terminal-backend 'ghostel)
;;   ;; (claude-code-terminal-backend 'vterm) ;; claude buffers can get verrrrry big
;;   (claude-code-toggle-auto-select nil)
;;   (claude-code-optimize-window-resize nil)
;;   (claude-code-display-window-fn
;;    ;; note this expects something `windowp' to be returned
;;    #'(lambda (buffer) (get-buffer-window
;;                        (switch-to-buffer buffer '((display-buffer-same-window))))))
;;   :init
;;   (defcustom claude-code-send-display-buffer nil
;;     "When non-nil, display the Claude buffer after sending commands."
;;     :type 'boolean
;;     :group 'claude-code)

;;   (define-advice claude-code-switch-to-buffer (:override (&optional arg) --replace-pop-to-buffer)
;;     "`claude-code-switch-to-buffer' hardcodes `pop-to-buffer', which we very much do not want."
;;     (interactive "P")
;;     (if arg
;;         ;; With prefix arg, show all Claude instances
;;         (claude-code--switch-to-all-instances-helper)
;;       ;; Without prefix arg, use normal behavior
;;       (if-let ((claude-code-buffer (claude-code--get-or-prompt-for-buffer)))
;;           (funcall claude-code-display-window-fn claude-code-buffer)
;;         (claude-code--show-not-running-message))))

;;   (define-advice claude-code--do-send-command (:around (orig-fn cmd) suppress-display)
;;     "Suppress `display-buffer' unless `claude-code-send-display-buffer' is non-nil."
;;     (if claude-code-send-display-buffer
;;         (funcall orig-fn cmd)
;;       (cl-letf (((symbol-function 'display-buffer) #'ignore))
;;         (funcall orig-fn cmd))))

;;   (define-advice claude-code--do-send-command (:before (cmd) auto-start)
;;     "Auto-start a Claude Code session if none exists for the current project."
;;     (unless (claude-code--get-or-prompt-for-buffer)
;;       (save-window-excursion
;;         (claude-code))
;;       (sit-for 2)))

;;   (defvar --claude-code-context-window 10)

;;   (evil-define-command --claude-code-send-command (prompt)
;;     "Send PROMPT to Claude with file/line context always appended.
;; If PROMPT is omitted, read it from the minibuffer."
;;     (interactive "<a>")
;;     (let* ((cmd (if (and prompt (not (string-empty-p prompt)))
;;                     prompt
;;                   (read-string "Claude command: " nil 'claude-code-command-history)))
;;            (ref
;;             ;; depending on whether there is a region, or whether
;;             ;; there is a file claude can read from, determine how to pass context to claude
;;             (pcase-exhaustive (list (and (use-region-p) t) (and buffer-file-name t))
;;               (`(t t)     (claude-code--format-file-reference
;;                            nil
;;                            (line-number-at-pos (region-beginning) t)
;;                            (line-number-at-pos (region-end) t)))
;;               (`(t nil)   (format "```\n%s\n```"
;;                                   (buffer-substring-no-properties
;;                                    (region-beginning) (region-end))))
;;               (`(nil t)   (claude-code--format-file-reference))
;;               ;; nothing claude can read, so send the surrounding lines
;;               (`(nil nil) (format "```\n%s\n```"
;;                                   (buffer-substring-no-properties
;;                                    (save-excursion (forward-line (- --claude-code-context-window))
;;                                                    (line-beginning-position))
;;                                    (save-excursion (forward-line --claude-code-context-window)
;;                                                    (line-end-position)))))))
;;            (text (if ref (format "%s\n%s" cmd ref) cmd)))
;;       (claude-code--do-send-command text)))

;;   (defun --claude-code-explain-thing-at-point (&optional arg)
;;     (interactive)
;;     (let ((question (read-string "Optional additional prompt: " nil 'claude-code-command-history)))
;;       (--claude-code-send-command (concat "Help me understand this please. " question))))

;;   (defun --claude-code-fix-error-at-point ()
;;     "Ask Claude whether the code at point is broken, including any
;; flymake/flycheck diagnostics on the region or current line."
;;     (interactive)
;;     (let* ((beg (if (use-region-p) (region-beginning) (line-beginning-position)))
;;            (end (if (use-region-p) (region-end) (line-end-position)))
;;            (errors
;;             (append
;;              (when (bound-and-true-p flymake-mode)
;;                (mapcar (lambda (d) (string-trim (flymake-diagnostic-text d)))
;;                        (flymake-diagnostics beg end)))
;;              (when (bound-and-true-p flycheck-mode)
;;                (mapcar #'flycheck-error-message (flycheck-overlay-errors-in beg end)))))
;;            (prompt "This looks broken."))
;;       (--claude-code-send-command
;;        (if errors
;;            (format "%s\nDiagnostics:\n%s" prompt (string-join errors "\n"))
;;          prompt))))

;;   (evil-ex-define-cmd "c1"       #'claude-code-send-1)
;;   (evil-ex-define-cmd "c2"       #'claude-code-send-2)
;;   (evil-ex-define-cmd "c3"       #'claude-code-send-3)
;;   (evil-ex-define-cmd "ccc"      #'claude-code-send-command)
;;   (evil-ex-define-cmd "cc"       #'--claude-code-send-command)
;;   (evil-ex-define-cmd "cq"       #'--claude-code-fix-error-at-point)
;;   (evil-ex-define-cmd "cx"       #'--claude-code-explain-thing-at-point)
;;   (evil-ex-define-cmd "claude"   #'claude-code-transient)
;;   (evil-ex-define-cmd "cl"       #'(lambda () (interactive) (claude-code--do-send-command "/clear")))
;;   (evil-ex-define-cmd "ccr"      #'(lambda () (interactive)
;;                                      (let* ((has-region (use-region-p))
;;                                             (beg (if has-region (region-beginning) (line-beginning-position)))
;;                                             (end (if has-region (region-end) (line-end-position)))
;;                                             (file (buffer-file-name))
;;                                             (prompt (read-string "Instructions for Claude: "))
;;                                             (ref (if file
;;                                                      (format "@%s:%d-%d"
;;                                                              file
;;                                                              (line-number-at-pos beg)
;;                                                              (line-number-at-pos end))
;;                                                    (buffer-substring-no-properties beg end)))
;;                                             (text (format "%s\n\n%s" prompt ref)))
;;                                        (claude-code--do-send-command text))))
;;   (evil-ex-define-cmd "ce"       #'claude-code-send-escape)
;;   (evil-ex-define-cmd "clt"      #'claude-code-toggle)
;;   (--evil-define-splits "clc"    #'--claude-code :bang t)
;;   (--evil-define-splits "clb"    #'--claude-code :bang t)
;;   (--evil-define-splits "cb"     "clb")
;;   (evil-ex-define-cmd "ct"       #'claude-code-toggle)

;;   (defun --claude-code ()
;;     "Spins up a claude code instance if there isn't one associated
;; with the project. Switch to it otherwise. Delete the window if
;; already on a claude code buffer.

;; With `evil-ex-bang' (e.g. `:cb!'), always start a fresh instance."
;;     (interactive)
;;     (let* ((dir (or (when (project-current)
;;                       (project-root (project-current)))
;;                     default-directory))
;;            (buffers
;;             (->> (buffer-list)
;;                  (seq-filter
;;                   #'(lambda (buf)
;;                       (and (claude-code--buffer-p buf)
;;                            (file-in-directory-p
;;                             (buffer-local-value 'default-directory buf)
;;                             dir)))))))
;;       (if (and buffers (not evil-ex-bang))
;;           (claude-code-switch-to-buffer)
;;         (claude-code))))

;;   :config
;;   ;; Override the global `(eat-term-scrollback-size nil)' (unlimited)
;;   ;; just for claude-code buffers. Unlimited scrollback in eat can lag
;;   ;; 500k is the README's recommended ceiling.
;;   (add-hook 'claude-code-start-hook
;;             (lambda ()
;;               (when (eq claude-code-terminal-backend 'eat)
;;                 (setq-local eat-term-scrollback-size 500000)))))

;; (use-package monet
;;   :disabled t
;;   :ensure (:host github :repo "stevemolitor/monet" :branch "main")
;;   :after claude-code
;;   :custom
;;   (monet-diff-tool nil) ;; disable diffing; the random popups are very annoying
;;   ;; (monet-diff-tool #'monet-ediff-tool)
;;   ;; (monet-diff-cleanup-tool #'monet-ediff-cleanup-tool)
;;   :hook
;;   (claude-code-process-environment-functions . monet-start-server-function)
;;   :config
;;   (defun --monet-cleanup-session-for-buffer ()
;;     "Stop monet sessions whose originating buffer is being killed."
;;     (let ((dying (current-buffer)))
;;       (maphash
;;        (lambda (key session)
;;          (when (eq (monet--session-originating-buffer session) dying)
;;            (monet-stop-server key)))
;;        monet--sessions)))
;;   (add-hook 'claude-code-start-hook
;;             (lambda ()
;;               (add-hook 'kill-buffer-hook
;;                         #'--monet-cleanup-session-for-buffer nil t))))

;; (use-package claude-code-ide
;;   :if (executable-find "claude")
;;   :after (evil eat)
;;   :ensure (:host github :repo "manzaltu/claude-code-ide.el" :branch "main")
;;   :custom
;;   (claude-code-ide-terminal-backend 'eat)
;;   :init
;;   (evil-ex-define-cmd "cl[aude]" #'claude-code-ide-menu)
;;   (evil-ex-define-cmd "cc" #'claude-code-ide-send-prompt)
;;   (evil-ex-define-cmd "ce" #'claude-code-ide-send-escape)
;;   :config
;;   (claude-code-ide-emacs-tools-setup))

;; (use-package emacs-opencode
;;   :ensure (:host github :repo "jdormit/emacs-opencode" :branch "master")
;;   :after evil
;;   :hook
;;   (opencode-session-mode-hook . visual-line-mode)
;;   :custom
;;   (opencode-session-show-reasoning nil)
;;   (opencode-ready-timeout 15)
;;   :config
;;   (evil-ex-define-cmd "o[pencode]" #'opencode)
;;   (evil-ex-define-cmd "oc" #'opencode-ask-contextual))

(use-package minuet
  :after evil
  :ensure (:host github :repo "milanglacier/minuet-ai.el" :branch "main")
  :general
  (minuet-active-mode-map
   "M-RET" #'minuet-accept-suggestion
   "M-p" #'minuet-next-suggestion
   "M-n" #'minuet-previous-suggestion
   "M-q" #'minuet-dismiss-suggestion)
  :custom
  (minuet-n-completions 1)
  (minuet-default-prompt
   (string-join
    '("You are an AI code completion engine. "
      "Provide contextually appropriate completions: "
      "- Code completions in code context"
      "- Comment/documentation text in comments"
      "- String content in string literals"
      "- Prose in markdown/documentation files"
      "- AND NOTHING ELSE"
      "  - No commentary"
      "  - No questions"
      "  - only completions"
      "Input markers:"
      "- `<contextAfterCursor>`: Context after cursor"
      "- `<cursorPosition>`: Current cursor location"
      "- `<contextBeforeCursor>`: Context before cursor"
      "Note that the user input will be provided in **reverse** order: first the context after cursor, followed by the context before cursor.")
    "\n"))
  (minuet-default-guidelines
   (string-join
    '("Guidelines:"
      "- Offer completions after the `<cursorPosition>` marker."
      "- ALWAYS make sure you maintain the user's existing whitespace and indentation."
      "- Return completions separated by the marker <endCompletion>."
      "- The returned message will be further parsed and processed. NEVER include additional comments or markdown code block fences. Return the result directly."
      ;; "- Keep each completion option concise, limiting it to a single line or a few lines."
      "- Create entirely new code completion that DO NOT REPEAT OR COPY any user's existing code around <cursorPosition>."
      "- Ensure all parentheses are matched accounting for surrounding context."
      "- Completions must be simple and straightforward.")
    "\n"))
  :init
  (evil-ex-define-cmd "mi" #'minuet-auto-suggestion-mode))
;; :hook
;; (prog-mode-hook . minuet-auto-suggestion-mode))

(use-package agent-shell
  :after (config-evil-helpers evil evil-collection)
  :functions evil-ex-define-cmd
  :custom
  (agent-shell-preferred-agent-config 'claude-code)
  (agent-shell-session-restore-verbosity 'full)
  (agent-shell-buffer-name-format 'kebab-case)
  (agent-shell-show-cost-indicator t)
  (agent-shell-show-session-id t)
  (agent-shell-system-prompt "Use Emacsclient; You are an agent operating inside the user's Emacs editor.")
  (agent-shell-confirm-interrupt nil)
  (agent-shell-header-style 'text)
  ;; we're advising it show whatever we want.
  (agent-shell-show-welcome-message t)
  ;; caveman's hook starts SDK sessions (CLAUDE_CODE_ENTRYPOINT=sdk-*) in
  ;; manual mode unless this is set.
  (agent-shell-anthropic-claude-environment
   (list "CAVEMAN_DEFAULT_MODE=caveman"))
  (agent-shell-dot-subdir-function #'--agent-shell-dot-subdir)
  (agent-shell-chat-label-function #'--agent-shell-chat-label)
  (agent-shell-context-sources '(files
                                 --agent-shell-bufferless-region-context
                                 region
                                 error
                                 --agent-shell-bufferless-line-context
                                 line))
  (agent-shell-show-usage-at-turn-end t)
  (agent-shell-usage-expand-by-default t)
  (agent-shell-thought-process-expand-by-default nil)
  (agent-shell-tool-use-expand-by-default nil)
  (agent-shell-user-message-expand-by-default nil)
  :ensure (:host github :repo "xenodium/agent-shell")
  :general
  (agent-shell-mode-map
   :states 'normal
   "g t" nil
   "g f" #'agent-shell-open-transcript
   ;; Unshadow evil-collection's `agent-shell-interrupt' (moved to C-c C-x)
   ;; so the global binding (link-hint, else evil's `browse-url-at-point')
   ;; applies.
   "g x" nil
   ;; "TAB", not "<tab>": tty frames send C-i, which evil-collection
   ;; binds to `agent-shell-next-item'.
   ;; "TAB" #'--agent-shell-ui-toggle-fragment
   "M-j" #'--agent-shell-next-item
   "M-k" #'--agent-shell-previous-item)
  ;; (agent-shell-mode-map
  ;;  ;; Shadows comint's `comint-get-next-from-history'.
  ;;  "C-c C-x" #'agent-shell-interrupt
  ;;  "C-c C-c" #'evil-collection-agent-shell-submit)
  :init
  (require 'xdg)
  (defun --agent-shell-dot-subdir (subdir)
    "Return $XDG_DATA_HOME/agent-shell/PROJECT/SUBDIR, keeping data out of repos.
Data, not state: SUBDIR may be \"worktrees\", which hold uncommitted work.
PROJECT is the shell's cwd with non-alphanumerics turned into dashes,
as in ~/.claude/projects/.  `file-truename' keeps symlinked paths
\(/apps/home vs /lxhome) from splitting a project."
    (file-name-concat
     (xdg-data-home)
     "agent-shell"
     (replace-regexp-in-string
      "[^[:alnum:]]" "-" (directory-file-name (file-truename (agent-shell-cwd))))
     subdir))
  (defconst --agent-shell-chat-names '((user . "Nascent Paperclip") (agent . "Abominable Intellect"))
    "Chat label text by :role; roles not listed keep agent-shell's text.")
  (defun --agent-shell-chat-label (label)
    "Draw LABEL as `agent-shell-chat-boxed-label' does, named by role.
The \"Me\" text is hardcoded at its call sites, so swap it by role
through `--agent-shell-chat-names'."
    (map-let (:text :role :prompt-start :steered) label
      (agent-shell-chat-boxed-label
       `((:text . ,(alist-get role --agent-shell-chat-names text))
         (:role . ,role)
         (:prompt-start . ,prompt-start)
         (:steered . ,steered)))))
  (defun --agent-shell-close-split (window buffer _event)
    "Delete WINDOW if it still shows BUFFER and is not its frame's last."
    (when (and (window-live-p window)
               (eq (window-buffer window) buffer)
               (eq (window-deletable-p window) t))
      (delete-window window)))
  (defun --agent-shell-here (command)
    "Return COMMAND wrapped to show the shell in the selected window.
`agent-shell--display-buffer' selects any window already showing the
shell, so without this a fresh split is left on the source buffer.
Displays deferred past COMMAND's return (shell not yet ready) escape
the override.

A new shell prompts for its session after COMMAND returns, out of reach
of `--evil-do-in-split''s cleanup; cancelling that prompt kills the
shell, so close the split then too."
    ;; Backquoted: this file is dynamically bound, so no closures.
    (require 'agent-shell)
    `(lambda () (interactive)
       ;; `agent-shell-buffers' is not autoloaded.
       (require 'agent-shell)
       (let ((shells (agent-shell-buffers)))
         (cl-letf (((symbol-function 'agent-shell--display-buffer)
                    #'switch-to-buffer))
           (call-interactively ',command))
         (dolist (shell (seq-difference (agent-shell-buffers) shells))
           (agent-shell-subscribe-to
            :shell-buffer shell
            :event 'session-selection-cancelled
            :on-event (apply-partially #'--agent-shell-close-split
                                       (selected-window)
                                       (window-buffer)))))))
  (defun --agent-shell-bufferless-context (beg end)
    "Return text from BEG to END headed by buffer name and lines, or nil.
Nil if the buffer visits a file, leaving upstream's path link.
Upstream sends a non-file buffer's text bare, so the agent cannot tell
where it came from."
    (unless (buffer-file-name)
      (let* ((first (line-number-at-pos beg t))
             ;; As upstream: a region ending at bol excludes that line.
             (last (save-excursion
                     (goto-char end)
                     (when (and (bolp) (> end beg))
                       (backward-char))
                     (line-number-at-pos nil t)))
             (label (if (= first last)
                        (format "%s:%d" (buffer-name) first)
                      (format "%s:%d-%d" (buffer-name) first last)))
             (text (buffer-substring-no-properties beg end)))
        (if (string-empty-p text)
            label
          (concat label "\n\n" text)))))
  (defun --agent-shell-bufferless-region-context ()
    "`agent-shell-context-sources' entry for the region of a non-file buffer.
See `--agent-shell-bufferless-context'."
    (when-let* (((region-active-p))
                (text (--agent-shell-bufferless-context (region-beginning)
                                                        (region-end))))
      (deactivate-mark)
      text))
  (defun --agent-shell-bufferless-line-context ()
    "`agent-shell-context-sources' entry for the line of a non-file buffer.
See `--agent-shell-bufferless-context'."
    (--agent-shell-bufferless-context (line-beginning-position)
                                      (line-end-position)))
  (defun --agent-shell-send-dwim-insert ()
    "Run `agent-shell-send-dwim', then enter insert state in the shell.
With an ex `!', run `--agent-shell-send-dwim-to' instead.
Sending selects the shell window, so continue typing at the prompt.
Displays deferred until a new shell's session is selected stay in the
shell's initial state."
    (interactive)
    (call-interactively (if (bound-and-true-p evil-ex-bang)
                            #'--agent-shell-send-dwim-to
                          #'agent-shell-send-dwim))
    (when (derived-mode-p 'agent-shell-mode)
      (evil-insert-state)))
  (defun --agent-shell-send-dwim-to ()
    "Like `agent-shell-send-dwim', but prompt for the shell to send to.
Upstream's C-u C-u variant also prompts, but inserts even while the
shell is busy instead of queueing."
    (interactive)
    (require 'agent-shell)
    (let ((shell (agent-shell--read-shell-buffer :prompt "Send to shell: ")))
      (cl-letf (((symbol-function 'agent-shell--shell-buffer)
                 (lambda (&rest _) shell)))
        (agent-shell-send-dwim))))
  (--evil-define-splits "cc" #'--agent-shell-send-dwim-insert
                        :bang t
                        :split (--agent-shell-here #'--agent-shell-send-dwim-insert)
                        :vsplit (--agent-shell-here #'--agent-shell-send-dwim-insert))
  (--evil-define-splits "cb" #'agent-shell
                        :split (--agent-shell-here #'agent-shell)
                        :vsplit (--agent-shell-here #'agent-shell))
  (evil-ex-define-cmd "cl" #'agent-shell-restart)
  :config

  (defun --agent-shell-welcome (_config)
    "\n Once men turned their thinking over to machines in the hope that this
would set them free. But that only permitted other men with machines to
enslave them.\n")

  ;; Every agent's :welcome-function draws its own banner; use ours for all.
  (define-advice agent-shell--start (:filter-args (args) --my-welcome)
    (let ((config (plist-get args :config)))
      (if (map-elt config :welcome-function)
          (plist-put (copy-sequence args) :config
                     (cons (cons :welcome-function #'--agent-shell-welcome)
                           (assq-delete-all :welcome-function (copy-alist config))))
        args)))

  ;; Upstream calls `line-number-at-pos' without ABSOLUTE, so dwim
  ;; context in a narrowed buffer reports lines relative to `point-min'.
  (define-advice agent-shell--context (:around (orig &rest args) widen)
    (save-restriction
      (widen)
      (apply orig args)))

  ;; evil-commentary's minor-mode "g y" (`evil-commentary-yank') outranks
  ;; evil-collection's major-mode "g y" (accept). Diffs are read-only, so
  ;; switch the global mode off in them only.
  (defun --agent-shell-diff-no-commentary ()
    "Turn off `evil-commentary-mode' in this buffer only."
    ;; Not (evil-commentary-mode -1): the mode is global, so that would
    ;; turn it off everywhere. A buffer-local nil hides its keymap here
    ;; only, and skips nothing but the mode's hooks: the mode has no body.
    ;; Its command sets the default value, so later global toggles leave
    ;; this nil in place.
    (setq-local evil-commentary-mode nil))
  (add-hook 'agent-shell-diff-mode-hook #'--agent-shell-diff-no-commentary))

(use-package agent-shell-consult
  :after (config-evil-helpers agent-shell)
  :ensure (:host github :repo "Gleek/agent-shell-consult")
  :init
  (--evil-define-splits "fcb" #'agent-shell-consult)
  (--evil-define-splits "fc" "fcb"))

(use-package ob-agent-shell
  :ensure (:host github :repo "eddof13/ob-agent-shell")
  :after (agent-shell org)
  :config
  (add-to-list 'org-babel-load-languages '(agent-shell . t))
  (org-babel-do-load-languages 'org-babel-load-languages
                               org-babel-load-languages)
  ;; Avoid org fontification error for agent-shell blocks
  (add-to-list 'org-src-lang-modes '("agent-shell" . text)))

(use-package agent-shell-attention
  :after agent-shell
  :ensure (:host github :repo "ultronozm/agent-shell-attention.el")
  :general
  ;; The dashboard starts in normal state (inherited from
  ;; `tabulated-list-mode'), where evil shadows the package's keys.
  ;; "j" stays `evil-next-line', so the ambient directory moves to "J".
  (agent-shell-attention-dashboard-mode-map
   :states 'normal
   "RET" #'agent-shell-attention-dashboard-visit
   "o" #'agent-shell-attention-dashboard-visit-other-window
   "J" #'agent-shell-attention-dashboard-open-ambient-directory
   "D" #'agent-shell-attention-dashboard-kill-session)
  :init
  (--evil-define-splits "cba" #'agent-shell-attention-dashboard)
  :config
  (agent-shell-attention-mode))

;; (use-package agent-recall
;;   :after agent-shell
;;   :ensure (:host github :repo "mrx-xo/agent-recall")
;;   :config
;;   (defun --agent-recall-refresh-extra-dirs (&rest _)
;;     "Point `agent-recall-extra-transcript-dirs' at each project's transcripts.
;; agent-recall expects PROJECT/.agent-shell/transcripts/ and does not
;; recurse into extra dirs, so list every
;; $XDG_DATA_HOME/agent-shell/PROJECT/transcripts/ (see
;; `--agent-shell-dot-subdir') with an explicit :project; without it,
;; agent-recall names them all \"agent-shell\".  PROJECT's dashes are
;; lossy, so :project is the dashed name, not the path."
;;     (let ((root (expand-file-name "agent-shell" (xdg-data-home))))
;;       (setq agent-recall-extra-transcript-dirs
;;             (when (file-directory-p root)
;;               (mapcar (lambda (dir)
;;                         (list :dir (expand-file-name "transcripts" dir)
;;                               :project (file-name-nondirectory dir)))
;;                       (seq-filter
;;                        (lambda (dir)
;;                          (file-directory-p (expand-file-name "transcripts" dir)))
;;                        (directory-files root t "\\`[^.]")))))))
;;   (defun --agent-recall-add-shell-transcript-dir ()
;;     "Create this shell's transcript dir now and re-list project dirs.
;; agent-shell only creates it on first write, after agent-recall may
;; already have looked."
;;     (make-directory (--agent-shell-dot-subdir "transcripts") t)
;;     (--agent-recall-refresh-extra-dirs))
;;   (--agent-recall-refresh-extra-dirs)
;;   (add-hook 'agent-shell-mode-hook #'--agent-recall-add-shell-transcript-dir))

(provide 'config-llm)
