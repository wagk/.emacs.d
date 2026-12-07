;; -*- lexical-binding: nil; -*-

(require 'use-package)
(require 'config-helpers)
(require 'config-project) ;; jira stuff
(eval-when-compile (when (locate-library "transient")
                     (let ((after-load-alist nil)
                           (after-load-functions nil))
                       (require 'transient))))
(eval-when-compile (when (locate-library "evil")
                     (let ((after-load-alist nil)
                           (after-load-functions nil))
                       (require 'evil)))) ;; evil-define-command, etc.

(declare-function --evil-async-jj-command "config-git")

(eval-when-compile (require 'general nil t)) ;; `general-define-key' macro

;; Runtime-only references for native-compile cleanliness.
(declare-function evil-collection-with-editor-setup "evil-collection-with-editor")
(declare-function markdown-mode "markdown-mode")

(declare-function --evil-async-jj-command "config-git")

(eval-when-compile (require 'general nil t)) ;; `general-define-key' macro

;; Runtime-only references for native-compile cleanliness.
(declare-function evil-collection-with-editor-setup "evil-collection-with-editor")
(declare-function markdown-mode "markdown-mode")

(use-package with-editor
  :demand t
  :ensure (:host github :repo "magit/with-editor" :branch "main")
  :hook
  (vterm-mode-hook . with-editor-export-editor)
  (term-mode-hook . with-editor-export-editor)
  (shell-mode-hook . with-editor-export-editor)
  (eshell-mode-hook . with-editor-export-editor)
  :config
  (with-eval-after-load 'evil-collection-with-editor
    (evil-collection-with-editor-setup))
  (add-to-list 'with-editor-server-window-alist
               '("\\.jjdescription\\'" . switch-to-buffer)))

;; (with-editor-post-finish-hook . delete-window))

;; Managed as a transient/magit-section dependency by elpaca; re-declaring it
;; here causes a double-enqueue crash in daemon mode (elpaca bug: warn return
;; value used as struct).
;; (use-package cond-let
;;   :ensure (:host github :repo "tarsius/cond-let" :branch "main"))

;; If magit complains about not finding the config on windows, it's
;; because of [this issue], the easiest solution is to make a link.
;;
;; `mklink %APPDATA%\.gitconfig %USERPROFILE%\.gitconfig`
;;
;; [this issue]: https://github.com/magit/magit/issues/1497
(use-package magit
  :ensure (:host github :repo "magit/magit" :branch "main")
  :after (with-editor cond-let evil config-theme)
  :demand t
  :custom
  (magit-prefer-remote-upstream t)
  (magit-log-auto-more t)
  (magit-log-show-refname-after-summary t)
  (magit-show-long-lines-warning nil)
  (magit-commit-ask-to-stage 'stage)
  :custom-face
  (magit-keyword ((default . (:foreground ,sol-cyan))))
  (magit-keyword-squash ((default . (:bold t
                                     :foreground ,sol-green))
                         (((type tty)) . (:bold nil))))
  (magit-header-line ((default . (:underline t
                                  :inherit magit-section-heading))
                      (((type tty)) . (:underline nil))))
  (magit-keyword-squash ((default . (:bold t
                                     :foreground ,sol-green))
                         (((type tty)) . (:bold nil))))
  (magit-head ((default . (:bold t
                           :foreground ,sol-magenta))
               (((type tty)) . (:bold nil))))
  (magit-branch-remote-head ((default . (:box nil
                                         :inverse-video t
                                         :inherit magit-branch-remote))))
  (magit-branch-current ((default . (:box nil
                                     :inverse-video t
                                     :inherit magit-branch-local))))
  (magit-branch-local ((default . (:bold t
                                   :foreground ,sol-blue))
                       (((type tty)) . (:bold nil))))
  (magit-branch-remote ((default . (:bold t
                                    :foreground ,sol-green))
                        (((type tty)) . (:bold nil))))
  (magit-tag ((default . (:bold t
                          :foreground ,sol-violet))
              (((type tty)) . (:bold nil))))
  (magit-dimmed ((default . (:inherit sol-light-foreground
                             :foreground unspecified))))
  (magit-hash ((default . (:foreground unspecified
                           :bold nil
                           :inherit (sol-foreground)))
               (((type tty)) . (:bold nil))))
  (magit-cherry-equivalent ((default . (:foreground ,sol-magenta))))
  (magit-cherry-unmatched ((default . (:foreground ,sol-cyan))))
  :general
  ;; (general-define-key
  ;;   :keymaps 'project-prefix-map
  ;;   "v" 'magit-status)
  (magit-mode-map
   :states '(normal)
   "g x" 'magit-browse-thing)
  :init
  (cl-defun --magit-on-mode-save-buffers ()
    (save-some-buffers t #'save-some-buffers-root))

  ;; the *dispatch commands are probably the most important
  (evil-ex-define-cmd "gg"      'magit-dispatch)
  (evil-ex-define-cmd "ggg"     'magit-file-dispatch)
  (evil-ex-define-cmd "gf"      'magit-file-dispatch)

  ;; (evil-ex-define-cmd "gB"      'magit-branch)
  (evil-ex-define-cmd "gd[iff]" 'magit-diff)
  ;; (evil-ex-define-cmd "gb"      'magit-blame-addition)
  ;; (evil-ex-define-cmd "blame"   'magit-blame-addition)
  (evil-ex-define-cmd "gblame"  'magit-blame)
  (evil-ex-define-cmd "gc"      'magit-commit)
  (evil-ex-define-cmd "git"     'ex-magit-cli)
  ;; (evil-ex-define-cmd "gl"      'magit-log)
  (evil-ex-define-cmd "glf"     'magit-log-buffer-file)
  (evil-ex-define-cmd "glb"    "glf")
  ;; (evil-ex-define-cmd "gll"     'magit-log-current)
  ;; (evil-ex-define-cmd "gp"      'magit-push)
  (evil-ex-define-cmd "gz"      'magit-stash)
  (cl-defun --update-git-commit-comment-info ()
    "Markdown-mode sets the comments to HTML comments, but git commit messages
assume # starts a comment."
    (setq-local comment-start "#"
                comment-end ""))
  (cl-defun --prepare-git-commit-message ()
    "Prepopulates the commit message with stuff we want.
- Captures git subject prefixes [0], if any.
- Captures jira ticket from branch, if any.

[0]: https://kernelnewbies.org/PatchTipsAndTricks"
    (require 'dash)
    (if-let* (((--> (buffer-substring-no-properties
                     (point-min) (point-max))
                    (with-temp-buffer
                      (insert it)
                      (goto-char (point-min))
                      ;; remove all lines starting with #
                      (while (re-search-forward "^#.*\n?" nil t)
                        (replace-match ""))
                      (buffer-string))
                    (string-match (rx (not (any whitespace))) it))))
        (message "Commit buffer not empty. Discarding preparations.")
      (let ((subject nil)
            ;; (--> (--read-word-list :prompt "Tags")
            ;;      (unless (string-empty-p it)
            ;;        (format "[%s]" it))))
            (jira (let* ((branch (magit-get-current-branch)))
                    (if-let* ((point (string-match --jira-regex branch)))
                        (match-string 0 branch)))))
        (insert (pcase-exhaustive (list subject jira)
                  (`(nil nil) "")
                  (`(,s nil) (concat s ": "))
                  (`(nil ,b) (concat b ": "))
                  (`(,s ,b) (concat s " " b ": ")))))))
  :hook ((git-commit-setup-hook . evil-insert-state)
         (git-commit-setup-hook . --prepare-git-commit-message)
         (git-commit-setup-hook . aggressive-fill-paragraph-mode)
         ;; markdown-mode (which gfm-mode triggers hooks for) turns on
         ;; visual-line-fill-column-mode. For git commits we do not want that,
         ;; preferring aggressive-fill-paragraph-mode instead.
         (git-commit-setup-hook . (lambda ()
                                    (when (fboundp 'visual-line-fill-column-mode)
                                      (visual-line-fill-column-mode -1))))
         ;; note that the ordering here is important: we want this function to
         ;; fire _after_ `markdown-mode' has set up the comment-start/end
         ;; variables.
         (git-commit-setup-hook . --update-git-commit-comment-info)
         ;; evil-markdown-mode should fire after markdown-mode
         (git-commit-setup-hook . evil-markdown-mode)
         (git-commit-setup-hook . markdown-mode)
         (magit-mode-hook . --magit-on-mode-save-buffers))
  :config
  (require 'git-commit)
  (define-advice magit-log-propertize-keywords
      (:override (_rev msg) handle-conventional-commits)
    "https://github.com/magit/magit/issues/4027#issuecomment-1372397053"
    (let ((boundary 0))
      (when (string-match "^\\(?:squash\\|fixup\\)! " msg boundary)
        (setq boundary (match-end 0))
        (magit--put-face (match-beginning 0) (1- boundary)
                         'magit-keyword-squash msg))
      (when magit-log-highlight-keywords
        ;; Case [...]
        (while (string-match "\\[[^[]*?]" msg boundary)
          (setq boundary (match-end 0))
          (magit--put-face (match-beginning 0) boundary
                           'magit-keyword msg))
        ;; Conventional commits
        (while (string-match "^\\(?:feat\\|fix\\|chore\\|docs\\|style\\|refactor\\|perf\\|test\\)\\(?:\\(?:[(].*[)]\\)\\|\\(?:!\\)\\)?:" msg boundary)
          (setq boundary (match-end 0))
          (magit--put-face (match-beginning 0) boundary
                           'magit-keyword msg)))
      msg)))

(use-package magit-bisect
  :ensure nil
  :no-require t
  :after (magit config-theme)
  :custom-face
  (magit-bisect-bad
   ((default . (:foreground ,sol-red))))
  (magit-bisect-good
   ((default . (:foreground ,sol-green))))
  (magit-bisect-skip
   ((default . (:foreground ,sol-yellow)))))

(use-package magit-blame
  :ensure nil
  :no-require t
  :after (magit config-theme)
  :hook
  (magit-blame-mode-hook . (lambda ()
                             (read-only-mode
                              (if magit-blame-mode 1 -1))))
  :custom
  (magit-blame-echo-style 'headings)
  (magit-blame-read-only t)
  :custom-face
  (magit-blame-highlight
   ((default . (:foreground unspecified
                :background unspecified
                :inherit sol-superlight-background)))))

(use-package magit-sequence
  :ensure nil
  :no-require t
  :after (magit config-theme)
  :custom-face
  (magit-sequence-head
   ((default . (:foreground ,sol-green))))
  (magit-sequence-drop
   ((default . (:foreground ,sol-red
                :strike-through t))))
  (magit-sequence-part
   ((default . (:foreground ,sol-yellow))))
  (magit-sequence-stop
   ((default . (:foreground ,sol-violet)))))

(use-package magit-section
  :ensure nil
  :no-require t
  :after (magit config-theme)
  :custom
  (magit-section-visibility-indicators '(("..." . t)))
  :custom-face
  (magit-section-heading
   ((default . (:foreground unspecified
                :underline t
                :inherit sol-foreground))
    (((type nil)) . (:inherit sol-strong-foreground))))
  (magit-section-heading-selection
   ((default . (:foreground unspecified
                :background unspecified
                :inherit region))))
  (magit-section-highlight
   ((default . (:background unspecified
                :bold t
                :inherit sol-superlight-background))
    (((type tty)) . (:bold nil)))))

(use-package magit-log
  :ensure nil
  :no-require t
  :after (magit config-theme)
  :custom-face
  (magit-log-graph
   ((default . (:foreground unspecified
                :inherit sol-foreground))))
  (magit-log-author
   ((default . (:foreground unspecified
                :inherit sol-foreground))))
  (magit-log-date
   ((default . (:foreground unspecified
                :inherit sol-foreground)))))

(use-package magit-reflog
  :ensure nil
  :no-require t
  :after (config-theme magit)
  :custom-face
  (magit-reflog-amend
   ((default . (:foreground ,sol-magenta))))
  (magit-reflog-checkout
   ((default . (:foreground ,sol-blue))))
  (magit-reflog-cherry-pick
   ((default . (:foreground ,sol-green))))
  (magit-reflog-commit
   ((default . (:foreground ,sol-green))))
  (magit-reflog-merge
   ((default . (:foreground ,sol-green))))
  (magit-reflog-other
   ((default . (:foreground ,sol-cyan))))
  (magit-reflog-rebase
   ((default . (:foreground ,sol-magenta))))
  (magit-reflog-remote
   ((default . (:foreground ,sol-cyan))))
  (magit-reflog-reset
   ((default . (:foreground ,sol-red)))))

(use-package magit-diff
  :ensure nil
  :no-require t
  :after (magit config-theme)
  :general
  (magit-diff-mode-map
   :states 'normal
   "[[" 'help-go-back
   "]]" 'help-go-forward)
  (magit-revision-mode-map
   :states 'normal
   "g o" #'magit-diff-visit-file-other-window
   "g O" #'magit-diff-visit-worktree-file-other-window)
  :custom-face
  ;; base
  (magit-diff-context ((default . (:foreground unspecified
                                   :extend t
                                   :inherit sol-superlight-background))))
  (magit-diff-context-highlight ((default . (:foreground unspecified
                                             :background unspecified
                                             :inherit (sol-superlight-background
                                                       magit-diff-context)))))
  ;; removed
  (magit-diff-removed ((default . (:background unspecified
                                   :foreground ,sol-red
                                   :inherit magit-diff-context))))
  (magit-diff-removed-highlight ((default . (:foreground unspecified
                                             :background unspecified
                                             :inherit (magit-diff-removed
                                                       magit-diff-context-highlight)))))
  (magit-diffstat-removed ((t . (:foreground ,sol-red))))
  ;; added
  (magit-diff-added
   ((default . (:foreground ,sol-green
                :background unspecified
                :inherit magit-diff-context))))
  (magit-diff-added-highlight
   ((default . (:foreground unspecified
                :background unspecified
                :inherit (magit-diff-added
                          magit-diff-context-highlight)))))
  (magit-diffstat-added
   ((t . (:foreground ,sol-green))))
  ;; (rebase) ours
  (magit-diff-our
   ((default . (:foreground ,sol-violet
                :extend t
                :inherit sol-superlight-background))))
  (magit-diff-our-highlight
   ((default . (:inherit magit-diff-our))))
  ;; (rebase) theirs
  (magit-diff-their
   ((default . (:foreground ,sol-yellow
                :extend t
                :inherit sol-superlight-background))))
  (magit-diff-their-highlight
   ((default . (:inherit magit-diff-their))))
  ;; (rebase) base
  (magit-diff-base
   ((default . (:foreground ,sol-blue
                :background unspecified
                :extend t
                :inherit sol-superlight-background))))
  (magit-diff-base-highlight
   ((default . (:foreground unspecified
                :background unspecified
                :inherit magit-diff-base))))
  ;; hunk
  (magit-diff-hunk-heading
   ((default . (:bold nil
                :foreground unspecified
                :background unspecified
                :extend nil
                :inherit (sol-strong-foreground
                          sol-superlight-background)))))
  (magit-diff-hunk-heading-highlight
   ((default . (:foreground unspecified
                :background unspecified
                :inherit (sol-superlight-background
                          sol-strong-foreground
                          magit-diff-hunk-heading)))))
  (magit-diff-hunk-heading-selection
   ((default . (:foreground unspecified
                :inherit magit-diff-hunk-heading-highlight))))
  ;; file
  (magit-diff-file-heading
   ((default . (:foreground unspecified
                :inherit sol-foreground
                :bold t))))
  (magit-diff-file-heading-highlight
   ((default . (:inherit (magit-diff-file-heading
                          sol-superlight-background)
                :bold t))))
  (magit-diff-file-heading-selection
   ((default . (:foreground unspecified
                :inherit magit-diff-file-heading-highlight))))
  (magit-diff-lines-heading
   ((default . (:foreground unspecified
                :background unspecified
                :inherit magit-diff-hunk-heading-highlight))))
  ;; conflict markers
  (magit-diff-conflict-heading
   ((default . (:foreground ,sol-cyan
                :extend t
                :inherit sol-superlight-background))))
  ;; revision (?)
  (magit-diff-revision-summary
   ((default . (:inherit sol-foreground)))))

(use-package consult-git-log-grep
  :ensure (:host github :repo "ghosty141/consult-git-log-grep")
  :commands (consult-git-log-grep)
  :after (magit consult evil)
  :init
  (evil-ex-define-cmd "fg" #'consult-git-log-grep)
  (evil-ex-define-cmd "gl" "fg")
  :config
  (set-default 'consult-git-log-grep-open-function #'magit-show-commit))

;; ;; Add section headings for submodule information
;; ;;
;; ;; Also remember that C-u (or g C-u last I checked) applies individual
;; ;; submodule commands to all submodules
;; ;; https://github.com/magit/magit/issues/2657#issuecomment-220851059
;; ;; Disabled on windows because magit is _slow_ there. Hopefully mac is faster.
;; ;; TODO: some way to conditionally toggle this.
;;
;; (when (not (eq system-type 'windows-nt))
;;   (magit-add-section-hook 'magit-status-sections-hook
;;                           'magit-insert-modules-unpulled-from-upstream
;;                           'magit-insert-unpulled-from-upstream)
;;   (magit-add-section-hook 'magit-status-sections-hook
;;                           'magit-insert-modules-unpulled-from-pushremote
;;                           'magit-insert-unpulled-from-upstream)
;;   (magit-add-section-hook 'magit-status-sections-hook
;;                           'magit-insert-modules-unpushed-to-upstream
;;                           'magit-insert-unpulled-from-upstream)
;;   (magit-add-section-hook 'magit-status-sections-hook
;;                           'magit-insert-modules-unpushed-to-pushremote
;;                           'magit-insert-unpulled-from-upstream)
;;   (magit-add-section-hook 'magit-status-sections-hook
;;                           'magit-insert-modules-overview
;;                           'magit-insert-unpulled-from-upstream))

;; TODO: jigger `magit-todos-keyword-suffix' to handle rust todo!()
;; macros
;; TODO: Somehow jigger `magit-todos-branch-list' to *only* show
;; branch todos instead of it being an appended section
(use-package magit-todos
  :after hl-todo
  :commands (magit-todos-list)
  ;; :init
  ;; (with-eval-after-load 'evil
  ;;   (evil-ex-define-cmd "tt" #'(lambda () (interactive)
  ;;                                (require 'magit)
  ;;                                (magit-todos-list))))
  :custom
  (magit-todos-keyword-suffix
   (rx (optional (0+ blank) "(" (1+ (not (any ")"))) ")" (0+ blank)) ": "))
  (magit-todos-ignore-case t)
  (magit-todos-nice
   (not (eq system-type 'windows-nt))
   "`nice' does not exist on windows")
  (magit-todos-branch-list t)
  (magit-todos-group-by '(magit-todos-item-first-path-component
                          magit-todos-item-filename)))
;; magit-todos-item-keyword))
;; :hook)
;; (magit-status-mode-hook . magit-todos-mode))

(use-package magit-lfs
  :after magit)

(use-package git-link
  :after evil
  :commands (git-link-dispatch
             git-link
             git-link-commit
             git-link-homepage)
  :custom
  (git-link-open-in-browser nil)
  (git-link-default-branch "master")
  :init
  (with-eval-after-load 'evil
    (evil-ex-define-cmd "gld" #'git-link-dispatch)
    (evil-ex-define-cmd "gy" #'git-link-dispatch))
  (with-eval-after-load 'magit
    (general-define-key
     :states 'normal
     :keymaps 'magit-mode-map
     "y x" #'git-link-commit
     "y X" #'(lambda () (interactive)
               (require 'git-link)
               (let ((browse-url-browser-function #'browse-url-default-browser)
                     (url (progn
                            (git-link-commit (git-link--select-remote))
                            (pop kill-ring))))
                 (browse-url url)))))
  ;; TODO (pangt): something like :byg but for git specifically
  (evil-ex-define-cmd "repo" #'git-link-homepage))
;; (evil-ex-define-cmd "repo" #'(lambda () (interactive)
;;                                (require 'git-link)
;;                                (let ((browse-url-browser-function #'browse-url-default-browser)
;;                                      (url (progn
;;                                               (git-link-homepage (git-link--select-remote))
;;                                               (pop kill-ring))))
;;                                  (browse-url url)))))
;; (evil-ex-define-cmd "pulls" #'(lambda () (interactive)
;;                                 (require 'git-link)
;;                                 (let ((url (progn
;;                                              (git-link-homepage (git-link--select-remote))
;;                                              (pop kill-ring)))
;;                                       (browse-url-browser-function #'browse-url-default-browser))
;;                                  (browse-url (concat url "/pulls"))))))

;; (use-package magit-blame-color-by-age
;;   :ensure (:host github :repo "jdtsmith/magit-blame-color-by-age")
;;   :hook (magit-blame-mode-hook . magit-blame-color-by-age-mode))

(use-package git-timemachine
  :ensure (:host github :repo "emacsmirror/git-timemachine" :branch "master")
  :commands git-timemachine
  :after (evil transient general)
  :general
  (git-timemachine-mode-map
   :states 'motion
   "[["  'git-timemachine-show-previous-revision
   "]]"  'git-timemachine-show-next-revision
   "M-k" 'git-timemachine-show-next-revision
   "M-j" 'git-timemachine-show-previous-revision
   "g ?" 'git-timemachine-help
   "RET" '--git-timemachine)
  :init
  (transient-define-prefix --git-timemachine ()
    [:description "Git Timemachine dispatcher"
     ["Configuration"
      ("b" "Blame" git-timemachine-blame)
      ("?" "Help" git-timemachine-help)]
     ["Display"
      ("RET" "Show current commit" git-timemachine-show-commit)
      ("c c" "Fuzzy find commit" git-timemachine-show-revision-fuzzy)
      ("c n" "Nearest commit" git-timemachine-show-nearest-revision)]
     ["Navigation"
      ("j" "Previous commit" git-timemachine-show-previous-revision :transient t)
      ("k" "Next commit" git-timemachine-show-next-revision :transient t)
      ("t" "Fuzzy find commit" git-timemachine-show-revision-fuzzy)
      ("g" "Nth commit from start" git-timemachine-show-nth-revision)
      ("h" "Nearest commit to X" git-timemachine-show-nearest-revision)]
     ["Capture"
      ("y" "Yank short hash" git-timemachine-kill-abbreviated-revision)
      ("Y" "Yank full hash" git-timemachine-kill-revision)]])
  (evil-ex-define-cmd "glt" #'git-timemachine))

(use-package abridge-diff
  :after magit
  :hook (magit-diff-mode-hook . abridge-diff-enable))

(use-package blamer
  :disabled t ;; looks cool but not all that helpful
  :ensure (:host github :repo "Artawower/blamer.el")
  :after (magit config-theme)
  :custom
  (blamer-commit-formatter ": %s")
  (blamer-min-offset 5)
  (blamer-idle-time 1)
  (blamer-view 'overlay-right)
  :custom-face
  (blamer-face
   ((default . (:foreground unspecified
                :background unspecified
                :inherit sol-light-foreground))
    (((supports (:weight))) . (:weight extra-light))))
  :hook
  (prog-mode-hook . blamer-mode))

(use-package diff-hl
  :ensure (:host github :repo "dgutov/diff-hl")
  :after (dired config-theme)
  :custom
  (diff-hl-disable-on-remote t)
  :custom-face
  (diff-hl-change
   ((default . (:foreground unspecified
                :background unspecified
                :inherit (sol-superlight-foreground
                          sol-superlight-background)))))
  (diff-hl-insert
   ((default . (:foreground unspecified
                :background unspecified
                :inherit (sol-light-foreground
                          sol-superlight-background)))))
  (diff-hl-delete
   ((default . (:foreground unspecified
                :inherit diff-hl-change))))
  (diff-hl-reverted-chunk-highlight
   ((default . (:inherit diff-hl-change))))
  :hook
  (dired-mode-hook . diff-hl-dired-mode-unless-remote)
  :config
  (global-diff-hl-mode)
  (with-eval-after-load 'magit
    (add-hook 'magit-pre-refresh-hook 'diff-hl-magit-pre-refresh)
    (add-hook 'magit-post-refresh-hook 'diff-hl-magit-post-refresh)))

(use-package magit-blame-color-by-age
  :disabled t ;; it's not newline-ing the blame properly
  :after (magit-blame config-theme)
  :ensure (:host github :repo "jdtsmith/magit-blame-color-by-age")
  :hook (magit-blame-mode-hook . magit-blame-color-by-age-mode)
  :custom
  (magit-blame-color-by-age-full-heading nil)
  ;; green is old == good. Red is new == bad
  (magit-blame-color-by-age-colors `(,sol-green . ,sol-red)))

;; jj-specific packages

(use-package vc-jj
  :ensure (:host github :repo "emacs-straight/vc-jj" :branch "master"))

(defvar --vc-jj--recovering nil
  "Dynamic guard preventing recursive auto-recovery in the stale-workspace
advice on `vc-jj--call'.")

(define-advice vc-jj--call
    (:around (orig-fn infile buffer &rest args) auto-update-stale)
  "Recover from a stale jj workspace.
When ORIG-FN exits non-zero and stderr contains the \"working copy is
stale\" marker, run `jj workspace update-stale' once in
`default-directory' and retry.  Other failures pass through."
  (if (or --vc-jj--recovering
          (not (equal buffer '(t nil)))
          (and (member "workspace" args) (member "update-stale" args)))
      (apply orig-fn infile buffer args)
    (let* ((stderr-file (make-temp-file "vc-jj-stderr-"))
           (status (apply orig-fn infile (list t stderr-file) args)))
      (unwind-protect
          (if (or (zerop status)
                  (not (with-temp-buffer
                         (insert-file-contents stderr-file)
                         (re-search-forward "working copy is stale" nil t))))
              status
            (let ((--vc-jj--recovering t))
              (message "stale workspace at %s; running `jj workspace update-stale'"
                       default-directory)
              (call-process vc-jj-program nil nil nil
                            "workspace" "update-stale")
              (apply orig-fn infile buffer args)))
        (ignore-errors (delete-file stderr-file))))))

(use-package majutsu
  :disabled t
  ;; majutsu is pretty much a ripoff of magit, so much so that it
  ;; currently still uses magit faces
  :after (magit config-evil-helpers)
  :ensure (:host github :repo "0WD0/majutsu" :branch "main")
  :commands (majutsu majutsu-annotate-addition)
  :general
  (majutsu-annotate-read-only-mode-map
   :states 'normal
   "RET" #'majutsu-annotate-show-commit
   "q"   #'majutsu-annotate-quit
   "b"   #'majutsu-annotate-addition)
  :custom-face
  (majutsu-annotate-highlight
   ((default . (:foreground unspecified
                :background unspecified
                :inherit sol-superlight-background)))))

;; (evil-ex-define-cmd "bl[ame]" #'(lambda ()
;;                                   (interactive)
;;                                   (require 'magit)
;;                                   (majutsu-annotate-addition))))

;; (use-package jj-mode
;;   :after evil
;;   :ensure (:host github :repo "bolivier/jj-mode.el" :branch "main")
;;   :commands jj-log
;;   :init
;;   ;; this parsing fucks up sometimes. I don't know where the json
;;   ;; parsing breaks
;;   (evil-ex-define-cmd "jj" #'jj-log)
;;   :general
;;   (jj-mode-map
;;    :states 'normal
;;     "."   #'jj-goto-current
;;     "gr"  #'jj-log-refresh
;;     "c"   #'jj-commit
;;     "e"   #'jj-edit-changeset
;;     "u"   #'jj-undo
;;     "s"   #'jj-squash-transient
;;     "c"   #'jj-commit
;;     "d"   #'jj-describe
;;     "a"   #'jj-abandon
;;     "RET" #'jj-enter-dwim
;;     "r"   #'jj-rebase-transient
;;     "G"   #'jj-git-transient
;;     "D"   #'jj-diff
;;     "E"   #'jj-diffedit-emacs
;;     "M"   #'jj-diffedit-smerge
;;     "?"   #'jj-mode-transient))

(defface --jj-comment-line
  `((default . (:slant unspecified
                :extend t
                :inherit font-lock-comment-face)))
  ""
  :group 'personal)

(cl-defun --maybe-rebind-with-editor-keys-if-jjdescription ()
  "When editing `.jjdescription' files, do the following:"
  (when (string-equal (file-name-extension (buffer-file-name))
                      "jjdescription")
    (general-define-key
     :keymaps 'local
     :states 'normal
     [remap evil-save-and-close]          #'with-editor-finish
     [remap evil-save-modified-and-close] #'with-editor-finish
     [remap evil-quit]                    #'with-editor-cancel
     "C-c C-c"                            #'with-editor-finish
     "C-c C-k"                            #'with-editor-cancel)

    (with-eval-after-load 'display-fill-column-indicator
      (display-fill-column-indicator-mode))

    ;; (require 'git-commit nil t)
    ;; (with-eval-after-load 'git-commit
    ;;   (git-commit-setup-font-lock))

    (markdown-mode)

    ;; since this is a JJ buffer we can do some font-locking
    (font-lock-add-keywords
     nil
     `((,(rx line-start "JJ:" (0+ not-newline)) . '--jj-comment-line)
       (,(rx buffer-start (not (any "JJ: ")) (0+ not-newline)) . 'sol-strong-foreground)))

    ;; strip leading JJ: comment line so it doesn't interfere with
    ;; aggressive-fill-paragraph-mode
    (save-excursion
      (goto-char (point-min))
      (when (looking-at (rx "JJ:" (0+ not-newline) "\n"))
        (replace-match "")))

    ;; bit of a hack, but turn on aggressive fill paragraph here,
    ;; since we're going to be typing a commit message
    (when (fboundp 'aggressive-fill-paragraph-mode)
      (aggressive-fill-paragraph-mode))))

(add-hook 'find-file-hook #'--maybe-rebind-with-editor-keys-if-jjdescription)

(with-eval-after-load 'evil
  (defvar --jj-command-history nil)

  ;; From ex, ARGS is the ex argument; from the `--jj' transient (or M-x),
  ;; prompt for it.
  (defun --evil-async-jj-command (&optional args)
    (interactive (list (if evil-called-from-ex-p
                           evil-ex-argument
                         (read-string "jj " nil '--jj-command-history))))
    (let* ((args (or args ""))
           (command (string-trim (concat "jj " args)))
           (buffer-name (if-let* ((project (project-current nil)))
                            (format "*%s <%s>*" command (project-root project))
                          (format "*%s*" command)))
           ;; `compile' so `g' reruns.  --no-pager rather than PAGER=cat:
           ;; ghostel-compile forces PAGER= and ui.pager falls back to less
           ;; on empty, and a recompile would drop a let-bound environment.
           ;; Editors are `false' so interactive subcommands fail instead
           ;; of hanging in the non-interactive compile buffer.
           (run (string-trim
                 (concat "jj --no-pager"
                         " --config 'ui.editor=\"false\"'"
                         " --config 'ui.diff-editor=\"false\"'"
                         " --config 'ui.merge-editor=\"false\"' "
                         args))))
      (add-to-history 'compile-history run)
      (compilation-start run nil (lambda (_) buffer-name))))
  (evil-set-command-property #'--evil-async-jj-command :ex-arg t)

  ;; `:jj ARGS' runs ARGS directly; bare `:jj' opens the `--jj' transient
  ;; (defined in the consult-jj config), or prompts if consult-jj is absent.
  ;; Expanded `(interactive "<a>")'; :ex-arg attached below.
  (defun --evil-jj (&optional args)
    (interactive (list (when evil-called-from-ex-p evil-ex-argument)))
    (cond ((not (string-empty-p (string-trim (or args ""))))
           (--evil-async-jj-command args))
          ((fboundp '--jj) (call-interactively #'--jj))
          (t (call-interactively #'--evil-async-jj-command))))
  (evil-set-command-property #'--evil-jj :ex-arg t)
  (evil-ex-define-cmd "jj" #'--evil-jj)
  (evil-ex-define-cmd "j" "jj"))

(defun --delete-git-lock-file ()
  (interactive)
  (when (project-current)
    (delete-file (file-name-concat
                  (project-root (project-current)) ".git" "index.lock"))))

;; stolen from https://github.com/tim-janik/jj-fzf/blob/trunk/contrib/jj-undirty.el
;; == jj-undirty ==
;; Update JJ repo after saving a buffer

(defun jj-undirty()
  "Execute `jj status' to snapshot the current repository.
This function checks if the current buffer resides in a JJ repository,
and if so executes `jj status' while logging the command output to
the `*jj-undirty*' buffer.
This function is most useful as hook, to frequently snapshot the
workgin copy and update the JJ op log after files have been modified:
  (add-hook \\='after-save-hook \\='jj-undirty)"
  (interactive)
  (when (locate-dominating-file "." ".jj")          ; detect JJ repo
    (progn
      (let ((process-connection-type nil))          ; use a pipe instead of a pty
        ;; (message "jj-undirty: after-save-hook: %s" (buffer-file-name))
        (start-process "jj status" nil         ; asynchronous snapshotting
                       "jj" "--no-pager" "status" "--color=never")))))

(when (executable-find "jj")
  ;; Detect JJ repo and snapshot on every save
  (add-hook 'after-save-hook 'jj-undirty)
  (require 'config-jj-blame-mode)
  (require 'config-jj-todo)
  (require 'config-jj-git-link)
  (with-eval-after-load 'ol
    (require 'config-jj-org-link)))

(with-eval-after-load 'project
  ;; Detect `.jj' roots as projects regardless of whether a VC backend
  ;; for jj is available — without a backend `project-files' falls back
  ;; to a directory walk, which is still better than no project at all.
  (add-to-list 'project-vc-extra-root-markers ".jj"))

;; Only advertise `JJ' to `project-try-vc--search' when `vc-jj' is
;; actually loaded; the alist would otherwise claim a backend that
;; does not exist in `vc-handled-backends'.
(with-eval-after-load 'vc-jj
  (with-eval-after-load 'project
    (add-to-list 'project-vc-backend-markers-alist '(JJ . ".jj"))))

;;; vc-jj local patches
;;
;; `conflicted-files' and `mark-resolved' are missing from vc-jj upstream
;; (stubs exist but bodies are empty); `vc-jj--deduce-state-from-diff-types'
;; is present but signals on resolved conflicts.  These definitions win only
;; until the next elpaca update pulls a version that fixes them upstream — at
;; that point, compare and drop whichever is no longer needed.

(with-eval-after-load 'vc-jj

  ;; Upstream's `cond' only accepts ?C in the *after* position, so the three
  ;; codes for a RESOLVED conflict — "CF", "CL", "CG" (conflict before, plain
  ;; file/symlink/submodule after) — fall through to its error branch and
  ;; signal "vc-jj: Unexpected diff types string: CF".  That breaks
  ;; `vc-jj-state' and hence the mode line for any file whose conflict the
  ;; user just fixed.  A was-conflict-now-isn't file is simply `edited'.
  (defun vc-jj--deduce-state-from-diff-types (diff-types)
    "Return the file state deduced from DIFF-TYPES.
DIFF-TYPES is nil or a two-character string from \"jj diff --types\",
where each character is one of `-FLCG' (absent, file, symlink, conflict,
git submodule)."
    (when diff-types
      (let ((before (aref diff-types 0))
            (after (aref diff-types 1)))
        (cond ((eq ?C after) 'conflict)
              ((eq ?- before) 'added)
              ((eq ?- after) 'removed)
              ;; ?C included in the before-set: a resolved conflict.
              ((and (memq before '(?F ?L ?G ?C))
                    (memq after  '(?F ?L ?G)))
               'edited)
              (t (error "vc-jj: Unexpected diff types string: %s" diff-types))))))

  ;; Upstream passes nil as the file argument to `vc-jj--process-lines', which
  ;; then resolves the repo root from the *caller's* `default-directory' rather
  ;; than from FILE.  Mode-line redisplay routinely happens while
  ;; `default-directory' points elsewhere (another project's buffer, a dired
  ;; buffer, M-x from $HOME), so jj either runs in the wrong repo and exits 1
  ;; — "Vc-jj: 'jj' exited with status 1" — or, outside any repo, `vc-jj-root'
  ;; returns nil and the let-binding signals (wrong-type-argument stringp nil).
  ;; Binding `default-directory' to the file's own root fixes both.
  (defun vc-jj-mode-line-string (file)
    "Return a mode line string and tooltip for FILE."
    (let ((default-directory (or (vc-jj-root file) default-directory)))
      (pcase-let* ((long-rev (vc-jj-working-revision file))
                   (`(,short-rev ,description)
                    (vc-jj--process-lines
                     nil "log" "--no-graph" "-r" long-rev
                     "-T" "self.change_id().shortest() ++ '\n' ++ description.first_line() ++ '\n'"))
                   (def-ml (vc-default-mode-line-string 'JJ file))
                   (help-echo (get-text-property 0 'help-echo def-ml))
                   (face (get-text-property 0 'face def-ml)))
        (propertize (concat (substring def-ml 0 3) short-rev)
                    'face face
                    'help-echo (concat help-echo
                                       "\nCurrent change: " long-rev
                                       " (" description ")")))))

  ;; `vc-find-conflicted-file' (M-x vc-find-conflicted-file) calls this method.
  ;; `jj resolve --list' exits non-zero with "No conflicts found" when clean, so
  ;; we must catch that error.  Paths are separated from the conflict description
  ;; by two or more spaces — handle paths with internal spaces correctly.
  (defun vc-jj-conflicted-files (dir)
    "Return the list of files with unresolved conflicts under DIR."
    (let ((default-directory (vc-jj-root dir)))
      (mapcar
       (lambda (line)
         (expand-file-name (car (split-string line "  +" t))))
       (ignore-errors
         (vc-jj--process-lines nil "resolve" "--list")))))

  ;; `vc-next-action' / `vc-mark-resolved' calls this after the user has
  ;; edited a conflicted file.  jj resolves conflicts implicitly on snapshot;
  ;; running any jj command (here `jj status') forces a snapshot so that the
  ;; resolved state is visible to subsequent `vc-jj-state' calls.
  (defun vc-jj-mark-resolved (files)
    "Snapshot the working copy so resolved conflicts in FILES are recorded."
    (let ((default-directory (vc-jj-root
                              (or (car-safe files) default-directory))))
      (vc-jj--process-lines nil "status")))

  ;; `vc-call-backend' memoises per-method dispatch in (get 'JJ 'vc-functions).
  ;; If vc-jj loaded before these defuns existed, the cache holds a stale nil
  ;; entry.  Evict both so the next call picks up the real implementations.
  (dolist (--m (list 'conflicted-files 'mark-resolved 'mode-line-string))
    (put 'JJ 'vc-functions
         (delq (assoc --m (get 'JJ 'vc-functions))
               (get 'JJ 'vc-functions)))))

(use-package consult-jj
  :ensure (:host github :repo "lanceberge/consult-jj")
  :if (executable-find "jj")
  :after (evil)
  :init
  ;; Workaround: jj >= 0.47 (jiff strftime) rejects "%+".  Rewrite it to an explicit
  ;; ISO 8601 format in the commit-record template and in direct
  ;; `consult-jj-jj--run' args (used by rebase source timestamps).
  ;; Must be :init, not :config: the template is baked into defconsts at
  ;; load time, and nadvice can advise functions before they are defined.
  (defun +consult-jj--fix-time-format (s)
    (if (stringp s)
        (string-replace "format(\"%+\")" "format(\"%Y-%m-%dT%H:%M:%S%.3f%:z\")" s)
      s))
  (advice-add 'consult-jj-jj--commit-record-template :filter-return #'+consult-jj--fix-time-format)
  (advice-add 'consult-jj-jj--run :filter-args
              (lambda (args) (mapcar #'+consult-jj--fix-time-format args))
              '((name . +consult-jj--fix-time-format-args)))
  :config
  (require 'transient)
  (require 'ansi-color)

  (defun --jj-log-string ()
    "Return colourised `jj log' output for the transient header."
    (with-temp-buffer
      (process-file "jj" nil t nil "log" "--limit" "10"
                    "--color=always" "--no-pager")
      ;; `face', not `font-lock-face': the menu buffer has no font-lock.
      (let ((ansi-color-apply-face-function
             (lambda (beg end face)
               (when face (put-text-property beg end 'face face)))))
        (ansi-color-apply-on-region (point-min) (point-max)))
      (string-trim-right (buffer-string))))

  ;; Sub-panels for consult-jj command families.  Placement variants
  ;; (`consult-jj-new-after', `-rebase-onto', `-commit-duplicate-before',
  ;; ...) are omitted: the base commands already prompt for placement.
  ;; Target-only actions (`consult-jj-split', `consult-jj-squash',
  ;; `consult-jj-diff-show', ...) need a candidate set, so they belong to
  ;; embark rather than here.
  (transient-define-prefix --jj-bookmark ()
    ["jj bookmarks"
     ("b" "Browse" consult-jj-bookmark)
     ("s" "Set" consult-jj-bookmark-set)
     ("m" "Move" consult-jj-bookmark-move)
     ("a" "Advance" consult-jj-bookmark-advance)
     ("p" "Push" consult-jj-bookmark-push)
     ("d" "Delete" consult-jj-bookmark-delete)])

  (transient-define-prefix --jj-git ()
    ["jj git"
     ["Sync"
      ("f" "Fetch" consult-jj-git-fetch)
      ("p" "Push" consult-jj-git-push)]
     ["Remotes"
      ("r" "Browse" consult-jj-git-remote)
      ("a" "Add" consult-jj-git-remote-add)
      ("R" "Rename" consult-jj-git-remote-rename)
      ("u" "Set URL" consult-jj-git-remote-set-url)
      ("y" "Copy URL" consult-jj-git-remote-copy-url)
      ("o" "Open" consult-jj-git-remote-open)
      ("k" "Remove" consult-jj-git-remote-remove)]
     ["Repository"
      ("i" "Init" consult-jj-git-init)
      ("c" "Clone" consult-jj-git-clone)]])

  (transient-define-prefix --jj-workspace ()
    ["jj workspaces"
     ("w" "Select" consult-jj-workspace-select)
     ("l" "List" consult-jj-workspace-list)
     ("a" "Add" consult-jj-workspace-add)
     ("f" "Forget" consult-jj-workspace-forget)
     ("u" "Update stale" consult-jj-workspace-update-stale)])

  (transient-define-prefix --jj-operation ()
    ["jj operations"
     ("l" "Log" consult-jj-op-log)
     ("s" "Show" consult-jj-op-show)
     ("d" "Diff" consult-jj-op-diff)
     ("e" "Ediff" consult-jj-op-ediff)
     ("v" "Revert" consult-jj-op-revert)
     ("r" "Restore" consult-jj-op-restore)])

  (transient-define-prefix --jj ()
    ;; Separate group: multi-line text inside a column breaks the layout.
    [(:info (lambda () (transient-scope)) :format "%d")]
    [["Change"
      ("n" "New" consult-jj-new)
      ("N" "New on @" consult-jj-new-dwim)
      ("e" "Edit" consult-jj-edit)
      ("d" "Describe" consult-jj-commit-describe)
      ("s" "Squash" consult-jj-commit-squash)
      ("R" "Rebase" consult-jj-rebase)
      ("m" "Merge" consult-jj-merge)
      ("y" "Duplicate" consult-jj-commit-duplicate)
      ("V" "Revert" consult-jj-commit-revert)
      ("a" "Abandon" consult-jj-commit-abandon)]
     ["Browse"
      ("r" "Revision" consult-jj-revision)
      ("l" "Log" consult-jj-log)
      ("L" "Revset" consult-jj-revset)
      ("v" "Evolog" consult-jj-evolog)
      ("t" "File history" consult-jj-timemachine)
      ("T" "Tags" consult-jj-tag)
      ("c" "Conflicted commits" consult-jj-conflicted-commits)]
     ["Files"
      ("f" "Modified files" consult-jj-modified-files)
      ("F" "Files in commit" consult-jj-modified-files-in-commit)
      ("h" "Modified hunks" consult-jj-modified-hunks)
      ("H" "Hunks in commit" consult-jj-modified-hunks-in-commit)
      ("x" "Conflicted files" consult-jj-conflicted-files)
      ("X" "Conflicted hunks" consult-jj-conflicted-hunks)
      ("o" "File at revision" consult-jj-view-file-in-revision)
      ("O" "Restore file" consult-jj-restore-file-from-revision)]
     ["Diff"
      ("= =" "Diff" consult-jj-diff)
      ("= f" "Diff file" consult-jj-diff-file)
      ("= r" "File diff at revision" consult-jj-view-diff-in-revision)
      ("= e" "Ediff" consult-jj-ediff)
      ("= E" "Ediff file" consult-jj-ediff-file)]
     ["More"
      ("u" "Undo" consult-jj-undo)
      ("U" "Redo" consult-jj-redo)
      ("b" "Bookmarks…" --jj-bookmark)
      ("g" "Git…" --jj-git)
      ("w" "Workspaces…" --jj-workspace)
      ("p" "Operations…" --jj-operation)
      ("!" "Run jj command" --evil-async-jj-command)]]
    (interactive)
    ;; Scope caches the log; :info is otherwise re-run on every redisplay.
    (transient-setup '--jj nil nil :scope (--jj-log-string))))

(provide 'config-git)
