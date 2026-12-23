;; -*- lexical-binding: t; -*-

(require 'config-theme)

(eval-when-compile (require 'general nil t)) ;; `general-define-key' macro

;; Loaded on demand by `config-jj-blame-show-change-at-point' below.
(declare-function config-jj-show "config-jj-show-mode")
(declare-function evil-ex-define-cmd "evil-ex")

(defface config-jj-blame-change-id
  `((default . (:foreground unspecified
                :inherit sol-strong-foreground)))
  "Face for the change-id prefix in jj blame overlays."
  :group 'personal)

(defface config-jj-blame-author
  `((default . (:foreground unspecified
                :inherit sol-foreground)))
  "Face for the author in jj blame overlays."
  :group 'personal)

(defface config-jj-blame-annotation
  `((default . (:foreground unspecified
                :inherit sol-light-foreground)))
  "Face for the rest of jj blame overlays (change-id suffix, date)."
  :group 'personal)

(defface config-jj-blame-separator
  `((default . (:foreground unspecified
                :inherit sol-superlight-foreground)))
  "Face for the separator between annotation and code."
  :group 'personal)

(defface config-jj-blame-working-copy
  `((default . (:foreground unspecified
                :inherit sol-light-foreground)))
  "Face for the `@' working copy marker in jj blame overlays."
  :group 'personal)

(defcustom config-jj-blame-timestamp-gradient t
  "When non-nil, colorize timestamps with a recency gradient."
  :type 'boolean
  :group 'personal)

(defcustom config-jj-blame-gradient-recent-color sol-red
  "Foreground color for recent timestamps."
  :type 'color
  :group 'personal)

(defcustom config-jj-blame-gradient-old-color sol-green
  "Foreground color for old timestamps."
  :type 'color
  :group 'personal)

(defcustom config-jj-blame-gradient-range-days (* 30 6)
  "Age in days at which timestamps are fully the old color.
Timestamps newer than this are interpolated; older ones are clamped."
  :type 'integer
  :group 'personal)

(defcustom config-jj-blame-mark-working-copy t
  "When non-nil, show `@' after the change-id of the working copy revision."
  :type 'boolean
  :group 'personal)

(defcustom config-jj-blame-stripe-enabled t
  "When non-nil, draw alternating background stripes by change ID."
  :type 'boolean
  :group 'personal)

(defface config-jj-blame-stripe
  `((default . (:background unspecified
                :inherit sol-superlight-background)))
  "Face for alternating change-id stripes in jj blame overlays."
  :group 'personal)

(defconst config-jj-blame--template
  (concat "commit.change_id().short(8)"
          " ++ \" \" ++ "
          "pad_end(8, truncate_end(8, commit.author().email().local()))"
          " ++ \" \" ++ "
          "commit_timestamp(commit).local().format(\"%Y-%m-%d %H:%M:%S\")"
          " ++ \" \" ++ "
          "pad_start(4, line_number)"
          " ++ commit.change_id().shortest(8).prefix()"
          " ++ \"\\n\"")
  "Template for `jj file annotate'.
Fields are fixed-width and parsed positionally.  The variable-length
shortest unique prefix is appended last, used only for its length.")

(defconst config-jj-blame--fixed-width 42
  "Number of fixed-width characters per annotation line.
Layout: change-id(8) SP author(8) SP date(19) SP linenum(4).")

(cl-defun config-jj-blame--parse-line (line)
  "Parse LINE from `jj file annotate -T'.
Fixed-width fields parsed positionally; the variable-length shortest
prefix appended at the end is used only for its length.
Returns a plist (:line-num :change-id :prefix-len :author :date) or nil."
  (when (> (length line) config-jj-blame--fixed-width)
    (let ((line-num (string-to-number (substring line 38 42))))
      (when (> line-num 0)
        (list :line-num line-num
              :change-id (substring line 0 8)
              :prefix-len (- (length line) config-jj-blame--fixed-width)
              :author (substring line 9 17)
              :date (substring line 18 37))))))

(defvar-local config-jj-blame-source nil
  "The (FILE . REVISION) shown by a buffer that visits no file, or nil.
Set by whatever shows FILE as of REVISION, so that it can be blamed.")

(defvar-local config-jj-blame--was-read-only nil
  "Whether the buffer was read-only before being blamed.")

(cl-defun config-jj-blame--directory (file)
  "Return the directory of FILE, or `default-directory' if it is gone."
  (let ((directory (file-name-directory file)))
    (if (file-directory-p directory) directory default-directory)))

(cl-defun config-jj-blame--get-annotations (file &optional (revision "@"))
  "Run `jj file annotate' on FILE at REVISION and return parsed annotations.
Each entry is a plist; see `config-jj-blame--parse-line'."
  (let ((default-directory (config-jj-blame--directory file)))
    (with-temp-buffer
      (let ((exit-code (call-process "jj" nil t nil
                                     "--no-pager" "file" "annotate"
                                     "--color=never"
                                     "-r" revision
                                     "-T" config-jj-blame--template
                                     (file-relative-name file))))
        (unless (zerop exit-code)
          (error "jj file annotate failed: %s" (buffer-string)))
        (goto-char (point-min))
        (let (result)
          (while (not (eobp))
            (let* ((line (buffer-substring-no-properties
                          (line-beginning-position)
                          (line-end-position)))
                   (parsed (config-jj-blame--parse-line line)))
              (when parsed (push parsed result)))
            (forward-line 1))
          (nreverse result))))))

(cl-defun config-jj-blame--date-recency-ratio (date-string)
  "Return a ratio in [0.0, 1.0] for how recent DATE-STRING is.
0.0 means >= `config-jj-blame-gradient-range-days' old; 1.0 means now."
  (let* ((time (date-to-time date-string))
         (age-seconds (float-time (time-subtract nil time)))
         (range-seconds (* config-jj-blame-gradient-range-days 86400.0))
         (ratio (- 1.0 (/ age-seconds range-seconds))))
    (max 0.0 (min 1.0 ratio))))

(cl-defun config-jj-blame--interpolate-color (ratio)
  "Interpolate between old and recent gradient colors by RATIO.
RATIO 0.0 = old color, 1.0 = recent color."
  (let ((c0 (color-values config-jj-blame-gradient-old-color))
        (c1 (color-values config-jj-blame-gradient-recent-color)))
    (cl-flet ((lerp (a b) (min 255 (max 0 (ash (+ a (round (* ratio (- b a)))) -8)))))
      (format "#%02x%02x%02x"
              (lerp (nth 0 c0) (nth 0 c1))
              (lerp (nth 1 c0) (nth 1 c1))
              (lerp (nth 2 c0) (nth 2 c1))))))

(cl-defun config-jj-blame--working-copy-id (directory)
  "Return the short(8) change-id of the `@' revision in DIRECTORY."
  (let ((default-directory directory))
    (with-temp-buffer
      (when (zerop (call-process "jj" nil t nil
                                 "--no-pager" "log" "--no-graph"
                                 "-r" "@"
                                 "-T" "self.change_id().short(8)"))
        (string-trim (buffer-string))))))

(cl-defun config-jj-blame--add-overlays (annotations &optional working-copy-id)
  "Create before-string overlays from ANNOTATIONS alist.
ANNOTATIONS must be sorted by line number (ascending)."
  (save-excursion
    (goto-char (point-min))
    (let ((current-line 1)
          (prev-id nil)
          (stripe nil))
      (dolist (ann annotations)
        (let ((line-num (plist-get ann :line-num))
              (change-id (plist-get ann :change-id))
              (prefix-len (plist-get ann :prefix-len))
              (author (plist-get ann :author))
              (date (plist-get ann :date)))
          (when config-jj-blame-stripe-enabled
            (unless (equal change-id prev-id)
              (setq stripe (not stripe))
              (setq prev-id change-id)))
          (forward-line (- line-num current-line))
          (setq current-line line-num)
          (let ((ov (make-overlay (line-beginning-position)
                                  (line-beginning-position))))
            (overlay-put ov 'config-jj-blame t)
            (overlay-put ov 'config-jj-blame-change-id change-id)
            (let* ((wc-p (and working-copy-id (equal change-id working-copy-id)))
                   (str (concat (propertize (substring change-id 0 prefix-len)
                                            'face 'config-jj-blame-change-id)
                                (propertize (concat (substring change-id prefix-len) " ")
                                            'face 'config-jj-blame-annotation)
                                (propertize author
                                            'face 'config-jj-blame-author)
                                (propertize (concat " " date)
                                            'face (if config-jj-blame-timestamp-gradient
                                                      `(:foreground ,(config-jj-blame--interpolate-color
                                                                      (config-jj-blame--date-recency-ratio date)))
                                                    'config-jj-blame-annotation))
                                (if wc-p
                                    (concat (propertize " "
                                                        'face 'config-jj-blame-separator)
                                            (propertize "@"
                                                        'face 'config-jj-blame-working-copy)
                                            (propertize " "
                                                        'face 'config-jj-blame-separator))
                                  (propertize " | "
                                              'face 'config-jj-blame-separator)))))
              (when (and config-jj-blame-stripe-enabled stripe)
                (add-face-text-property 0 (- (length str) 3) 'config-jj-blame-stripe t str))
              (add-face-text-property 0 (length str) 'default t str)
              (overlay-put ov 'before-string str))))))))

(cl-defun config-jj-blame-show-changeset ()
  "Show the jj changeset for the blame annotation at point."
  (interactive)
  (let ((change-id
         (cl-loop for ov in (overlays-in (line-beginning-position)
                                         (1+ (line-beginning-position)))
                  thereis (overlay-get ov 'config-jj-blame-change-id))))
    (unless change-id
      (user-error "No blame annotation at point"))
    (require 'config-jj-show-mode)
    (config-jj-show change-id)))

(cl-defun config-jj-blame--remove-overlays ()
  "Remove all jj blame overlays from the current buffer."
  (remove-overlays (point-min) (point-max) 'config-jj-blame t))

(cl-defun config-jj-blame-enable ()
  "Activate jj blame overlays in the current buffer."
  (interactive)
  (pcase-let ((`(,file . ,revision)
               (or config-jj-blame-source
                   (list (or buffer-file-name
                             (user-error "Buffer is not visiting a file"))))))
    (unless (locate-dominating-file file ".jj")
      (user-error "Not in a jj repository"))
    (when (buffer-modified-p)
      (message "Saving buffer before applying jj annotation overlay")
      (save-buffer))
    (let ((wc-id (when config-jj-blame-mark-working-copy
                   (config-jj-blame--working-copy-id
                    (config-jj-blame--directory file)))))
      (config-jj-blame--add-overlays
       (config-jj-blame--get-annotations file (or revision "@")) wc-id))
    (setq config-jj-blame--was-read-only buffer-read-only)
    (read-only-mode 1)))

(cl-defun config-jj-blame-disable ()
  "Deactivate jj blame overlays in the current buffer."
  (config-jj-blame--remove-overlays)
  (unless config-jj-blame--was-read-only
    (read-only-mode -1)))

(defvar config-jj-blame-mode-map (make-sparse-keymap)
  "Keymap active while `config-jj-blame-mode' is on.")

(define-minor-mode config-jj-blame-mode
  "Toggle jj file annotate overlays in the current buffer."
  :lighter " jj-blame"
  :keymap config-jj-blame-mode-map
  (if config-jj-blame-mode
      (condition-case err
          (config-jj-blame-enable)
        (error
         (setq config-jj-blame-mode nil)
         (message "%s" (error-message-string err))))
    (config-jj-blame-disable))
  (when (fboundp 'evil-normalize-keymaps)
    (evil-normalize-keymaps)))

(with-eval-after-load 'evil
  (general-define-key
   :states 'normal
   :keymaps 'config-jj-blame-mode-map
   "q" #'config-jj-blame-mode
   "RET" #'config-jj-blame-show-changeset)
  (evil-ex-define-cmd "bl" #'config-jj-blame-mode))

(provide 'config-jj-blame-mode)
