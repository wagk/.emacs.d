;; -*- lexical-binding: t; -*-

(defface config-jj-blame-change-id
  `((default . (:foreground unspecified
                :inherit sol-foreground)))
  "Face for the change-id prefix in jj blame overlays."
  :group 'personal)

(defface config-jj-blame-author
  `((default . (:foreground unspecified
                :inherit sol-light-foreground)))
  "Face for the author in jj blame overlays."
  :group 'personal)

(defface config-jj-blame-annotation
  `((default . (:foreground unspecified
                :inherit sol-light-foreground)))
  "Face for the rest of jj blame overlays (change-id suffix, date)."
  :group 'personal)

(defface config-jj-blame-separator
  `((default . (:foreground unspecified
                :inherit sol-light-foreground)))
  "Face for the separator between annotation and code."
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

(cl-defun config-jj-blame--get-annotations (file)
  "Run `jj file annotate' on FILE and return parsed annotations.
Each entry is a plist; see `config-jj-blame--parse-line'."
  (let ((default-directory (file-name-directory file)))
    (with-temp-buffer
      (let ((exit-code (call-process "jj" nil t nil
                                     "--no-pager" "file" "annotate"
                                     "--color=never"
                                     "-T" config-jj-blame--template
                                     (file-name-nondirectory file))))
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

(cl-defun config-jj-blame--add-overlays (annotations)
  "Create before-string overlays from ANNOTATIONS alist.
ANNOTATIONS must be sorted by line number (ascending)."
  (save-excursion
    (goto-char (point-min))
    (let ((current-line 1))
      (dolist (ann annotations)
        (let ((line-num (plist-get ann :line-num))
              (change-id (plist-get ann :change-id))
              (prefix-len (plist-get ann :prefix-len))
              (author (plist-get ann :author))
              (date (plist-get ann :date)))
          (forward-line (- line-num current-line))
          (setq current-line line-num)
          (let ((ov (make-overlay (line-beginning-position)
                                  (line-beginning-position))))
            (overlay-put ov 'config-jj-blame t)
            (let ((str (concat (propertize (substring change-id 0 prefix-len)
                                           'face 'config-jj-blame-change-id)
                               (propertize (concat (substring change-id prefix-len) " ")
                                           'face 'config-jj-blame-annotation)
                               (propertize author
                                           'face 'config-jj-blame-author)
                               (propertize (concat " " date " ")
                                           'face 'config-jj-blame-annotation)
                               (propertize "| "
                                           'face 'config-jj-blame-separator))))
              (add-face-text-property 0 (length str) 'default t str)
              (overlay-put ov 'before-string str))))))))

(cl-defun config-jj-blame--remove-overlays ()
  "Remove all jj blame overlays from the current buffer."
  (remove-overlays (point-min) (point-max) 'config-jj-blame t))

(cl-defun config-jj-blame-enable ()
  "Activate jj blame overlays in the current buffer."
  (interactive)
  (let ((file (or buffer-file-name
                  (user-error "Buffer is not visiting a file"))))
    (unless (locate-dominating-file file ".jj")
      (user-error "Not in a jj repository"))
    (config-jj-blame--add-overlays (config-jj-blame--get-annotations file))
    (read-only-mode 1)))

(cl-defun config-jj-blame-disable ()
  "Deactivate jj blame overlays in the current buffer."
  (config-jj-blame--remove-overlays)
  (read-only-mode -1))

(defvar-local config-jj-blame-keymap (make-sparse-keymap)
  "Keymap active while `config-jj-blame-mode' is on.")

(define-minor-mode config-jj-blame-mode
  "Toggle jj file annotate overlays in the current buffer."
  :lighter " jj-blame"
  :keymap config-jj-blame-keymap
  (if config-jj-blame-mode
      (condition-case err
          (config-jj-blame-enable)
        (error
         (setq config-jj-blame-mode nil)
         (message "%s" (error-message-string err))))
    (config-jj-blame-disable)))

(with-eval-after-load 'evil
  ;; (evil-ex-define-cmd "gb" #'config-jj-blame-mode)
  (general-define-key
   :states 'normal
   :keymaps 'config-jj-blame-keymap
    "q" #'config-jj-blame-mode)
  (evil-ex-define-cmd "bl" #'config-jj-blame-mode))

(provide 'config-jj-blame-mode)
