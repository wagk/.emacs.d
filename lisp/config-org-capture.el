;; -*- lexical-binding: nil; -*-

(eval-when-compile
  (require 'dash nil t))   ;; `->>' threading macro

(declare-function project-root "project")

(require 'config-org)

(use-package anaphora)

(use-package org-capture
  :ensure nil ;; because org-capture is from org
  :after (org config-evil-helpers)
  :defer 20
  :commands (org-capture
             org-capture-templates)
  :functions org-capture-upgrade-templates
  :general
  (org-capture-mode-map
   [remap evil-save-and-close]          'org-capture-finalize
   [remap evil-save-modified-and-close] 'org-capture-finalize
   [remap evil-quit]                    'org-capture-kill)
  :hook ((org-capture-mode-hook . evil-insert-state)
         (org-capture-prepare-finalize-hook . --org-capture-align-tags))
  :custom
  (org-capture-bookmark nil)
  :init
  (cl-defun --org-capture-completing-read ()
    "Select capture template, stolen from
   https://github.com/raxod502/selectrum/wiki/Useful-Commands#user-content-org-capture-template"
    (interactive)
    (require 'org-capture)
    (require 'anaphora)
    (let (prefixes)
      (alet (mapcan (lambda (x)
                      (let ((x-keys (car x)))
                        ;; Remove prefixed keys until we get one that matches the current item.
                        (while (and prefixes
                                    (let ((p1-keys (caar prefixes)))
                                      (or (<= (length x-keys) (length p1-keys))
                                          (not (string-prefix-p p1-keys x-keys)))))
                          (pop prefixes))
                        (if (> (length x) 2)
                            (let ((desc (mapconcat #'cadr (reverse (cons x prefixes)) " | ")))
                              (list (cons (format "%-5s %s" x-keys desc) x-keys)))
                          (push x prefixes)
                          nil)))
                    (-> org-capture-templates
                        (org-capture-upgrade-templates)
                        (org-contextualize-keys org-capture-templates-contexts)))
        ;; Map the choice back to its keys; keys may contain spaces.
        (funcall #'org-capture nil (cdr (assoc (--completing-read "Capture template: "
                                                                  (mapcar #'car it)
                                                                  :require-match t)
                                               it))))))
  (evil-ex-define-cmd "aa" '--org-capture-completing-read)
  (evil-ex-define-cmd "oc" '--org-capture-completing-read)
  (evil-ex-define-cmd "nc" '--org-capture-completing-read)
  (evil-ex-define-cmd "capture" '--org-capture-completing-read)
  :config
  (cl-defun --org-capture-align-tags ()
    "Align tags in the captured entry.
The capture buffer is still narrowed to the entry at this point."
    (when (derived-mode-p 'org-mode)
      (org-align-tags t)))
  (cl-defun --select-org-agenda-file ()
    (require 'org-agenda)
    (let ((targets
           (->> org-agenda-files
                (-map-when
                 #'f-directory-p
                 #'(lambda (dir)
                     (f-files dir
                              (lambda (file)
                                (string-equal (f-ext file) "org")))))
                (-flatten))))
      (if (eq 1 (safe-length targets))
          (car targets)
        (--completing-read "Capture target: " targets
                           :require-match t))))
  (cl-defun --select-project-todo-file ()
    (require 'org-agenda)
    (require 'project)
    (if-let* ((project (project-current))
              (root (project-root project))
              (todo-file (f-join root "todo.org")))
        (progn
          (unless (f-file-p todo-file)
            (f-touch todo-file))
          todo-file)
      (error "Not in a project directory (%s)" default-directory))))

;; https://github.com/progfolio/doct
(use-package doct
  :after org-capture
  ;; No :commands: it defers loading until a doct command is called,
  ;; and nothing calls one, so :config would never register the template.
  :ensure (:host github :repo "progfolio/doct")
  :config
  (setq org-capture-templates
        (doct-add-to org-capture-templates
                     '(("Todo"
                        :keys "todo"
                        :file "~/TODO.org"
                        :datetree t
                        :template "* TODO %?\n%{scheduled}"
                        :scheduled ""
                        :children
                        ("Today" :keys "today"
                         :scheduled "SCHEDULED: %t"))))))

(cl-defun --dedent-text (text)
  (with-temp-buffer
    (insert text)
    (untabify (point-min) (point-max))
    (let ((dedent-by (indent-rigidly--current-indentation (point-min) (point-max))))
      (indent-rigidly (point-min) (point-max) (- dedent-by))
      (buffer-substring (point-min) (point-max)))))

(cl-defun --capture-template-interesting (&optional &key timestamp-format collect-tags)
  "Populates an `org-capture' template that stores interesting information.
Note that capture templates are called in the originating buffer; the one you
were at when you called for the capture.

Assumes Markdown formatting."
  (let* ((region (when (use-region-p)
                   (let* ((beg (region-beginning))
                          (end (region-end))
                          (text (buffer-substring beg end)))
                     (->> text
                          (--dedent-text)
                          ;; We do this because we return this region as part of
                          ;; an org capture template, which org will then parse
                          ;; for %'s to expand, which might cause some
                          ;; unexpected results.
                          ;;
                          ;; Org only removes the slashes if it escapes known
                          ;; org-capture template sequences, so we should escape
                          ;; only known org-capture template sequences, instead
                          ;; of unilaterally. But I don't know of any builtin
                          ;; function that does this for us. I also don't really
                          ;; feel like maintaining my own list right now, so use
                          ;; this as a stopgap for now.
                          (string-replace "%" "\\%")))))
         (filepath (pcase-exhaustive (list (project-current nil)
                                           (buffer-file-name))
                     (`(,_ nil) (buffer-name))
                     (`(nil ,name) (file-name-nondirectory name))
                     (`(,proj ,name) (file-relative-name
                                      name (project-root proj)))))
         (line-number (number-to-string (line-number-at-pos)))
         (filepath-and-line (concat filepath ":" line-number)))
    ;; (concat (format "## %s %%^{What's interesting?}\n" (format-time-string "%F"))
    (concat (when timestamp-format
              (format "%s" (format-time-string timestamp-format)))
            (when collect-tags
              " %(--read-tags)")
            (when region (concat (format "\nAt `%s`:\n" filepath-and-line)
                                 "```\n"
                                 region
                                 "```\n"))
            "\n%?")))

(cl-defun --HACK-discard-last-stored-marker ()
  "Org assumes that the capture will be done inside an `org' buffer and
helpfully does some parsing(?) if this marker is set as it should be. Remove
this assumption."
  (setq org-capture-last-stored-marker (make-marker)))

;; (with-eval-after-load 'org-capture
;;   (with-eval-after-load 'doct
;;     (setq org-capture-templates
;;           (doct-add-to
;;            org-capture-templates
;;            `(("Scratch"
;;               :keys "scratch"
;;               :type plain
;;               :function
;;               ,#'(lambda () (scratch-buffer) (goto-char (point-max)))
;;               :empty-lines-before 1
;;               :unnarrowed nil
;;               :no-save t
;;               :template
;;               ,#'--capture-template-interesting
;;               :after-finalize
;;               ,#'--HACK-discard-last-stored-marker))))))

;; (with-eval-after-load 'evil
;;   (evil-ex-define-cmd "ss" #'(lambda () (interactive)
;;                                (require 'org-capture)
;;                                (org-capture nil "scratch"))))

(provide 'config-org-capture)
