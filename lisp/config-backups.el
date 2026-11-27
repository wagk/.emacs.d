;; -*- lexical-binding: t; -*-

;; [SLOP] Author: Claude. Extracted from local.el.
;;
;; Periodically copy files into a backup repository, then run a shell
;; command there (by default: commit and push with jj). We run this in
;; Emacs because it seemed the most expedient, but maybe not the best
;; solution.
;;
;; Usage (e.g. in local.el):
;;
;;   (require 'config-backups)
;;   (setq config-backups-directory "~/repos/backups/"
;;         config-backups-files '(("~/TODO.org"         "org/")
;;                                ("~/TODO.org_archive" "org/" :optional t)))
;;   (config-backups-mode 1)

(require 'format-spec)

(defgroup config-backups nil
  "Periodic file backups into a repository."
  :group 'personal)

(defcustom config-backups-directory "~/repos/backups/"
  "Backup destination. Relative destinations resolve against it."
  :type 'directory)

(defcustom config-backups-files nil
  "Files to back up, as a list of (SOURCE DEST . PROPS).

DEST is relative to `config-backups-directory'. A DEST ending in
\"/\" names a directory, and SOURCE's file name is appended.

PROPS is a plist. `:optional' non-nil skips a missing SOURCE;
otherwise a missing SOURCE aborts the backup before anything is
copied."
  :type '(repeat (cons file (cons string plist))))

;; TODO (pangt): abstract this to a diff check command and maybe a
;; reporting command, then the actual backup command.
(defcustom config-backups-command
  (concat "[ -z \"$(jj diff --summary)\" ] || "
          "{ stat=$(jj diff --stat --color=never | tail -n1)"
          " && jj commit -m %t"
          " && jj bookmark set master -r @-"
          " && jj git push --bookmark master"
          " && echo \"backup: $stat\"; }")
  "Shell command run in `config-backups-directory' after copying.

`%t' expands to a shell-quoted timestamp. The last output line
starting with \"backup: \" is echoed on success. The default does
nothing when there is no diff, so master only moves on change."
  :type 'string)

(defcustom config-backups-interval 60
  "Seconds between backups. Toggle `config-backups-mode' to apply."
  :type 'natnum)

(defconst config-backups--buffer "*file-backups*")

(defvar config-backups--timer nil)

(defun config-backups--resolve (spec)
  "Return (SOURCE DEST OPTIONAL) with absolute paths for SPEC."
  (pcase-let* ((`(,src ,dest . ,props) spec)
               (src (expand-file-name src))
               (dest (expand-file-name dest config-backups-directory)))
    (list src
          (if (directory-name-p dest)
              (expand-file-name (file-name-nondirectory src) dest)
            dest)
          (plist-get props :optional))))

(defun config-backups--sentinel (proc _change)
  (let ((status (process-status proc))
        (code (process-exit-status proc)))
    (cond
     ((and (eq status 'exit) (zerop code))
      (with-current-buffer (process-buffer proc)
        (goto-char (point-max))
        (when (re-search-backward "^backup: \\(.*\\)$" nil t)
          (message "backup: %s" (match-string 1)))))
     ((eq status 'exit) (message "backup exited abnormally with %d" code))
     ((eq status 'signal) (message "backup received signal %d" code)))))

(defun config-backups-run ()
  "Copy `config-backups-files' and run `config-backups-command'."
  (interactive)
  (let ((dir (expand-file-name config-backups-directory))
        (specs (mapcar #'config-backups--resolve config-backups-files)))
    (unless (file-directory-p dir)
      (user-error "Backup directory %s not found" dir))
    ;; Check everything first so a missing file never leaves a
    ;; half-updated backup.
    (pcase-dolist (`(,src ,_ ,optional) specs)
      (unless (or optional (file-exists-p src))
        (user-error "Backup source %s not found" src)))
    ;; A slow push can outlast the interval; don't stack runs.
    (if (process-live-p (get-buffer-process config-backups--buffer))
        (message "backup: previous run still in progress, skipping")
      (pcase-dolist (`(,src ,dest ,_) specs)
        (when (file-exists-p src)
          (make-directory (file-name-directory dest) t)
          (copy-file src dest :overwrite :keep-time)))
      (let ((default-directory dir)
            (cmd (format-spec config-backups-command
                              `((?t . ,(shell-quote-argument
                                        (format-time-string "%FT%H%M")))))))
        ;; Fresh buffer so the sentinel never reports a stale stat line.
        (with-current-buffer (get-buffer-create config-backups--buffer)
          (erase-buffer))
        (set-process-sentinel
         (start-process-shell-command
          config-backups--buffer config-backups--buffer cmd)
         #'config-backups--sentinel)))))

(define-minor-mode config-backups-mode
  "Run `config-backups-run' every `config-backups-interval' seconds."
  :global t
  (when (timerp config-backups--timer)
    (cancel-timer config-backups--timer))
  (setq config-backups--timer
        (and config-backups-mode
             (run-at-time t config-backups-interval #'config-backups-run))))

(provide 'config-backups)
