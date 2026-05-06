;;; claude-code-notify.el --- Mode-line notifications for Claude Code hooks -*- lexical-binding: t; -*-

(require 'cl-lib)

;; Provided by the `claude-code' package, available at runtime.
(declare-function claude-code--buffer-p "claude-code")

(defgroup claude-code-notify nil
  "Mode-line notifications for Claude Code."
  :group 'tools
  :prefix "claude-code-notify-")

(defface claude-code-notify
  '((t :foreground "white" :background "#b58900" :weight bold))
  "Face for Claude Code notification indicator."
  :group 'claude-code-notify)

(defcustom claude-code-notify-timeout 120
  "Seconds before a notification auto-clears.  nil to disable."
  :type '(choice (integer :tag "Seconds")
                 (const :tag "No timeout" nil))
  :group 'claude-code-notify)

(defvar claude-code-notify--active nil
  "Alist of active notifications.  Keys are project names (strings).
Values are plists (:type STRING :cwd STRING :timer TIMER).")

(defun claude-code-notify--mode-line ()
  "Return the mode-line string for active Claude Code notifications."
  (when claude-code-notify--active
    (mapconcat
     (lambda (entry)
       (let* ((project (car entry))
              (props   (cdr entry))
              (type    (plist-get props :type)))
         (propertize
          (format " [CC:%s] " project)
          'face 'claude-code-notify
          'help-echo (format "Claude Code %s: %s\nmouse-1: jump"
                             (if (equal type "permission_prompt")
                                 "needs permission" "waiting for input")
                             (plist-get props :cwd)))))
     claude-code-notify--active
     "")))

(defun claude-code-notify--clear (project)
  "Clear the notification for PROJECT."
  (when-let* ((entry (assoc project claude-code-notify--active)))
    (when-let* ((timer (plist-get (cdr entry) :timer)))
      (cancel-timer timer))
    (setq claude-code-notify--active
          (assoc-delete-all project claude-code-notify--active)))
  (force-mode-line-update t))

;;;###autoload
(defun claude-code-notify (project type cwd)
  "Register a notification for PROJECT of TYPE from CWD."
  (claude-code-notify--clear project)
  (let ((timer (when claude-code-notify-timeout
                 (run-at-time claude-code-notify-timeout nil
                              #'claude-code-notify--clear project))))
    (push (cons project (list :type type :cwd cwd :timer timer))
          claude-code-notify--active))
  (force-mode-line-update t)
  (message "Claude Code [%s]: %s"
           project
           (if (equal type "permission_prompt")
               "needs permission" "waiting for input")))

;;;###autoload
(defun claude-code-notify-jump ()
  "Jump to the Claude Code buffer that triggered the most recent notification."
  (interactive)
  (unless claude-code-notify--active
    (user-error "No active Claude Code notifications"))
  (let* ((entry (if (= 1 (length claude-code-notify--active))
                    (car claude-code-notify--active)
                  (let* ((choices (mapcar #'car claude-code-notify--active))
                         (pick (completing-read "Jump to CC: " choices nil t)))
                    (assoc pick claude-code-notify--active))))
         (project (car entry))
         (cwd     (plist-get (cdr entry) :cwd))
         (target  (cl-find-if
                   (lambda (buf)
                     (and (claude-code--buffer-p buf)
                          (file-in-directory-p
                           (buffer-local-value 'default-directory buf)
                           cwd)))
                   (buffer-list))))
    (claude-code-notify--clear project)
    (if target
        (funcall (or (bound-and-true-p claude-code-display-window-fn)
                     #'pop-to-buffer)
                 target)
      (user-error "No Claude Code buffer found for %s (%s)" project cwd))))

;;;###autoload
(defun claude-code-notify-dismiss ()
  "Dismiss the most recent Claude Code notification."
  (interactive)
  (if claude-code-notify--active
      (let ((project (caar claude-code-notify--active)))
        (claude-code-notify--clear project)
        (message "Dismissed notification for %s" project))
    (message "No active notifications")))

;;;###autoload
(defun claude-code-notify-install ()
  "Install the notification segment at the front of `mode-line-format'."
  (let ((segment '(:eval (claude-code-notify--mode-line))))
    (unless (member segment (default-value 'mode-line-format))
      (setq-default mode-line-format
                    (append (list (car (default-value 'mode-line-format))
                                 segment)
                            (cdr (default-value 'mode-line-format)))))))

(provide 'claude-code-notify)
;;; claude-code-notify.el ends here
