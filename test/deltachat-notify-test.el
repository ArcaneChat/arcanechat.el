;;; deltachat-notify-test.el --- Notifications through a real D-Bus session  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run by `make notify' in a graphical Emacs, in a D-Bus session of its own
;; with test/notify-service.el as the notification service, so that nothing
;; reaches the desktop of whoever runs it.  Bob writes to Alice while her chat
;; is closed; the notification must arrive, its click must open the chat, and
;; seeing the chat must close it.  The result goes to $DELTACHAT_NOTIFY_RESULT.

;;; Code:

(require 'deltachat-e2e)

(defun deltachat-notify-test--result (format &rest args)
  (with-temp-buffer
    (insert (apply #'format format args) "\n")
    (append-to-file (point-min) (point-max) (getenv "DELTACHAT_NOTIFY_RESULT"))))

(run-at-time
 1 nil
 (lambda ()
   (condition-case err
       (let* ((dir (make-temp-file "deltachat-notify" t))
              (deltachat-accounts-dir (expand-file-name "accounts" dir))
              (deltachat-rpc-server (deltachat-e2e--server)))
         (deltachat-start)
         (unless (deltachat--dbus-p) (error "No notification service on D-Bus"))
         (pcase-let ((`(,alice ,bob ,alice-chat ,bob-chat) (deltachat-e2e--pair)))
           (switch-to-buffer "*scratch*")
           (deltachat-call-sync "misc_send_text_message" bob bob-chat "are you there? <3 & more")
           (let ((deadline (+ (float-time) 30)))
             (while (and (< (float-time) deadline)
                         (not (eq (window-buffer) (deltachat--chat-buffer alice alice-chat))))
               (sit-for 0.2)))
           (deltachat-notify-test--result "opened by the click: %S"
                                          (eq (window-buffer) (deltachat--chat-buffer alice alice-chat)))
           (sit-for 2)
           (deltachat-notify-test--result "open notifications left: %d"
                                          (hash-table-count deltachat--notifications)))
         (deltachat-quit)
         (delete-directory dir t))
     (error (deltachat-notify-test--result "ERROR %S" err)))
   (kill-emacs 0)))

;;; deltachat-notify-test.el ends here
