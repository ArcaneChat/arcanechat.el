;;; arcanechat-notify-test.el --- Notifications through a real D-Bus session  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run by `make notify' in a graphical Emacs, in a D-Bus session of its own
;; with test/notify-service.el as the notification service, so that nothing
;; reaches the desktop of whoever runs it.  Bob writes to Alice while her chat
;; is closed; the notification must arrive, its click must open the chat, and
;; seeing the chat must close it.  The result goes to $ARCANECHAT_NOTIFY_RESULT.

;;; Code:

(require 'arcanechat-e2e)

(defun arcanechat-notify-test--result (format &rest args)
  (with-temp-buffer
    (insert (apply #'format format args) "\n")
    (append-to-file (point-min) (point-max) (getenv "ARCANECHAT_NOTIFY_RESULT"))))

(run-at-time
 1 nil
 (lambda ()
   (condition-case err
       (let* ((dir (make-temp-file "arcanechat-notify" t))
              (arcanechat-config-dir dir)
              (arcanechat-rpc-server (arcanechat-e2e--server)))
         (arcanechat-start)
         (unless (arcanechat--dbus-p) (error "No notification service on D-Bus"))
         (pcase-let ((`(,alice ,bob ,alice-chat ,bob-chat) (arcanechat-e2e--pair)))
           (switch-to-buffer "*scratch*")
           (arcanechat-call-sync "misc_send_text_message" bob bob-chat "are you there? <3 & more")
           (let ((deadline (+ (float-time) 30)))
             (while (and (< (float-time) deadline)
                         (not (eq (window-buffer) (arcanechat--chat-buffer alice alice-chat))))
               (sit-for 0.2)))
           (arcanechat-notify-test--result "opened by the click: %S"
                                          (eq (window-buffer) (arcanechat--chat-buffer alice alice-chat)))
           (sit-for 2)
           (arcanechat-notify-test--result "open notifications left: %d"
                                          (hash-table-count arcanechat--notifications)))
         (arcanechat-quit)
         (delete-directory dir t))
     (error (arcanechat-notify-test--result "ERROR %S" err)))
   (kill-emacs 0)))

;;; arcanechat-notify-test.el ends here
