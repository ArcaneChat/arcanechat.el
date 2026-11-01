;;; notify-service.el --- A stand-in desktop notification service on D-Bus  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run in a D-Bus session of its own, as `make notify' does.  It logs every
;; notification to the file in $ARCANECHAT_NOTIFY_LOG and clicks the first one.

;;; Code:

(require 'dbus)

(defvar notify-service-log (getenv "ARCANECHAT_NOTIFY_LOG"))
(defvar notify-service-next-id 0)
(defvar notify-service-clicked nil)

(defun notify-service-log (format &rest args)
  (with-temp-buffer
    (insert (apply #'format format args) "\n")
    (append-to-file (point-min) (point-max) notify-service-log)))

(dbus-register-service :session "org.freedesktop.Notifications")
(dbus-register-method :session "org.freedesktop.Notifications" "/org/freedesktop/Notifications"
                      "org.freedesktop.Notifications" "GetCapabilities"
                      (lambda () '((:array "actions" "body" "body-markup"))))
(dbus-register-method
 :session "org.freedesktop.Notifications" "/org/freedesktop/Notifications"
 "org.freedesktop.Notifications" "Notify"
 (lambda (app replaces icon title body actions hints _timeout)
   (let ((id (if (> replaces 0) replaces (cl-incf notify-service-next-id))))
     (notify-service-log "NOTIFY id=%d replaces=%d app=%S icon=%S title=%S body=%S actions=%S category=%S"
                         id replaces app icon title body actions
                         (car (alist-get "category" hints nil nil #'equal)))
     ;; someone clicks the first one a moment later
     (unless notify-service-clicked
       (setq notify-service-clicked t)
       (run-at-time 1 nil (lambda ()
                            (notify-service-log "CLICK id=%d" id)
                            (dbus-send-signal :session nil "/org/freedesktop/Notifications"
                                              "org.freedesktop.Notifications" "ActionInvoked"
                                              :uint32 id "default"))))
     (list :uint32 id))))
(dbus-register-method
 :session "org.freedesktop.Notifications" "/org/freedesktop/Notifications"
 "org.freedesktop.Notifications" "CloseNotification"
 (lambda (id)
   (notify-service-log "CLOSE id=%d" id)
   (dbus-send-signal :session nil "/org/freedesktop/Notifications"
                     "org.freedesktop.Notifications" "NotificationClosed" :uint32 id :uint32 3)
   :ignore))

(notify-service-log "READY")
;; batch Emacs handles D-Bus events while it reads events
(while t (read-event nil nil 0.5))

;;; notify-service.el ends here
