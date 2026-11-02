;;; arcanechat.el --- ArcaneChat client on top of deltachat-rpc-server  -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))
;; Keywords: comm, chat

;;; Commentary:

;; Chat with ArcaneChat from Emacs.  `arcanechat' starts
;; deltachat-rpc-server as a subprocess on an accounts directory,
;; shows the chats of all its profiles in a list, and opens one
;; buffer per chat in which RET sends what is typed after the prompt.
;;
;; The profile is usually set up beforehand, for example by
;; `arcanechat-import-backup' with a backup exported from another device,
;; `arcanechat-add-as-second-device' with the QR code text of a phone,
;; or `arcanechat-create-profile' for a fresh profile on a chatmail relay.
;;
;; deltachat-rpc-server is taken from the `exec-path', and the directory
;; of arcanechat.el is asked for on the first start, unless they are set:
;;
;;   (setq arcanechat-rpc-server "~/.local/bin/deltachat-rpc-server"
;;         arcanechat-config-dir "~/.local/share/arcanechat-emacs")
;;
;; The profiles go into accounts in it.  An accounts directory can be open
;; in one process only, so Emacs needs one of its own, not Desktop's.
;;
;; Next to arcanechat.el lie the files it comes with: arcanechat-webxdc.py,
;; which runs apps, calls and voice recording, arcanechat-call.html, the
;; calls web app, and maps.xdc, the maps app.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'button)
(require 'tabulated-list)
(require 'text-property-search)
(require 'dom)
(require 'url-util)
(require 'dnd)

(defconst arcanechat--dir (file-name-directory (or load-file-name buffer-file-name default-directory))
  "The directory of arcanechat.el, where the files that come with it lie.")

(defun arcanechat--file (name)
  "Return the file NAME that comes with arcanechat.el, next to it."
  (let ((file (expand-file-name name arcanechat--dir)))
    (if (file-readable-p file) file
      (user-error "%s is not next to arcanechat.el; the README says how to install all its files" name))))
(declare-function svg-create "svg")
(declare-function svg-rectangle "svg")
(declare-function svg-embed "svg")
(declare-function svg-text "svg")
(declare-function svg-image "svg")

(defgroup arcanechat nil
  "ArcaneChat in Emacs."
  :group 'comm
  :prefix "arcanechat-")

(defcustom arcanechat-rpc-server nil
  "The deltachat-rpc-server program, a name on variable `exec-path' or a file name.
nil is deltachat-rpc-server on the `exec-path'."
  :type '(choice (const :tag "deltachat-rpc-server on the exec-path" nil) string))

(defcustom arcanechat-config-dir nil
  "The directory of arcanechat.el.
Its subdirectory accounts is what deltachat-rpc-server opens, with the
profiles; only that one process at a time touches it.  Next to it are the
thumbnails of the media lists and what apps keep.
nil asks for it on the first start, and offers to save the answer."
  :type '(choice (const :tag "Ask" nil) directory))

(defcustom arcanechat-history 50
  "How many messages a chat buffer shows when it opens."
  :type 'natnum)

(defcustom arcanechat-prompt "> "
  "The prompt in front of the input in a chat buffer."
  :type 'string)

(defcustom arcanechat-notify t
  "Whether arriving messages show a desktop notification.
They do when their chat is not on screen or Emacs has no focus, and
never for muted chats.  Without a notification service on D-Bus, the
message shows in the echo area instead."
  :type 'boolean)

(defcustom arcanechat-notify-sound nil
  "The sound a notification asks for, an XDG sound name; nil for none."
  :type '(choice (const :tag "No sound" nil)
                 (const :tag "Default message sound" "message-new-instant")
                 (string :tag "XDG sound name")))

(defcustom arcanechat-enter-sends t
  "Whether RET in the input sends it.
Otherwise RET starts a new line, and C-RET sends."
  :type 'boolean)

(defcustom arcanechat-color-text t
  "Whether message text is drawn in the color of its sender.
Quotes then take the color of their author.  Names are always
in their contact color."
  :type 'boolean)

(defcustom arcanechat-list-avatars t
  "Whether the chat list shows each chat's image, or its letter, in front of it.
Only in a graphical Emacs; the images are one line high."
  :type 'boolean)

(defcustom arcanechat-show-images t
  "Whether images show inline, where Emacs can display them."
  :type 'boolean)

(defcustom arcanechat-image-max-width 320
  "The largest width of an inline image, in pixels."
  :type 'natnum)

(defcustom arcanechat-webxdc-python nil
  "The Python that runs apps (webxdc) in a window, a program and its arguments.
It needs PySide6, the Qt for Python with its web engine:
`pip install PySide6'.  nil takes python3 or python if it has PySide6,
else `uv run --with PySide6 python', which fetches PySide6 the first time."
  :type '(choice (const :tag "Find one" nil) (repeat string)))

(defcustom arcanechat-webxdc-store "https://apps.testrun.org/xdcget-lock.json"
  "The index of the store of apps (webxdc) that `arcanechat-app-store' lists.
Its icons and apps are named relative to it."
  :type 'string)

(defcustom arcanechat-image-max-height 250
  "The largest height of an inline image, in pixels."
  :type 'natnum)

(defcustom arcanechat-open-file-function #'view-file-other-window
  "The function that opens an attachment, called with its file name.
The file lives in the profile's blob directory, so it is opened for viewing."
  :type 'function)

(defcustom arcanechat-external-open-command
  (pcase system-type
    ('darwin "open")
    ((or 'windows-nt 'ms-dos 'cygwin) nil)
    (_ "xdg-open"))
  "The program that opens a file in the system's application for it.
nil uses the Windows shell's open action."
  :type '(choice string (const :tag "Windows shell" nil)))

(defcustom arcanechat-timeout 60
  "Seconds to wait for an answer of deltachat-rpc-server."
  :type 'number)

(defvar arcanechat-incoming-message-functions nil
  "Functions called with ACCOUNT, CHAT and MESSAGE when a message arrives.
MESSAGE is the alist core returns for `get_message'.")

(defface arcanechat-time '((t :inherit shadow))
  "Face of the time in front of a message.")

(defface arcanechat-self '((t :inherit font-lock-keyword-face :weight bold))
  "Face of a name that core sent no color for.")

(defface arcanechat-info '((t :inherit shadow :slant italic))
  "Face of info messages, like a member joining.")

(defface arcanechat-quote '((t :inherit font-lock-comment-face))
  "Face of a quoted message.")

(defface arcanechat-failed '((t :inherit error))
  "Face of a message that could not be sent.")

(defface arcanechat-prompt '((t :inherit minibuffer-prompt))
  "Face of the prompt.")

(defface arcanechat-app-summary '((t :inherit shadow :height 0.85))
  "Face of the line under the name of an app in a chat, like \"3 votes\".")

(defface arcanechat-draft
  '((((class color) (min-colors 88) (background light)) :background "grey93" :extend t)
    (((class color) (min-colors 88) (background dark)) :background "grey20" :extend t)
    (t :inherit secondary-selection :extend t))
  "Face of what waits above the prompt: the reply, the file, a contact request.")

(defface arcanechat-separator '((t :inherit shadow :underline t :extend t))
  "Face of the line between the messages and what is being written.")

(defface arcanechat-fresh '((t :inherit bold))
  "Face of chats with new messages in the chat list.")

(defface arcanechat-header-detail '((t))
  "Face of the subtitle and the pinned message over a chat.
It has the color of the chat's name, so that it reads in a terminal too.")

(defface arcanechat-marked '((t :inherit region))
  "Face of marked chats in the chat list.")

;;;; JSON-RPC over the pipes of deltachat-rpc-server
;;
;; One JSON object per line each way.  Callbacks run from the process
;; filter, so they never wait for another answer; events are handled
;; from a timer, where waiting is allowed.

(defvar arcanechat--process nil)
(defvar arcanechat--next-id 0)
(defvar arcanechat--pending (make-hash-table))
(defvar arcanechat--partial nil "Chunks of an unfinished line, newest first.")
(defvar arcanechat--lines nil "Whole lines from the server not handled yet, oldest first.")
(defvar arcanechat--events nil)
(defvar arcanechat--draining nil)
(defvar arcanechat--core-version nil)
(defvar arcanechat--quitting nil)
(defvar arcanechat--activity nil
  "Chats with messages not seen yet, as ((ACCOUNT . CHAT) NAME . COUNT).")
(defvar arcanechat--accounts)
(defvar arcanechat--buffers)
(defvar arcanechat--chat-names)
(defvar arcanechat--generation)

(defun arcanechat--log (format &rest args)
  "Append a line made from FORMAT and ARGS to the *arcanechat-log* buffer."
  (with-current-buffer (get-buffer-create "*arcanechat-log*")
    (goto-char (point-max))
    (insert (format-time-string "%T ") (apply #'format format args) "\n")))

(defun arcanechat--parse (line)
  (condition-case nil
      (json-parse-string line :object-type 'alist :array-type 'list
                         :null-object nil :false-object nil)
    ;; half an emoji, a lone surrogate, as cut text can have, which Emacs
    ;; refuses (Emacs 30 with an error of its own): read as the replacement
    ;; character, the rest stays
    (error
     (json-parse-string (arcanechat--mend-surrogates line) :object-type 'alist :array-type 'list
                        :null-object nil :false-object nil))))

(defun arcanechat--mend-surrogates (json)
  "Return JSON with each lone UTF-16 surrogate escape replaced by U+FFFD."
  (let ((case-fold-search t))
    (replace-regexp-in-string
     "\\\\u\\(d[89ab][0-9a-f][0-9a-f]\\)\\(\\\\u\\(d[c-f][0-9a-f][0-9a-f]\\)\\)?\\|\\\\u\\(d[c-f][0-9a-f][0-9a-f]\\)"
     (lambda (m) (if (match-beginning 2) m "\\ufffd"))
     json t t)))

(defun arcanechat--filter (_proc string)
  "Split the server's output STRING into lines and handle each.
A callback that waits for an answer runs this inside itself, so the
lines and the unfinished rest are stored before any is handled, and
handled in the order they came, by whichever run is first free."
  ;; a long answer comes in many chunks; only a chunk with a newline is joined
  (if (not (string-search "\n" string))
      (push string arcanechat--partial)
    (let ((data (apply #'concat (nreverse (cons string arcanechat--partial)))) (start 0) end lines)
      (while (setq end (string-search "\n" data start))
        (when (> end start) (push (substring data start end) lines))
        (setq start (1+ end)))
      (setq arcanechat--partial (and (< start (length data)) (list (substring data start)))
            arcanechat--lines (nconc arcanechat--lines (nreverse lines)))))
  (while arcanechat--lines
    (arcanechat--handle-line (pop arcanechat--lines))))

(defun arcanechat--handle-line (line)
  (let* ((reply (condition-case err (arcanechat--parse line)
                  (error
                   (arcanechat--log "unparsable (%S): %s" err (truncate-string-to-width line 300))
                   ;; its caller hears of it, the events above all, which ask again
                   (when (string-match "\\`{\"jsonrpc\":\"2.0\",\"id\":\\([0-9]+\\)" line)
                     `((id . ,(string-to-number (match-string 1 line)))
                       (error . ((message . "unparsable reply"))))))))
         (id (alist-get 'id reply))
         (callbacks (and id (gethash id arcanechat--pending))))
    (when callbacks
      (remhash id arcanechat--pending)
      (condition-case err
          (if-let* ((failure (alist-get 'error reply)))
              (funcall (cdr callbacks) failure)
            (funcall (car callbacks) (alist-get 'result reply)))
        (error (arcanechat--log "callback of request %s failed: %S" id err))))))

(defun arcanechat--report (failure)
  (message "ArcaneChat: %s" (alist-get 'message failure)))

(defun arcanechat-call (method params &optional callback errback)
  "Call METHOD with the list PARAMS, then CALLBACK with the result.
ERRBACK gets the error object.  JSON arrays in PARAMS are vectors,
null is :null and false is :false."
  (unless (process-live-p arcanechat--process)
    (user-error "ArcaneChat is not running, start it with M-x arcanechat"))
  ;; nil would go out as {}, never what a caller means
  (when (memq nil params)
    (error "ArcaneChat %s: nil in parameters %S" method params))
  (let ((id (cl-incf arcanechat--next-id)))
    (puthash id (cons (or callback #'ignore) (or errback #'arcanechat--report))
             arcanechat--pending)
    (process-send-string
     arcanechat--process
     (concat (json-serialize `((jsonrpc . "2.0") (id . ,id) (method . ,method)
                               (params . ,(vconcat params))))
             "\n"))
    id))

(defun arcanechat--stderr-tail ()
  (if-let* ((buf (get-buffer " *arcanechat-stderr*")))
      (with-current-buffer buf
        (string-trim (buffer-substring-no-properties
                      (save-excursion (goto-char (point-max)) (forward-line -3) (point))
                      (point-max))))
    ""))

(defun arcanechat-call-sync (method &rest params)
  "Call METHOD with PARAMS and return its result, waiting for it.
Not for use in callbacks of `arcanechat-call'."
  (let (done result failure)
    (arcanechat-call method params
                    (lambda (r) (setq result r done t))
                    (lambda (e) (setq failure e done t)))
    (let ((deadline (+ (float-time) arcanechat-timeout)))
      (while (and (not done) (process-live-p arcanechat--process)
                  (< (float-time) deadline))
        (accept-process-output arcanechat--process 0.05)))
    (cond (failure (error "ArcaneChat %s: %s" method (alist-get 'message failure)))
          ((not (process-live-p arcanechat--process))
           (error "ArcaneChat %s: deltachat-rpc-server exited: %s"
                  method (arcanechat--stderr-tail)))
          ((not done) (error "ArcaneChat %s: no answer in %s seconds" method arcanechat-timeout)))
    result))

(defun arcanechat--call-k (method params k)
  "Call METHOD with PARAMS, then K with the result, or with nil after an error."
  (arcanechat-call method params k (lambda (failure) (arcanechat--report failure) (funcall k nil))))

(defun arcanechat--gather (thunks done)
  "Call each of THUNKS with a continuation.
Once all continued, call DONE with their values in order."
  (if (null thunks)
      (funcall done nil)
    (let* ((results (make-vector (length thunks) nil)) (left (length thunks)))
      (cl-loop for thunk in thunks for i from 0
               do (let ((i i))
                    (funcall thunk (lambda (value)
                                     (aset results i value)
                                     (when (zerop (cl-decf left))
                                       (funcall done (append results nil))))))))))

(defmacro arcanechat--in (buf &rest body)
  "Run BODY in BUF if it is still live."
  (declare (indent 1))
  `(when (buffer-live-p ,buf) (with-current-buffer ,buf ,@body)))

(defun arcanechat--json-text (object)
  "Return OBJECT as JSON text.  From Emacs 30 on `json-serialize' gives
UTF-8 bytes, which a request to core cannot carry in a string."
  (let ((json (json-serialize object)))
    (if (multibyte-string-p json) json (decode-coding-string json 'utf-8 t))))

(defun arcanechat--lookup (map id)
  "Return the value of the numeric key ID in the JSON object MAP."
  (alist-get (intern (number-to-string id)) map))

(defun arcanechat--sentinel (proc event)
  (arcanechat--log "deltachat-rpc-server: %s" (string-trim event))
  ;; the end of a server is reported late at times, when a new one already
  ;; runs and has requests waiting; those are none of the old one's business
  (when (and (eq proc arcanechat--process) (not (process-live-p proc)))
    (let ((failure `((message . ,(format "deltachat-rpc-server exited: %s"
                                         (arcanechat--stderr-tail))))))
      ;; on a deliberate quit nobody waits for the requests still open
      (unless arcanechat--quitting
        (maphash (lambda (_id callbacks) (ignore-errors (funcall (cdr callbacks) failure)))
                 arcanechat--pending)))
    (clrhash arcanechat--pending)
    (unless arcanechat--quitting
      (message "ArcaneChat stopped: %s" (arcanechat--stderr-tail)))
    (force-mode-line-update t)))

;;;; Events

(defvar arcanechat--poll-id nil "The id of the get_next_event_batch request waiting.")

(defun arcanechat--poll-events ()
  "Keep one get_next_event_batch request waiting for events.
A failed one is asked again a second later, so that events never stop."
  (when (process-live-p arcanechat--process)
    (setq arcanechat--poll-id
          (arcanechat-call "get_next_event_batch" nil
                          (lambda (events)
                            (setq arcanechat--events (append arcanechat--events events))
                            (run-at-time 0 nil #'arcanechat--drain-events)
                            (arcanechat--poll-events))
                          (lambda (failure)
                            (arcanechat--log "events: %S, asking again" failure)
                            (run-at-time 1 nil #'arcanechat--poll-events))))))

(defun arcanechat--drain-events ()
  ;; waiting for an answer runs timers, so a second drain could start inside the first
  (unless arcanechat--draining
    (let ((arcanechat--draining t))
      (while arcanechat--events
        (let ((event (pop arcanechat--events)))
          (condition-case err
              (arcanechat--handle-event (alist-get 'contextId event) (alist-get 'event event))
            (error (arcanechat--log "event %S failed: %S" event err))))))))

(defvar arcanechat--dirty (make-hash-table :test #'equal)
  "Chats whose buffer needs updating.
Maps (ACCOUNT . CHAT) to message ids, or to t for all of them.")
(defvar arcanechat--dirty-info nil "Chats, as (ACCOUNT . CHAT), whose name or state changed.")
(defvar arcanechat--arrived nil "Arrived messages as (ACCOUNT CHAT ID), newest first.")
(defvar arcanechat--list-stale nil "Whether the chat list needs loading again.")
(defvar arcanechat--flush-timer nil)

(defun arcanechat--schedule ()
  "Fetch what the events made stale soon, once for a burst of events."
  (unless arcanechat--flush-timer
    (setq arcanechat--flush-timer (run-at-time 0.05 nil #'arcanechat--flush))))

(defun arcanechat--watch-events ()
  "Start the events again if nothing waits for them, and a flush lost on its way.
Both would leave the buffers as they are until `revert-buffer'."
  (when (process-live-p arcanechat--process)
    (unless (and arcanechat--poll-id (gethash arcanechat--poll-id arcanechat--pending))
      (arcanechat--log "events: none waited for, asking again")
      (arcanechat--poll-events))
    (when (and arcanechat--flush-timer (not (memq arcanechat--flush-timer timer-list)))
      (arcanechat--log "flush: its timer was gone")
      (setq arcanechat--flush-timer nil)
      (arcanechat--schedule))))

(defun arcanechat--dirty-message (account chat id)
  "Note that message ID of CHAT of ACCOUNT changed; ID or CHAT 0 stands for all."
  (if (or (null chat) (zerop chat))
      (maphash (lambda (key _) (when (eql (car key) account) (puthash key t arcanechat--dirty)))
               arcanechat--buffers)
    (let* ((key (cons account chat)) (old (gethash key arcanechat--dirty)))
      (when (and (gethash key arcanechat--buffers) (not (eq old t)))
        (puthash key (if (or (null id) (zerop id)) t (cons id old)) arcanechat--dirty)))))

(defun arcanechat--handle-event (account event)
  "Note what EVENT of ACCOUNT changed, without waiting for the server."
  (let ((chat (alist-get 'chatId event)) (msg (alist-get 'msgId event)))
    (pcase (alist-get 'kind event)
      ("IncomingMsg"
       (push (list account chat msg) arcanechat--arrived)
       ;; the line over the chat changes too: when the contact was seen, and
       ;; a new description, which core can store after its ChatModified
       (when (arcanechat--chat-buffer account chat)
         (cl-pushnew (cons account chat) arcanechat--dirty-info :test #'equal))
       (arcanechat--dirty-message account chat msg)
       (setq arcanechat--list-stale t)
       (arcanechat--schedule))
      ((or "MsgsChanged" "MsgDelivered" "MsgFailed" "MsgRead" "ReactionsChanged"
           "IncomingReaction" "MsgDeleted")
       (when (equal (alist-get 'kind event) "IncomingReaction")
         (arcanechat--reaction-arrived account chat msg))
       (arcanechat--dirty-message account chat msg)
       (setq arcanechat--list-stale t)
       (arcanechat--schedule))
      ((or "ImexProgress" "ImexFileWritten") (arcanechat--backup-event account event))
      ((or "IncomingCall" "OutgoingCallAccepted" "IncomingCallAccepted" "CallEnded")
       (arcanechat--call-event account event))
      ("WebxdcRealtimeData"
       (arcanechat--app-send account msg `((op . "realtime") (data . ,(vconcat (alist-get 'data event))))))
      ("WebxdcStatusUpdate"
       (arcanechat--app-send account msg '((op . "updates")))
       ;; the app's summary may have changed; the event does not say in which chat
       (maphash (lambda (key buf)
                  (when (and (eql (car key) account) (buffer-live-p buf)
                             (with-current-buffer buf (arcanechat--message-region msg)))
                    (arcanechat--dirty-message account (cdr key) msg)
                    (arcanechat--schedule)))
                arcanechat--buffers))
      ((or "ChatModified" "ChatEphemeralTimerModified")
       (cl-pushnew (cons account chat) arcanechat--dirty-info :test #'equal)
       (setq arcanechat--list-stale t)
       (arcanechat--schedule))
      ((or "ChatlistChanged" "ChatlistItemChanged" "MsgsNoticed" "ChatDeleted")
       (setq arcanechat--list-stale t)
       (arcanechat--schedule))
      ("ContactsChanged"
       (maphash (lambda (key _) (when (eql (car key) account)
                                  (cl-pushnew key arcanechat--dirty-info :test #'equal)))
                arcanechat--buffers)
       (arcanechat--schedule))
      ("AccountsChanged"
       (setq arcanechat--accounts nil arcanechat--list-stale t)
       (arcanechat--schedule))
      ("ConnectivityChanged"
       (force-mode-line-update t)
       (arcanechat--connectivity-changed account)
       (arcanechat--proxies-changed account))
      ((or "Error" "ErrorSelfNotInGroup")
       (arcanechat--log "error: %s" (alist-get 'msg event))
       (message "ArcaneChat: %s" (alist-get 'msg event)))
      ("Warning" (arcanechat--log "warning: %s" (alist-get 'msg event))))))

(defun arcanechat--flush ()
  "Ask the server for what the events since the last flush made stale."
  (setq arcanechat--flush-timer nil)
  (let ((dirty arcanechat--dirty) (info arcanechat--dirty-info)
        (arrived (reverse arcanechat--arrived)))
    (setq arcanechat--dirty (make-hash-table :test #'equal)
          arcanechat--dirty-info nil arcanechat--arrived nil)
    (when (process-live-p arcanechat--process)
      (condition-case err
          (progn
            (maphash (lambda (key ids)
                       (when-let* ((buf (arcanechat--chat-buffer (car key) (cdr key))))
                         (if (eq ids t)
                             (arcanechat--render-async buf)
                           (arcanechat--update-async buf (sort (delete-dups ids) #'<)))))
                     dirty)
            (dolist (key info)
              (when-let* ((buf (arcanechat--chat-buffer (car key) (cdr key))))
                (arcanechat--load-info-async buf)))
            (when arrived (arcanechat--arrivals arrived))
            (when arcanechat--list-stale (arcanechat--refresh-list-async)))
        (error (arcanechat--log "flush failed: %S" err))))))

;;;; Starting and stopping

(defun arcanechat--maybe-network ()
  "Tell core the network may have changed, so it reconnects now instead of later."
  (when (process-live-p arcanechat--process)
    (arcanechat-call "maybe_network" nil)))

(defvar arcanechat--last-tick nil "When `arcanechat--tick' last ran.")
(defvar arcanechat--tick-timer nil)

(defun arcanechat--tick (&optional now)
  "Run every 30 seconds; when it runs much later, the machine slept, so reconnect.
NOW is the time to take as the present."
  (let ((now (or now (float-time))))
    (when (and arcanechat--last-tick (> (- now arcanechat--last-tick) 90))
      (arcanechat--maybe-network))
    (setq arcanechat--last-tick now)
    (arcanechat--watch-events)))

(defun arcanechat--server-program ()
  "Return the program to run as deltachat-rpc-server.
Unset and not on the `exec-path', or not running there, it is asked for,
and kept for next time if wanted."
  (let* ((program (or arcanechat-rpc-server "deltachat-rpc-server"))
         ;; a bare name is looked up on the exec-path, not in this directory
         (name (and (file-name-directory program) (expand-file-name program))))
    (or (and name (file-executable-p name) (not (file-directory-p name)) name)
        (and (not name)
             (let ((found (executable-find program)))
               (and found (or arcanechat-rpc-server (arcanechat--runs-p found)) found)))
        (if arcanechat-rpc-server
            (user-error "Cannot find %s, install it or set `arcanechat-rpc-server'" program)
          (arcanechat--ask-server-program)))))

(defun arcanechat--runs-p (program)
  "Whether PROGRAM runs, answering --version."
  (eql 0 (ignore-errors (call-process program nil nil nil "--version"))))

(defun arcanechat--ask-server-program ()
  "Ask where deltachat-rpc-server is, until it is a program that runs."
  (let (program)
    (while (not program)
      (let ((file (expand-file-name (read-file-name "deltachat-rpc-server is not on the PATH; where is it? "
                                                    nil nil t))))
        (if (and (file-executable-p file) (not (file-directory-p file)) (arcanechat--runs-p file))
            (setq program file)
          (message "%s does not run as deltachat-rpc-server" file)
          (sit-for 1))))
    (setq arcanechat-rpc-server program)
    (when (arcanechat--keep-p (format "Keep %s as `arcanechat-rpc-server' for next time? " program))
      (customize-save-variable 'arcanechat-rpc-server program))
    program))

(defun arcanechat--keep-p (prompt)
  "Ask PROMPT with one key; y is yes, RET or n is no."
  (memq (read-char-choice (concat prompt "(y or RET for no) ") '(?y ?Y ?n ?N ?\r ?\n)) '(?y ?Y)))

(defun arcanechat--accounts-path ()
  "The accounts directory deltachat-rpc-server opens: accounts in the config."
  (expand-file-name "accounts" (arcanechat--config-dir)))

(defun arcanechat--config-dir ()
  "Return `arcanechat-config-dir', asking for it when it is not set."
  (or arcanechat-config-dir
      (let ((dir (expand-file-name
                  (read-directory-name "Directory for ArcaneChat in Emacs, its profiles in accounts there: "
                                       (file-name-as-directory (locate-user-emacs-file "arcanechat"))))))
        (setq arcanechat-config-dir dir)
        (when (arcanechat--keep-p (format "Keep %s as `arcanechat-config-dir' for next time? " dir))
          (customize-save-variable 'arcanechat-config-dir dir))
        dir)))

(defun arcanechat-start ()
  "Start deltachat-rpc-server, unless it runs, on its accounts directory
in `arcanechat-config-dir'."
  (interactive)
  (unless (process-live-p arcanechat--process)
    (let ((program (arcanechat--server-program))
          (process-environment
           (cons (concat "DC_ACCOUNTS_PATH=" (arcanechat--accounts-path))
                 process-environment))
          (stderr (get-buffer-create " *arcanechat-stderr*")))
      (with-current-buffer stderr (erase-buffer))
      (setq arcanechat--partial nil arcanechat--lines nil arcanechat--events nil arcanechat--accounts nil)
      (clrhash arcanechat--pending)
      (setq arcanechat--process
            ;; the chat list holds the connection, so killing it or Emacs asks first
            (make-process :name "deltachat-rpc-server" :command (list program)
                          :buffer (arcanechat--list-buffer)
                          :connection-type 'pipe :coding 'utf-8-unix
                          :stderr stderr :filter #'arcanechat--filter
                          :sentinel #'arcanechat--sentinel))
      (when-let* ((errproc (get-buffer-process stderr)))
        (set-process-query-on-exit-flag errproc nil))
      (let ((info (arcanechat-call-sync "get_system_info")))
        (setq arcanechat--core-version (alist-get 'deltachat_core_version info)))
      (arcanechat-call-sync "start_io_for_all_accounts")
      (arcanechat--poll-events)
      (setq arcanechat--last-tick (float-time))
      (unless arcanechat--tick-timer
        (setq arcanechat--tick-timer (run-at-time 30 30 #'arcanechat--tick)))
      (add-hook 'kill-emacs-hook #'arcanechat-quit)
      (add-function :after after-focus-change-function #'arcanechat--focus-changed)
      (unless (member '(:eval (arcanechat--mode-line)) global-mode-string)
        (setq global-mode-string
              (append (or global-mode-string '("")) '((:eval (arcanechat--mode-line))))))))
  arcanechat--process)

(defun arcanechat-quit ()
  "Stop deltachat-rpc-server, which closes the profiles cleanly."
  (interactive)
  (when (process-live-p arcanechat--process)
    (maphash (lambda (_key buf) (when (buffer-live-p buf)
                                  (with-current-buffer buf (arcanechat--save-draft))))
             arcanechat--buffers)
    (setq arcanechat--quitting t)
    (ignore-errors
      (let ((arcanechat-timeout 5))
        (arcanechat-call-sync "stop_io_for_all_accounts")))
    (ignore-errors (process-send-eof arcanechat--process))
    (let ((deadline (+ (float-time) 5)))
      (while (and (process-live-p arcanechat--process) (< (float-time) deadline))
        (accept-process-output arcanechat--process 0.05)))
    (when (process-live-p arcanechat--process)
      (delete-process arcanechat--process))
    (when arcanechat--flush-timer (cancel-timer arcanechat--flush-timer))
    (when arcanechat--tick-timer (cancel-timer arcanechat--tick-timer))
    (setq arcanechat--tick-timer nil)
    (setq arcanechat--quitting nil arcanechat--flush-timer nil arcanechat--activity nil
          arcanechat--arrived nil arcanechat--dirty-info nil arcanechat--list-stale nil)
    (clrhash arcanechat--dirty)
    (clrhash arcanechat--chat-names)
    (force-mode-line-update t)))

;;;; Profiles

(defvar arcanechat--accounts nil
  "The configured profiles as a list of (ID . NAME), nil until loaded.")

(defun arcanechat--accounts ()
  (or arcanechat--accounts
      (setq arcanechat--accounts
            (cl-loop for id in (arcanechat-call-sync "get_all_account_ids")
                     for info = (arcanechat-call-sync "get_account_info" id)
                     when (equal (alist-get 'kind info) "Configured")
                     collect (cons id (arcanechat--account-name id info))))))

(defvar arcanechat--account-infos (make-hash-table)
  "The account info of each profile, for its color and image.")

(defvar arcanechat--connectivity (make-hash-table) "The connectivity of each profile, as core last said.")

(defvar arcanechat--muted-profiles (make-hash-table)
  "The profiles whose \"is_muted\" config was last seen set.")

(defun arcanechat--account-name (id info)
  (puthash id info arcanechat--account-infos)
  (or (alist-get 'displayName info) (format "profile %d" id)))

(defvar arcanechat--accounts-loads 0 "How many times the profiles were loaded.")

(defun arcanechat--with-accounts (fn)
  "Call FN with the configured profiles, loading them without waiting.
A load overtaken by a newer one, as after a profile changed, is dropped:
what it says can be from before the change."
  (if arcanechat--accounts
      (funcall fn arcanechat--accounts)
    (let ((load (cl-incf arcanechat--accounts-loads)))
      (arcanechat--call-k
       "get_all_account_ids" nil
       (lambda (ids)
         (arcanechat--gather
          (mapcar (lambda (id) (lambda (k) (arcanechat--call-k "get_account_info" (list id) k))) ids)
          (lambda (infos)
            (when (= load arcanechat--accounts-loads)
              (setq arcanechat--accounts
                    (cl-loop for id in ids for info in infos
                             when (equal (alist-get 'kind info) "Configured")
                             collect (cons id (arcanechat--account-name id info))))
              (funcall fn arcanechat--accounts)))))))))

(defvar-local arcanechat--account nil)

(defun arcanechat--context-account ()
  "Return the profile of the line in the chat list, or of this buffer, or nil."
  (if (derived-mode-p 'arcanechat-list-mode)
      (let ((id (tabulated-list-get-id)))
        (if (keywordp (car-safe id)) (cadr id) (car-safe id)))
    arcanechat--account))

(defun arcanechat--read-account (&optional prompt)
  "Return the id of a profile, asking with PROMPT when there are several.
An empty answer takes the profile of the line in the chat list,
or of this buffer."
  (let* ((accounts (arcanechat--accounts))
         (choices (mapcar (lambda (a) (format "%d %s" (car a) (cdr a))) accounts))
         (here (assq (arcanechat--context-account) accounts))
         (default (and here (format "%d %s" (car here) (cdr here)))))
    (cond ((null accounts) (user-error "No profile in %s yet" (arcanechat--accounts-path)))
          ((null (cdr accounts)) (caar accounts))
          (t (string-to-number
              (completing-read (format-prompt (or prompt "Profile") (and here (cdr here)))
                               choices nil t nil nil default))))))

(defun arcanechat--new-account (setup)
  "Add a profile, call SETUP with its id, start it and return the id.
A profile whose setup fails is removed again."
  (arcanechat-start)
  (let ((account (arcanechat-call-sync "add_account")))
    (condition-case err
        (let ((arcanechat-timeout (max arcanechat-timeout 600)))
          (funcall setup account))
      (error (ignore-errors (arcanechat-call-sync "remove_account" account))
             (signal (car err) (cdr err))))
    (arcanechat-call-sync "start_io" account)
    (setq arcanechat--accounts nil)
    (arcanechat--chatlist-changed)
    account))

(defun arcanechat-add-profile (qr name &optional avatar)
  "Add a profile called NAME, with the image AVATAR, on the relays of QR.
QR is an invite link or a relay code; empty, core takes the chatmail
relay that answers fastest.  Name and image are set before the relays."
  (interactive
   (let* ((qr (read-string "Invite link or relay code (empty for the fastest relay): "))
          (name (read-string "Your name: ")))
     (when (string-empty-p (string-trim name)) (user-error "A profile needs a name"))
     (list qr name (read-file-name "Your image (empty for none): " nil ""))))
  (let ((qr (string-trim (or qr "")))
        (name (string-trim name))
        (avatar (and avatar (not (string-empty-p avatar)) (expand-file-name avatar))))
    (when (string-empty-p name) (user-error "A profile needs a name"))
    (message "Making the profile %s…" name)
    (prog1 (arcanechat--new-account
            (lambda (account)
              (arcanechat-call-sync "set_config" account "displayname" name)
              (when avatar (arcanechat-call-sync "set_config" account "selfavatar" avatar))
              (arcanechat-call-sync "init_transports" account (if (string-empty-p qr) :null qr))))
      (message "Made the profile %s" name))))

(defun arcanechat-create-profile (relay name)
  "Create a new profile called NAME on the chatmail RELAY, like nine.testrun.org."
  (interactive "sChatmail relay: \nsYour name: ")
  (arcanechat--new-account
   (lambda (account)
     (arcanechat-call-sync "set_config" account "displayname" name)
     (arcanechat-call-sync "add_transport_from_qr" account (concat "dcaccount:" relay)))))

(defun arcanechat-import-backup (file &optional passphrase)
  "Add the profile from the backup FILE that another device exported.
PASSPHRASE is that of an encrypted backup.
This becomes a second device of that profile."
  (interactive "fBackup file: ")
  (arcanechat--new-account
   (lambda (account)
     (arcanechat-call-sync "import_backup" account (expand-file-name file)
                          (or passphrase :null)))))

(defun arcanechat-add-as-second-device (qr)
  "Make this device a second device of a profile another device offers with QR.
QR is the text of the QR code that \"Add Second Device\" there shows."
  (interactive "sQR code text from \"Add Second Device\": ")
  (arcanechat--new-account
   (lambda (account) (arcanechat-call-sync "get_backup" account (string-trim qr)))))

(defun arcanechat-invite-link (account)
  "Copy the invite link of ACCOUNT, which others open to chat with it."
  (interactive (list (arcanechat--read-account)))
  (let ((link (arcanechat-call-sync "get_chat_securejoin_qr_code" account :null)))
    (kill-new link)
    (message "Copied invite link: %s" link)
    link))

(defun arcanechat-join (account link)
  "Open the invite LINK of a contact or group with ACCOUNT, and open the chat."
  (interactive (list (arcanechat--read-account) (read-string "Invite link: ")))
  (let ((chat (arcanechat-call-sync "secure_join" account (string-trim link))))
    (arcanechat--chatlist-changed)
    (when (called-interactively-p 'any)
      (arcanechat-open-chat account chat))
    chat))

;;;; Chat buffers

(defvar arcanechat--buffers (make-hash-table :test #'equal)
  "Chat buffers by (ACCOUNT . CHAT).")

(defvar arcanechat--chat-names (make-hash-table :test #'equal)
  "Chat names by (ACCOUNT . CHAT), as far as seen.")

(defvar-local arcanechat--generation 0
  "Counts the loads of a buffer, so that only the newest one fills it.")

(defvar-local arcanechat--chat nil)
(defvar-local arcanechat--info nil "The full chat info of the buffer's chat.")
(defvar-local arcanechat--prompt-marker nil)
(defvar-local arcanechat--input-marker nil)
(defvar-local arcanechat--attachment nil
  "The file to send with the next message, as (FILE . NAME).
It shows above the prompt.")
(defvar-local arcanechat--read-counts nil
  "How many have read each of my messages in a group or channel, by id.")
(defvar-local arcanechat--counts-wanted nil "The messages whose read count to ask for.")
(defvar arcanechat--redrawing nil
  "Non-nil while a message is drawn anew for what was fetched after drawing it.")
(defvar-local arcanechat--webxdc nil
  "For each app message by id, (INFO . ICON): its webxdc info and icon bytes.")
(defvar-local arcanechat--webxdc-wanted nil "The app messages whose info to ask for.")
(defvar-local arcanechat--draft-app nil
  "The app waiting to be sent, as its draft in core says: (NAME SUMMARY ICON).")

(defvar-local arcanechat--attachment-viewtype nil
  "The view type of the file to send, like \"Webxdc\", when core should not guess it.")
(defvar-local arcanechat--attachment-vcard nil
  "When the file to send is a contact's vCard, that contact as core parsed it.")
(defvar-local arcanechat--quote nil "The message id the next message replies to.")
(defvar-local arcanechat--quote-info nil
  "What the reply above the prompt shows, as (AUTHOR COLOR TEXT).")
(defvar-local arcanechat--count nil)
(defvar-local arcanechat--description nil "The description of a group or channel.")

(defvar arcanechat-chat-mode-map (make-sparse-keymap) "Keymap of `arcanechat-chat-mode'.")

;; bound outside the defvar, so that loading a new version updates them
(let ((map arcanechat-chat-mode-map))
  (define-key map (kbd "RET") #'arcanechat-return)
  (define-key map (kbd "C-<return>") #'arcanechat-control-return)
  (define-key map (kbd "S-<return>") #'newline)
  ;; a terminal sends RET for S-RET and C-RET
  (define-key map (kbd "M-RET") #'newline)
  (define-key map (kbd "C-c C-r") #'arcanechat-reply)
  (define-key map (kbd "C-c C-u") #'arcanechat-cancel-reply)
  (define-key map (kbd "C-c M-r") #'arcanechat-reply-privately)
  (define-key map (kbd "C-c C-a") #'arcanechat-attach)
  (define-key map (kbd "C-c C-e") #'arcanechat-react)
  (define-key map (kbd "C-c C-w") #'arcanechat-edit)
  (define-key map (kbd "C-c M-w") #'arcanechat-copy-text)
  (define-key map (kbd "C-c M-W") #'arcanechat-copy-image)
  (define-key map (kbd "C-c C-k") #'arcanechat-delete)
  (define-key map (kbd "C-c C-o") #'arcanechat-open-attachment)
  (define-key map (kbd "C-c M-o") #'arcanechat-pinned-open)
  (define-key map (kbd "C-c C-s") #'arcanechat-save-attachment)
  (define-key map (kbd "C-c C-x") #'arcanechat-open-attachment-externally)
  (define-key map (kbd "C-c C-d") #'arcanechat-download)
  (define-key map (kbd "C-c C-p") #'arcanechat-load-more)
  (define-key map (kbd "C-c C-y") #'arcanechat-accept)
  (define-key map (kbd "C-c C-q") #'arcanechat-leave-chat)
  (define-key map (kbd "C-c C-n") #'arcanechat-chat-profile)
  (define-key map (kbd "C-c C-v") #'arcanechat-chat-settings)
  (define-key map (kbd "C-c C-b") #'arcanechat-pinned-list)
  (define-key map (kbd "C-c C-j") #'arcanechat-pinned-next)
  (define-key map (kbd "C-c C-t") #'arcanechat-pin)
  (define-key map (kbd "C-c C-f") #'arcanechat-forward)
  (define-key map (kbd "C-c M-f") #'arcanechat-share)
  (define-key map (kbd "C-c M-h") #'arcanechat-show-full-message)
  (define-key map (kbd "C-c M-y") #'arcanechat-paste-image)
  (define-key map (kbd "C-c M-t") #'arcanechat-paste-text-file)
  (define-key map (kbd "C-c M-a") #'arcanechat-attach-contact)
  (define-key map (kbd "C-c C-z") #'arcanechat-open-app)
  (define-key map (kbd "C-c M-c") #'arcanechat-start-call)
  (define-key map (kbd "C-c M-e") #'arcanechat-reactions)
  (define-key map (kbd "C-c M-s") #'arcanechat-read-receipts)
  (define-key map (kbd "C-c M-n") #'arcanechat-clone-chat)
  (define-key map (kbd "C-c M-m") #'arcanechat-media)
  (define-key map (kbd "C-c M-v") #'arcanechat-record-voice)
  (define-key map (kbd "C-c M-p") #'arcanechat-take-photo)
  (define-key map (kbd "C-c M-i") #'arcanechat-message-info)
  (define-key map (kbd "C-c M-x") #'arcanechat-app-store)
  (define-key map (kbd "C-c M-l") #'arcanechat-open-map)
  (define-key map [remap yank] #'arcanechat-yank)
  (define-key map (kbd "C-c C-m") #'arcanechat-mark-message)
  (define-key map (kbd "C-c C-/") #'arcanechat-search-messages)
  ;; a terminal sends C-_ for C-/
  (define-key map (kbd "C-c C-_") #'arcanechat-search-messages)
  (define-key map (kbd "C-c C-SPC") #'arcanechat-next-unread))

(define-derived-mode arcanechat-chat-mode text-mode "AC"
  "Major mode of an ArcaneChat chat.
Type after the prompt and press RET to send.
\\{arcanechat-chat-mode-map}"
  ;; % in a chat name or description is no mode line escape
  ;; the name on the tab line, so that the header line under it can show
  ;; the pinned messages
  (setq-local tab-line-format '(:eval (arcanechat--header-display)))
  (setq-local header-line-format nil)
  ;; revert-buffer draws the chat anew, keeping the input
  (setq-local revert-buffer-function (lambda (&rest _) (arcanechat--load-info) (arcanechat--render)))
  (visual-line-mode 1)
  ;; the no-break spaces of the reactions look like spaces
  (setq-local nobreak-char-display nil)
  ;; M-x yank-media pastes an image from the clipboard as the file to send
  (when (fboundp 'yank-media-handler)
    (yank-media-handler "image/.*" #'arcanechat--yank-image))
  ;; a file dropped from a file manager waits to be sent, as C-c C-a puts it
  (setq-local dnd-protocol-alist (cons '("^file:" . arcanechat--drop-file) dnd-protocol-alist))
  (add-hook 'window-buffer-change-functions #'arcanechat--shown nil t)
  (add-hook 'kill-buffer-hook #'arcanechat--forget nil t))

(defvar-local arcanechat--deleted nil "Whether the buffer's chat was deleted.")

(defun arcanechat--forget ()
  (unless arcanechat--deleted (arcanechat--save-draft))
  (remhash (cons arcanechat--account arcanechat--chat) arcanechat--buffers))

(defun arcanechat--chat-buffer (account chat &optional create)
  "Return the buffer of CHAT of ACCOUNT, making it if CREATE."
  (let ((buf (gethash (cons account chat) arcanechat--buffers)))
    (cond ((buffer-live-p buf) buf)
          (create
           (let* ((header (arcanechat--wait-for
                           (lambda (k) (arcanechat--fetch-header account chat k))))
                  (buf (generate-new-buffer
                        (format "*ac: %s*" (alist-get 'name (plist-get header :info))))))
             (puthash (cons account chat) buf arcanechat--buffers)
             (with-current-buffer buf
               (arcanechat-chat-mode)
               (setq arcanechat--account account arcanechat--chat chat
                     arcanechat--count arcanechat-history)
               (arcanechat--set-header header)
               (arcanechat--render)
               (arcanechat--load-draft))
             buf)))))

(defun arcanechat-open-chat (account chat)
  "Show the buffer of CHAT of ACCOUNT."
  (let ((buf (arcanechat--chat-buffer account chat t)))
    (pop-to-buffer-same-window buf)
    (arcanechat--seen buf)
    buf))

(defun arcanechat--wait-for (start)
  "Call START with a continuation, wait until it is called, return its value.
Not for use in callbacks of `arcanechat-call'."
  (let (done value (deadline (+ (float-time) arcanechat-timeout)))
    (funcall start (lambda (v) (setq value v done t)))
    (while (and (not done) (process-live-p arcanechat--process) (< (float-time) deadline))
      (accept-process-output arcanechat--process 0.05))
    (unless done (error "ArcaneChat: no answer in %s seconds" arcanechat-timeout))
    value))

;;;; The line over a chat

(defvar-local arcanechat--subtitle nil
  "What the line over a chat says under its name, like \"3 members\".")
(defvar-local arcanechat--avatar nil "The image file of the chat, if it has one.")
(defvar-local arcanechat--header-cache nil "The last drawn header as (KEY . IMAGE).")
(defvar-local arcanechat--pinned nil "The pinned messages of the chat, most recent first.")
(defvar-local arcanechat--pinned-index 0
  "Which pinned message the banner shows, 0 the most recent.")

(defun arcanechat--described-p (info)
  "Whether the chat of INFO can have a description: groups and channels."
  (member (alist-get 'chatType info) '("Group" "OutBroadcast" "InBroadcast")))

(defun arcanechat--fetch-header (account chat k)
  "Fetch what the line over CHAT of ACCOUNT shows, then call K with it as a plist.
The plist has :info, the full chat, :description, :subtitle, :avatar,
and :pinned, the pinned messages most recent first."
  (arcanechat--call-k
   "get_full_chat_by_id" (list account chat)
   (lambda (full)
     (let* ((members (alist-get 'contactIds full))
            (single (and full (equal (alist-get 'chatType full) "Single")
                         (not (alist-get 'isSelfTalk full)) (not (alist-get 'isDeviceChat full))
                         members)))
       (arcanechat--gather
        (list (lambda (k2) (if single
                               (arcanechat--call-k "get_contact" (list account (car members)) k2)
                             (funcall k2 nil)))
              (lambda (k2) (if (arcanechat--described-p full)
                               (arcanechat--call-k "get_chat_description" (list account chat) k2)
                             (funcall k2 nil)))
              (lambda (k2) (arcanechat--fetch-pinned account chat k2)))
        (lambda (results)
          (funcall k (list :info full :description (cadr results)
                           :subtitle (and full (arcanechat--subtitle full (car results)))
                           :avatar (alist-get 'profileImage full)
                           :pinned (nth 2 results)))))))))

(defun arcanechat--fetch-pinned (account chat k)
  "Call K with the pinned messages of CHAT of ACCOUNT, most recent first."
  (arcanechat--call-k
   "get_pinned_messages" (list account chat)
   (lambda (ids)
     (if (null ids)
         (funcall k nil)
       (arcanechat--call-k "get_messages" (list account (vconcat ids))
                          ;; core lists them oldest first
                          (lambda (msgs)
                            (arcanechat--gather
                             (mapcar (lambda (msg) (lambda (k2) (arcanechat--pinned-extras account msg k2)))
                                     (delq nil (mapcar (lambda (id) (arcanechat--lookup msgs id)) (reverse ids))))
                             k)))))))

(defun arcanechat--pinned-visual-p (msg)
  "Whether MSG shows in the banner as a thumbnail: an image or an app."
  (member (alist-get 'viewType msg) '("Image" "Gif" "Sticker" "Webxdc")))

(defun arcanechat--pinned-extras (account msg k)
  "Call K with MSG of ACCOUNT and what its banner shows: the summary core
writes for it, without the type and \"forwarded\" where a thumbnail shows,
and the icon of an app."
  (let ((id (alist-get 'id msg)) (visual (arcanechat--pinned-visual-p msg)))
    (arcanechat--gather
     (list (lambda (k2)
             (arcanechat--call-k "get_message_summary_text"
                                (list account id (if visual :false t) (if visual :false t) 100) k2))
           (lambda (k2)
             (if (not (and (equal (alist-get 'viewType msg) "Webxdc") (arcanechat--images-p)))
                 (funcall k2 nil)
               (arcanechat-call "get_webxdc_info" (list account id)
                               (lambda (info)
                                 (if (not (alist-get 'icon info)) (funcall k2 nil)
                                   (arcanechat-call "get_webxdc_blob" (list account id (alist-get 'icon info))
                                                   (lambda (b64) (funcall k2 (ignore-errors (arcanechat--base64-bytes b64))))
                                                   (lambda (_) (funcall k2 nil)))))
                               (lambda (_) (funcall k2 nil))))))
     (lambda (results)
       (funcall k (append `((arcanechat-summary . ,(car results)) (arcanechat-icon . ,(cadr results))) msg))))))

(defun arcanechat--set-header (header)
  "Take HEADER from `arcanechat--fetch-header' for this buffer."
  (when-let* ((info (plist-get header :info)))
    (setq arcanechat--info info
          arcanechat--description (plist-get header :description)
          arcanechat--subtitle (plist-get header :subtitle)
          arcanechat--avatar (plist-get header :avatar)
          arcanechat--pinned (plist-get header :pinned)
          arcanechat--pinned-index (if (< arcanechat--pinned-index (length arcanechat--pinned))
                                      arcanechat--pinned-index 0)
          header-line-format (and arcanechat--pinned '(:eval (arcanechat--pinned-display))))
    (puthash (cons arcanechat--account arcanechat--chat) (alist-get 'name info) arcanechat--chat-names)
    ;; a contact request shows above the prompt
    (when arcanechat--input-marker (arcanechat--draw-prompt))
    (force-mode-line-update)))

(defun arcanechat--load-info ()
  (arcanechat--set-header (arcanechat--wait-for
                          (lambda (k) (arcanechat--fetch-header arcanechat--account arcanechat--chat k)))))

(defun arcanechat--load-info-async (buf)
  (with-current-buffer buf
    (arcanechat--fetch-header arcanechat--account arcanechat--chat
                             (lambda (header) (arcanechat--in buf (arcanechat--set-header header))))))

;;;; Pinned messages

(defun arcanechat--pinned-banner (&optional width)
  "Return the banner of the pinned messages, cut to WIDTH.
It reads like \"1/4 | text\", 1 being the most recent, the text the summary
core writes; an image or an app has its thumbnail or icon before it."
  (when arcanechat--pinned
    (let* ((msg (nth arcanechat--pinned-index arcanechat--pinned))
           (head (format "%d/%d | " (1+ arcanechat--pinned-index) (length arcanechat--pinned)))
           (image (arcanechat--pinned-image msg))
           (text (or (alist-get 'arcanechat-summary msg) ""))
           (room (- (or width (window-width)) (length head)
                    (if image (1+ (ceiling (- (* 2 (frame-char-height)) 4) (float (frame-char-width)))) 0))))
      (concat head (when image (concat image " ")) (arcanechat--fit text (max 4 room))))))

(defvar-local arcanechat--pinned-images nil "The thumbnails of the banner, by message id.")

(defun arcanechat--pinned-image (msg)
  "The thumbnail of the pinned MSG, as big as a contact's image, or nil."
  (when (and (arcanechat--pinned-visual-p msg) (arcanechat--images-p t))
    (unless arcanechat--pinned-images (setq arcanechat--pinned-images (make-hash-table :test #'equal)))
    (let ((key (cons (alist-get 'id msg) (alist-get 'arcanechat-icon msg)))
          (file (alist-get 'file msg))
          (icon (alist-get 'arcanechat-icon msg))
          (side (- (* 2 (frame-char-height)) 4)))
      (or (gethash key arcanechat--pinned-images)
          (puthash key
                   (cond (icon (arcanechat--avatar-image 2 :data icon))
                         ((and file (equal (alist-get 'downloadState msg) "Done")
                               (not (equal (alist-get 'viewType msg) "Webxdc")))
                          ;; the kept thumbnail of the gallery if there is one, not a whole photo
                          (let ((thumb (arcanechat--thumb-file file)))
                            (propertize " " 'display (arcanechat--thumb-image
                                                      (if (and thumb (file-exists-p thumb)) thumb file) side)))))
                   arcanechat--pinned-images)))))

(defvar arcanechat-pinned-banner-map
  (let ((map (make-sparse-keymap)))
    (define-key map [header-line mouse-1] #'arcanechat-pinned-next)
    map)
  "Keymap of the banner of the pinned messages.")

(defun arcanechat--pinned-display ()
  (when-let* ((banner (arcanechat--pinned-banner (1- (window-width)))))
    (propertize (string-replace "%" "%%" banner)
                'face 'arcanechat-header-detail 'mouse-face 'highlight 'keymap arcanechat-pinned-banner-map
                'help-echo "go to this message, C-c C-j too; C-c M-o opens its file, C-c C-b shows them all")))

(defun arcanechat--goto-message (id)
  "Put point on message ID, loading older messages if it is not shown yet."
  (unless (arcanechat--message-region id)
    (let* ((all (arcanechat-call-sync "get_message_ids" arcanechat--account arcanechat--chat :false :false))
           (from-end (length (memql id all))))
      (when (> from-end arcanechat--count)
        (setq arcanechat--count from-end)
        (arcanechat--render))))
  (if-let* ((region (arcanechat--message-region id)))
      (progn (goto-char (car region))
             (dolist (w (get-buffer-window-list (current-buffer) nil t))
               (set-window-point w (point))))
    (message "That message is not in this chat any more")))

(defun arcanechat-pinned-next (&optional event)
  "Go to the pinned message the banner shows, then let it show the next older one.
After the oldest comes the newest again.  EVENT is the click on the banner."
  (interactive (list last-nonmenu-event))
  (with-current-buffer (if (mouse-event-p event) (window-buffer (posn-window (event-start event)))
                         (current-buffer))
    (when arcanechat--pinned
      (arcanechat--goto-message (alist-get 'id (nth arcanechat--pinned-index arcanechat--pinned)))
      (setq arcanechat--pinned-index (mod (1+ arcanechat--pinned-index) (length arcanechat--pinned)))
      (force-mode-line-update))))

(defvar arcanechat-pinned-mode-map (make-sparse-keymap) "Keymap of `arcanechat-pinned-mode'.")

(let ((map arcanechat-pinned-mode-map))
  (define-key map (kbd "RET") #'arcanechat-pinned-goto))

(define-derived-mode arcanechat-pinned-mode special-mode "ArcaneChat pinned"
  "The pinned messages of a chat, drawn as in the chat; RET goes to one there.
\\{arcanechat-pinned-mode-map}"
  (visual-line-mode 1)
  (setq-local nobreak-char-display nil))

(defvar-local arcanechat--pinned-chat nil "The chat buffer whose pinned messages these are.")

(defun arcanechat-pinned-list ()
  "Show the pinned messages of this chat as the chat shows them, oldest first.
RET on one goes to it in the chat."
  (interactive)
  (unless arcanechat--pinned (user-error "No pinned messages in this chat"))
  (let ((chat (current-buffer))
        (account arcanechat--account)
        (pinned (reverse arcanechat--pinned))
        (buf (get-buffer-create (format "*ac pinned: %s*" (alist-get 'name arcanechat--info)))))
    (with-current-buffer buf
      (arcanechat-pinned-mode)
      ;; the buttons in the messages, like reactions, act for this account
      (setq arcanechat--account account arcanechat--pinned-chat chat)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (dolist (msg pinned) (insert (arcanechat--format-message msg))))
      (goto-char (point-min)))
    (pop-to-buffer buf)
    buf))

(defun arcanechat-pinned-goto ()
  "Go to the pinned message at point in its chat."
  (interactive)
  (let ((id (or (get-text-property (point) 'arcanechat-msg) (user-error "No message here")))
        (chat arcanechat--pinned-chat))
    (unless (buffer-live-p chat) (user-error "The chat is closed"))
    (pop-to-buffer chat)
    (arcanechat--goto-message id)))

(defvar arcanechat-search-mode-map (make-sparse-keymap) "Keymap of `arcanechat-search-mode'.")

(let ((map arcanechat-search-mode-map))
  (define-key map (kbd "/") #'arcanechat-search-again))

(define-derived-mode arcanechat-search-mode arcanechat-pinned-mode "ArcaneChat found"
  "The messages of a chat matching a search, drawn as in the chat.
RET goes to one there, / searches again.
\\{arcanechat-search-mode-map}")

(defun arcanechat-search-messages (query)
  "Show the messages of this chat matching QUERY, oldest first.
RET on one goes to it in the chat, / searches again."
  (interactive (list (read-string "Search messages: ")))
  (let* ((query (string-trim query))
         (chat (current-buffer))
         (account arcanechat--account)
         (ids (if (string-empty-p query) (user-error "Nothing to search for")
                (arcanechat-call-sync "search_messages" account query arcanechat--chat)))
         (msgs (and ids (arcanechat-call-sync "get_messages" account (vconcat ids))))
         (found (sort (delq nil (mapcar (lambda (id) (arcanechat--lookup msgs id)) ids))
                      (lambda (a b)
                        (let ((ta (or (alist-get 'timestamp a) 0)) (tb (or (alist-get 'timestamp b) 0)))
                          (or (< ta tb) (and (= ta tb) (< (alist-get 'id a) (alist-get 'id b))))))))
         (buf (get-buffer-create (format "*ac search: %s*" (alist-get 'name arcanechat--info)))))
    (unless found (user-error "No message here matches %s" query))
    (with-current-buffer buf
      (arcanechat-search-mode)
      (setq arcanechat--account account arcanechat--pinned-chat chat
            mode-name (format "ArcaneChat found[%s: %d]" query (length found)))
      (let ((inhibit-read-only t) (case-fold-search t))
        (erase-buffer)
        (dolist (msg found) (insert (arcanechat--format-message msg)))
        (goto-char (point-min))
        (while (search-forward query nil t)
          (overlay-put (make-overlay (match-beginning 0) (match-end 0)) 'face 'match)))
      (goto-char (point-min)))
    (pop-to-buffer buf)
    buf))

(defun arcanechat-search-again (query)
  "Search the chat of these messages for QUERY instead."
  (interactive (list (read-string "Search messages: ")))
  (let ((chat arcanechat--pinned-chat) (old (current-buffer)))
    (unless (buffer-live-p chat) (user-error "The chat is closed"))
    (with-current-buffer chat (arcanechat-search-messages query))
    (unless (eq old (window-buffer)) (kill-buffer old))))

(defvar arcanechat-found-mode-map (make-sparse-keymap) "Keymap of `arcanechat-found-mode'.")

(let ((map arcanechat-found-mode-map))
  (define-key map (kbd "RET") #'arcanechat-found-goto)
  (define-key map (kbd "/") #'arcanechat-list-search-messages)
  (define-key map (kbd "C-c /") #'arcanechat-list-search-messages))

(define-derived-mode arcanechat-found-mode special-mode "ArcaneChat found"
  "The messages of all chats of all profiles matching a search.
RET goes to one in its chat, / searches again.
\\{arcanechat-found-mode-map}"
  (visual-line-mode 1)
  (setq-local nobreak-char-display nil))

(defun arcanechat-list-search-messages (query &optional account)
  "Show the messages of all chats of all profiles matching QUERY, or with
a prefix argument only those of ACCOUNT, the profile of the line.
They come by profile, then by chat, the chat with the newest match first;
RET on one goes to it in its chat."
  (interactive
   (let ((account (and current-prefix-arg
                       (or (car (get-text-property (point) 'arcanechat-found))
                           (if (derived-mode-p 'arcanechat-list-mode) (arcanechat--list-profile-at-point)
                             (arcanechat--read-account))))))
     (list (read-string (if account (format "Search the messages of %s: " (arcanechat--profile-name account))
                          "Search all messages: "))
           account)))
  (let* ((query (if (string-empty-p (string-trim query)) (user-error "Nothing to search for") (string-trim query)))
         (accounts (if account (list (assq account (arcanechat--accounts))) (arcanechat--accounts)))
         (results (mapcar (lambda (account)
                            (let ((ids (arcanechat-call-sync "search_messages" (car account) query :null)))
                              (list account (length ids)
                                    (and ids (arcanechat-call-sync "get_messages" (car account) (vconcat ids)))
                                    ids)))
                          accounts))
         (total (apply #'+ (mapcar #'cadr results)))
         ;; core gives at most 1000 per profile
         (more (seq-some (lambda (r) (>= (cadr r) 1000)) results))
         (buf (get-buffer-create "*ac search*")))
    (when (zerop total) (user-error "No message matches %s" query))
    (with-current-buffer buf
      (arcanechat-found-mode)
      (setq mode-name (format "ArcaneChat found[%s: %d%s]" query total (if more "+" "")))
      (let ((inhibit-read-only t) (case-fold-search t))
        (erase-buffer)
        (pcase-dolist (`(,account ,count ,msgs ,ids) results)
          (when (> count 0)
            (when (cdr accounts)
              (let ((color (alist-get 'color (gethash (car account) arcanechat--account-infos))))
                (insert (propertize (cdr account) 'face (if color `(:foreground ,color :weight bold) 'bold)) "\n")))
            (let ((chats (seq-group-by (lambda (m) (alist-get 'chatId m))
                                       (delq nil (mapcar (lambda (id) (arcanechat--lookup msgs id)) ids))))
                  (newest (lambda (c) (apply #'max (mapcar (lambda (m) (or (alist-get 'timestamp m) 0)) (cdr c))))))
              (dolist (chat (sort chats (lambda (a b) (> (funcall newest a) (funcall newest b)))))
                (insert (propertize (arcanechat--chat-name (car account) (car chat)) 'face 'bold) "\n")
                (dolist (msg (sort (cdr chat) (lambda (a b) (< (or (alist-get 'timestamp a) 0)
                                                               (or (alist-get 'timestamp b) 0)))))
                  (let ((start (point)))
                    (insert (arcanechat--format-message msg))
                    ;; buttons would act for another profile; RET goes to the message
                    (remove-list-of-text-properties start (point) '(button category keymap action mouse-face))
                    (put-text-property start (point) 'arcanechat-found (list (car account) (car chat)))))))))
        (goto-char (point-min))
        (while (search-forward query nil t)
          (overlay-put (make-overlay (match-beginning 0) (match-end 0)) 'face 'match)))
      (goto-char (point-min)))
    (pop-to-buffer buf)
    buf))

(defun arcanechat--chat-name (account chat)
  "Return the name of CHAT of ACCOUNT, asking core once."
  (or (gethash (cons account chat) arcanechat--chat-names)
      (puthash (cons account chat)
               (or (alist-get 'name (arcanechat-call-sync "get_basic_chat_info" account chat)) "?")
               arcanechat--chat-names)))

(defun arcanechat-found-goto ()
  "Go to the message at point in its chat."
  (interactive)
  (pcase-let ((`(,account ,chat) (or (get-text-property (point) 'arcanechat-found) (user-error "No message here")))
              (id (get-text-property (point) 'arcanechat-msg)))
    (arcanechat-open-chat account chat)
    (arcanechat--goto-message id)))

(defun arcanechat-pin ()
  "Pin the message at point, or unpin it if it is pinned."
  (interactive)
  (let* ((id (arcanechat--msg-at-point))
         (pinned (alist-get 'isPinned (arcanechat--fetch arcanechat--account id))))
    (arcanechat-call-sync "set_pinned_message_state" arcanechat--account id (if pinned :false t))
    (message (if pinned "Unpinned" "Pinned"))
    (arcanechat--load-info)))

(defun arcanechat--count-of (n one other)
  (format (if (= n 1) one other) n))

(defun arcanechat--duration (seconds)
  "Say SECONDS in the largest unit that divides them, as \"2 hours\"."
  (cl-loop for (unit . n) in '(("year" . 31536000) ("week" . 604800) ("day" . 86400)
                               ("hour" . 3600) ("minute" . 60) ("second" . 1))
           when (zerop (% seconds n))
           return (arcanechat--count-of (/ seconds n) (concat "%d " unit) (concat "%d " unit "s"))))

(defun arcanechat--title (info)
  "Return the name of the chat INFO, with when its messages disappear."
  (let ((seconds (alist-get 'ephemeralTimer info)))
    (concat (or (alist-get 'name info) "")
            (unless (memql seconds '(0 nil)) (format " [auto-delete: %s]" (arcanechat--duration seconds))))))

(defun arcanechat--last-seen (seen &optional now)
  "Say when a contact was last SEEN, in seconds since the epoch, as of NOW."
  (let* ((now (or now (float-time)))
         (age (- now seen))
         (day (lambda (time) (format-time-string "%F" time))))
    (cond ((zerop seen) "Never seen")
          ((equal (funcall day seen) (funcall day now)) "Seen today")
          ((equal (funcall day seen) (funcall day (- now 86400))) "Seen yesterday")
          ((< age (* 7 86400)) "Seen within a week")
          ((<= age (* 31 86400)) "Seen within a month")
          ((< age (* 365 86400))
           (arcanechat--count-of (floor age (* 31 86400)) "Seen %d month ago" "Seen %d months ago"))
          (t "Seen a long time ago"))))

(defun arcanechat--subtitle (full contact &optional now)
  "Return the line under the name of the chat FULL, as ArcaneChat words it.
CONTACT is the other side of a one-to-one chat, NOW the time to count from."
  (let ((members (alist-get 'contactIds full)))
    (pcase (alist-get 'chatType full)
      ("Mailinglist" "Mailing list")
      ("InBroadcast" "Channel")
      ("OutBroadcast" (arcanechat--count-of (length members) "%d subscriber" "%d subscribers"))
      ("Group" (if (or (cdr members) (memql 1 members))
                   (arcanechat--count-of (length members) "%d member" "%d members")
                 "…"))
      (_ (cond ((alist-get 'isSelfTalk full) "Messages to Self")
               ((alist-get 'isDeviceChat full) "Locally generated messages")
               ;; an invitation still on its way
               ((and (not (alist-get 'canSend full)) (not (alist-get 'isContactRequest full))) nil)
               ((or (null contact) (eql (alist-get 'id contact) 1)) nil)
               ((alist-get 'isBlocked contact) "You blocked the contact")
               ((alist-get 'isBot contact) "bot")
               ((equal (alist-get 'freshness contact) "RecentlySeen") "Seen recently")
               (t (arcanechat--last-seen (or (alist-get 'lastSeen contact) 0) now)))))))

(defun arcanechat--one-line (text)
  (and text (string-trim (replace-regexp-in-string "[ \t]*\n[ \t\n]*" " " text))))

(defun arcanechat--fit (text room)
  "Cut TEXT to ROOM columns, ending it in … when cut."
  (if (<= (string-width text) room)
      text
    (concat (string-trim-right (truncate-string-to-width text (max 0 (1- room)))) "…")))

(defun arcanechat--header-line (&optional width)
  "Return the one line over a chat, cut to fit WIDTH.
It holds the chat's name, the subtitle and the description of a group
or channel.  WIDTH is the window's width by default."
  (let* ((head (propertize (arcanechat--title arcanechat--info) 'face 'bold))
         (room (- (or width (window-width)) (string-width head) 2))
         (rest (string-join (seq-remove #'string-empty-p
                                        (delq nil (list arcanechat--subtitle
                                                        (arcanechat--one-line arcanechat--description))))
                            " | ")))
    (if (or (string-empty-p rest) (< room 2))
        head
      (concat head "  " (propertize (arcanechat--fit rest room) 'face 'arcanechat-header-detail)))))

(defun arcanechat--header-display ()
  "Return what the header line shows: a drawn header or the text line."
  (or (and (arcanechat--svg-p)
           (ignore-errors (arcanechat--header-image)))
      (string-replace "%" "%%" (arcanechat--header-line))))

(defun arcanechat--mime (file)
  (pcase (downcase (or (file-name-extension file) ""))
    ((or "jpg" "jpeg") "image/jpeg") ("gif" "image/gif") ("webp" "image/webp") (_ "image/png")))

(defun arcanechat--color (face attribute)
  "Return ATTRIBUTE of FACE, a color as #rrggbb since SVG knows few color names."
  (let* ((value (face-attribute face attribute nil t))
         (value (if (or (null value) (memq value '(unspecified unspecified-fg unspecified-bg))
                        (and (stringp value) (string-prefix-p "unspecified" value)))
                    (face-attribute 'default attribute nil t)
                  value)))
    (if-let* (((memq attribute '(:foreground :background)))
              ((stringp value))
              (rgb (color-values value)))
        (apply #'format "#%02x%02x%02x" (mapcar (lambda (c) (/ c 256)) rgb))
      value)))

(defun arcanechat--svg-text (text)
  "Encode TEXT for an SVG text node, non-ASCII characters as references."
  (mapconcat (lambda (c)
               (pcase c (?& "&amp;") (?< "&lt;") (?> "&gt;")
                      (_ (if (< c 128) (string c) (format "&#%d;" c)))))
             text ""))

(cl-defun arcanechat--draw-avatar (svg x y side &key file data color letter family)
  "Draw a SIDE pixels square avatar into SVG at X, Y.
It is the image FILE, or the image DATA, cut to a square, or else LETTER
in white on COLOR."
  (cond (file
         (svg-embed svg file (arcanechat--mime file) nil :x x :y y :width side :height side
                    :preserveAspectRatio "xMidYMid slice"))
        (data
         (svg-embed svg data (arcanechat--mime-of-data data) t :x x :y y :width side :height side
                    :preserveAspectRatio "xMidYMid slice"))
        ((and color letter)
         (let ((size (round (* 0.55 side))))
           (svg-rectangle svg x y side side :fill color)
           (dom-append-child
            svg (dom-node 'text `((x . ,(+ x (/ side 2)))
                                  ;; centered by hand, older renderers lack dominant-baseline
                                  (y . ,(+ y (/ side 2) (round (* 0.36 size))))
                                  (text-anchor . "middle")
                                  (font-family . ,(or family (arcanechat--color 'default :family)))
                                  (font-size . ,size) (font-weight . "bold") (fill . "#ffffff"))
                          (arcanechat--svg-text letter)))))))

(defun arcanechat--mime-of-data (data)
  (cond ((string-prefix-p "\x89PNG" data) "image/png")
        ((string-prefix-p "GIF8" data) "image/gif")
        ((string-prefix-p "RIFF" data) "image/webp")
        (t "image/jpeg")))

(defun arcanechat--first-letter (name)
  (and name (not (string-empty-p name)) (upcase (substring name 0 1))))

(defun arcanechat--svg-p ()
  "Whether this display can show SVG images, which most of the drawing is."
  (and (display-images-p) (image-type-available-p 'svg)))

(defun arcanechat--images-p (&optional svg)
  "Whether images show: `arcanechat-show-images' on a display that can show
them, and SVG ones too if SVG."
  (and arcanechat-show-images (if svg (arcanechat--svg-p) (display-images-p))))

(defun arcanechat--avatar-image (lines &rest args)
  "Return a string showing an avatar as high as LINES, or nil without images.
ARGS are the keys of `arcanechat--draw-avatar'."
  (when (arcanechat--images-p t)
    (require 'svg)
    (let* ((side (- (* lines (frame-char-height)) 4))
           (svg (svg-create side side)))
      (apply #'arcanechat--draw-avatar svg 0 0 side args)
      (propertize " " 'display (svg-image svg :ascent 'center :scale 1)))))

(defun arcanechat--vcard-line (msg)
  "Return the contact that MSG shares as a vCard: avatar, name, [Start Chat]."
  (let* ((contact (alist-get 'vcardContact msg))
         (name (alist-get 'displayName contact))
         (file (alist-get 'file msg))
         (picture (alist-get 'profileImage contact))
         (avatar (ignore-errors
                   (arcanechat--avatar-image
                    2 :data (and picture (base64-decode-string picture))
                    :color (alist-get 'color contact) :letter (arcanechat--first-letter name)))))
    (concat (when avatar (concat avatar " "))
            (propertize (or name "?") 'face 'bold)
            " "
            (arcanechat--button "Start Chat"
                              'action (lambda (_) (arcanechat-start-chat-from-vcard file))))))

(defun arcanechat-start-chat-from-vcard (file)
  "Add the contact of the vCard FILE and open the chat with it."
  (let* ((account arcanechat--account)
         (contact (car (arcanechat-call-sync "import_vcard" account file)))
         (chat (and contact (arcanechat-call-sync "create_chat_by_contact_id" account contact))))
    (unless chat (user-error "No contact in this vCard"))
    (arcanechat-open-chat account chat)))

(defun arcanechat--header-image ()
  "Return the header drawn two lines high.
It shows the avatar, the name, and under it the subtitle and description."
  (require 'svg)
  (let* ((line (frame-char-height))
         (char (frame-char-width))
         (height (* 2 line))
         (width (window-pixel-width))
         (avatar (and arcanechat--avatar (file-readable-p arcanechat--avatar) arcanechat--avatar))
         (name (or (alist-get 'name arcanechat--info) ""))
         (full-title (arcanechat--title arcanechat--info))
         ;; without an image, the first letter on the chat's color, as other clients do
         (color (and (not avatar) (not (string-empty-p name)) (alist-get 'color arcanechat--info)))
         (letter (and color (arcanechat--first-letter name)))
         (side (- height 4))
         (left (if (or avatar letter) (+ height 6) 4))
         (room (max 4 (/ (- width left 4) char)))
         (title (arcanechat--fit full-title room))
         ;; "3 members | the description", cut to the line
         (subtitle (let ((parts (seq-remove #'string-empty-p
                                            (delq nil (list arcanechat--subtitle
                                                            (arcanechat--one-line arcanechat--description))))))
                     (and parts (arcanechat--fit (string-join parts " | ") room))))
         (fg (arcanechat--color 'tab-line :foreground))
         (bg (arcanechat--color 'tab-line :background))
         (detail (if (stringp (face-attribute 'arcanechat-header-detail :foreground nil t))
                     (arcanechat--color 'arcanechat-header-detail :foreground)
                   fg))
         (family (arcanechat--color 'default :family))
         ;; a monospace glyph is about 0.6 of the font size wide; older SVG
         ;; renderers ignore textLength, so the size alone has to fit the columns
         (size (min (or (and (fboundp 'font-info)
                             (ignore-errors (aref (funcall #'font-info (face-font 'default)) 2)))
                        (round (* 0.8 line)))
                    (floor char 0.6)))
         (key (list width height avatar color letter title subtitle fg bg detail family)))
    (if (equal key (car arcanechat--header-cache))
        (cdr arcanechat--header-cache)
      (let ((svg (svg-create width height)))
        (svg-rectangle svg 0 0 width height :fill bg)
        (arcanechat--draw-avatar svg 3 2 side :file avatar :color color :letter letter :family family)
        ;; each piece at its column and stretched to its width in columns,
        ;; so that it fits however the SVG renderer measures the font
        (cl-flet ((put (text column y fill &optional bold)
                    (when (and text (not (string-empty-p text)))
                      (dom-append-child
                       svg (dom-node 'text `((x . ,(+ left (* column char))) (y . ,y)
                                             (textLength . ,(* (string-width text) char))
                                             (lengthAdjust . "spacingAndGlyphs")
                                             (font-family . ,family) (font-size . ,size) (fill . ,fill)
                                             ,@(when bold '((font-weight . "bold"))))
                                     (arcanechat--svg-text text))))))
          (let ((y1 (round (* 0.78 line))) (y2 (+ line (round (* 0.78 line)))))
            (put title 0 y1 fg t)
            (put subtitle 0 y2 detail)))
        (let ((image (svg-image svg :ascent 'center :scale 1)))
          (setq arcanechat--header-cache (cons key (propertize " " 'display image)))
          (cdr arcanechat--header-cache))))))

(defun arcanechat--render ()
  "Fill the buffer with the last messages of its chat, waiting for them."
  (let* ((all (arcanechat-call-sync "get_message_ids" arcanechat--account arcanechat--chat
                                   :false :false))
         (ids (last all arcanechat--count))
         (msgs (and ids (arcanechat-call-sync "get_messages" arcanechat--account (vconcat ids)))))
    (cl-incf arcanechat--generation)
    (arcanechat--fill all ids msgs)))

(defun arcanechat--render-async (buf)
  "Fill BUF with the last messages of its chat once the server sent them."
  (with-current-buffer buf
    (let ((account arcanechat--account) (chat arcanechat--chat) (count arcanechat--count)
          (generation (cl-incf arcanechat--generation)))
      (cl-flet ((fill (all ids msgs)
                  (arcanechat--in buf
                    (when (= generation arcanechat--generation)
                      (arcanechat--fill all ids msgs)))))
        (arcanechat--call-k
         "get_message_ids" (list account chat :false :false)
         (lambda (all)
           (let ((ids (last all count)))
             (if (null ids)
                 (fill all ids nil)
               (arcanechat--call-k "get_messages" (list account (vconcat ids))
                                  (lambda (msgs) (fill all ids msgs)))))))))))

(defvar-local arcanechat--marked nil "The ids of the marked messages of this chat.")

(defun arcanechat--shift-undo (entries delta)
  "Return the undo ENTRIES with their positions moved by DELTA."
  (if (zerop delta) entries
    (mapcar (lambda (e)
              (pcase e
		((pred integerp) (+ e delta))
		(`(,(and (pred integerp) beg) . ,(and (pred integerp) end)) (cons (+ beg delta) (+ end delta)))
		(`(,(and (pred stringp) text) . ,(and (pred integerp) pos))
		 (cons text (if (< pos 0) (- pos delta) (+ pos delta))))
		(`(nil ,prop ,val ,(and (pred integerp) beg) . ,(and (pred integerp) end))
		 `(nil ,prop ,val ,(+ beg delta) . ,(+ end delta)))
		(_ e)))
            entries)))

(defmacro arcanechat--outside-input (&rest body)
  "Run BODY, which changes the chat buffer outside the input, without undo
for it: undo is for what is typed.  What undo keeps of the input moves along
with it, as the messages above it grow or shrink."
  (declare (indent 0))
  (let ((before (make-symbol "before")) (undo (make-symbol "undo")))
    `(let ((,before (and arcanechat--input-marker (marker-position arcanechat--input-marker)))
           (,undo buffer-undo-list))
       (prog1 (let ((buffer-undo-list t)) ,@body)
         (when (and ,before (consp ,undo) arcanechat--input-marker)
           (setq buffer-undo-list (arcanechat--shift-undo ,undo (- arcanechat--input-marker ,before))))))))

(defun arcanechat--fill (all ids msgs)
  "Show the messages IDS, out of ALL of the chat, from the map MSGS.
The input stays as it is."
  (arcanechat--outside-input
    (let* ((inhibit-read-only t)
           (input (if arcanechat--input-marker
                      (buffer-substring-no-properties arcanechat--input-marker (point-max))
                    ""))
           ;; where point is in the input, here and in every window on the buffer
           (offset (lambda (pos) (and arcanechat--input-marker (>= pos arcanechat--input-marker)
                                      (- pos arcanechat--input-marker))))
           (here (funcall offset (point)))
           (windows (mapcar (lambda (w) (cons w (funcall offset (window-point w))))
                            (get-buffer-window-list (current-buffer) nil t)))
           ;; and where windows that showed it before come back to
           (earlier (mapcar (lambda (m) (cons m (funcall offset m))) (arcanechat--earlier-points))))
      (erase-buffer)
      (when (> (length all) (length ids))
        (insert (propertize (format "-- %d older messages, C-c C-p shows more --\n"
                                    (- (length all) (length ids)))
                            'face 'arcanechat-info 'read-only t 'front-sticky '(read-only))))
      (dolist (id ids)
        (let ((msg (arcanechat--lookup msgs id)))
          (when (equal (alist-get 'kind msg) "message")
            (insert (arcanechat--format-message msg)))))
      (setq arcanechat--prompt-marker (point-marker)
            arcanechat--input-marker (point-marker))
      (set-marker-insertion-type arcanechat--prompt-marker t)
      (arcanechat--draw-prompt)
      (save-excursion (goto-char (point-max)) (insert input))
      (goto-char (if here (+ arcanechat--input-marker here) (point-max)))
      (dolist (w windows)
        (set-window-point (car w) (if (cdr w) (+ arcanechat--input-marker (cdr w)) (point-max))))
      (pcase-dolist (`(,marker . ,off) earlier)
        (set-marker marker (if off (+ arcanechat--input-marker off) (point-max))))
      (setq arcanechat--marked (seq-filter (lambda (id) (memql id ids)) arcanechat--marked))
      (arcanechat--show-msg-marks)
      (set-buffer-modified-p nil)
      (when arcanechat--counts-wanted (arcanechat--fetch-read-counts))
      (when arcanechat--webxdc-wanted (arcanechat--fetch-webxdc)))))

(defun arcanechat--earlier-points ()
  "The markers of where windows that showed this buffer before come back to.
Emacs keeps them; drawing the buffer anew would move them off their place."
  (delq nil (mapcar (lambda (w)
                      (when-let* ((entry (assq (current-buffer) (window-prev-buffers w)))
                                  ((markerp (nth 2 entry))))
                        (nth 2 entry)))
                    (window-list-1 nil 'nomini t))))

(defun arcanechat--draw-prompt ()
  "Draw what is between the messages and the input.
That is a contact request, the reply and the file waiting to be sent,
if any, and the prompt.  Point inside it, as on a [Discard] button,
goes to the end of the input."
  (arcanechat--outside-input
    (let* ((inhibit-read-only t)
           (start (marker-position arcanechat--prompt-marker))
           ;; at the very start of the input counts too: the new lines would push it
           ;; in front of them
           (in (lambda (pos) (and (>= pos start) (<= pos arcanechat--input-marker))))
           (inside (funcall in (point)))
           ;; and so for the other windows on it, and those that showed it before
           (windows (seq-filter (lambda (w) (funcall in (window-point w))) (get-buffer-window-list nil nil t)))
           (earlier (seq-filter in (arcanechat--earlier-points))))
      (save-excursion
        (delete-region start arcanechat--input-marker)
        (goto-char start)
        ;; a line across the window under the messages
        (insert (propertize " " 'display '(space :align-to right) 'face 'arcanechat-separator
                            'arcanechat-separator t)
                (propertize "\n" 'arcanechat-separator t))
        (insert (arcanechat--on-draft-background
                 (concat (when (alist-get 'isContactRequest arcanechat--info) (arcanechat--request-line))
                         (when arcanechat--quote (apply #'arcanechat--reply-line arcanechat--quote-info))
                         (when arcanechat--attachment
                           (cond (arcanechat--attachment-vcard
                                  (arcanechat--vcard-attachment-line arcanechat--attachment-vcard))
                                 (arcanechat--draft-app (arcanechat--app-attachment-line arcanechat--draft-app))
                                 (t (arcanechat--attachment-line (car arcanechat--attachment)
                                                                (cdr arcanechat--attachment)
                                                                arcanechat--attachment-viewtype)))))))
        (insert (propertize arcanechat-prompt 'face 'arcanechat-prompt 'font-lock-face 'arcanechat-prompt
                            'field 'prompt))
        (add-text-properties start (point) '(read-only t front-sticky (read-only) rear-nonsticky t))
        (set-marker arcanechat--prompt-marker start)
        (set-marker arcanechat--input-marker (point)))
      (when inside (goto-char (point-max)))
      (dolist (w windows) (set-window-point w (point-max)))
      (dolist (m earlier) (set-marker m (point-max)))
      (set-buffer-modified-p nil))))

(defun arcanechat--on-draft-background (string)
  "Return STRING with the face `arcanechat-draft' under its own faces.
Buttons keep their look, and font lock leaves it all alone."
  (let ((pos 0) next)
    (while (< pos (length string))
      (setq next (next-single-property-change pos 'category string (length string)))
      (when (and (get-text-property pos 'button string) (not (get-text-property pos 'face string)))
        (put-text-property pos next 'face (arcanechat--button-face) string))
      (setq pos next)))
  (add-face-text-property 0 (length string) 'arcanechat-draft t string)
  (arcanechat--lock-faces string))

(defun arcanechat--request-line ()
  "Return the line offering to accept a contact request.
Its other button blocks a one-to-one request or deletes a group one."
  (concat (propertize "Contact Request " 'face 'warning)
          (arcanechat--button "Accept" 'action (lambda (_) (arcanechat-accept)))
          " "
          (if (equal (alist-get 'chatType arcanechat--info) "Single")
              (arcanechat--button "Block" 'action (lambda (_) (arcanechat--refuse-request)))
            (arcanechat--button "Delete" 'action (lambda (_) (arcanechat--refuse-request))))
          "\n"))

(defun arcanechat--refuse-request ()
  "Refuse a contact request after asking.
A one-to-one request is blocked with its contact, a group one deleted."
  (let ((name (alist-get 'name arcanechat--info))
        (single (equal (alist-get 'chatType arcanechat--info) "Single"))
        (account arcanechat--account) (chat arcanechat--chat))
    (when (y-or-n-p (if single (format "Block %s? No messages from them will reach you. " name)
                      (format "Delete the chat %s and its messages? " name)))
      (arcanechat-call-sync (if single "block_chat" "delete_chat") account chat)
      (setq arcanechat--deleted t)
      (kill-buffer)
      (arcanechat--chatlist-changed))))

(defvar arcanechat-quote-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'arcanechat-goto-quote)
    (define-key map [mouse-1] #'arcanechat-goto-quote)
    map)
  "Keymap on a quote, which leads to the quoted message.")

(defun arcanechat--quote-link (text id chat)
  "Return TEXT as a link to message ID of CHAT; without ID, just TEXT."
  (if (not id)
      text
    (let ((text (copy-sequence text)))
      (add-text-properties 0 (length text)
                           `(arcanechat-quote-msg ,id arcanechat-quote-chat ,chat
                                                 keymap ,arcanechat-quote-map mouse-face highlight
                                                 help-echo "go to the quoted message")
                           text)
      text)))

(defun arcanechat-goto-quote (&optional event)
  "Go to the message quoted at point, or where EVENT clicked.
A message quoted from another chat opens that chat."
  (interactive (list last-nonmenu-event))
  (let* ((posn (and (mouse-event-p event) (event-start event)))
         (buf (if posn (window-buffer (posn-window posn)) (current-buffer)))
         (pos (if posn (posn-point posn) (point))))
    (with-current-buffer buf
      (let ((id (get-text-property pos 'arcanechat-quote-msg))
            (chat (or (get-text-property pos 'arcanechat-quote-chat) arcanechat--chat)))
        (unless id (user-error "No quoted message here"))
        (if (eql chat arcanechat--chat)
            (arcanechat--goto-message id)
          (with-current-buffer (arcanechat-open-chat arcanechat--account chat)
            (arcanechat--goto-message id)))))))

(defun arcanechat--reply-line (author color text &optional chat)
  "Return the line showing the message the next one replies to.
AUTHOR, COLOR and TEXT describe it, CHAT is where it is if not here;
[Discard] after it cancels the reply."
  (concat (arcanechat--quote-link (arcanechat--quote-text author color text) arcanechat--quote (or chat arcanechat--chat))
          " "
          (arcanechat--button "Discard" 'action (lambda (_) (arcanechat-cancel-reply)))
          "\n"))

(defun arcanechat--set-quote (id &optional info)
  "Make the next message a reply to message ID, shown above the prompt.
nil ID means no reply.  It goes into the chat's draft in core at once,
which then says how the quote looks.  INFO, (AUTHOR COLOR TEXT CHAT),
stands in when core has no draft to say it, and is fetched without it."
  (setq arcanechat--quote id
        arcanechat--quote-info
        (and id (or info
                    (let* ((msg (arcanechat--fetch arcanechat--account id))
                           (sender (alist-get 'sender msg))
                           (text (alist-get 'text msg)))
                      (list (arcanechat--sender-name msg)
                            (alist-get 'color sender)
                            (if (and text (not (string-empty-p text))) text
                              (or (alist-get 'fileName msg) ""))
                            (alist-get 'chatId msg))))))
  (arcanechat--sync-draft))

(defun arcanechat--sync-draft ()
  "Put what is being written into the chat's draft in core, and show the
draft as core has it: the quote and the file as it will send them."
  (arcanechat--save-draft)
  (let ((draft (and arcanechat--chat arcanechat--input-marker (process-live-p arcanechat--process)
                    (ignore-errors (let ((arcanechat-timeout 5))
                                     (arcanechat-call-sync "get_draft" arcanechat--account arcanechat--chat))))))
    (when draft (arcanechat--take-draft draft)))
  (arcanechat--draw-prompt))

(defun arcanechat--take-draft (draft)
  "Take the quote and the file of DRAFT, core's draft message, as what waits."
  (let ((quoted (alist-get 'quote draft))
        (file (alist-get 'file draft))
        (type (alist-get 'viewType draft)))
    (if (not (equal (alist-get 'kind quoted) "WithMessage"))
        (setq arcanechat--quote nil arcanechat--quote-info nil)
      (setq arcanechat--quote (alist-get 'messageId quoted)
            arcanechat--quote-info (list (alist-get 'authorDisplayName quoted)
                                        (alist-get 'authorDisplayColor quoted)
                                        (or (alist-get 'text quoted) "")
                                        (alist-get 'chatId quoted))))
    (setq arcanechat--attachment (and file (cons file (or (alist-get 'fileName draft) (file-name-nondirectory file))))
          arcanechat--attachment-vcard (and file (equal type "Vcard") (alist-get 'vcardContact draft))
          ;; as an image, which core makes smaller, a sticker, or a file as it is
          arcanechat--attachment-viewtype (and file type)
          arcanechat--draft-app (and file (equal type "Webxdc") (arcanechat--app-info arcanechat--account (alist-get 'id draft))))))

(defun arcanechat--app-info (account id &optional name)
  "Return (NAME SUMMARY ICON) of the app in the message ID of ACCOUNT, from
core; NAME stands in when core has none."
  (ignore-errors
    (let* ((info (arcanechat-call-sync "get_webxdc_info" account id))
           (icon (and (alist-get 'icon info) (arcanechat--images-p)
                      (ignore-errors (arcanechat--base64-bytes
                                      (arcanechat-call-sync "get_webxdc_blob" account id (alist-get 'icon info)))))))
      (list (arcanechat--app-name info name) (arcanechat--app-summary (alist-get 'summary info)) icon))))

(defun arcanechat--app-name (info &optional name)
  "Return the name of the app of INFO from core, NAME if it has none,
after the name of its document if it has one, as \"DOCUMENT - APP\"."
  (let ((app (or (alist-get 'name info) name "?")) (doc (alist-get 'document info)))
    (if (and doc (not (string-empty-p doc))) (concat doc " - " app) app)))

(defun arcanechat--app-summary (summary)
  "SUMMARY of an app, or App when it has none."
  (if (and summary (not (string-empty-p summary))) summary "App"))

(defun arcanechat--app-card (name summary icon &optional columns separator)
  "Return the card of an app: ICON, NAME and under it SUMMARY, drawn as one
image over the text NAME SUMMARY, which \\[isearch-forward] finds; without images the text,
NAME bold, SEPARATOR between, a space if nil.  With COLUMNS, both are cut
to fit them.  Its width in columns is its property `arcanechat-columns'."
  (let* ((cut (lambda (text width) (if columns (truncate-string-to-width text (max 1 width) nil nil "…") text)))
         (room (and columns (- columns (if icon (ceiling (arcanechat--card-width icon "" "") (frame-char-width)) 1))))
         (image (and (arcanechat--images-p t)
                     ;; the summary is smaller
                     (ignore-errors (arcanechat--card-image icon (funcall cut name room)
                                                           (funcall cut summary (and room (floor room 0.85))))))))
    (if image
        (propertize (concat name " " summary) 'display image
                    'arcanechat-columns (ceiling (/ (float (arcanechat--card-width icon name summary)) (frame-char-width))))
      (let ((name (funcall cut name columns)))
        (concat (propertize name 'face 'bold) (or separator " ")
                (propertize (funcall cut summary (and columns (- columns (string-width name) 1)))
                            'face 'arcanechat-app-summary))))))

(defun arcanechat--app-attachment-line (app)
  "Return the line showing the app APP, (NAME SUMMARY ICON), as waiting to be sent."
  (concat (propertize "app to send: " 'face 'arcanechat-time)
          (apply #'arcanechat--app-card app)
          " "
          (arcanechat--button "Discard" 'action (lambda (_) (arcanechat-discard-attachment)))
          "\n"))

(defun arcanechat--image-file-p (file)
  (member (downcase (or (file-name-extension file) "")) '("png" "jpg" "jpeg" "gif" "webp")))

(defun arcanechat--attachment-line (file name &optional viewtype)
  "Return the lines showing FILE, called NAME, as waiting to be sent as VIEWTYPE."
  (let* ((size (if (file-exists-p file) (file-size-human-readable (file-attribute-size (file-attributes file))) "?"))
         (thumb (and (arcanechat--images-p) (arcanechat--image-file-p file)
                     (ignore-errors
                       (create-image file nil nil :max-height (* 4 (frame-char-height))
                                     :max-width (* 12 (frame-char-width)))))))
    (concat
     (when thumb (propertize (concat (propertize " " 'display thumb) "\n") 'arcanechat-opens file))
     (propertize "to send: " 'face 'arcanechat-time 'arcanechat-opens file)
     (arcanechat--button (format "%s %s %s" (pcase viewtype ((or "Image" "Gif") "image") ("Sticker" "sticker") (_ "file"))
                                 name size)
                       'action (lambda (_) (funcall arcanechat-open-file-function file)))
     " "
     (arcanechat--button "Discard" 'action (lambda (_) (arcanechat-discard-attachment)))
     "\n")))

(defun arcanechat--vcard-attachment-line (contact)
  "Return the line showing the vCard of CONTACT as waiting to be sent."
  (let* ((name (alist-get 'displayName contact))
         (picture (alist-get 'profileImage contact))
         (avatar (ignore-errors
                   (arcanechat--avatar-image 2 :data (and picture (base64-decode-string picture))
                                            :color (alist-get 'color contact)
                                            :letter (arcanechat--first-letter name)))))
    (concat (propertize "contact to send: " 'face 'arcanechat-time)
            (when avatar (concat avatar " "))
            (propertize (or name "?") 'face 'bold)
            " "
            (arcanechat--button "Discard" 'action (lambda (_) (arcanechat-discard-attachment)))
            "\n")))

(defun arcanechat--set-attachment (attachment &optional vcard viewtype)
  "Make ATTACHMENT, (FILE . NAME), the file to send; VCARD is its contact
when it is a vCard to show as one, VIEWTYPE its view type if not guessed.
It goes into the chat's draft in core at once, which then says how it looks."
  (setq arcanechat--attachment attachment
        arcanechat--attachment-vcard (and attachment vcard)
        arcanechat--attachment-viewtype (and attachment (if vcard "Vcard" viewtype))
        arcanechat--draft-app nil)
  (arcanechat--sync-draft))

(defun arcanechat-paste-image ()
  "Attach the image on the clipboard, like a screenshot or an image
copied from a web page; RET sends it with the text typed."
  (interactive)
  (let ((found (seq-some (lambda (type)
                           (let ((data (ignore-errors (gui-get-selection 'CLIPBOARD type))))
                             (and (stringp data) (> (length data) 0) (cons type data))))
                         '(image/png image/jpeg image/gif image/webp))))
    (unless found (user-error "No image on the clipboard"))
    (arcanechat--yank-image (car found) (cdr found))))

(defun arcanechat-paste-text-file ()
  "Attach the text last copied, from the clipboard or the kill ring, as the
file paste.txt; RET sends it with the text typed.  For text too long for a
message, or to keep as it is."
  (interactive)
  (let ((text (ignore-errors (current-kill 0))))
    (unless (and text (not (string-empty-p text))) (user-error "No text to paste"))
    (let ((file (expand-file-name "paste.txt" (make-temp-file "arcanechat-paste-" t))))
      (let ((coding-system-for-write 'utf-8-unix))
        (write-region (substring-no-properties text) nil file nil 'silent))
      (arcanechat-attach file))))

(defun arcanechat--bytes (data)
  "Return DATA from the clipboard as the bytes it stands for.
X hands them over as a string of characters up to 255, or of raw bytes,
which written as they are would come out as UTF-8."
  (if (not (multibyte-string-p data)) data
    (apply #'unibyte-string
           (mapcar (lambda (c) (cond ((< c 256) c)
                                     ((eq (char-charset c) 'eight-bit) (- c #x3fff00))
                                     (t (error "Not image data: character %d" c))))
                   data))))

(defun arcanechat-yank (&optional arg)
  "Paste as `yank' does; when the clipboard holds an image and no text,
like after a screenshot, attach the image instead.  ARG goes to `yank'."
  (interactive "*P")
  (if (and (not arg) (display-graphic-p) (arcanechat--clipboard-image-only-p))
      (arcanechat-paste-image)
    (yank arg)))

(defun arcanechat--clipboard-image-only-p ()
  "Whether the clipboard offers an image and no text."
  (let ((targets (append (ignore-errors (gui-get-selection 'CLIPBOARD 'TARGETS)) nil)))
    (and (seq-some (lambda (target) (string-prefix-p "image/" (symbol-name target))) targets)
         (not (seq-some (lambda (target) (memq target '(UTF8_STRING STRING TEXT COMPOUND_TEXT text/plain
                                                        text/plain\;charset=utf-8)))
                        targets)))))

(defun arcanechat--yank-image (type data)
  "Attach the image DATA of the mime TYPE, written to a file of its own."
  (let* ((ext (pcase type ('image/jpeg "jpg") ('image/gif "gif") ('image/webp "webp") (_ "png")))
         (file (expand-file-name (format-time-string (concat "pasted-%Y%m%d-%H%M%S." ext))
                                 (make-temp-file "arcanechat-paste-" t)))
         (coding-system-for-write 'no-conversion))
    (write-region (arcanechat--bytes data) nil file nil 'silent)
    (arcanechat--set-attachment (cons file (file-name-nondirectory file)) nil "Image")
    (goto-char (point-max))
    (message "The image waits above the prompt; RET sends it")))

(defun arcanechat-discard-attachment ()
  "Do not send the file waiting above the prompt."
  (interactive)
  (arcanechat--set-attachment nil))

(defun arcanechat-load-more ()
  "Show more of the older messages."
  (interactive)
  (setq arcanechat--count (+ arcanechat--count arcanechat-history))
  (save-excursion (arcanechat--render)))

(defun arcanechat--time (timestamp)
  (format-time-string
   (if (equal (format-time-string "%F" timestamp) (format-time-string "%F")) "%H:%M" "%F %H:%M")
   timestamp))

(defun arcanechat--state-mark (msg &optional readers)
  "Return the mark of my message MSG: sending, delivered, read or failed.
READERS, when known, is how many have read it, as groups and channels say."
  (when (eql (alist-get 'fromId msg) 1)
    (pcase (alist-get 'state msg)
      ((or 18 20) " …")
      (24 (let ((err (alist-get 'error msg)))
            (if (not (and err (not (string-empty-p err))))
                (propertize " ✗" 'face 'arcanechat-failed)
              ;; the error only on request, RET or a click on the mark
              (concat " " (make-text-button "✗" nil 'face 'arcanechat-failed
                                            'help-echo "why it was not sent"
                                            'action (lambda (_) (arcanechat--show-error err)))))))
      (26 " ✓")
      (28 (if (and readers (> readers 0)) (format " ✓✓ %d" readers) " ✓✓")))))


(defun arcanechat--readers (msg)
  "Return how many have read my message MSG in this group or channel, if known.
Drawn here, the count is asked for, and the message drawn anew when it changed."
  (when (and (eql (alist-get 'fromId msg) 1) (eql (alist-get 'state msg) 28)
             (derived-mode-p 'arcanechat-chat-mode)
             (member (alist-get 'chatType arcanechat--info) '("Group" "OutBroadcast")))
    (unless arcanechat--redrawing (push msg arcanechat--counts-wanted))
    (and arcanechat--read-counts (gethash (alist-get 'id msg) arcanechat--read-counts))))

(defun arcanechat--fetch-read-counts ()
  "Ask for the read counts wanted, drawing anew the messages whose count changed."
  (let ((buf (current-buffer)) (wanted arcanechat--counts-wanted))
    (setq arcanechat--counts-wanted nil)
    (dolist (msg wanted)
      (let ((id (alist-get 'id msg)))
        (arcanechat--call-k
         "get_message_read_receipt_count" (list arcanechat--account id)
         (lambda (n)
           (arcanechat--in buf
             (unless arcanechat--read-counts (setq arcanechat--read-counts (make-hash-table)))
             (unless (eql n (gethash id arcanechat--read-counts))
               (puthash id n arcanechat--read-counts)
               (when (arcanechat--message-region id)
                 (let ((arcanechat--redrawing t)) (arcanechat--put-message id msg)))))))))))

(defmacro arcanechat--user-errors (&rest body)
  "Run BODY; an error, as core reports one, shows as a message, not a bug."
  (declare (indent 0))
  `(condition-case err (progn ,@body)
     (error (user-error "%s" (error-message-string err)))))

(define-derived-mode arcanechat-text-mode special-mode "ArcaneChat"
  "A text to read, such as the info of a message; q closes it.")

(defmacro arcanechat--with-text-buffer (name &rest body)
  "Show the buffer NAME with what BODY inserts, read only, from its top.
Return the buffer."
  (declare (indent 1))
  (let ((buf (make-symbol "buf")))
    `(let ((,buf (get-buffer-create ,name)))
       (with-current-buffer ,buf
         (let ((inhibit-read-only t))
           (erase-buffer)
           ,@body
           (unless (bolp) (insert "\n")))
         (arcanechat-text-mode)
         (goto-char (point-min)))
       (pop-to-buffer ,buf)
       ,buf)))

(defun arcanechat--show-error (err)
  "Show ERR, why a message was not sent, in a buffer of its own."
  (with-current-buffer (get-buffer-create "*ac error*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (propertize "Not sent:" 'face 'arcanechat-failed) "\n\n" err "\n"))
    (arcanechat-text-mode)
    (goto-char (point-min))
    (display-buffer (current-buffer))
    (current-buffer)))

(defun arcanechat--first-line (text width)
  (truncate-string-to-width (car (split-string (or text "") "\n")) width nil nil "…"))

(defun arcanechat--attachment (msg)
  "Return the line describing the file of MSG, nil if it has none."
  (if (and (equal (alist-get 'viewType msg) "Vcard") (alist-get 'vcardContact msg)
           (equal (alist-get 'downloadState msg) "Done"))
      (arcanechat--vcard-line msg)
    (arcanechat--file-line msg)))

(defun arcanechat--webxdc-card (msg)
  "Return the card of the app MSG: its icon, its name and its summary.
In a graphical Emacs it is drawn as one image two lines high, like the
header, over the text \"NAME SUMMARY\"; until the info is there, the file
stands in for it."
  (let* ((cached (and arcanechat--webxdc (gethash (alist-get 'id msg) arcanechat--webxdc)))
         (info (car cached)))
    (unless arcanechat--redrawing (push msg arcanechat--webxdc-wanted))
    (if (not info)
        (arcanechat--file-button msg)
      (arcanechat--app-card (arcanechat--app-name info) (arcanechat--app-summary (alist-get 'summary info))
                           (cdr cached) nil "\n"))))

(defun arcanechat--card-width (icon title subtitle)
  "Return how wide in pixels `arcanechat--card-image' draws ICON, TITLE, SUBTITLE."
  (let* ((char (frame-char-width))
         (left (if icon (+ (- (* 2 (frame-char-height)) 4) 8) 0)))
    (+ left 4 (* char (max (string-width title) (ceiling (* 0.85 (string-width subtitle))))))))

(defun arcanechat--card-image (icon title subtitle)
  "Return an image two lines high: ICON, image bytes or nil, then TITLE in bold
and SUBTITLE smaller and gray under it, in the colors of the text."
  (require 'svg)
  (let* ((line (frame-char-height))
         (char (frame-char-width))
         (height (* 2 line))
         (side (- height 4))
         (left (if icon (+ side 8) 0))
         (small 0.85)
         (width (arcanechat--card-width icon title subtitle))
         (family (arcanechat--color 'default :family))
         (size (min (or (and (fboundp 'font-info)
                             (ignore-errors (aref (funcall #'font-info (face-font 'default)) 2)))
                        (round (* 0.8 line)))
                    (floor char 0.6)))
         (svg (svg-create width height)))
    (when icon
      (svg-embed svg icon (arcanechat--mime-of-data icon) t :x 2 :y 2 :width side :height side
                 :preserveAspectRatio "xMidYMid slice"))
    (cl-flet ((put (text y fill scale &optional bold)
                (dom-append-child
                 svg (dom-node 'text `((x . ,left) (y . ,y)
                                       (textLength . ,(round (* scale (string-width text) char)))
                                       (lengthAdjust . "spacingAndGlyphs")
                                       (font-family . ,family) (font-size . ,(round (* scale size)))
                                       (fill . ,fill) ,@(when bold '((font-weight . "bold"))))
                               (arcanechat--svg-text text)))))
      (put title (round (* 0.8 line)) (arcanechat--color 'default :foreground) 1 t)
      (put subtitle (+ line (round (* 0.75 line))) (arcanechat--color 'shadow :foreground) small))
    (svg-image svg :ascent 'center :scale 1)))

(defun arcanechat--fetch-webxdc ()
  "Ask for the info, and once for the icon, of the app messages drawn;
draw anew those that changed."
  (let ((buf (current-buffer)) (wanted arcanechat--webxdc-wanted) (account arcanechat--account))
    (setq arcanechat--webxdc-wanted nil)
    (dolist (msg wanted)
      (let ((id (alist-get 'id msg)))
        (arcanechat--call-k
         "get_webxdc_info" (list account id)
         (lambda (info)
           (arcanechat--in buf
             (unless arcanechat--webxdc (setq arcanechat--webxdc (make-hash-table)))
             (let* ((old (gethash id arcanechat--webxdc))
                    (store (lambda (icon)
                             (arcanechat--in buf
                               (unless (equal (cons info icon) old)
                                 (puthash id (cons info icon) arcanechat--webxdc)
                                 (when (arcanechat--message-region id)
                                   (let ((arcanechat--redrawing t)) (arcanechat--put-message id msg))))))))
               (if (or (cdr old) (not (alist-get 'icon info)) (not (arcanechat--images-p)))
                   (funcall store (cdr old))
                 (arcanechat--call-k "get_webxdc_blob" (list account id (alist-get 'icon info))
                                    (lambda (data)
                                      (funcall store (ignore-errors (arcanechat--base64-bytes data))))))))))))))

(defun arcanechat--base64-bytes (data)
  "Return the bytes of DATA, base64 that may lack its padding."
  (base64-decode-string (concat data (make-string (% (- 4 (% (length data) 4)) 4) ?=))))

(defun arcanechat--file-button (msg)
  "Return the button opening the file of MSG."
  (let ((file (alist-get 'file msg)))
    (arcanechat--button (format "%s %s %s"
                               (if (equal (alist-get 'viewType msg) "Webxdc") "app" "file")
                               (or (alist-get 'fileName msg) "file")
                               (file-size-human-readable (or (alist-get 'fileBytes msg) 0)))
                       'action (if (arcanechat--external-p msg)
                                      ;; Emacs cannot play them: their application does
                                      (lambda (button) (save-excursion (goto-char button)
                                                                       (arcanechat-open-attachment-externally)))
                                    (lambda (_) (funcall arcanechat-open-file-function file))))))

(defun arcanechat--file-line (msg)
  "Return the line describing the file of MSG, nil if it has none."
  (let ((name (or (alist-get 'fileName msg) "file"))
        (size (file-size-human-readable (or (alist-get 'fileBytes msg) 0)))
        (file (alist-get 'file msg)))
    (pcase (alist-get 'downloadState msg)
      ((or "Available" "Failure")
       (format "[%s %s not downloaded, C-c C-d downloads]" name size))
      ("InProgress" (format "[%s %s downloading]" name size))
      (_ (when file
           (let ((image (and (member (alist-get 'viewType msg) '("Image" "Gif" "Sticker"))
                             (arcanechat--images-p)
                             (ignore-errors
                               (create-image file nil nil :max-width arcanechat-image-max-width
                                             :max-height arcanechat-image-max-height)))))
             (cond
              ;; the image is enough, and a click on it opens it
              (image (make-text-button (propertize " " 'display image) nil
                                       'face nil 'mouse-face nil
                                       'action (lambda (_) (funcall arcanechat-open-file-function file))
                                       'help-echo (format "%s %s, a click opens it" name size)))
              ((and (equal (alist-get 'viewType msg) "Webxdc") (derived-mode-p 'arcanechat-chat-mode))
               (arcanechat--webxdc-card msg))
              (t (arcanechat--file-button msg)))))))))

(defun arcanechat--name (name color)
  "Return NAME in the contact COLOR that core chose, like other clients show it.
Without COLOR, NAME gets the face `arcanechat-self'."
  (propertize name 'face (if color `(:foreground ,color :weight bold) 'arcanechat-self)))

(defun arcanechat--tint (text color &optional face)
  "Return TEXT in COLOR if `arcanechat-color-text' is on, else in FACE."
  (cond ((and arcanechat-color-text color) (propertize text 'face `(:foreground ,color)))
        (face (propertize text 'face face))
        (t text)))

(defun arcanechat--lock-faces (string)
  "Copy the faces in STRING to `font-lock-face' and return STRING.
Font lock removes plain faces when it is on, for example because a
`text-mode-hook' adds keywords, but leaves `font-lock-face' alone."
  (let ((pos 0) next)
    (while (< pos (length string))
      (setq next (next-single-property-change pos 'face string (length string)))
      (when-let* ((face (get-text-property pos 'face string)))
        (put-text-property pos next 'font-lock-face face string))
      (setq pos next))
    string))

(defun arcanechat--button-face ()
  "The face of buttons: raised as in Customize in a graphical Emacs."
  (when (and (display-graphic-p) (not (facep 'custom-button)))
    (ignore-errors (require 'cus-edit)))
  (if (and (display-graphic-p) (facep 'custom-button)) 'custom-button 'button))

(defun arcanechat--button (label &rest properties)
  "Return a button showing LABEL, with PROPERTIES as `make-text-button' takes.
In a graphical Emacs it is drawn as a button, as Customize and the package
list draw theirs; in a terminal it is [LABEL]."
  (apply #'make-text-button (if (display-graphic-p) label (concat "[" label "]")) nil
         (append (unless (plist-member properties 'face) (list 'face (arcanechat--button-face)))
                 properties)))

(defun arcanechat--reaction-button (id reaction)
  "Return a button for REACTION to message ID.
It reacts the same, or takes my reaction back if it is mine."
  (let ((emoji (alist-get 'emoji reaction))
        (mine (alist-get 'isFromSelf reaction)))
    (arcanechat--button (format "%s\u00a0%d" emoji (alist-get 'count reaction))
                       'face (if mine (list 'bold (arcanechat--button-face)) (arcanechat--button-face))
                      'help-echo (if mine "take my reaction back" (format "react with %s too" emoji))
                      'action (lambda (_)
                                ;; one reaction per person, so a new one replaces mine
                                (arcanechat-call-sync "send_reaction" arcanechat--account id
                                                     (if mine [] (vector emoji)))))))

(defun arcanechat--sender-name (msg)
  "The name MSG shows as its sender: me, or the name a bot gives, or the contact's."
  (if (eql (alist-get 'fromId msg) 1) "me"
    (or (alist-get 'overrideSenderName msg) (alist-get 'displayName (alist-get 'sender msg)) "?")))

(defun arcanechat--quote-text (author color text)
  "Return the line quoting TEXT by AUTHOR, if known, in AUTHOR's COLOR."
  (concat (arcanechat--tint "> " color 'arcanechat-quote)
          (when author (concat (arcanechat--name author color) (arcanechat--tint ": " color 'arcanechat-quote)))
          (arcanechat--tint (arcanechat--first-line text 60) color 'arcanechat-quote)))

(defun arcanechat--format-message (msg)
  "Return the text showing MSG, ending in a newline, with its id as property."
  (let* ((self (eql (alist-get 'fromId msg) 1))
         (color (alist-get 'color (alist-get 'sender msg)))
         (text (or (alist-get 'text msg) ""))
         (quoted (alist-get 'quote msg))
         (reactions (alist-get 'reactions (alist-get 'reactions msg)))
         (file (arcanechat--attachment msg))
         (body (string-join (delq nil (list (unless (string-empty-p text) (arcanechat--tint text color)) file))
                            "\n"))
         ;; an app's card or an image without text goes under the name
         (body (if (and (string-empty-p text) file
                        (or (equal (alist-get 'viewType msg) "Webxdc")
                            (eq (car-safe (get-text-property 0 'display body)) 'image)))
                   (concat "\n" body)
                 body))
         (head (propertize (concat (arcanechat--time (alist-get 'timestamp msg)) " ") 'face 'arcanechat-time))
         (out
          (if (alist-get 'isInfo msg)
              (concat head (propertize (concat "-- " text) 'face 'arcanechat-info))
            (concat
             head
             (arcanechat--name (arcanechat--sender-name msg) color)
             ": "
             (when (alist-get 'isForwarded msg) (propertize "Forwarded\n  " 'face 'arcanechat-info))
             (when quoted
               (concat "\n  "
                       (arcanechat--quote-link
                        (arcanechat--quote-text (alist-get 'authorDisplayName quoted)
                                               (alist-get 'authorDisplayColor quoted) (alist-get 'text quoted))
                        (and (equal (alist-get 'kind quoted) "WithMessage") (alist-get 'messageId quoted))
                        (alist-get 'chatId quoted))
                       "\n  "))
             (replace-regexp-in-string "\n" "\n  " body)
             (when (alist-get 'isEdited msg) (propertize " (edited)" 'face 'arcanechat-time))
             (arcanechat--state-mark msg (arcanechat--readers msg))
             ;; a mail with an HTML part, which the text is only taken from
             (when (alist-get 'hasHtml msg)
               (concat "\n  " (arcanechat--button "Show Full Message"
                                                  'action (lambda (_) (arcanechat-show-full-message)))))
             ;; on a line of their own, with no-break spaces in and between
             ;; the buttons, so that a list too long wraps between them
             (when reactions
               (concat "\n  " (mapconcat (lambda (r) (arcanechat--reaction-button (alist-get 'id msg) r))
                                          reactions "\u00a0")))))))
    (setq out (arcanechat--lock-faces (concat out "\n")))
    (add-text-properties 0 (length out) (arcanechat--message-props msg self) out)
    out))

(defun arcanechat--message-props (msg self)
  "Return the text properties of the message MSG, mine if SELF."
  (let ((done (equal (alist-get 'downloadState msg) "Done"))
        (type (alist-get 'viewType msg)))
    `(arcanechat-msg ,(alist-get 'id msg) arcanechat-out ,self arcanechat-file ,(alist-get 'file msg)
                    arcanechat-call ,(equal type "Call")
                    arcanechat-external ,(arcanechat--external-p msg)
                    arcanechat-app ,(and (equal type "Webxdc") done (alist-get 'file msg) t)
                    arcanechat-file-name ,(alist-get 'fileName msg)
                    ;; an info message about another one, like an app's
                    arcanechat-parent ,(and (alist-get 'isInfo msg) (alist-get 'parentId msg))
                    arcanechat-parent-app ,(equal (alist-get 'systemMessageType msg) "WebxdcInfoMessage")
                    ;; what RET anywhere on the message opens; a shared contact
                    ;; has its own button
                    arcanechat-opens ,(and (not (equal type "Vcard")) done (alist-get 'file msg))
                    read-only t front-sticky (read-only))))

(defun arcanechat--message-region (id)
  "Return (BEG . END) of the message ID in the current buffer, or nil."
  (save-excursion
    (goto-char (point-min))
    (when-let* ((match (text-property-search-forward 'arcanechat-msg id t)))
      (cons (prop-match-beginning match) (prop-match-end match)))))

(defun arcanechat--put-message (id msg &optional shown)
  "Show MSG, the message ID of this buffer's chat, in place; nil MSG removes it.
SHOWN is the list of the chat's message ids, asked for when not given."
  (arcanechat--outside-input
    (let* ((inhibit-read-only t)
           (region (arcanechat--message-region id))
           (show (and msg (equal (alist-get 'kind msg) "message")
                      (eql (alist-get 'chatId msg) arcanechat--chat)
                      ;; core sends reactions and the like as hidden messages
                      (or region
                          (memql id (or shown (arcanechat-call-sync "get_message_ids" arcanechat--account
                                                                   arcanechat--chat :false :false)))))))
      ;; point in a message drawn anew stays where it was in it, in every window,
      ;; as after pressing one of its reaction buttons
      (let* ((inside (lambda (pos) (and region (>= pos (car region)) (< pos (cdr region)) (- pos (car region)))))
             (here (funcall inside (point)))
             (windows (delq nil (mapcar (lambda (w) (when-let* ((off (funcall inside (window-point w)))) (cons w off)))
                                        (get-buffer-window-list (current-buffer) nil t))))
             end)
        (save-excursion
          (when region (delete-region (car region) (cdr region)))
          (when show
            (goto-char (if region (car region) arcanechat--prompt-marker))
            (insert (arcanechat--format-message msg))
            (setq end (point))))
        (when (and region end)
          (let ((back (lambda (off) (min (+ (car region) off) (1- end)))))
            (when here (goto-char (funcall back here)))
            (dolist (w windows) (set-window-point (car w) (funcall back (cdr w)))))))
      (when (or arcanechat--marked (overlays-in (point-min) (point-max)))
        (unless show (setq arcanechat--marked (delq id arcanechat--marked)))
        (arcanechat--show-msg-marks))
      (set-buffer-modified-p nil)
      (when arcanechat--counts-wanted (arcanechat--fetch-read-counts))
      (when arcanechat--webxdc-wanted (arcanechat--fetch-webxdc)))))

(defun arcanechat--fetch (account id)
  (arcanechat--lookup (arcanechat-call-sync "get_messages" account (vector id)) id))

(defun arcanechat--update-async (buf ids)
  "Show the messages IDS of the chat in BUF anew once the server sent them."
  (with-current-buffer buf
    (let ((account arcanechat--account) (chat arcanechat--chat))
      (arcanechat--call-k
       "get_message_ids" (list account chat :false :false)
       (lambda (shown)
         (arcanechat--call-k
          "get_messages" (list account (vconcat ids))
          (lambda (msgs)
            (arcanechat--in buf
              (dolist (id ids)
                (arcanechat--put-message id (arcanechat--lookup msgs id) (or shown '(0))))))))))))

(defun arcanechat--visible-p (buf)
  (and buf (get-buffer-window buf t)))

(defvar-local arcanechat--unseen-reaction nil
  "Whether a reaction came while the chat was not on screen.")

(defun arcanechat--seen (buf &optional ids)
  "Tell core that the user saw the messages IDS of the chat in BUF.
Without IDS, all messages in the buffer count."
  (with-current-buffer buf
    (let ((account arcanechat--account) (chat arcanechat--chat))
      (unless ids
        (save-excursion
          (goto-char (point-min))
          (let (match)
            (while (setq match (text-property-search-forward 'arcanechat-msg nil nil))
              (unless (get-text-property (prop-match-beginning match) 'arcanechat-out)
                (push (prop-match-value match) ids))))))
      (setq arcanechat--activity (assoc-delete-all (cons account chat) arcanechat--activity)
            arcanechat--unseen-reaction nil)
      (force-mode-line-update t)
      (arcanechat--close-notification account chat)
      (arcanechat-call "marknoticed_chat" (list account chat))
      (when ids (arcanechat-call "markseen_msgs" (list account (vconcat (delete-dups ids))))))))

(defun arcanechat--shown (window)
  ;; the buffer-local hook also runs for the window this buffer just left
  (let ((buf (window-buffer window)))
    (when (buffer-local-value 'arcanechat--chat buf)
      (arcanechat--seen buf))))

;;;; Arriving messages and activity

(defun arcanechat--arrivals (arrived)
  "Fetch the ARRIVED messages, each (ACCOUNT CHAT ID), and take note of them."
  (dolist (account (delete-dups (mapcar #'car arrived)))
    (let ((mine (seq-filter (lambda (a) (eql (car a) account)) arrived)))
      (arcanechat--call-k "get_messages" (list account (vconcat (mapcar #'cl-third mine)))
                         (lambda (msgs)
                           (dolist (a mine)
                             (when-let* ((msg (arcanechat--lookup msgs (cl-third a))))
                               (arcanechat--arrived account (cl-second a) msg))))))))

(defun arcanechat--focused-p (buf)
  "Whether BUF is on screen in a frame that has the focus."
  (when-let* ((window (arcanechat--visible-p buf)))
    (not (null (frame-focus-state (window-frame window))))))

(defun arcanechat--reaction-arrived (account chat msg)
  "Have core notice CHAT of ACCOUNT on screen, which marks its reactions seen.
MSG is the message reacted to, seen with them.
Then the other devices of the profile drop their notification of it."
  (when-let* ((buf (arcanechat--chat-buffer account chat)))
    (if (arcanechat--focused-p buf)
        (arcanechat--seen buf (list msg))
      (with-current-buffer buf (setq arcanechat--unseen-reaction t)))))

(defun arcanechat--arrived (account chat msg)
  (let ((buf (arcanechat--chat-buffer account chat)))
    (if (arcanechat--focused-p buf)
        (arcanechat--seen buf (list (alist-get 'id msg)))
      (arcanechat--count-activity account chat msg))
    (with-demoted-errors "ArcaneChat incoming message hook: %S"
      (run-hook-with-args 'arcanechat-incoming-message-functions account chat msg))))

(defun arcanechat--count-activity (account chat msg)
  "Count MSG as not seen in CHAT of ACCOUNT, and notify about it if wanted."
  (let* ((key (cons account chat))
         (entry (assoc key arcanechat--activity))
         (name (or (cadr entry) (gethash key arcanechat--chat-names)))
         (announce (lambda (_name)
                     (force-mode-line-update t)
                     (when arcanechat-notify
                       (arcanechat--notify account chat msg (cddr (assoc key arcanechat--activity)))))))
    (setq arcanechat--activity
          (cons (cons key (cons (or name "?") (1+ (if entry (cddr entry) 0))))
                (assoc-delete-all key arcanechat--activity)))
    (if name
        (funcall announce name)
      (arcanechat--call-k "get_basic_chat_info" (list account chat)
                         (lambda (info)
                           (let ((name (or (alist-get 'name info) "?")))
                             (puthash key name arcanechat--chat-names)
                             (when-let* ((entry (assoc key arcanechat--activity)))
                               (setcar (cdr entry) name))
                             (funcall announce name)))))))

(defvar arcanechat--dbus 'unknown "Whether a notification service answers on D-Bus.")

(defun arcanechat--dbus-p ()
  "Whether desktop notifications can be shown; asked once, as ement.el does."
  (when (eq arcanechat--dbus 'unknown)
    (setq arcanechat--dbus
          (ignore-errors
            (and (featurep 'dbusbind) (require 'dbus nil t) (require 'notifications nil t)
                 (dbus-get-unique-name :session)
                 ;; with no service, Emacs would wait 25 seconds for an answer
                 (dbus-ping :session "org.freedesktop.Notifications" 2000)
                 t))))
  arcanechat--dbus)

(defvar arcanechat--notifications (make-hash-table :test #'equal)
  "The notification shown for each chat, (ACCOUNT . CHAT) to its id.")

(declare-function notifications-notify "notifications")
(declare-function dbus-ping "dbus")
(declare-function dbus-get-unique-name "dbusbind.c")
(declare-function notifications-close-notification "notifications")

(defun arcanechat--markup-escape (text)
  (replace-regexp-in-string "[&<>]" (lambda (c) (pcase c ("&" "&amp;") ("<" "&lt;") (_ "&gt;"))) text))

(defun arcanechat--notify (account chat msg count)
  "Notify about MSG in CHAT of ACCOUNT, the COUNTth not seen there.
One notification per chat, updated in place; none for a muted chat
or a muted profile.  A failing notification never stops the handling
of the message."
  (arcanechat--call-k
   "get_config" (list account "is_muted")
   (lambda (muted)
     (if (equal muted "1") (puthash account t arcanechat--muted-profiles)
       (remhash account arcanechat--muted-profiles)
       (arcanechat--notify-unmuted account chat msg count)))))

(defun arcanechat--notify-unmuted (account chat msg count)
  "Notify about MSG in CHAT of ACCOUNT, a profile not muted."
  (arcanechat--call-k
   "get_basic_chat_info" (list account chat)
   (lambda (info)
     (with-demoted-errors "ArcaneChat notification: %S"
       (unless (or (null info) (alist-get 'isMuted info))
         (let* ((key (cons account chat))
                (sender (arcanechat--sender-name msg))
                (title (if (equal (alist-get 'chatType info) "Single") sender
                         (format "%s in %s" sender (alist-get 'name info))))
                (text (alist-get 'text msg))
                (body (concat (if (and text (not (string-empty-p text))) (arcanechat--first-line text 200)
                                (format "[%s]" (or (alist-get 'fileName msg) (alist-get 'viewType msg))))
                              (when (and count (> count 1)) (format " (%d new)" count)))))
           (cond
            ((arcanechat--dbus-p)
             (puthash key
                      (notifications-notify
                       :title title :body (arcanechat--markup-escape body) :app-name "ArcaneChat"
                       :app-icon (alist-get 'profileImage info) :category "im.received"
                       :replaces-id (gethash key arcanechat--notifications)
                       :sound-name arcanechat-notify-sound
                       :actions '("default" "Open")
                       :on-action (lambda (_id _action) (arcanechat--open-from-notification account chat))
                       :on-close (lambda (id _reason)
                                   (when (eql (gethash key arcanechat--notifications) id)
                                     (remhash key arcanechat--notifications))))
                      arcanechat--notifications))
            ;; tests and scripts run without a display, and want no messages
            ((not noninteractive) (message "%s: %s" title body)))))))))

(defun arcanechat--open-from-notification (account chat)
  "Open CHAT of ACCOUNT, as a click on its notification asks, and focus Emacs."
  (let ((buf (arcanechat-open-chat account chat)))
    (when-let* ((window (get-buffer-window buf t)))
      (select-frame-set-input-focus (window-frame window)))))

(defun arcanechat--close-notification (account chat)
  "Close the notification of CHAT of ACCOUNT, once its messages are seen."
  (when-let* ((id (gethash (cons account chat) arcanechat--notifications)))
    (remhash (cons account chat) arcanechat--notifications)
    (when (arcanechat--dbus-p)
      (ignore-errors (notifications-close-notification id)))))

(defun arcanechat--focus-changed ()
  "When Emacs gets the focus, the chats on screen count as seen."
  (maphash (lambda (_key buf) (when (and (buffer-live-p buf) (arcanechat--focused-p buf)
                                         (with-current-buffer buf
                                           (or arcanechat--unseen-reaction
                                               (assoc (cons arcanechat--account arcanechat--chat)
                                                      arcanechat--activity))))
                                (arcanechat--seen buf)))
           arcanechat--buffers))

(defun arcanechat--mode-line ()
  (when arcanechat--activity
    (concat " dc["
            (mapconcat (lambda (a) (format "%s:%d" (truncate-string-to-width (cadr a) 12) (cddr a)))
                       arcanechat--activity ",")
            "]")))

(defun arcanechat-next-unread ()
  "Show the chat that most recently got a message not seen yet."
  (interactive)
  (if-let* ((key (caar arcanechat--activity)))
      (arcanechat-open-chat (car key) (cdr key))
    (message "No new messages")))

;;;; Commands in a chat buffer

(defun arcanechat--show-msg-marks ()
  "Highlight the marked messages."
  (remove-overlays (point-min) (point-max) 'arcanechat-mark t)
  (dolist (id arcanechat--marked)
    (when-let* ((region (arcanechat--message-region id)))
      (let ((o (make-overlay (car region) (cdr region))))
        (overlay-put o 'arcanechat-mark t)
        (overlay-put o 'face 'arcanechat-marked)))))

(defun arcanechat-mark-message (unmark-all)
  "Mark the message at point for the next commands, or unmark it, and go on.
With an active region, that goes for the messages in it; with prefix
argument UNMARK-ALL, all messages are unmarked."
  (interactive "P")
  (let ((ids (cond (unmark-all nil)
                   ((use-region-p) (prog1 (arcanechat--msgs-in (region-beginning) (region-end)) (deactivate-mark)))
                   (t (list (arcanechat--msg-at-point))))))
    (if unmark-all (setq arcanechat--marked nil)
      (let ((unmark (and ids (seq-every-p (lambda (id) (memql id arcanechat--marked)) ids))))
        (dolist (id ids)
          (setq arcanechat--marked (delq id arcanechat--marked))
          (unless unmark (push id arcanechat--marked)))
        (when (= (length ids) 1)
          (goto-char (cdr (arcanechat--message-region (car ids)))))))
    (arcanechat--show-msg-marks)
    (message (if arcanechat--marked
                 (format "%s marked; C-u C-c C-m unmarks all"
                         (arcanechat--count-of (length arcanechat--marked) "%d message" "%d messages"))
               "No message marked"))))

(defun arcanechat--msg-targets ()
  "Return the ids of the messages a command acts on, oldest first.
That is the marked messages, else those in the active region, else the
message at point."
  (cond (arcanechat--marked
         (sort (copy-sequence arcanechat--marked)
               (lambda (a b) (< (or (car (arcanechat--message-region a)) 0) (or (car (arcanechat--message-region b)) 0)))))
        ((use-region-p) (or (arcanechat--msgs-in (region-beginning) (region-end))
                            (user-error "No message in the region")))
        (t (list (arcanechat--msg-at-point)))))

(defun arcanechat--msg-at-point ()
  (or (get-text-property (point) 'arcanechat-msg)
      (and (> (point) (point-min)) (get-text-property (1- (point)) 'arcanechat-msg))
      (user-error "No message here")))

(defun arcanechat-show-full-message ()
  "Show the message at point as its sender wrote it, from its HTML part, in a
window of its own: a static page with its styles and images, which runs no
scripts and gets nothing from the internet; a link clicked there opens in
the browser, after asking."
  (interactive)
  (let* ((account arcanechat--account)
         (id (arcanechat--msg-at-point))
         (html (arcanechat-call-sync "get_message_html" account id)))
    (unless (stringp html) (user-error "This message has nothing more to show"))
    (let* ((msg (arcanechat--fetch account id))
           (about (seq-find (lambda (s) (and (stringp s) (not (string-empty-p s))))
                            (list (alist-get 'subject msg) (alist-get 'text msg))))
           (title (string-join (delq nil (list (and about (truncate-string-to-width
                                                           (arcanechat--one-line about) 60 nil nil "…"))
                                               (arcanechat--sender-name msg)))
                               " - "))
           (dir (make-temp-file "arcanechat-html-" t))
           (file (expand-file-name "message.html" dir)))
      (let ((coding-system-for-write 'utf-8)) (write-region html nil file nil 'silent))
      (arcanechat--start-window (format "ac-html %s" title) file `((mode . "html") (title . ,title))
                                (lambda (_proc line) (arcanechat--html-message line))
                                (lambda (_proc) (delete-directory dir t))))))

(defun arcanechat--html-message (line)
  "Act on LINE from a window showing a message: open a link clicked there,
log the rest."
  (let ((m (ignore-errors (json-parse-string line :object-type 'alist))))
    (if (not (equal (alist-get 'op m) "link"))
        (arcanechat--log "html: %s" line)
      (let ((url (alist-get 'url m)))
        (when (y-or-n-p (format "Open %s in the browser? " url))
          (browse-url url))))))

(defun arcanechat--send (data)
  "Send the MessageData alist DATA to this buffer's chat and show it.
The quote and the waiting file go with it, and the draft is gone."
  (let* ((data (if arcanechat--quote (cons `(quotedMessageId . ,arcanechat--quote) data) data))
         (data (if arcanechat--attachment
                   (append `((file . ,(car arcanechat--attachment))
                             (filename . ,(cdr arcanechat--attachment)))
                           (when arcanechat--attachment-viewtype `((viewtype . ,arcanechat--attachment-viewtype)))
                           data)
                 data))
         (id (arcanechat-call-sync "send_msg" arcanechat--account arcanechat--chat data)))
    (setq arcanechat--quote nil arcanechat--quote-info nil arcanechat--attachment nil
          arcanechat--attachment-vcard nil arcanechat--attachment-viewtype nil arcanechat--draft-app nil)
    (arcanechat--draw-prompt)
    ;; gone before anything asks for it again, as the request would race it
    (arcanechat-call-sync "remove_draft" arcanechat--account arcanechat--chat)
    (arcanechat--put-message id (arcanechat--fetch arcanechat--account id))
    id))

(defun arcanechat--take-input ()
  (prog1 (string-trim (buffer-substring-no-properties arcanechat--input-marker (point-max)))
    (delete-region arcanechat--input-marker (point-max))))

(defun arcanechat-return ()
  "Send the input, or start a new line in it if `arcanechat-enter-sends' is nil.
Above it, open the file of the message at point, or go to the quoted message;
on an info message, open the app it comes from or go to the message it is about."
  (interactive)
  (cond ((>= (point) arcanechat--input-marker)
         (if arcanechat-enter-sends (arcanechat-send-input) (newline)))
        ((get-text-property (point) 'arcanechat-parent) (arcanechat-goto-parent))
        ((get-text-property (point) 'arcanechat-quote-msg) (arcanechat-goto-quote))
        ((get-text-property (point) 'arcanechat-app) (arcanechat-open-app))
        ((get-text-property (point) 'arcanechat-call) (arcanechat-answer-call))
        ((and (get-text-property (point) 'arcanechat-external) (get-text-property (point) 'arcanechat-opens))
         (arcanechat-open-attachment-externally))
        ((get-text-property (point) 'arcanechat-opens)
         (funcall arcanechat-open-file-function (get-text-property (point) 'arcanechat-opens)))))

(defun arcanechat-goto-parent ()
  "Open the app the info message at point comes from, or go to its message."
  (interactive)
  (let ((parent (or (get-text-property (point) 'arcanechat-parent)
                    (user-error "This message is about no other"))))
    (if (get-text-property (point) 'arcanechat-parent-app)
        (arcanechat--open-app arcanechat--account parent)
      (arcanechat--goto-message parent))))

(defun arcanechat-control-return ()
  "Send the input; above it, go to the input."
  (interactive)
  (if (>= (point) arcanechat--input-marker) (arcanechat-send-input) (goto-char (point-max))))

(defun arcanechat-send-input ()
  "Send what is typed after the prompt."
  (interactive)
  (let ((text (string-trim (buffer-substring-no-properties arcanechat--input-marker (point-max)))))
    (when (and (string-empty-p text) (not arcanechat--attachment)) (user-error "Nothing to send"))
    (arcanechat--send (unless (string-empty-p text) `((text . ,text))))
    (arcanechat--take-input)))

(defvar-local arcanechat--dropped nil "The files of a drop, gathered until it is over.")

(defun arcanechat--drop-file (uris action)
  "Take the files of URIS, one or a list, dropped into the chat; return ACTION.
Emacs 28 hands those of one drop over one by one, so they are gathered
and taken together once the drop is over."
  (let ((files (mapcar (lambda (uri) (or (dnd-get-local-file-name uri t) (user-error "No file to attach at %s" uri)))
                       (ensure-list uris))))
    (unless arcanechat--dropped (run-at-time 0 nil #'arcanechat--take-drop (current-buffer)))
    (setq arcanechat--dropped (append arcanechat--dropped files)))
  action)

(put 'arcanechat--drop-file 'dnd-multiple-handler t)

(defun arcanechat--take-drop (buf)
  "Take the files dropped into the chat BUF: one waits to be sent, as
\\[arcanechat-attach] puts it; several are sent at once, after asking."
  (arcanechat--in buf
    (let ((files (prog1 arcanechat--dropped (setq arcanechat--dropped nil))))
      (cond ((null (cdr files)) (when files (arcanechat-attach (car files))))
            ((y-or-n-p (format "Send %d files to %s? " (length files) (alist-get 'name arcanechat--info)))
             (mapc #'arcanechat--send-file files)
             (message "Sent %d files" (length files)))))))

(defun arcanechat--send-file (file &optional data)
  "Send FILE with the MessageData DATA, leaving the draft as it is, and show it."
  (let ((id (arcanechat-call-sync "send_msg" arcanechat--account arcanechat--chat
                                 `((file . ,file) (filename . ,(file-name-nondirectory file)) ,@data))))
    (arcanechat--put-message id (arcanechat--fetch arcanechat--account id))
    id))

(defconst arcanechat--attach-kinds
  '((?f "file" "File") (?i "image" "Image") (?s "sticker" "Sticker"))
  "How a file can be attached, as (KEY LABEL VIEWTYPE).")

(defun arcanechat-attach (file &optional viewtype)
  "Put FILE above the prompt, to be sent with the next message as VIEWTYPE:
\"File\" as it is, \"Image\", which core makes smaller, or \"Sticker\";
interactively, it asks first which.  RET sends it with the text typed;
its [Discard] button takes it back."
  (interactive
   (let ((kind (cdr (assq (car (read-multiple-choice
                                "Attach as" (mapcar (lambda (k) (list (car k) (cadr k))) arcanechat--attach-kinds)))
                          arcanechat--attach-kinds))))
     (list (read-file-name (format "Attach as %s: " (car kind)) nil nil t) (cadr kind))))
  (let ((file (expand-file-name file)))
    (unless (file-readable-p file) (user-error "Cannot read %s" file))
    (arcanechat--set-attachment (cons file (file-name-nondirectory file)) nil viewtype)
    ;; ready to type the text that goes with it
    (goto-char (point-max))))

;;;; Chat settings

(defconst arcanechat--timers
  '((?o "off" 0) (?m "5 minutes" 300) (?h "1 hour" 3600) (?d "1 day" 86400)
    (?w "1 week" 604800) (?f "5 weeks" 3024000) (?y "1 year" 31536000))
  "The disappearing message timers offered, as (KEY LABEL SECONDS).")

(defun arcanechat--timer-label (seconds)
  (if (memql seconds '(0 nil)) "off" (format "after %s" (arcanechat--duration seconds))))

(defun arcanechat-chat-settings ()
  "Change the name, the description or the disappearing messages of this chat.
In a one-to-one chat, the name is the contact's."
  (interactive)
  (let* ((info arcanechat--info)
         (name (alist-get 'name info))
         (single (equal (alist-get 'chatType info) "Single"))
         (what (car (read-multiple-choice
                     (format "Change %s (disappearing messages %s):" name
                             (arcanechat--timer-label (alist-get 'ephemeralTimer info)))
                     (append '((?n "name"))
                             (when (member (alist-get 'chatType info) '("Group" "OutBroadcast"))
                               '((?d "description")))
                             '((?t "disappearing messages") (?c "cancel")))))))
    (arcanechat--user-errors
      (pcase what
        (?n (let ((new (string-trim (read-string (if single "Name (empty for their own): " "Name: ")
                                                 name))))
              ;; for a contact the name is my alias, and an empty one takes it away
              (when (and (string-empty-p new) (not single)) (user-error "A name cannot be empty"))
              (if single
                  ;; the other one, never me
                  (arcanechat-call-sync "change_contact_name" arcanechat--account
                                       (car (remq 1 (alist-get 'contactIds info))) new)
                (arcanechat-call-sync "set_chat_name" arcanechat--account arcanechat--chat new))))
        (?d (arcanechat-call-sync "set_chat_description" arcanechat--account arcanechat--chat
                                 (string-trim (read-string "Description: " arcanechat--description))))
        (?t (when-let* ((timer (assq (car (read-multiple-choice "Messages disappear"
                                                                (mapcar (lambda (timer) (list (car timer) (cadr timer)))
                                                                        arcanechat--timers)))
                                     arcanechat--timers)))
              (arcanechat-call-sync "set_chat_ephemeral_timer" arcanechat--account arcanechat--chat
                                   (nth 2 timer))))))
    (when (memq what '(?n ?d ?t))
      (arcanechat--load-info)
      (arcanechat--chatlist-changed))))

;;;; Leaving and deleting chats

(defun arcanechat--leave (account chat)
  "Ask whether to leave CHAT of ACCOUNT, delete it too, or neither, and do it.
A chat that cannot be left, like a one-to-one chat, can only be deleted."
  (let* ((full (arcanechat-call-sync "get_full_chat_by_id" account chat))
         (name (alist-get 'name full))
         (leavable (and (member (alist-get 'chatType full) '("Group" "InBroadcast"))
                        (alist-get 'selfInGroup full)))
         (answer (car (read-multiple-choice
                       (if leavable (format "Leave group %s?" name) (format "Delete chat %s?" name))
                       (if leavable
                           '((?l "leave" "leave the group, the others are told")
                             (?d "leave & delete" "leave, then delete the chat and its messages here")
                             (?c "cancel" "do nothing"))
                         '((?d "delete" "delete the chat and its messages here")
                           (?c "cancel" "do nothing")))))))
    (when (and leavable (memq answer '(?l ?d)))
      (arcanechat-call-sync "leave_group" account chat))
    (when (eq answer ?d)
      (arcanechat-call-sync "delete_chat" account chat)
      (when-let* ((buf (arcanechat--chat-buffer account chat)))
        (with-current-buffer buf (setq arcanechat--deleted t))
        (kill-buffer buf)))
    (arcanechat--chatlist-changed)
    answer))

(defun arcanechat-leave-chat ()
  "Leave this group, or delete this chat, after asking."
  (interactive)
  (arcanechat--leave arcanechat--account arcanechat--chat))

(defun arcanechat-list-leave ()
  "Leave the group on this line, or delete the chat, after asking.
With marked chats, or chats in the active region, that goes for all of them."
  (interactive)
  (let ((targets (arcanechat--list-targets)))
    (if (cdr targets) (arcanechat--leave-several targets)
      (arcanechat--leave (caar targets) (cdar targets)))))

(defun arcanechat--leave-several (targets)
  "Ask once whether to leave the groups among TARGETS, delete all, or neither.
TARGETS are (ACCOUNT . CHAT); chats that cannot be left can only be deleted."
  (let* ((leavable (seq-filter (lambda (c)
                                 (let ((full (arcanechat-call-sync "get_full_chat_by_id" (car c) (cdr c))))
                                   (and (member (alist-get 'chatType full) '("Group" "InBroadcast"))
                                        (alist-get 'selfInGroup full))))
                               targets))
         (answer (car (read-multiple-choice
                       (format "Delete %d chats?" (length targets))
                       (if leavable
                           `((?l "leave" ,(format "leave the %d groups among them, the others are told"
                                                  (length leavable)))
                             (?d "leave & delete" "leave the groups, then delete all the chats and their messages here")
                             (?c "cancel" "do nothing"))
                         '((?d "delete" "delete the chats and their messages here")
                           (?c "cancel" "do nothing")))))))
    (when (memq answer '(?l ?d))
      (dolist (c leavable) (arcanechat-call-sync "leave_group" (car c) (cdr c))))
    (when (eq answer ?d)
      (dolist (c targets)
        (arcanechat-call-sync "delete_chat" (car c) (cdr c))
        (when-let* ((buf (arcanechat--chat-buffer (car c) (cdr c))))
          (with-current-buffer buf (setq arcanechat--deleted t))
          (kill-buffer buf))))
    (when (memq answer '(?l ?d))
      (message "%s %d chats" (if (eq answer ?d) "Deleted" "Left the groups among") (length targets)))
    (arcanechat--chatlist-changed)
    answer))

;;;; Drafts

(defun arcanechat--save-draft ()
  "Keep the input, the quote and the waiting file as the chat's draft in core.
Without any of them, the chat has no draft."
  (when (and arcanechat--chat arcanechat--input-marker (process-live-p arcanechat--process))
    (let ((text (string-trim (buffer-substring-no-properties arcanechat--input-marker (point-max)))))
      (ignore-errors
        (let ((arcanechat-timeout 5))
          (if (and (string-empty-p text) (not arcanechat--attachment) (not arcanechat--quote))
              (arcanechat-call-sync "remove_draft" arcanechat--account arcanechat--chat)
            (arcanechat-call-sync "misc_set_draft" arcanechat--account arcanechat--chat
                                 (if (string-empty-p text) :null text)
                                 (or (car arcanechat--attachment) :null)
                                 (or (cdr arcanechat--attachment) :null)
                                 (or arcanechat--quote :null)
                                 (or arcanechat--attachment-viewtype :null))))))))

(defun arcanechat--load-draft ()
  "Put the chat's draft from core into the input.
Its quote and file become the reply and the waiting file."
  (when-let* ((draft (arcanechat-call-sync "get_draft" arcanechat--account arcanechat--chat)))
    (arcanechat--take-draft draft)
    (arcanechat--draw-prompt)
    (let ((inhibit-read-only t))
      (delete-region arcanechat--input-marker (point-max))
      (save-excursion (goto-char (point-max)) (insert (or (alist-get 'text draft) ""))))
    (goto-char (point-max))
    (set-buffer-modified-p nil)))

(defun arcanechat-reply ()
  "Make the next message a reply to the message at point."
  (interactive)
  (arcanechat--set-quote (arcanechat--msg-at-point))
  (goto-char (point-max)))

(defun arcanechat-reply-privately ()
  "Reply to the message at point in the one-to-one chat with its sender.
That chat opens with the message as its reply; in a one-to-one chat
this is a plain reply."
  (interactive)
  (let* ((id (arcanechat--msg-at-point))
         (from (alist-get 'fromId (arcanechat--fetch arcanechat--account id))))
    (when (eql from 1) (user-error "That is my own message"))
    (if (equal (alist-get 'chatType arcanechat--info) "Single")
        (arcanechat-reply)
      (let ((chat (arcanechat-call-sync "create_chat_by_contact_id" arcanechat--account from)))
        (with-current-buffer (arcanechat-open-chat arcanechat--account chat)
          (arcanechat--set-quote id)
          (goto-char (point-max)))))))

(defun arcanechat-cancel-reply ()
  "Send the next message without quote."
  (interactive)
  (arcanechat--set-quote nil))

(defun arcanechat-react (reaction)
  "React with REACTION to the message at point; an empty one takes mine back."
  (interactive (list (read-string "Reaction (empty removes): " nil nil "👍")))
  (arcanechat-call-sync "send_reaction" arcanechat--account (arcanechat--msg-at-point)
                       (if (string-empty-p reaction) [] (vector reaction))))

(defun arcanechat-copy-text ()
  "Copy the text of the message at point, or of the marked ones, or of those
in the region, to the kill ring and the clipboard; several apart by a line."
  (interactive)
  (let* ((ids (arcanechat--msg-targets))
         (msgs (arcanechat-call-sync "get_messages" arcanechat--account (vconcat ids)))
         (texts (delq nil (mapcar (lambda (id) (let ((text (alist-get 'text (arcanechat--lookup msgs id))))
                                                 (and text (not (string-empty-p text)) text)))
                                  ids))))
    (unless texts (user-error (if (cdr ids) "These messages have no text" "This message has no text")))
    (kill-new (string-join texts "\n\n"))
    (deactivate-mark)
    (message "Copied the text of %s" (arcanechat--count-of (length texts) "%d message" "%d messages"))))

(defun arcanechat-copy-image ()
  "Copy the image of the message at point to the clipboard, to paste into
other programs: with wl-copy on Wayland, with xclip on X11."
  (interactive)
  (let* ((msg (arcanechat--fetch arcanechat--account (arcanechat--msg-at-point)))
         (file (alist-get 'file msg)))
    (unless (and file (member (alist-get 'viewType msg) '("Image" "Gif" "Sticker")))
      (user-error "This message has no image"))
    (arcanechat--copy-image file)))

(defun arcanechat--copy-image (file)
  "Put the image FILE on the clipboard, with wl-copy or xclip."
  (let ((mime (arcanechat--mime file))
        (wl-copy (and (getenv "WAYLAND_DISPLAY") (executable-find "wl-copy")))
        (xclip (and (getenv "DISPLAY") (executable-find "xclip"))))
    ;; both keep the image on the clipboard after they return
    (cond (wl-copy (call-process wl-copy file 0 nil "--type" mime))
          (xclip (call-process xclip nil 0 nil "-selection" "clipboard" "-t" mime "-i" file))
          (t (user-error "Copying an image needs wl-copy (Wayland) or xclip (X11)")))
    (message "Copied the image")))

(defun arcanechat-edit (text)
  "Replace the text of my message at point with TEXT, for everyone."
  (interactive
   (let ((id (arcanechat--msg-at-point)))
     (unless (get-text-property (point) 'arcanechat-out) (user-error "Only my own messages can be edited"))
     (list (read-string "Edit: " (alist-get 'text (arcanechat--fetch arcanechat--account id))))))
  (arcanechat-call-sync "send_edit_request" arcanechat--account (arcanechat--msg-at-point) text))

(defun arcanechat-delete (everyone)
  "Delete the message at point here, or the marked ones, or those in the region.
With prefix argument EVERYONE, delete them for all members.
In the input, and above it, without marks or a region, clear what is
being written instead."
  (interactive "P")
  (if (and (>= (point) arcanechat--prompt-marker) (not arcanechat--marked) (not (use-region-p)))
      (arcanechat-clear-draft)
    (dolist (id (arcanechat--delete-messages everyone)) (arcanechat--put-message id nil))))

(defun arcanechat-clear-draft ()
  "Clear what is being written: the text, to the kill ring, the reply and the file."
  (interactive)
  (let ((inhibit-read-only t))
    (when (> (point-max) arcanechat--input-marker) (kill-region arcanechat--input-marker (point-max))))
  (setq arcanechat--quote nil arcanechat--quote-info nil)
  ;; with the text gone, this takes the draft away in core too
  (arcanechat--set-attachment nil)
  (goto-char (point-max))
  (message "Cleared; C-y brings the text back"))

(defun arcanechat--delete-messages (everyone)
  "Delete the messages at point, marked or in the region, after asking;
EVERYONE for all members.  Return their ids, nil if not deleted."
  (let* ((ids (arcanechat--msg-targets))
         (what (if (cdr ids) (format "these %d messages" (length ids)) "this message")))
    (when (yes-or-no-p (if everyone (format "Delete %s for everyone? " what) (format "Delete %s here? " what)))
      (arcanechat--user-errors
        (arcanechat-call-sync (if everyone "delete_messages_for_all" "delete_messages")
                             arcanechat--account (vconcat ids)))
      (deactivate-mark)
      (message "Deleted %s" what)
      ids)))

(defun arcanechat--file-at-point ()
  (or (get-text-property (point) 'arcanechat-file)
      (user-error "This message has no file")))

(defun arcanechat-open-attachment ()
  "Open the file of the message at point."
  (interactive)
  (funcall arcanechat-open-file-function (arcanechat--file-at-point)))

(declare-function w32-shell-execute "w32fns.c")

(defun arcanechat-open-attachment-externally ()
  "Open the file of the message at point in the system's application for it.
The file is copied under its real name first, since core keeps it under another."
  (interactive)
  (let ((blob (arcanechat--file-at-point)))
    (arcanechat--open-externally blob (get-text-property (point) 'arcanechat-file-name))))

(defun arcanechat--open-externally (blob name)
  "Open the file BLOB, a copy under its NAME, in the system's application."
  (let* ((name (or name (file-name-nondirectory blob)))
         (copy (expand-file-name (file-name-nondirectory name) (make-temp-file "arcanechat-" t))))
    (copy-file blob copy)
    (if arcanechat-external-open-command
        (call-process arcanechat-external-open-command nil 0 nil copy)
      (w32-shell-execute "open" copy))
    (message "Opened %s" name)))

(defun arcanechat-pinned-open ()
  "Open the file of the pinned message the banner shows, as RET does on it in
the chat: an app runs, video and audio go to their application."
  (interactive)
  (let* ((pinned (or (nth arcanechat--pinned-index arcanechat--pinned) (user-error "No pinned message")))
         (msg (arcanechat--fetch arcanechat--account (alist-get 'id pinned)))
         (file (alist-get 'file msg)))
    (cond ((not file) (user-error "The pinned message has no file"))
          ((not (equal (alist-get 'downloadState msg) "Done"))
           (user-error "Its file is not downloaded yet; C-c C-j goes to it, C-c C-d there downloads it"))
          ((equal (alist-get 'viewType msg) "Webxdc") (arcanechat--open-app arcanechat--account (alist-get 'id msg)))
          ((equal (alist-get 'viewType msg) "Vcard") (arcanechat-start-chat-from-vcard file))
          ((arcanechat--external-p msg) (arcanechat--open-externally file (alist-get 'fileName msg)))
          (t (funcall arcanechat-open-file-function file)))))

(defun arcanechat-save-attachment (target &optional files)
  "Copy the file of the message at point to TARGET.
With marked messages, or messages in the region, their files go into the
directory TARGET under their names.  FILES are theirs, as (FILE . NAME)."
  (interactive (let ((files (arcanechat--msg-files arcanechat--account (arcanechat--msg-targets))))
                 (list (arcanechat--read-save-target files) files)))
  (arcanechat--save-files (or files (arcanechat--msg-files arcanechat--account (arcanechat--msg-targets)))
                         target))

(defun arcanechat--msg-files (account ids)
  "The files of the messages IDS of ACCOUNT, as (FILE . NAME)."
  (let ((msgs (and ids (arcanechat-call-sync "get_messages" account (vconcat ids)))))
    (delq nil (mapcar (lambda (id)
                        (let ((msg (arcanechat--lookup msgs id)))
                          (when (alist-get 'file msg)
                            (cons (alist-get 'file msg)
                                  (file-name-nondirectory (or (alist-get 'fileName msg) (alist-get 'file msg)))))))
                      ids))))

(defun arcanechat--read-save-target (files)
  "Ask where FILES, as (FILE . NAME), go: a file for one, a directory for several."
  (cond ((null files) (user-error "No file here"))
        ((cdr files) (read-directory-name "Save the files to directory: "))
        (t (read-file-name "Save to: " nil nil nil (cdar files)))))

(defun arcanechat--save-files (files target)
  "Copy FILES, as (FILE . NAME), to TARGET: one under that name or into that
directory under its own name, several into the directory TARGET."
  (unless files (user-error "No file here"))
  (if (cdr files)
      (arcanechat--copy-files files target)
    (let ((dest (if (file-directory-p target) (expand-file-name (cdar files) target) target)))
      (copy-file (caar files) dest 1)
      (message "Saved %s" (abbreviate-file-name dest)))))

(defun arcanechat--copy-files (files dir)
  "Copy FILES, each (FILE . NAME), into DIR under their names, numbering a
name already taken."
  (make-directory dir t)
  (pcase-dolist (`(,blob . ,name) files)
    (let ((target (expand-file-name name dir)) (n 1))
      (while (file-exists-p target)
        (setq target (expand-file-name (format "%s (%d)%s" (file-name-sans-extension name) (cl-incf n)
                                               (if (file-name-extension name) (concat "." (file-name-extension name)) ""))
                                       dir)))
      (copy-file blob target)))
  (deactivate-mark)
  (message "Saved %s to %s" (arcanechat--count-of (length files) "%d file" "%d files") dir))

(defun arcanechat-download ()
  "Download the full message at point, for files not fetched automatically."
  (interactive)
  (arcanechat-call-sync "download_full_message" arcanechat--account (arcanechat--msg-at-point)))

(defun arcanechat-accept ()
  "Accept the contact request of this chat."
  (interactive)
  (arcanechat-call-sync "accept_chat" arcanechat--account arcanechat--chat)
  (arcanechat--load-info))

;;;; The chat list

(defvar arcanechat-list-mode-map (make-sparse-keymap) "Keymap of `arcanechat-list-mode'.")

;; bound outside the defvar, so that loading a new version updates them
(let ((map arcanechat-list-mode-map))
  (set-keymap-parent map tabulated-list-mode-map)
  (define-key map (kbd "RET") #'arcanechat-list-open-or-toggle)
  (define-key map (kbd "TAB") #'arcanechat-list-toggle-profile)
  (define-key map (kbd "<backtab>") #'arcanechat-list-toggle-all-profiles)
  (define-key map (kbd "R") #'arcanechat-list-relays)
  (define-key map (kbd "D") #'arcanechat-list-delete-profile)
  (define-key map (kbd "+") #'arcanechat-add-profile)
  (define-key map (kbd "C") #'arcanechat-list-config)
  (define-key map (kbd "g") #'arcanechat-list-refresh)
  (define-key map (kbd "a") #'arcanechat-list-accept)
  (define-key map (kbd "j") #'arcanechat-join)
  (define-key map (kbd "i") #'arcanechat-list-invite)
  (define-key map (kbd "u") #'arcanechat-list-toggle-unread)
  (define-key map (kbd "l") #'arcanechat-list-leave)
  (define-key map (kbd "A") #'arcanechat-list-toggle-archived)
  (define-key map (kbd "c") #'arcanechat-contacts)
  (define-key map (kbd "n") #'arcanechat-new-chat)
  (define-key map (kbd "e") #'arcanechat-list-archive)
  (define-key map (kbd "m") #'arcanechat-list-mute)
  (define-key map (kbd "M") #'arcanechat-list-mute-profile)
  (define-key map (kbd "E") #'arcanechat-list-edit-profile)
  (define-key map (kbd "S") #'arcanechat-list-backup)
  (define-key map (kbd "T") #'arcanechat-list-add-second-device)
  (define-key map (kbd "P") #'arcanechat-list-proxies)
  (define-key map (kbd "G") #'arcanechat-list-media)
  (define-key map (kbd "V") #'arcanechat-list-info)
  (define-key map (kbd "L") #'arcanechat-list-map)
  (define-key map (kbd "p") #'arcanechat-list-pin)
  (define-key map (kbd "r") #'arcanechat-list-toggle-read)
  (define-key map (kbd "*") #'arcanechat-list-mark)
  (define-key map (kbd "C-c /") #'arcanechat-list-search-messages)
  (define-key map (kbd "N") #'arcanechat-clone-chat)
  (define-key map (kbd "U") #'arcanechat-list-unmark-all)
  (define-key map (kbd "I") #'arcanechat-list-chat-invite-link)
  (define-key map (kbd "v") #'arcanechat-list-chat-profile)
  (define-key map (kbd "q") #'arcanechat-list-quit)
  (define-key map (kbd "/") #'arcanechat-list-search)
  (define-key map (kbd "C-c C-SPC") #'arcanechat-next-unread))

(define-derived-mode arcanechat-list-mode tabulated-list-mode "ArcaneChat"
  "The chats of all ArcaneChat profiles.
\\{arcanechat-list-mode-map}"
  (setq tabulated-list-padding 1)
  (setq-local revert-buffer-function (lambda (&rest _) (arcanechat--maybe-network) (arcanechat-list-refresh)))
  (add-hook 'window-buffer-change-functions #'arcanechat--list-shown nil t)
  (add-hook 'kill-buffer-hook #'arcanechat--list-killed nil t)
  (setq mode-line-process '(:eval (unless (process-live-p arcanechat--process) " stopped"))))

(defun arcanechat--chatlist-changed ()
  "Load the chat list again soon."
  (setq arcanechat--list-stale t)
  (arcanechat--schedule))

(defvar-local arcanechat--list-query nil
  "The query the chat list shows the chats of, like \"is:unread\"; nil for all.")

(defun arcanechat-list-toggle-unread ()
  "Show only the chats with unread messages, or all chats again."
  (interactive)
  (arcanechat--set-list-query (unless (equal arcanechat--list-query "is:unread") "is:unread")))

(defun arcanechat-list-search (query)
  "Show only the chats matching QUERY; an empty QUERY shows all chats."
  (interactive (list (read-string "Search chats (empty shows all): ")))
  (arcanechat--set-list-query (unless (string-empty-p (string-trim query)) (string-trim query))))

(defvar-local arcanechat--list-archived nil
  "Whether the chat list shows the archived chats instead of the others.")

;; core ignores the archived flag when there is a query, so the archived
;; view and a query replace each other instead of adding up
(defun arcanechat--set-list-query (query &optional archived)
  (with-current-buffer (get-buffer-create "*arcanechat*")
    (setq arcanechat--list-query query
          arcanechat--list-archived (and archived (not query)))
    (setq mode-name (cond (arcanechat--list-archived "ArcaneChat[archived]")
                          ((null query) "ArcaneChat")
                          ((equal query "is:unread") "ArcaneChat[unread]")
                          (t (format "ArcaneChat[%s]" query))))
    (force-mode-line-update)
    (arcanechat-list-refresh)))

(defun arcanechat-list-quit ()
  "End a search, the unread or the archived chats, back to all chats; with
all shown, hide the chat list, which stays for the connection it holds."
  (interactive)
  (if (or arcanechat--list-query arcanechat--list-archived)
      (arcanechat--set-list-query nil)
    (quit-window)))

(defun arcanechat-list-toggle-archived ()
  "Show only the archived chats, or the other chats again."
  (interactive)
  (arcanechat--set-list-query nil (not arcanechat--list-archived)))

(defun arcanechat-new-chat ()
  "Create a group or a channel, asking which with one key, and open it.
A new group then offers the contacts to add."
  (interactive)
  (let ((kind (car (read-multiple-choice "New" '((?g "group") (?c "channel") (?x "cancel"))))))
    (when (memq kind '(?g ?c))
      (let* ((account (arcanechat--read-account))
             (name (string-trim (read-string (if (eq kind ?g) "Group name: " "Channel name: ")))))
        (when (string-empty-p name) (user-error "A chat needs a name"))
        (let ((chat (if (eq kind ?g)
                        (arcanechat-call-sync "create_group_chat" account name :false)
                      (arcanechat-call-sync "create_broadcast" account name))))
          (arcanechat--chatlist-changed)
          (with-current-buffer (arcanechat-open-chat account chat)
            (if (eq kind ?c)
                (message "Channel %s made; I in the chat list copies its invite link" name)
              ;; members right away, as other clients ask for them
              (condition-case nil
                  (with-current-buffer (arcanechat-chat-profile) (arcanechat-chat-profile-add))
                (user-error (message "Group %s made; C-c C-n, then a, adds members" name))))))))))

(defun arcanechat-clone-chat ()
  "Make a new group or channel like this one, or like the one on the line.
It gets the same name, image and description, and a group the same members;
the subscribers of a channel come only by its invite link."
  (interactive)
  (pcase-let* ((`(,account . ,chat) (if (derived-mode-p 'arcanechat-list-mode) (arcanechat--list-chat-at-point)
                                       (cons arcanechat--account arcanechat--chat)))
               (full (arcanechat-call-sync "get_full_chat_by_id" account chat))
               (type (alist-get 'chatType full))
               (name (alist-get 'name full))
               (others (remq 1 (alist-get 'contactIds full))))
    (unless (member type '("Group" "OutBroadcast")) (user-error "Only a group or a channel can be cloned"))
    (when (y-or-n-p (if (equal type "Group")
                        (format "Make a new group %s with its %s? " name
                                (arcanechat--count-of (length others) "%d other member" "%d other members"))
                      (format "Make a new channel %s, without subscribers until they join? " name)))
      (let ((new (if (equal type "Group")
                     (arcanechat-call-sync "create_group_chat" account name :false)
                   (arcanechat-call-sync "create_broadcast" account name)))
            (description (arcanechat-call-sync "get_chat_description" account chat))
            (image (alist-get 'profileImage full)))
        (when (and description (not (string-empty-p description)))
          (arcanechat-call-sync "set_chat_description" account new description))
        (when image (arcanechat-call-sync "set_chat_profile_image" account new image))
        (when (equal type "Group")
          (dolist (contact others) (arcanechat-call-sync "add_contact_to_chat" account new contact)))
        (arcanechat--chatlist-changed)
        (arcanechat-open-chat account new)
        (message (if (equal type "Group") "Made the group %s; they see it with the first message"
                   "Made the channel %s; I in the chat list copies its invite link")
                 name)
        new))))

(defun arcanechat-list-chat-invite-link ()
  "Show the invite QR code of the group or channel on this line."
  (interactive)
  (pcase-let ((`(,account . ,chat) (arcanechat--list-chat-at-point)))
    (arcanechat--chat-invite account chat)))

(defun arcanechat-list-chat-profile ()
  "Show the profile of the chat on this line, as C-c C-n in the chat."
  (interactive)
  (pcase-let ((`(,account . ,chat) (arcanechat--list-chat-at-point)))
    (arcanechat--show-profile account chat nil (arcanechat--list-name (list (cons account chat))))))

(defun arcanechat--chat-invite (account chat)
  "Show the invite QR code of the group or channel CHAT of ACCOUNT."
  (let* ((full (arcanechat-call-sync "get_full_chat_by_id" account chat))
         (name (alist-get 'name full)))
    ;; core still makes a link for a group I left, which could let nobody in
    (when (and (equal (alist-get 'chatType full) "Group") (not (alist-get 'selfInGroup full)))
      (user-error "You left %s, so you cannot invite to it" name))
    ;; which chats have a link at all, core knows: it refuses the others
    (let ((link (condition-case nil
                    (arcanechat-call-sync "get_chat_securejoin_qr_code" account chat)
                  (error nil))))
      (when (or (null link) (string-empty-p link))
        (user-error "%s has no invite link; groups and your own channels have one" name))
      (arcanechat--invite-qr account chat name (format "Scan this to join %s, or send the invite link:" name)))))

(defun arcanechat--list-name (targets)
  "Name the chats TARGETS for a message: the name of one, or how many."
  (if (cdr targets) (format "%d chats" (length targets))
    (alist-get 'name (arcanechat-call-sync "get_basic_chat_info" (caar targets) (cdar targets)))))

(defun arcanechat-list-mute ()
  "Mute the marked chats, or the chat on this line, for a time asked for
with one key.  When all are muted, they are unmuted."
  (interactive)
  (let* ((targets (arcanechat--list-targets))
         (name (arcanechat--list-name targets))
         (duration
          (if (seq-every-p (lambda (c) (alist-get 'isMuted (arcanechat-call-sync "get_basic_chat_info" (car c) (cdr c))))
                           targets)
              '((kind . "NotMuted"))
            (pcase (car (read-multiple-choice
                         (format "Mute %s for" name)
                         '((?h "1 hour") (?8 "8 hours") (?d "1 day") (?w "7 days")
                           (?f "forever") (?c "cancel"))))
              (?h '((kind . "Until") (duration . 3600)))
              (?8 '((kind . "Until") (duration . 28800)))
              (?d '((kind . "Until") (duration . 86400)))
              (?w '((kind . "Until") (duration . 604800)))
              (?f '((kind . "Forever")))))))
    (when duration
      (dolist (c targets) (arcanechat-call-sync "set_chat_mute_duration" (car c) (cdr c) duration))
      (message "%s %s" (if (equal (alist-get 'kind duration) "NotMuted") "Unmuted" "Muted") name)
      (arcanechat-list-refresh))))

(defun arcanechat--list-set-visibility (field visibility done undone)
  "Give the marked chats, or the chat on this line, VISIBILITY.
When all already have it, as their FIELD says, they get \"Normal\" back.
DONE and UNDONE are the words for the message."
  (let* ((targets (arcanechat--list-targets))
         (name (arcanechat--list-name targets))
         (undo (seq-every-p (lambda (c) (alist-get field (arcanechat-call-sync "get_basic_chat_info" (car c) (cdr c))))
                            targets)))
    (dolist (c targets)
      (arcanechat-call-sync "set_chat_visibility" (car c) (cdr c) (if undo "Normal" visibility)))
    (message "%s %s" (if undo undone done) name)
    (arcanechat-list-refresh)))

(defun arcanechat-list-pin ()
  "Pin the marked chats, or the chat on this line, to the top of the list.
When all are pinned, they are unpinned."
  (interactive)
  (arcanechat--list-set-visibility 'pinned "Pinned" "Pinned" "Unpinned"))

(defvar-local arcanechat--list-marks nil "The marked chats, each (ACCOUNT . CHAT).")

(defun arcanechat-list-toggle-read ()
  "Mark the marked chats, or the chat on this line, read if one has
new messages, else unread.  On a profile header, mark all its chats read."
  (interactive)
  (let ((id (tabulated-list-get-id)))
    (if (and (keywordp (car-safe id)) (not arcanechat--list-marks) (not (use-region-p)))
        (arcanechat--profile-read (cadr id))
      (arcanechat--toggle-read))))

(defun arcanechat--profile-read (account)
  "Mark all chats of ACCOUNT read, and close their notifications."
  (arcanechat-call-sync "marknoticed_all_chats" account)
  (dolist (entry arcanechat--activity)
    (when (eql (caar entry) account) (arcanechat--close-notification account (cdar entry))))
  (setq arcanechat--activity (seq-remove (lambda (entry) (eql (caar entry) account)) arcanechat--activity))
  (maphash (lambda (key _) (when (eql (car key) account) (arcanechat--close-notification account (cdr key))))
           arcanechat--notifications)
  (force-mode-line-update t)
  (message "Marked all chats of %s read" (arcanechat--profile-name account))
  (arcanechat-list-refresh))

(defun arcanechat--toggle-read ()
  "Mark the marked chats, or the chat on this line, read or unread."
  (let* ((targets (arcanechat--list-targets))
         (fresh (seq-some (lambda (c) (> (or (arcanechat-call-sync "get_fresh_msg_cnt" (car c) (cdr c)) 0) 0))
                          targets)))
    (dolist (c targets)
      (if (not fresh)
          (arcanechat-call-sync "markfresh_chat" (car c) (cdr c))
        (arcanechat-call-sync "marknoticed_chat" (car c) (cdr c))
        (setq arcanechat--activity (assoc-delete-all c arcanechat--activity))
        (arcanechat--close-notification (car c) (cdr c))))
    (force-mode-line-update t)
    (message "Marked %s %s" (arcanechat--list-name targets) (if fresh "read" "unread"))
    (arcanechat-list-refresh)))

(defun arcanechat-list-archive ()
  "Archive the marked chats, or the chat on this line.
When all are archived, they are unarchived."
  (interactive)
  (arcanechat--list-set-visibility 'archived "Archived" "Archived" "Unarchived"))

(defun arcanechat--list-chats-in (beg end)
  "Return the ids on the lines from BEG to END, but those of headers."
  (save-excursion
    (goto-char beg)
    (let (ids)
      (while (< (point) end)
        (let ((id (tabulated-list-get-id)))
          (when (and id (not (keywordp (car-safe id)))) (push id ids)))
        (forward-line 1))
      (nreverse ids))))

(defun arcanechat--region-ids ()
  "Return the ids on the lines of the region, but those of headers."
  (arcanechat--list-chats-in (save-excursion (goto-char (region-beginning)) (line-beginning-position))
                            (region-end)))

(defun arcanechat--list-targets ()
  "Return the chats a command in the chat list acts on.
That is the marked chats, else those in the active region, else the chat
on this line."
  (cond (arcanechat--list-marks (reverse arcanechat--list-marks))
        ((use-region-p)
         (or (arcanechat--region-ids) (user-error "No chat in the region")))
        (t (list (arcanechat--list-chat-at-point)))))

(defun arcanechat-list-mark ()
  "Mark the chat on this line for the next commands, or unmark it, and go on.
On a profile header, that goes for all its chats shown;
with an active region, for the chats in it."
  (interactive)
  (let* ((id (or (tabulated-list-get-id) (user-error "No chat here")))
         (ids (cond ((use-region-p)
                     (prog1 (arcanechat--region-ids) (deactivate-mark)))
                    ((keywordp (car id))
                     (seq-filter (lambda (i) (eql (car i) (cadr id)))
                                 (arcanechat--list-chats-in (point-min) (point-max))))
                    (t (list id))))
         (unmark (and ids (seq-every-p (lambda (i) (member i arcanechat--list-marks)) ids))))
    (dolist (i ids)
      (setq arcanechat--list-marks (delete i arcanechat--list-marks))
      (unless unmark (push i arcanechat--list-marks)))
    (arcanechat--list-show-marks)
    (unless (keywordp (car id)) (forward-line 1))))

(defun arcanechat-list-unmark-all ()
  "Unmark all chats."
  (interactive)
  (setq arcanechat--list-marks nil)
  (arcanechat--list-show-marks))

(defun arcanechat--list-show-marks ()
  "Show the marks on the chats in the list, and forget those no longer there."
  (remove-overlays (point-min) (point-max) 'arcanechat-mark t)
  (let ((shown (arcanechat--list-chats-in (point-min) (point-max))))
    (setq arcanechat--list-marks (seq-filter (lambda (i) (member i shown)) arcanechat--list-marks)))
  (save-excursion
    (goto-char (point-min))
    (while (not (eobp))
      (when (member (tabulated-list-get-id) arcanechat--list-marks)
        (let ((line (make-overlay (line-beginning-position) (line-end-position)))
              (tag (make-overlay (point) (1+ (point)))))
          (overlay-put line 'arcanechat-mark t)
          (overlay-put line 'face 'arcanechat-marked)
          (overlay-put tag 'arcanechat-mark t)
          (overlay-put tag 'display "*")))
      (forward-line 1))))

(defun arcanechat--list-chat-at-point ()
  "Return (ACCOUNT . CHAT) of the line in the chat list.
A profile header is refused."
  (let ((id (or (tabulated-list-get-id) (user-error "No chat here"))))
    (when (keywordp (car id)) (user-error "That is a profile, not a chat"))
    id))

(defvar-local arcanechat--list-collapsed nil "The profiles whose chats the list hides.")
(defvar-local arcanechat--list-last nil "The last ACCOUNTS and LISTS printed, for toggling.")
(defvar-local arcanechat--list-colors nil "The color of each profile, as an alist.")
(defvar-local arcanechat--list-section nil
  "A function of a profile and whether it is collapsed, returning its entries.
That is its header line, and unless collapsed the lines under it.")

(defun arcanechat-list-toggle-profile ()
  "Hide the chats of the profile on this line, or show them again."
  (interactive)
  (let* ((id (or (tabulated-list-get-id) (user-error "No chat here")))
         (account (if (keywordp (car id)) (cadr id) (car id))))
    (setq arcanechat--list-collapsed
          (if (memql account arcanechat--list-collapsed) (delq account arcanechat--list-collapsed)
            (cons account arcanechat--list-collapsed)))
    (when arcanechat--list-section (arcanechat--redraw-section account))
    ;; the cursor on the header of that profile
    (goto-char (point-min))
    (while (and (not (equal (tabulated-list-get-id) (list :profile account))) (zerop (forward-line 1))))
    (dolist (w (get-buffer-window-list (current-buffer) nil t)) (set-window-point w (point)))))

(defun arcanechat-list-toggle-all-profiles ()
  "Hide the chats of all profiles, or show them all when all are hidden."
  (interactive)
  (let* ((accounts (delq nil (mapcar (lambda (e) (and (keywordp (car-safe (car e))) (cadr (car e))))
                                     tabulated-list-entries)))
         (here (let ((id (tabulated-list-get-id))) (if (keywordp (car-safe id)) (cadr id) (car-safe id))))
         (hide (seq-some (lambda (a) (not (memql a arcanechat--list-collapsed))) accounts)))
    (unless (and accounts arcanechat--list-section) (user-error "Only one profile, nothing to hide"))
    (dolist (account accounts)
      (unless (eq (and (memql account arcanechat--list-collapsed) t) hide)
        (setq arcanechat--list-collapsed (if hide (cons account arcanechat--list-collapsed)
                                          (delq account arcanechat--list-collapsed)))
        (arcanechat--redraw-section account)))
    ;; the cursor on the header of the profile it was in
    (goto-char (point-min))
    (while (and here (not (equal (tabulated-list-get-id) (list :profile here))) (zerop (forward-line 1))))
    (dolist (w (get-buffer-window-list (current-buffer) nil t)) (set-window-point w (point)))))

(defun arcanechat--redraw-section (account)
  "Draw the lines of the profile ACCOUNT anew, and only those.
With thousands of lines, printing all of them again takes seconds."
  (let* ((inhibit-read-only t)
         (gc-cons-threshold (max gc-cons-threshold 50000000))
         (new (funcall arcanechat--list-section account (memql account arcanechat--list-collapsed)))
         (owner (lambda (id) (if (keywordp (car-safe id)) (cadr id) (car-safe id))))
         done)
    (save-excursion
      (goto-char (point-min))
      (while (and (not (equal (tabulated-list-get-id) (list :profile account))) (zerop (forward-line 1))))
      (let ((beg (point)))
        (forward-line 1)
        (while (and (not (eobp)) (eql (funcall owner (tabulated-list-get-id)) account)) (forward-line 1))
        (delete-region beg (point))
        (goto-char beg)
        (dolist (entry new) (funcall tabulated-list-printer (car entry) (cadr entry)))))
    (setq tabulated-list-entries
          (let (out)
            (dolist (entry tabulated-list-entries (nreverse out))
              (if (not (eql (funcall owner (car entry)) account)) (push entry out)
                (unless done (setq out (append (reverse new) out) done t))))))
    (when (derived-mode-p 'arcanechat-list-mode) (arcanechat--list-show-marks))
    (set-buffer-modified-p nil)))

(defun arcanechat--profile-name (account)
  "The name of the profile ACCOUNT, or its number while it has none."
  (or (alist-get account (arcanechat--accounts)) (format "profile %d" account)))

(defun arcanechat--profile-buffer (account title mode fill)
  "Return the buffer TITLE of ACCOUNT, its name after it, in MODE, filled by
the command FILL."
  (with-current-buffer (get-buffer-create (format "*ac %s: %s*" title (arcanechat--profile-name account)))
    (funcall mode)
    (setq arcanechat--account account)
    (funcall fill)
    (current-buffer)))

(defun arcanechat--relays-buffer (account)
  "Return the buffer listing the relays of ACCOUNT, filled."
  (arcanechat--profile-buffer account "relays" #'arcanechat-relays-mode #'arcanechat-relays-refresh))

(defun arcanechat--proxies-buffer (account)
  "Return the buffer listing the proxies of ACCOUNT, filled."
  (arcanechat--profile-buffer account "proxies" #'arcanechat-proxies-mode #'arcanechat-proxies-refresh))

(defun arcanechat--config-buffer (account)
  "Return the buffer with the configuration of ACCOUNT, filled."
  (arcanechat--profile-buffer account "config" #'arcanechat-config-mode #'arcanechat-config-refresh))

(defun arcanechat--list-profile-at-point ()
  "Return the profile of the line in the chat list.
Without a line, ask which."
  (let ((id (tabulated-list-get-id)))
    (cond ((keywordp (car-safe id)) (cadr id))
          (id (car id))
          (t (arcanechat--read-account)))))

(defvar arcanechat-relays-mode-map (make-sparse-keymap) "Keymap of `arcanechat-relays-mode'.")

(let ((map arcanechat-relays-mode-map))
  (define-key map (kbd "a") #'arcanechat-relays-add)
  (define-key map (kbd "d") #'arcanechat-relays-remove)
  (define-key map (kbd "g") #'arcanechat-relays-refresh))

(define-derived-mode arcanechat-relays-mode special-mode "ArcaneChat relays"
  "The relays of a profile; a adds one, d removes the one at point.
\\{arcanechat-relays-mode-map}"
  (setq-local revert-buffer-function (lambda (&rest _) (arcanechat-relays-refresh))))

(defun arcanechat-relays-refresh ()
  "Load the relays of this profile again."
  (interactive)
  (let ((inhibit-read-only t)
        (line (line-number-at-pos))
        ;; these come with their passwords, which are never shown
        (transports (arcanechat-call-sync "list_transports" arcanechat--account)))
    (erase-buffer)
    (dolist (transport transports)
      (let ((addr (alist-get 'addr transport)))
        (insert (propertize (format "%-28s %s" (cadr (split-string addr "@")) addr) 'arcanechat-relay addr)
                "\n")))
    (goto-char (point-min))
    (forward-line (1- (min line (max 1 (length transports)))))))

;;;; Proxies
;;
;; The proxies of a profile are the lines of its proxy_url config; the
;; first is the one in use when proxy_enabled is 1.

(defvar arcanechat-proxies-mode-map (make-sparse-keymap) "Keymap of `arcanechat-proxies-mode'.")

(let ((map arcanechat-proxies-mode-map))
  (define-key map (kbd "RET") #'arcanechat-proxies-use)
  (define-key map (kbd "a") #'arcanechat-proxies-add)
  (define-key map (kbd "d") #'arcanechat-proxies-remove)
  (define-key map (kbd "g") #'arcanechat-proxies-refresh))

(define-derived-mode arcanechat-proxies-mode special-mode "ArcaneChat proxies"
  "The proxies of a profile; * marks the one in use.
RET uses the proxy on the line, or on the one in use turns proxies off;
a adds one, d removes one.
\\{arcanechat-proxies-mode-map}")

(defun arcanechat--proxies (account)
  "Return the proxy URLs of ACCOUNT, the one used first."
  (split-string (or (arcanechat-call-sync "get_config" account "proxy_url") "") "\n" t "[ \t\r]+"))

(defun arcanechat--restart-io (account)
  "Restart the connection of ACCOUNT, so that it goes through the proxy now."
  (arcanechat-call-sync "stop_io" account)
  (arcanechat-call-sync "start_io" account))

(defun arcanechat--use-proxy (account url)
  "Use URL as the proxy of ACCOUNT: core puts it first and turns proxies on."
  (arcanechat-call-sync "set_config_from_qr" account url)
  (arcanechat--restart-io account))

(defun arcanechat--proxy-line (url used connectivity)
  "Return the line showing the proxy URL, USED or not, never its password.
CONNECTIVITY is how the profile is connected, shown when USED."
  (let* ((parsed (ignore-errors (url-generic-parse-url url)))
         (host (or (and parsed (url-host parsed)) "?"))
         (port (and parsed (url-port parsed)))
         (name (and parsed (url-target parsed))))
    (propertize
     (concat (if used "* " "  ")
             (format "%-8s %s" (or (and parsed (url-type parsed)) "?")
                     (if port (format "%s:%s" host port) host))
             (when (and name (not (string-empty-p name))) (concat " " (url-unhex-string name)))
             (when used (propertize (concat "  " (arcanechat--connectivity-name connectivity)) 'face 'shadow))
             "\n")
     'arcanechat-proxy url)))

(defun arcanechat--connectivity-name (connectivity)
  (cond ((null connectivity) "")
        ((>= connectivity 4000) "Connected")
        ((>= connectivity 3000) "Updating…")
        ((>= connectivity 2000) "Connecting…")
        (t "Not connected")))

(defun arcanechat-list-proxies ()
  "Show the proxies of the profile on this line; RET there uses one."
  (interactive)
  (pop-to-buffer (arcanechat--proxies-buffer (arcanechat--list-profile-at-point))))

(defun arcanechat-proxies-refresh ()
  "List the proxies again, with how the profile is connected now."
  (interactive)
  (let* ((urls (arcanechat--proxies arcanechat--account))
         (enabled (equal (arcanechat-call-sync "get_config" arcanechat--account "proxy_enabled") "1"))
         (connectivity (and enabled urls (arcanechat-call-sync "get_connectivity" arcanechat--account)))
         (here (get-text-property (point) 'arcanechat-proxy))
         (inhibit-read-only t))
    (erase-buffer)
    (if (not urls)
        (insert (propertize "No proxies; a adds one.\n" 'face 'shadow))
      (cl-loop for url in urls for first = t then nil
               do (insert (arcanechat--proxy-line url (and first enabled) connectivity))))
    (goto-char (point-min))
    (when here
      (let ((match (text-property-search-forward 'arcanechat-proxy here t)))
        (when match (goto-char (prop-match-beginning match)))))))

(defun arcanechat--proxy-at-point ()
  (or (get-text-property (point) 'arcanechat-proxy) (user-error "No proxy here")))

(defun arcanechat-proxies-use ()
  "Use the proxy on this line; on the one in use, turn proxies off or on again."
  (interactive)
  (let* ((url (arcanechat--proxy-at-point))
         (urls (arcanechat--proxies arcanechat--account))
         (enabled (equal (arcanechat-call-sync "get_config" arcanechat--account "proxy_enabled") "1")))
    (arcanechat--user-errors
      (if (and enabled (equal url (car urls)))
          (progn (arcanechat-call-sync "set_config" arcanechat--account "proxy_enabled" "0")
                 (arcanechat--restart-io arcanechat--account))
        (arcanechat--use-proxy arcanechat--account url)))
    (arcanechat-proxies-refresh)))

(defun arcanechat-proxies-add (url)
  "Add the proxy URL and use it, as core does with a proxy link."
  (interactive (list (read-string "Proxy to add (socks5://, ss://, http(s):// or a proxy link): ")))
  (let ((qr (arcanechat-call-sync "check_qr" arcanechat--account (string-trim url))))
    ;; only a proxy: another code would change something else
    (unless (equal (alist-get 'kind qr) "proxy") (user-error "That is not a proxy"))
    (arcanechat--user-errors (arcanechat--use-proxy arcanechat--account (string-trim url)))
    (arcanechat-proxies-refresh)
    (message "Using the proxy %s" (alist-get 'host qr))))

(defun arcanechat-proxies-remove ()
  "Remove the proxy on this line, after asking; without any left, proxies are off."
  (interactive)
  (let ((url (arcanechat--proxy-at-point)))
    (when (y-or-n-p (format "Remove the proxy %s? "
                            (or (ignore-errors (url-host (url-generic-parse-url url))) "on this line")))
      (let ((urls (delete url (arcanechat--proxies arcanechat--account))))
        (arcanechat-call-sync "set_config" arcanechat--account "proxy_url" (if urls (string-join urls "\n") :null))
        (unless urls (arcanechat-call-sync "set_config" arcanechat--account "proxy_enabled" "0"))
        (arcanechat--restart-io arcanechat--account))
      (arcanechat-proxies-refresh))))

(defun arcanechat--proxies-changed (account)
  "Show the new connectivity of ACCOUNT in its list of proxies, if on screen."
  (dolist (buf (buffer-list))
    (when (and (eq (buffer-local-value 'major-mode buf) 'arcanechat-proxies-mode)
               (eql (buffer-local-value 'arcanechat--account buf) account)
               (get-buffer-window buf t))
      ;; from a timer, not from inside the handling of the event
      (run-at-time 0 nil (lambda () (arcanechat--in buf (arcanechat-proxies-refresh)))))))

(defun arcanechat-list-relays ()
  "Show the relays of the profile on this line; there a adds one, d removes one."
  (interactive)
  (let ((buf (arcanechat--relays-buffer (arcanechat--list-profile-at-point))))
    (pop-to-buffer buf)
    buf))

(defun arcanechat-relays-add (relay)
  "Add RELAY to this profile: a domain, or a dcaccount: or dclogin: code."
  (interactive (list (read-string "Relay to add, a domain or a dcaccount: code: ")))
  (let* ((relay (string-trim relay))
         (qr (if (string-match-p ":" relay) relay (concat "dcaccount:" relay))))
    (when (string-empty-p relay) (user-error "No relay given"))
    (message "Adding the relay %s…" relay)
    (arcanechat--user-errors
      (let ((arcanechat-timeout (max arcanechat-timeout 600)))
        (arcanechat-call-sync "add_transport_from_qr" arcanechat--account qr)))
    (message "Added the relay %s" relay)
    (arcanechat-relays-refresh)))

(defun arcanechat-relays-remove ()
  "Remove the relay at point from this profile, after asking.
Core keeps the last one."
  (interactive)
  (let ((addr (or (get-text-property (line-beginning-position) 'arcanechat-relay)
                  (user-error "No relay here"))))
    (when (y-or-n-p (format "Remove the relay %s (%s)? " (cadr (split-string addr "@")) addr))
      (arcanechat--user-errors
        (arcanechat-call-sync "delete_transport" arcanechat--account addr))
      (message "Removed the relay %s" addr)
      (arcanechat-relays-refresh))))

(defvar arcanechat-config-mode-map (make-sparse-keymap) "Keymap of `arcanechat-config-mode'.")

(let ((map arcanechat-config-mode-map))
  (set-keymap-parent map tabulated-list-mode-map)
  (define-key map (kbd "RET") #'arcanechat-config-edit)
  (define-key map (kbd "e") #'arcanechat-config-edit)
  (define-key map (kbd "v") #'arcanechat-config-reveal)
  (define-key map (kbd "g") #'arcanechat-config-refresh))

(define-derived-mode arcanechat-config-mode tabulated-list-mode "ArcaneChat config"
  "The configuration of a profile; RET changes the value at point.
\\{arcanechat-config-mode-map}"
  (setq tabulated-list-padding 1)
  (setq-local revert-buffer-function (lambda (&rest _) (arcanechat-config-refresh))))

(defvar-local arcanechat--config-shown nil "The secret keys shown, not hidden.")
(defvar-local arcanechat--config-values nil "The values last loaded, as an alist.")

(defun arcanechat--config-secret-p (key)
  "Whether the value of KEY is a password or such, hidden unless asked for."
  (string-match-p "\\(?:_pw\\|password\\|token\\|proxy_url\\)\\'" key))

(defun arcanechat-config-refresh ()
  "Load the configuration of this profile again."
  (interactive)
  (let* ((keys (remove "sys.config_keys"
                       (split-string (or (arcanechat-call-sync "get_config" arcanechat--account "sys.config_keys") ""))))
         (values (and keys (arcanechat-call-sync "batch_get_config" arcanechat--account (vconcat keys)))))
    (setq arcanechat--config-values values)
    (setq tabulated-list-format [("Key" 34 t) ("Value" 0 nil)])
    (setq tabulated-list-entries
          (mapcar (lambda (key)
                    (let ((value (alist-get (intern key) values)))
                      (list key (vector key
                                        (cond ((null value) (propertize "unset" 'face 'shadow))
                                              ((and (arcanechat--config-secret-p key)
                                                    (not (member key arcanechat--config-shown))
                                                    (not (string-empty-p value)))
                                               (propertize "********" 'face 'shadow))
                                              (t (replace-regexp-in-string "\n" " " value)))))))
                  keys))
    (tabulated-list-init-header)
    (arcanechat--print-keeping-place)))

(defun arcanechat-list-config ()
  "Show the configuration of the profile on this line; RET there changes a value."
  (interactive)
  (let ((buf (arcanechat--config-buffer (arcanechat--list-profile-at-point))))
    (pop-to-buffer buf)
    buf))

(defun arcanechat-config-reveal ()
  "Show the hidden value at point, or hide it again."
  (interactive)
  (let ((key (or (tabulated-list-get-id) (user-error "No key here"))))
    (setq arcanechat--config-shown (if (member key arcanechat--config-shown)
                                      (delete key arcanechat--config-shown)
                                    (cons key arcanechat--config-shown)))
    (arcanechat-config-refresh)))

(defun arcanechat-config-edit ()
  "Change the value of the key at point; empty unsets it, after asking."
  (interactive)
  (let* ((key (or (tabulated-list-get-id) (user-error "No key here")))
         (current (alist-get (intern key) arcanechat--config-values))
         (value (if (arcanechat--config-secret-p key)
                    (read-passwd (format "New %s (empty unsets): " key))
                  (read-string (format "%s (empty unsets): " key) current))))
    (when (or (not (string-empty-p value)) (y-or-n-p (format "Unset %s? " key)))
      (arcanechat--user-errors
        (arcanechat-call-sync "set_config" arcanechat--account key
                             (if (string-empty-p value) :null value)))
      (message "%s %s" (if (string-empty-p value) "Unset" "Changed") key)
      (arcanechat-config-refresh))))

(defun arcanechat-list-delete-profile ()
  "Delete the profile on this line from this device, after asking.
All its chats and messages go with it."
  (interactive)
  (let* ((account (arcanechat--list-profile-at-point))
         (name (arcanechat--profile-name account)))
    (when (yes-or-no-p (format "It cannot be undone: delete the profile %s with all its chats and \
messages from this device? " name))
      (arcanechat-call-sync "remove_account" account)
      ;; its chats are gone, so their buffers keep no drafts
      (maphash (lambda (key buf)
                 (when (and (eql (car key) account) (buffer-live-p buf))
                   (with-current-buffer buf (setq arcanechat--deleted t))
                   (kill-buffer buf)))
               arcanechat--buffers)
      (remhash account arcanechat--account-infos)
      (setq arcanechat--accounts nil
            arcanechat--list-collapsed (delq account arcanechat--list-collapsed))
      (message "Deleted the profile %s" name)
      (arcanechat-list-refresh))))

(defvar arcanechat--backup nil
  "The backup being made or sent, (ACCOUNT NAME FILE DOING): FILE once core
wrote it, DOING what the progress says, like \"Backing up\".")

(defun arcanechat-list-backup ()
  "Save a backup of the profile on this line into a directory asked for.
It can be imported on another device; it takes a while, its progress
shows in the echo area."
  (interactive)
  (when arcanechat--backup (user-error "%s %s already" (nth 3 arcanechat--backup) (cadr arcanechat--backup)))
  (let* ((account (arcanechat--list-profile-at-point))
         (name (arcanechat--profile-name account))
         (dir (file-name-as-directory (expand-file-name (read-directory-name (format "Save a backup of %s in: " name)
                                                                             nil nil t)))))
    (setq arcanechat--backup (list account name nil "Backing up"))
    (message "Backing up %s..." name)
    (arcanechat-call "export_backup" (list account dir :null)
                    (lambda (_)
                      (message "Saved the backup of %s: %s" name (or (nth 2 arcanechat--backup) dir))
                      (setq arcanechat--backup nil))
                    (lambda (failure)
                      (message "The backup of %s failed: %s" name (alist-get 'message failure))
                      (setq arcanechat--backup nil)))))

(defvar arcanechat-qr-mode-map (make-sparse-keymap) "Keymap of `arcanechat-qr-mode'.")

(let ((map arcanechat-qr-mode-map))
  (define-key map (kbd "w") #'arcanechat-qr-copy))

(define-derived-mode arcanechat-qr-mode special-mode "ArcaneChat QR"
  "A QR code to scan with another device; w copies its text, q closes it.
\\{arcanechat-qr-mode-map}")

(defvar-local arcanechat--qr-text nil "The text of the QR code shown.")

(defun arcanechat--show-qr (buf intro text svg &optional outro)
  "Show in BUF the QR code of TEXT, drawn by core as SVG, after INTRO and
before OUTRO, which say what to do with it."
  (with-current-buffer buf
    (setq arcanechat--qr-text text)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert intro "\n\n")
      (if (and svg (arcanechat--svg-p))
          (insert-image (create-image svg 'svg t :scale 1))
        (insert "(the QR code shows in a graphical Emacs)"))
      (insert "\n\n" (or outro "w copies its text, q closes this.") "\n")
      (goto-char (point-min))))
  buf)

(defun arcanechat-qr-copy ()
  "Copy the text of the QR code."
  (interactive)
  (unless arcanechat--qr-text (user-error "The QR code is not ready yet"))
  (kill-new arcanechat--qr-text)
  (message "Copied: %s" arcanechat--qr-text))

(defun arcanechat-close ()
  "Close this buffer and its window, as q does in a QR code or a profile."
  (interactive)
  (quit-window t))

(defun arcanechat--invite-qr (account chat title intro)
  "Show the invite QR code of ACCOUNT, of CHAT or nil for the profile.
TITLE names the buffer, INTRO says what to do with it."
  (pcase-let ((`(,code ,svg) (arcanechat-call-sync "get_chat_securejoin_qr_code_svg" account (or chat :null)))
              (buf (get-buffer-create (format "*ac invite: %s*" title))))
    (with-current-buffer buf (arcanechat-qr-mode) (setq arcanechat--account account))
    (arcanechat--show-qr buf intro code svg "w copies the invite link, q closes this.")
    (pop-to-buffer buf)
    buf))

(defun arcanechat-list-invite ()
  "Show the invite QR code of the profile on this line, to scan or to copy."
  (interactive)
  (let* ((account (arcanechat--list-profile-at-point))
         (name (arcanechat--profile-name account)))
    (arcanechat--invite-qr account nil name
                          (format "Scan this to chat with %s, or send the invite link:" name))))

(defvar arcanechat-second-device-mode-map (make-sparse-keymap) "Keymap of `arcanechat-second-device-mode'.")

(let ((map arcanechat-second-device-mode-map))
  (set-keymap-parent map arcanechat-qr-mode-map)
  (define-key map (kbd "q") #'arcanechat-second-device-stop))

(define-derived-mode arcanechat-second-device-mode arcanechat-qr-mode "ArcaneChat second device"
  "The QR code another device scans to become a second device of a profile.
w copies its text; q or killing the buffer stops offering the profile.
\\{arcanechat-second-device-mode-map}"
  (add-hook 'kill-buffer-hook #'arcanechat--second-device-gone nil t))

(defvar-local arcanechat--second-device-qr nil "The text of the QR code shown.")

(defun arcanechat-list-add-second-device ()
  "Offer the profile on this line to a second device.
See `arcanechat-add-second-device'."
  (interactive)
  (arcanechat-add-second-device (arcanechat--list-profile-at-point)))

(defun arcanechat-add-second-device (account)
  "Offer the profile ACCOUNT to another device, which becomes its second device.
A QR code shows; on the other device choose \"Add as Second Device\" and scan
it, or paste its text there.  The profile goes over the network, directly."
  (interactive (list (arcanechat--read-account)))
  (let* ((name (arcanechat--profile-name account))
         (buf (get-buffer-create (format "*ac second device: %s*" name))))
    ;; offered already: its QR code again
    (when (and (eql (car arcanechat--backup) account) (equal (nth 3 arcanechat--backup) "Sending"))
      (pop-to-buffer buf)
      (user-error "Offering %s already; q there stops" name))
    (when arcanechat--backup (user-error "%s %s already" (nth 3 arcanechat--backup) (cadr arcanechat--backup)))
    (setq arcanechat--backup (list account name nil "Sending"))
    (with-current-buffer buf
      (arcanechat-second-device-mode)
      (setq arcanechat--account account)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "Getting the QR code ready…\n")))
    (pop-to-buffer buf)
    ;; it answers once the other device has the profile, or it was stopped
    (arcanechat-call "provide_backup" (list account)
                    (lambda (_)
                      ;; a stopped offer answers too, after its buffer went
                      (when (buffer-live-p buf)
                        (setq arcanechat--backup nil)
                        (let ((kill-buffer-hook nil)) (kill-buffer buf))
                        (message "%s is on the second device now" name)))
                    (lambda (failure)
                      ;; stopped by closing its buffer, the stop said so already
                      (when (buffer-live-p buf)
                        (setq arcanechat--backup nil)
                        (let ((kill-buffer-hook nil)) (kill-buffer buf))
                        (message "No second device: %s" (alist-get 'message failure)))))
    (arcanechat--call-k
     "get_backup_qr" (list account)
     (lambda (qr)
       (arcanechat--call-k
        "create_qr_svg" (list qr)
        (lambda (svg)
          (arcanechat--in buf
            (setq arcanechat--second-device-qr qr)
            (arcanechat--show-qr buf (format "To make another device a second device of %s, choose there\n%s"
                                            name "\"Add as Second Device\" and scan this QR code:")
                                qr svg "Or paste its text there: w copies it.  q stops offering the profile."))))))
    buf))

(defun arcanechat-second-device-stop ()
  "Stop offering the profile, and close its QR code."
  (interactive)
  (quit-window t))

(defun arcanechat-second-device-copy ()
  "Copy the text of the QR code, to paste on the other device."
  (interactive)
  (unless arcanechat--second-device-qr (user-error "The QR code is not ready yet"))
  (kill-new arcanechat--second-device-qr)
  (message "Copied the code; paste it in \"Add as Second Device\" on the other device"))

(define-key arcanechat-second-device-mode-map (kbd "w") #'arcanechat-second-device-copy)

(defun arcanechat--second-device-gone ()
  "Stop offering the profile when its QR code goes before the other device took it."
  (when (eql (car arcanechat--backup) arcanechat--account)
    ;; another can start at once; core's answer to the stopped one says no more
    (setq arcanechat--backup nil)
    (ignore-errors (arcanechat-call "stop_ongoing_process" (list arcanechat--account)))
    (message "Stopped offering %s to a second device"
             (or (alist-get arcanechat--account arcanechat--accounts) "the profile"))))

(defun arcanechat--backup-event (account event)
  "Show the progress of the backup of ACCOUNT, and note the file EVENT names."
  (when (eql (car arcanechat--backup) account)
    (pcase (alist-get 'kind event)
      ("ImexProgress"
       (let ((progress (alist-get 'progress event)))
         (when (< 0 progress 1000)
           ;; in the echo area only, not a hundred lines in *Messages*
           (let ((message-log-max nil))
             (message "%s %s: %d%%" (or (nth 3 arcanechat--backup) "Backing up")
                      (cadr arcanechat--backup) (/ progress 10))))))
      ("ImexFileWritten" (setf (nth 2 arcanechat--backup) (alist-get 'path event))))))

(defun arcanechat-list-edit-profile ()
  "Change the image, name, bio or calls of the profile on this line.
What is asked with one key.
An empty image or bio takes it away; a name cannot be empty.  Calls says
whether accepted contacts can call, showing the calls screen, or nobody."
  (interactive)
  (let* ((account (arcanechat--list-profile-at-point))
         (name (or (arcanechat-call-sync "get_config" account "displayname") ""))
         (what (car (read-multiple-choice (format "Change for %s" (if (string-empty-p name) "this profile" name))
                                          '((?a "image") (?n "name") (?s "bio")
                                            (?k "calls" "show calls screen for accepted contacts, or not")
                                            (?c "cancel"))))))
    (pcase what
      (?a (let ((file (read-file-name "Image (empty takes it away): " nil "" t)))
            (if (string-empty-p file)
                (when (y-or-n-p "Take the profile image away? ")
                  (arcanechat-call-sync "set_config" account "selfavatar" :null))
              (arcanechat-call-sync "set_config" account "selfavatar" (expand-file-name file)))))
      (?n (let ((new (string-trim (read-string "Name: " name))))
            (when (string-empty-p new) (user-error "A profile needs a name"))
            (arcanechat-call-sync "set_config" account "displayname" new)))
      (?s (let ((new (string-trim (read-string "Bio: " (or (arcanechat-call-sync "get_config" account "selfstatus") "")))))
            (arcanechat-call-sync "set_config" account "selfstatus" (if (string-empty-p new) :null new))))
      ;; of the three ways core knows, Contacts (1) and Nobody (2)
      (?k (let* ((on (not (equal (arcanechat-call-sync "get_config" account "who_can_call_me") "2")))
                 (yes (y-or-n-p (format "Calls: show calls screen for accepted contacts (now %s)? "
                                        (if on "yes" "no")))))
            (arcanechat-call-sync "set_config" account "who_can_call_me" (if yes "1" "2"))
            (message "Calls %s for %s" (if yes "ring from accepted contacts" "do not ring") name))))
    (when (memq what '(?a ?n ?s ?k))
      ;; the header shows the new name and image
      (setq arcanechat--accounts nil)
      (remhash account arcanechat--account-infos)
      (arcanechat-list-refresh))))

(defun arcanechat-list-info ()
  "Show what core says about the profile on this line: versions, connection,
database, settings.  A value that looks like a password stays hidden."
  (interactive)
  (let* ((account (arcanechat--list-profile-at-point))
         (name (arcanechat--profile-name account))
         (info (arcanechat-call-sync "get_info" account))
         (width (apply #'max 0 (mapcar (lambda (e) (length (symbol-name (car e)))) info)))
         (buf (arcanechat--with-text-buffer (format "*ac info: %s*" name)
                (dolist (entry info)
                  (let ((key (symbol-name (car entry))) (value (format "%s" (or (cdr entry) ""))))
                    (insert (propertize (format (format "%%-%ds" width) key) 'face 'bold) "  "
                            (if (and (arcanechat--config-secret-p key) (not (string-empty-p value)))
                                (propertize "********" 'face 'shadow)
                              (replace-regexp-in-string "\n" (concat "\n" (make-string (+ width 2) ?\s)) value))
                            "\n"))))))
    ;; the storage report can take a while: it comes under the rest when ready
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (save-excursion (goto-char (point-max)) (insert "\n" (propertize "Measuring the storage…\n" 'face 'shadow)))))
    (arcanechat-call "get_storage_usage_report_string" (list account)
                    (lambda (report)
                      (arcanechat--in buf
                        (let ((inhibit-read-only t))
                          (save-excursion
                            (goto-char (point-max))
                            (forward-line -1)
                            (delete-region (point) (point-max))
                            (insert (or report "") (if (string-suffix-p "\n" (or report "")) "" "\n"))))))
                    (lambda (failure)
                      (arcanechat--in buf
                        (let ((inhibit-read-only t))
                          (save-excursion
                            (goto-char (point-max))
                            (forward-line -1)
                            (delete-region (point) (point-max))
                            (insert (format "No storage report: %s\n" (alist-get 'message failure))))))))
    buf))

(defun arcanechat-list-mute-profile ()
  "Mute the profile on this line, so that it shows no notifications, or unmute it."
  (interactive)
  (let* ((account (arcanechat--list-profile-at-point))
         (name (arcanechat--profile-name account))
         (mute (not (equal (arcanechat-call-sync "get_config" account "is_muted") "1"))))
    (arcanechat-call-sync "set_config" account "is_muted" (if mute "1" "0"))
    (if (not mute) (remhash account arcanechat--muted-profiles)
      (puthash account t arcanechat--muted-profiles)
      (maphash (lambda (key _id) (when (eql (car key) account) (arcanechat--close-notification account (cdr key))))
               (copy-hash-table arcanechat--notifications)))
    (message "%s the profile %s" (if mute "Muted" "Unmuted") name)
    (arcanechat-list-refresh)))

(defun arcanechat-list-open-or-toggle ()
  "Open the chat on this line; on a profile header, hide or show its chats."
  (interactive)
  (if (keywordp (car-safe (tabulated-list-get-id)))
      (arcanechat-list-toggle-profile)
    (arcanechat-list-open)))

(defun arcanechat--list-print-entry (id cols)
  "Print the list line ID with COLS.
A line whose id starts with a keyword is text, such as a profile header;
a chat gets its profile's bar in front."
  (if (keywordp (car-safe id))
      (let ((start (point)))
        (insert (aref cols 0) "\n")
        (add-text-properties start (point) `(tabulated-list-id ,id tabulated-list-entry ,cols)))
    (let ((start (point))
          (color (alist-get (car-safe id) arcanechat--list-colors)))
      (tabulated-list-print-entry id cols)
      (when color
        (save-excursion
          (goto-char start)
          (delete-char 1)
          (insert (propertize "▌" 'face `(:foreground ,color)
                              'tabulated-list-id id 'tabulated-list-entry cols)))))))

(defun arcanechat--list-header (account ids items images collapsed)
  "Return the header line of the profile ACCOUNT, over its chats IDS with ITEMS.
With IMAGES, its avatar shows; COLLAPSED says its chats are hidden."
  (let ((chats (seq-count (lambda (id) (equal (alist-get 'kind (arcanechat--lookup items id)) "ChatListItem")) ids))
        (fresh (apply #'+ (mapcar (lambda (id) (or (alist-get 'freshMessageCounter (arcanechat--lookup items id)) 0))
                                  ids))))
    (arcanechat--profile-header account images collapsed
                               (concat (arcanechat--count-of chats "%d chat" "%d chats")
                                       (when (> fresh 0) (format ", %d new" fresh))
                                       ;; nothing while all is well
                                       (when-let* ((connectivity (gethash (car account) arcanechat--connectivity))
                                                   ((< connectivity 4000)))
                                         (concat "  " (arcanechat--connectivity-name connectivity)))))))

(defun arcanechat--connectivity-changed (account)
  "Ask for the connectivity of ACCOUNT, and show it in its header in the chat list."
  (arcanechat--call-k "get_connectivity" (list account)
                     (lambda (connectivity)
                       (unless (eql connectivity (gethash account arcanechat--connectivity))
                         (puthash account connectivity arcanechat--connectivity)
                         (arcanechat--in (get-buffer "*arcanechat*") (arcanechat--redraw-header account))))))

(defun arcanechat--redraw-header (account)
  "Draw the header line of the profile ACCOUNT in this list anew, and only it."
  (when arcanechat--list-section
    (let* ((entry (car (funcall arcanechat--list-section account (memql account arcanechat--list-collapsed) t)))
           (inhibit-read-only t)
           ;; point, and the window points, on that header stay on it
           (windows (get-buffer-window-list (current-buffer) nil t))
           (on-it (lambda (pos) (save-excursion (goto-char pos)
                                                (and (equal (tabulated-list-get-id) (list :profile account))
                                                     (- pos (line-beginning-position))))))
           (here (funcall on-it (point)))
           (there (mapcar (lambda (w) (cons w (funcall on-it (window-point w)))) windows))
           start)
      (save-excursion
        (goto-char (point-min))
        (while (and (not (equal (tabulated-list-get-id) (list :profile account))) (zerop (forward-line 1))))
        (when (equal (tabulated-list-get-id) (list :profile account))
          (setq start (line-beginning-position))
          (delete-region start (min (point-max) (1+ (line-end-position))))
          (funcall tabulated-list-printer (car entry) (cadr entry))))
      (when start
        (let ((back (lambda (off) (min (+ start off) (save-excursion (goto-char start) (line-end-position))))))
          (when here (goto-char (funcall back here)))
          (dolist (w there) (when (cdr w) (set-window-point (car w) (funcall back (cdr w)))))))
      (setq tabulated-list-entries
            (mapcar (lambda (e) (if (equal (car e) (car entry)) entry e)) tabulated-list-entries))
      (set-buffer-modified-p nil))))

(defun arcanechat--profile-colors (accounts)
  "The color of each of ACCOUNTS, as an alist, for the headers of a list."
  (mapcar (lambda (a) (cons (car a) (alist-get 'color (gethash (car a) arcanechat--account-infos)))) accounts))

(defun arcanechat--section-header (account header columns)
  "The entry of the line HEADER over the section of ACCOUNT, in a list of COLUMNS."
  (list (list :profile account) (vconcat (list header) (make-list (1- columns) ""))))

(defun arcanechat--sections (found filtered)
  "The entries of the sections of a list, each its header and, unless the
profile is hidden, its lines.  FOUND says what each profile has, as
\(ACCOUNT . ITEMS); when FILTERED, a profile without any is left out."
  (cl-loop for (account . items) in found
           unless (and filtered (null items))
           append (funcall arcanechat--list-section account (memql account arcanechat--list-collapsed))))

(defun arcanechat--profile-header (account images collapsed counts)
  "Return the header line of the profile ACCOUNT, saying COUNTS in gray.
With IMAGES, its avatar shows; COLLAPSED says what is under it is hidden."
  (let* ((info (gethash (car account) arcanechat--account-infos))
         (color (alist-get 'color info))
         (muted (gethash (car account) arcanechat--muted-profiles))
         (avatar (and images (arcanechat--list-avatar `((avatarPath . ,(alist-get 'profileImage info))
                                                       (name . ,(cdr account)) (color . ,color))))))
    (concat (if collapsed "▸ " "▾ ")
            (when avatar (concat avatar " "))
            (propertize (cdr account) 'face (cond (muted 'shadow) (color `(:foreground ,color :weight bold))
                                                  (t 'bold)))
            (when muted (propertize " (muted)" 'face 'shadow))
            "  "
            (propertize counts 'face 'shadow))))

(defvar-local arcanechat--list-refreshes 0 "How many times this list was asked to load.")

(defun arcanechat--refresh-list-async (&optional buf)
  "Load the chat list again if it is on screen, else when it shows next.
With BUF, a list to forward to, load that one."
  (let* ((buf (or buf (get-buffer "*arcanechat*")))
         (forward (and buf (buffer-local-value 'arcanechat--forward buf))))
    (unless forward (setq arcanechat--list-stale (and buf (not (arcanechat--visible-p buf)))))
    (when (and buf (or forward (not arcanechat--list-stale)))
      (let ((refresh (with-current-buffer buf (cl-incf arcanechat--list-refreshes)))
            (query (or (buffer-local-value 'arcanechat--list-query buf) :null))
            ;; DC_GCL_FOR_FORWARDING | DC_GCL_NO_SPECIALS, or DC_GCL_ARCHIVED_ONLY
            (flags (cond (forward 10) ((buffer-local-value 'arcanechat--list-archived buf) 1) (t :null))))
      (arcanechat--with-accounts
       (lambda (accounts)
         (arcanechat--gather
          (mapcar (lambda (account)
                    (lambda (k)
                      (arcanechat--call-k
                       "get_config" (list (car account) "is_muted")
                       (lambda (muted)
                         (if (equal muted "1") (puthash (car account) t arcanechat--muted-profiles)
                           (remhash (car account) arcanechat--muted-profiles))
                         (arcanechat--call-k "get_connectivity" (list (car account))
                                            (lambda (c) (puthash (car account) c arcanechat--connectivity)))
                         (arcanechat--call-k
                          "get_chatlist_entries" (list (car account) flags query :null)
                          (lambda (ids)
                            (if (null ids)
                                (funcall k (list account nil nil))
                              (arcanechat--call-k "get_chatlist_items_by_entries"
                                                 (list (car account) (vconcat ids))
                                                 (lambda (items)
                                                   (funcall k (list account
                                                                    (if forward (arcanechat--forwardable ids items) ids)
                                                                    items)))))))))))
                  accounts)
          ;; only the newest refresh: an older one answering last is out of date
          (lambda (lists)
            (when (and (buffer-live-p buf) (= refresh (buffer-local-value 'arcanechat--list-refreshes buf)))
              (arcanechat--print-list accounts lists buf))))))))))

(defun arcanechat--forwardable (ids items)
  "Return the chats among IDS, with ITEMS, that messages can be forwarded to.
Core leaves out most others, but not when searching."
  (seq-remove (lambda (id)
                (let ((item (arcanechat--lookup items id)))
                  (or (alist-get 'isContactRequest item) (alist-get 'isDeviceTalk item)
                      (equal (alist-get 'chatType item) "InBroadcast")
                      (and (equal (alist-get 'chatType item) "Group") (not (alist-get 'isSelfInGroup item))))))
              ids))

(defun arcanechat--chatlist-format (images)
  "Return the columns of a list of chats, with a column of chat IMAGES."
  (vconcat '(("New" 4 nil :right-align t)) (when images '(("" 2 nil))) '(("Chat" 28 nil) ("Last message" 0 nil))))

(defun arcanechat--print-list (accounts lists &optional buf)
  "Show the chat LISTS, each (ACCOUNT IDS ITEMS), of ACCOUNTS in BUF, the chat list
by default."
  (arcanechat--in (or buf (get-buffer "*arcanechat*"))
    (setq arcanechat--list-last (list accounts lists))
    (let* ((images (arcanechat--list-images-p))
           (format (arcanechat--chatlist-format images))
           (several (cdr accounts))
           (filtered (or arcanechat--list-query arcanechat--list-archived)))
      (setq tabulated-list-format format
            tabulated-list-printer #'arcanechat--list-print-entry
            arcanechat--list-colors (and several (arcanechat--profile-colors accounts)))
      ;; with several profiles, each gets a header over its chats
      (setq arcanechat--list-section
            (and several
                 (lambda (account collapsed &optional header-only)
                   (pcase-let ((`(,acc ,ids ,items) (seq-find (lambda (l) (eql (caar l) account)) lists)))
                     (cons (arcanechat--section-header account (arcanechat--list-header acc ids items images collapsed)
                                                      (length format))
                           (unless (or collapsed header-only)
                             (arcanechat--chatlist-entries nil (list (list acc ids items)) images)))))))
      (setq tabulated-list-entries
            (if (not several)
                (arcanechat--chatlist-entries nil lists images)
              (arcanechat--sections (mapcar (lambda (l) (cons (caar l) (cadr l))) lists) filtered))))
    (tabulated-list-init-header)
    (let ((gc-cons-threshold (max gc-cons-threshold 50000000)))
      (arcanechat--print-keeping-place))
    (arcanechat--list-show-marks)))

(defun arcanechat--print-keeping-place ()
  "Print the tabulated list, keeping point on its entry, or on its line if it went."
  (let* ((windows (get-buffer-window-list (current-buffer) nil t))
         (id (tabulated-list-get-id))
         (line (line-number-at-pos)))
    (tabulated-list-print t)
    (unless (or (null id) (equal (tabulated-list-get-id) id))
      (goto-char (point-min))
      (forward-line (1- line))
      ;; past the last entry, go back to it
      (while (and (not (tabulated-list-get-id)) (> (line-number-at-pos) 1))
        (forward-line -1)))
    (dolist (w windows) (set-window-point w (point)))))

(defun arcanechat--list-shown (window)
  (when (and arcanechat--list-stale (eq (window-buffer window) (get-buffer "*arcanechat*")))
    (arcanechat--refresh-list-async)))

(defvar arcanechat--list-images (make-hash-table :test #'equal)
  "The small images of the chat list, made once each.")

(defun arcanechat--list-avatar (item)
  "Return the chat image of the chat list ITEM, one line high, or nil.
Without an image the chat's letter on its color stands in.  Each is made
once; Emacs decodes an image only when its line shows."
  (when (and arcanechat-list-avatars (arcanechat--svg-p))
    (let* ((side (frame-char-height))
           (file (alist-get 'avatarPath item))
           (color (alist-get 'color item))
           (letter (arcanechat--first-letter (alist-get 'name item)))
           (key (if file (list file side) (list color letter side))))
      (when (or file (and color letter))
        (or (gethash key arcanechat--list-images)
            (puthash key
                     (propertize "  " 'display
                                 (if file
                                     (create-image file nil nil :max-height side :max-width side :ascent 'center)
                                   (require 'svg)
                                   (let ((svg (svg-create side side)))
                                     (arcanechat--draw-avatar svg 0 0 side :color color :letter letter)
                                     (svg-image svg :ascent 'center :scale 1))))
                     arcanechat--list-images))))))

(defun arcanechat--chatlist-entries (several lists &optional images)
  "Return the tabulated list entries of LISTS.
With SEVERAL profiles, the first column names the profile; with IMAGES,
a column of chat images goes in front of the names."
  (let (entries)
    (pcase-dolist (`(,account ,ids ,items) lists)
      (progn
        (dolist (id ids)
          (let ((item (arcanechat--lookup items id)))
            (when (equal (alist-get 'kind item) "ChatListItem")
              (let* ((fresh (or (alist-get 'freshMessageCounter item) 0))
                     (face (cond ((alist-get 'isMuted item) 'shadow) ((> fresh 0) 'arcanechat-fresh)))
                     ;; the name in the chat's color, as other clients show it
                     (color (alist-get 'color item))
                     (name-face (cond ((alist-get 'isMuted item) 'shadow)
                                      (color `(:foreground ,color ,@(when (> fresh 0) '(:weight bold))))
                                      (t face)))
                     (name (concat (when (alist-get 'isPinned item) "* ")
                                   (alist-get 'name item)
                                   (when (alist-get 'isContactRequest item) " (request)")
                                   (when (alist-get 'isMuted item) " (muted)")))
                     (summary (string-join (seq-remove #'string-empty-p
                                                       (delq nil (list (alist-get 'summaryText1 item)
                                                                       (alist-get 'summaryText2 item))))
                                           ": ")))
                (puthash (cons (car account) id) (alist-get 'name item) arcanechat--chat-names)
                (push (list (cons (car account) id)
                            (vconcat
                             (when several (list (cdr account)))
                             (list (if (> fresh 0) (propertize (number-to-string fresh) 'face face) ""))
                             (when images (list (or (arcanechat--list-avatar item) "")))
                             (list (if name-face (propertize name 'face name-face) name)
                                   (propertize (replace-regexp-in-string "\n" " " summary) 'face 'shadow))))
                      entries)))))))
    (nreverse entries)))

(defun arcanechat-list-refresh ()
  "Load the chat list again.
Called by hand, it first tells core that the network may have changed,
as after waking up, so that it reconnects right away."
  (interactive)
  (when (called-interactively-p 'any) (arcanechat--maybe-network))
  (setq arcanechat--list-stale t)
  (arcanechat--refresh-list-async))

(defun arcanechat--list-buffer ()
  "Return the chat list buffer, which holds the connection to the server."
  (let ((buf (get-buffer-create "*arcanechat*")))
    (with-current-buffer buf
      (unless (derived-mode-p 'arcanechat-list-mode) (arcanechat-list-mode)))
    buf))

(defun arcanechat--list-killed ()
  "Stop the server cleanly when the buffer holding it goes."
  (when (and (processp arcanechat--process) (process-live-p arcanechat--process)
             (eq (process-buffer arcanechat--process) (current-buffer)))
    (arcanechat-quit)))

(defun arcanechat-list ()
  "Show the chats of all profiles."
  (interactive)
  (arcanechat-start)
  (let ((buf (arcanechat--list-buffer)))
    (pop-to-buffer-same-window buf)
    (arcanechat-list-refresh)
    (unless (arcanechat--accounts)
      (message "No profile in %s: M-x arcanechat-import-backup, arcanechat-add-as-second-device or arcanechat-create-profile"
               (arcanechat--accounts-path)))
    buf))

(defun arcanechat-list-open ()
  "Open the chat on this line."
  (interactive)
  (pcase-let ((`(,account . ,chat) (arcanechat--list-chat-at-point)))
    (arcanechat-open-chat account chat)))

(defun arcanechat-list-accept ()
  "Accept the contact request on this line."
  (interactive)
  (pcase-let ((`(,account . ,chat) (arcanechat--list-chat-at-point)))
    (arcanechat-call-sync "accept_chat" account chat)
    (arcanechat-list-refresh)))

;;;; Forwarding

(defvar-local arcanechat--forward nil
  "In a list to forward to, (ACCOUNT . IDS): the messages IDS of ACCOUNT.")

(defvar arcanechat-forward-mode-map (make-sparse-keymap) "Keymap of `arcanechat-forward-mode'.")

(let ((map arcanechat-forward-mode-map))
  (set-keymap-parent map tabulated-list-mode-map)
  (define-key map (kbd "RET") #'arcanechat-forward-here)
  (define-key map (kbd "TAB") #'arcanechat-list-toggle-profile)
  (define-key map (kbd "/") #'arcanechat-forward-search)
  (define-key map (kbd "g") #'arcanechat-forward-refresh)
  (define-key map (kbd "s") #'arcanechat-forward-save)
  (define-key map (kbd "q") #'arcanechat-forward-cancel))

(define-derived-mode arcanechat-forward-mode tabulated-list-mode "ArcaneChat forward"
  "The chats of all profiles to forward messages to.
\\{arcanechat-forward-mode-map}"
  (setq tabulated-list-padding 1))

(defun arcanechat--msgs-in (beg end)
  "Return the ids of the messages from BEG to END, oldest first."
  (let ((pos beg) ids)
    (while (< pos end)
      (let ((id (get-text-property pos 'arcanechat-msg)))
        (when (and id (not (memql id ids))) (push id ids)))
      (setq pos (next-single-property-change pos 'arcanechat-msg nil end)))
    (nreverse ids)))

(defun arcanechat-forward ()
  "Forward the message at point, or the marked ones, or those in the region.
The chat is chosen in a list of the chats of all profiles that can be
written to; RET there forwards.  Return that list."
  (interactive)
  (prog1 (arcanechat--forward-list arcanechat--account (arcanechat--msg-targets))
    (deactivate-mark)))

(defun arcanechat--forward-list (account ids)
  "Show the chats to forward the messages IDS of ACCOUNT to, and return them."
  (let ((buf (get-buffer-create "*ac forward*")))
    (with-current-buffer buf
      (arcanechat-forward-mode)
      (setq arcanechat--forward (cons account ids)
            mode-name (format "Forward %s" (arcanechat--count-of (length ids) "%d message" "%d messages"))))
    (pop-to-buffer buf)
    (arcanechat--refresh-list-async buf)
    (message "RET on a chat forwards there, s saves the files, / searches, q cancels")
    buf))

(defvar-local arcanechat--share nil
  "In a list to share to, the message whose text and file go into the draft.")

(defun arcanechat-share ()
  "Share the message at point: its text and file become the draft of a chat.
The chat is chosen as for forwarding; nothing is sent until RET there."
  (interactive)
  (let* ((msg (arcanechat--fetch arcanechat--account (arcanechat--msg-at-point)))
         (text (alist-get 'text msg)))
    (unless (or (alist-get 'file msg) (and text (not (string-empty-p text))))
      (user-error "This message has neither text nor a file"))
    (let ((buf (arcanechat-forward)))
      (with-current-buffer buf
        (setq arcanechat--share msg mode-name "Share 1 message"))
      (message "RET on a chat puts the message into its draft, s saves its file, / searches, q cancels")
      buf)))

(defun arcanechat--share-into (buf msg)
  "Put the text and the file of MSG into the input of the chat BUF.
Text typed there already stays, the shared text after it."
  (with-current-buffer buf
    (let ((text (alist-get 'text msg)))
      (goto-char (point-max))
      (when (and text (not (string-empty-p text)))
        (unless (= (point) arcanechat--input-marker) (insert "\n"))
        (insert text))
      (when (alist-get 'file msg)
        (arcanechat--set-attachment (cons (alist-get 'file msg)
                                         (or (alist-get 'fileName msg) (file-name-nondirectory (alist-get 'file msg))))
                                   (and (equal (alist-get 'viewType msg) "Vcard") (alist-get 'vcardContact msg))))
      (goto-char (point-max)))))

(defun arcanechat-forward-here ()
  "Forward the messages to the chat on this line, and open it.
Sharing puts the message into the draft there instead."
  (interactive)
  (pcase-let* ((`(,account . ,chat) (arcanechat--list-chat-at-point))
               (`(,from . ,ids) arcanechat--forward)
               (share arcanechat--share)
               (full (arcanechat-call-sync "get_full_chat_by_id" account chat)))
    (unless (eq (alist-get 'canSend full) t) (user-error "Cannot write to %s" (alist-get 'name full)))
    (if share
        (progn
          (quit-window t)
          (arcanechat--share-into (arcanechat-open-chat account chat) share)
          (message "Shared into the draft of %s; RET sends it" (alist-get 'name full)))
      (if (eql account from)
          (arcanechat-call-sync "forward_messages" from (vconcat ids) chat)
        (arcanechat-call-sync "forward_messages_to_account" from (vconcat ids) account chat))
      (quit-window t)
      (arcanechat-open-chat account chat)
      (message "Forwarded %s to %s" (arcanechat--count-of (length ids) "%d message" "%d messages")
               (alist-get 'name full)))))

(defun arcanechat-forward-search (query)
  "Show only the chats matching QUERY; an empty QUERY shows all chats."
  (interactive (list (read-string "Search chats (empty shows all): ")))
  (setq arcanechat--list-query (unless (string-empty-p (string-trim query)) (string-trim query)))
  (arcanechat--refresh-list-async (current-buffer)))

(defun arcanechat-forward-refresh ()
  "Load the chats to forward to again."
  (interactive)
  (arcanechat--refresh-list-async (current-buffer)))

(defun arcanechat-forward-save (target &optional files)
  "Save the file shared, or those of the messages forwarded, to TARGET, and
send nothing.  For several files TARGET is a directory.  FILES are theirs,
as (FILE . NAME)."
  (interactive (let ((files (arcanechat--forward-files))) (list (arcanechat--read-save-target files) files)))
  (arcanechat--save-files (or files (arcanechat--forward-files)) target)
  (quit-window t))

(defun arcanechat--forward-files ()
  "The files of what this list shares or forwards, as (FILE . NAME)."
  (if-let* ((share arcanechat--share))
      (and (alist-get 'file share)
           (list (cons (alist-get 'file share)
                       (file-name-nondirectory (or (alist-get 'fileName share) (alist-get 'file share))))))
    (arcanechat--msg-files (car arcanechat--forward) (cdr arcanechat--forward))))

(defun arcanechat-forward-cancel ()
  "Forward nothing."
  (interactive)
  (quit-window t))

;;;; Running apps
;;
;; An app (webxdc) is a zipped web page.  It runs in a window of its own,
;; made by a small Python program with Qt WebEngine, the same everywhere:
;; the page sees only its own files, every other request is blocked, and
;; WebRTC is gone.  The webxdc API in the page talks to that program, the
;; program to Emacs over its stdin and stdout, and Emacs to core.

(defvar arcanechat--apps (make-hash-table :test #'equal)
  "The running apps, (ACCOUNT . MSG) to their process.")

(defvar arcanechat--webxdc-python-found nil "The Python found to run apps, once looked for.")

(defun arcanechat--webxdc-python ()
  "Return the command running the helper, looking for one the first time."
  (or arcanechat-webxdc-python
      arcanechat--webxdc-python-found
      (setq arcanechat--webxdc-python-found
            (or (seq-some (lambda (name)
                            (when-let* ((python (executable-find name)))
                              (and (eql 0 (call-process python nil nil nil "-c"
                                                        "import PySide6.QtWebEngineWidgets"))
                                   (list python))))
                          '("python3" "python"))
                (when-let* ((uv (executable-find "uv")))
                  (list uv "run" "--quiet" "--no-project" "--with" "PySide6" "python"))
                (user-error "Apps need Python with PySide6: pip install PySide6, or install uv")))))

(defun arcanechat--webxdc-helper-file ()
  "The Python program that runs one app or call, records a voice message,
or makes thumbnails."
  (arcanechat--file "arcanechat-webxdc.py"))

(defun arcanechat-open-app ()
  "Run the app (webxdc) of the message at point in a window of its own.
It runs already, its window comes to the front."
  (interactive)
  (arcanechat--open-app arcanechat--account (arcanechat--msg-at-point)))

(defun arcanechat--open-app (account msg)
  "Run the app MSG of ACCOUNT in a window of its own, or bring it to the front.
An app core grants the internet, like the maps, gets it; others never."
  (let* ((key (cons account msg))
         (proc (gethash key arcanechat--apps)))
    (if (and (processp proc) (process-live-p proc))
        (progn (arcanechat--app-send account msg '((op . "raise"))) proc)
      (let* ((data (arcanechat--fetch account msg))
             (file (or (alist-get 'file data) (user-error "This message has no app")))
             (info (arcanechat-call-sync "get_webxdc_info" account msg))
             (title (arcanechat--app-name info))
             (config `((title . ,title)
                       (name . ,(or (alist-get 'name info) title))
                       (selfAddr . ,(alist-get 'selfAddr info))
                       (selfName . ,(or (arcanechat-call-sync "get_config" account "displayname")
                                        (alist-get 'selfAddr info)))
                       (internet . ,(if (eq (alist-get 'internetAccess info) t) t :false))
                       (profile . ,(format "webxdc-%d-%d" account msg))
                       (storage . ,(expand-file-name (format "webxdc/%d-%d" account msg)
                                                     (arcanechat--config-dir)))))
             )
        (setq proc (arcanechat--start-window
                    (format "ac-app %s" title) file config
                    (lambda (_proc line) (arcanechat--app-message account msg line))
                    (lambda (proc)
                      (when (eq (gethash key arcanechat--apps) proc) (remhash key arcanechat--apps))
                      (ignore-errors (arcanechat-call "leave_webxdc_realtime" (list account msg))))))
        (puthash key proc arcanechat--apps)
        proc))))

(defun arcanechat--line-filter (on-line)
  "Return a process filter calling ON-LINE with the process and each line.
Handling a line can wait for core, while Emacs reads more of the output
and runs the filter again: that run only adds to what is pending, the
outer one takes the lines off in order."
  (let ((pending "") (busy nil))
    (lambda (proc string)
      (setq pending (concat pending string))
      (unless busy
        (setq busy t)
        (unwind-protect
            (let (end)
              (while (setq end (string-search "\n" pending))
                (let ((line (substring pending 0 end)))
                  (setq pending (substring pending (1+ end)))
                  (unless (string-empty-p line) (funcall on-line proc line)))))
          (setq busy nil))))))

(defun arcanechat--start-window (name file config on-line on-exit)
  "Start the helper on FILE with CONFIG, an alist, as the process NAME.
ON-LINE gets the process and each line it writes, ON-EXIT the process
when it ended."
  (prog1 (make-process
          :name name :connection-type 'pipe :coding 'utf-8-unix :noquery t
          :command (append (arcanechat--webxdc-python)
                           (list (arcanechat--webxdc-helper-file) file (arcanechat--json-text config)))
          :stderr (get-buffer-create " *arcanechat-app-stderr*")
          :filter (arcanechat--line-filter on-line)
          :sentinel (lambda (proc _event) (unless (process-live-p proc) (funcall on-exit proc))))
    (message "Starting %s%s" (alist-get 'title config)
             (if (member "--with" (arcanechat--webxdc-python))
                 "; the first time, uv fetches PySide6, which takes a while" ""))))

(defun arcanechat--app-send (account msg message)
  "Send MESSAGE, an alist, to the app MSG of ACCOUNT if it runs."
  (let ((proc (gethash (cons account msg) arcanechat--apps)))
    (when (and (processp proc) (process-live-p proc))
      (process-send-string proc (concat (if (stringp message) message (json-serialize message)) "\n")))))

(defun arcanechat--app-message (account msg line)
  "Act on LINE from the app MSG of ACCOUNT: a call of the webxdc API."
  (let* ((m (condition-case nil
                (json-parse-string line :object-type 'alist :array-type 'array
                                   :null-object :null :false-object :false)
              (error nil)))
         (op (alist-get 'op m))
         (id (alist-get 'id m))
         (reply (lambda (result) (arcanechat--app-send account msg `((op . "result") (id . ,id) (result . ,result))))))
    (pcase op
      ("sendUpdate"
       (arcanechat-call "send_webxdc_status_update"
                       (list account msg (arcanechat--json-text (alist-get 'update m))
                             (let ((d (alist-get 'descr m))) (if (stringp d) d :null)))))
      ("getUpdates"
       (arcanechat-call "get_webxdc_status_updates" (list account msg (alist-get 'serial m))
                       ;; core hands over the updates as JSON text, with a line break
                       ;; between them, while the app reads a message a line; in
                       ;; JSON text a line break is only ever space between values
                       (lambda (json)
                         (arcanechat--app-send account msg (format "{\"op\":\"result\",\"id\":%d,\"result\":%s}"
                                                                  id (string-replace "\n" "" json))))))
      ("sendToChat" (arcanechat--app-send-to-chat account m) (funcall reply t))
      ("joinRealtime" (arcanechat-call "send_webxdc_realtime_advertisement" (list account msg)))
      ("sendRealtime" (arcanechat-call "send_webxdc_realtime_data" (list account msg (alist-get 'data m))))
      ("leaveRealtime" (arcanechat-call "leave_webxdc_realtime" (list account msg)))
      ("console" (arcanechat--log "app %d: %s" msg (alist-get 'text m)))
      (_ (arcanechat--log "app %d: %s" msg (truncate-string-to-width line 300 nil nil "…"))))))

(defun arcanechat--app-send-to-chat (account m)
  "Let the user choose a chat whose draft gets the text and file the app M
of ACCOUNT sends."
  (let* ((file (alist-get 'file m))
         (text (alist-get 'text m))
         (path (when (and (consp file) (stringp (alist-get 'name file)))
                 (let ((path (expand-file-name (file-name-nondirectory (alist-get 'name file))
                                               (make-temp-file "arcanechat-app-" t))))
                   (let ((coding-system-for-write 'no-conversion))
                     (write-region (base64-decode-string (alist-get 'base64 file)) nil path nil 'silent))
                   path)))
         (shared `((text . ,(and (stringp text) text)) (file . ,path)
                   (fileName . ,(and path (file-name-nondirectory path))))))
    (with-current-buffer (arcanechat--forward-list account nil)
      (setq arcanechat--share shared mode-name "Share from the app"))
    (select-frame-set-input-focus (selected-frame))
    (message "RET on a chat puts what the app sends into its draft, s saves its file, q cancels")))

;;;; Calls
;;
;; A call runs the calls web app of Delta Chat, the same one other
;; clients use, in a window of the helper, with WebRTC, the camera and the
;; microphone.  The app tells through `window.calls' what to send, and
;; Emacs tells it, through the hash of its address, what came; core
;; carries the offers and answers in the chat.

(defcustom arcanechat-ringtone nil
  "The sound file an incoming call rings with in its window, looped.
nil, or a file that cannot be read or played, rings with a tone."
  :type '(choice (const :tag "A tone" nil) file))

(defcustom arcanechat-call-windows t
  "Whether an incoming call opens its window to answer it.
Never for a muted chat or a muted profile."
  :type 'boolean)

(defvar arcanechat--calls nil "The call windows, processes with their call in properties.")
(defun arcanechat--calls-app-file ()
  "The calls web app of Delta Chat, one HTML file: index.html of
https://github.com/deltachat/calls-webapp, release v0.12.1 (GPL-3.0)."
  (arcanechat--file "arcanechat-call.html"))

(defun arcanechat--call-payload (sdp)
  "Return SDP as the calls app wants it in its hash: base64, url-encoded."
  (url-hexify-string (base64-encode-string (encode-coding-string sdp 'utf-8) t)))

(defun arcanechat--call-of (account msg)
  "Return the window of the call MSG of ACCOUNT, if open."
  (seq-find (lambda (proc) (and (process-live-p proc) (eql (process-get proc 'account) account)
                                (eql (process-get proc 'msg) msg)))
            arcanechat--calls))

(defun arcanechat--call-send (proc message)
  (when (and (processp proc) (process-live-p proc))
    (process-send-string proc (concat (json-serialize message) "\n"))))

(defun arcanechat--call-window (account chat msg hash video &optional info)
  "Open the call window for CHAT of ACCOUNT, the call MSG or nil for a new one.
HASH tells the calls app what to do, VIDEO whether to start with the camera on.
INFO is the chat's basic info, asked for when not given; callbacks give it,
as they must not wait for the server."
  (let* ((info (or info (arcanechat-call-sync "get_basic_chat_info" account chat)))
         (name (or (alist-get 'name info) "?"))
         (proc (arcanechat--start-window
                (format "ac-call %s" name) (arcanechat--calls-app-file)
                `((title . ,(format "Call with %s" name))
                  (mode . "call")
                  (avatar . ,(let ((file (alist-get 'profileImage info)))
                               (if (and file (file-readable-p file)) file :null)))
                  (ringing . ,(if (string-prefix-p "#offerIncomingCall" hash) t :false))
                  (ringtone . ,(let ((file (and arcanechat-ringtone (expand-file-name arcanechat-ringtone))))
                                 (if (and file (file-readable-p file)) file :null)))
                  (query . ,(concat (unless video "?noOutgoingVideoInitially") hash)))
                #'arcanechat--call-message
                (lambda (proc)
                  (unless (or (process-get proc 'ended) (not (process-get proc 'msg)))
                    (ignore-errors (arcanechat-call "end_call" (list account (process-get proc 'msg)))))
                  (setq arcanechat--calls (delq proc arcanechat--calls))))))
    (process-put proc 'account account)
    (process-put proc 'chat chat)
    (process-put proc 'msg msg)
    (process-put proc 'video video)
    (push proc arcanechat--calls)
    proc))

(defun arcanechat--call-message (proc line)
  "Act on LINE from the call window PROC: a call of `window.calls'."
  (let* ((m (condition-case nil (json-parse-string line :object-type 'alist) (error nil)))
         (account (process-get proc 'account))
         (msg (process-get proc 'msg)))
    (pcase (alist-get 'op m)
      ("startCall"
       (arcanechat-call "place_outgoing_call"
                       (list account (process-get proc 'chat) (alist-get 'payload m)
                             (if (process-get proc 'video) t :false))
                       (lambda (id) (process-put proc 'msg id))))
      ("acceptCall" (arcanechat-call "accept_incoming_call" (list account msg (alist-get 'payload m))))
      ("endCall"
       (when msg (arcanechat-call "end_call" (list account msg)))
       (process-put proc 'ended t)
       (arcanechat--call-send proc '((op . "close"))))
      ("getIceServers"
       (arcanechat-call "ice_servers" (list account)
                       (lambda (servers)
                         (arcanechat--call-send proc `((op . "result") (id . ,(alist-get 'id m))
                                                      (result . ,servers))))))
      ("console" (arcanechat--log "call %s: %s" msg (alist-get 'text m)))
      ((or "closed" "loaded") nil)
      (_ (arcanechat--log "call %s: %s" msg line)))))

(defun arcanechat--incoming-call (account chat msg sdp video)
  "Open the window to answer the call MSG in CHAT of ACCOUNT, unless muted.
SDP is the caller's offer, VIDEO whether it is a video call."
  ;; why a call rings or not goes to the log, to tell later
  (arcanechat--log "incoming call %s in chat %s of profile %s" msg chat account)
  (if (not arcanechat-call-windows)
      (arcanechat--log "call %s: no window, arcanechat-call-windows is off" msg)
    (arcanechat--call-k
     "get_config" (list account "is_muted")
     (lambda (muted)
       (if (equal muted "1")
           (arcanechat--log "call %s: no window, profile %s is muted" msg account)
         (arcanechat--call-k
          "get_basic_chat_info" (list account chat)
          (lambda (info)
            (cond ((alist-get 'isMuted info)
                   (arcanechat--log "call %s: no window, the chat %s is muted" msg (alist-get 'name info)))
                  ((arcanechat--call-of account msg)
                   (arcanechat--log "call %s: its window is open already" msg))
                  (t (arcanechat--call-window account chat msg
                                             (concat "#offerIncomingCall=" (arcanechat--call-payload sdp))
                                             video info))))))))))

(defun arcanechat--call-event (account event)
  "Act on the call EVENT of ACCOUNT."
  ;; core names the fields of the call events in snake case
  (cl-flet ((field (name) (alist-get name event)))
    (let ((msg (field 'msg_id)))
      (pcase (field 'kind)
        ("IncomingCall"
         (arcanechat--incoming-call account (field 'chat_id) msg (field 'place_call_info) (field 'has_video)))
        ("OutgoingCallAccepted"
         (arcanechat--call-send (arcanechat--call-of account msg)
                               `((op . "hash")
                                 (hash . ,(concat "#onAnswer=" (arcanechat--call-payload (field 'accept_call_info)))))))
        ;; answered on another device: this one stops ringing
        ("IncomingCallAccepted"
         (unless (field 'from_this_device)
           (arcanechat--call-close (arcanechat--call-of account msg))))
        ("CallEnded" (arcanechat--call-close (arcanechat--call-of account msg)))))))

(defun arcanechat--call-close (proc)
  "Close the call window PROC, the call being over."
  (when proc
    (process-put proc 'ended t)
    (arcanechat--call-send proc '((op . "close")))))

(defun arcanechat-start-call (video)
  "Call the contact or the group of this chat; VIDEO starts with the camera on.
Asked interactively with one key."
  (interactive (list (pcase (car (read-multiple-choice "Call" '((?v "video") (?a "audio") (?c "cancel"))))
                       (?v t) (?a nil) (_ (keyboard-quit)))))
  (arcanechat--call-window arcanechat--account arcanechat--chat nil "#startCall" video))

(defun arcanechat-answer-call ()
  "Open the window of the call at point to answer it, or bring it to the front."
  (interactive)
  (let* ((account arcanechat--account)
         (msg (arcanechat--msg-at-point))
         (proc (arcanechat--call-of account msg)))
    (if proc
        (arcanechat--call-send proc '((op . "raise")))
      (let ((info (arcanechat-call-sync "call_info" account msg)))
        (unless (and (equal (alist-get 'kind (alist-get 'state info)) "Alerting")
                     (not (eql (alist-get 'fromId (arcanechat--fetch account msg)) 1)))
          (user-error "This call is not ringing"))
        (arcanechat--call-window account arcanechat--chat msg
                                (concat "#offerIncomingCall=" (arcanechat--call-payload (alist-get 'sdpOffer info)))
                                (alist-get 'hasVideo info))))))

;;;; The map

;; maps.xdc is the maps app of https://github.com/deltachat/maps (MPL-2.0),
;; built with its create-xdc.sh
(defconst arcanechat--maps-version "a1d6d76" "The commit of maps.xdc, the maps app.")

(defun arcanechat-open-map ()
  "Open the map of this chat: where its members are, and the places sent.
A long click on the map sends a place with a label to the chat.  It is the
maps app of Delta Chat, which core makes the profile's map and lets reach
the internet, for the map tiles."
  (interactive)
  (arcanechat--open-map arcanechat--account arcanechat--chat))

(defun arcanechat-list-map ()
  "Open the map of the profile on this line: the places of all its chats."
  (interactive)
  (arcanechat--open-map (arcanechat--list-profile-at-point) :null))

(defvar arcanechat--map-chats nil
  "The chat the map of each profile shows, as (ACCOUNT . CHAT).")

(defun arcanechat--open-map (account chat)
  "Open the map of CHAT of ACCOUNT, or of the whole profile for :null CHAT.
A profile has one map, which core tells what chat it shows; open for
another chat, it starts again for this one."
  (unless (equal (arcanechat-call-sync "get_config" account "ui.emacs_maps_version") arcanechat--maps-version)
    (arcanechat-call-sync "set_webxdc_integration" account (arcanechat--file "maps.xdc"))
    (arcanechat-call-sync "set_config" account "ui.emacs_maps_version" arcanechat--maps-version))
  (let ((msg (arcanechat-call-sync "init_webxdc_integration" account chat)))
    (unless msg (user-error "Core has no map for this profile"))
    (let ((proc (gethash (cons account msg) arcanechat--apps)))
      (when (and (processp proc) (not (equal (alist-get account arcanechat--map-chats) chat)))
        (delete-process proc)
        (remhash (cons account msg) arcanechat--apps)))
    (setf (alist-get account arcanechat--map-chats) chat)
    (arcanechat--open-app account msg)))

;;;; The app store

(defvar arcanechat-app-store-mode-map (make-sparse-keymap) "Keymap of `arcanechat-app-store-mode'.")

(let ((map arcanechat-app-store-mode-map))
  (set-keymap-parent map tabulated-list-mode-map)
  (define-key map (kbd "RET") #'arcanechat-app-store-attach)
  (define-key map (kbd "i") #'arcanechat-app-store-info)
  (define-key map (kbd "/") #'arcanechat-app-store-search)
  (define-key map (kbd "g") #'arcanechat-app-store-refresh))

(define-derived-mode arcanechat-app-store-mode tabulated-list-mode "ArcaneChat apps"
  "The apps of the store; RET puts the one on the line into the chat's draft,
i shows all about it, / searches.
\\{arcanechat-app-store-mode-map}"
  (setq tabulated-list-padding 1))

(defvar-local arcanechat--store-apps nil "The apps of the store, as its index lists them.")
(defvar-local arcanechat--store-icons nil "The icons of the apps fetched, by app id.")
(defvar-local arcanechat--store-query nil "What the list is narrowed to.")
(defvar-local arcanechat--store-chat nil "The chat buffer the store was opened from.")
(defvar-local arcanechat--store-timer nil)

(defun arcanechat--store-url (relname)
  "Return the address of RELNAME next to the store's index."
  (concat (file-name-directory arcanechat-webxdc-store) relname))

(defun arcanechat--http-bytes (account url k &optional errback)
  "Fetch URL through core for ACCOUNT, which caches, and call K with its bytes."
  (arcanechat-call "get_http_response" (list account url)
                  (lambda (response) (funcall k (arcanechat--base64-bytes (alist-get 'blob response))))
                  (or errback (lambda (failure) (arcanechat--log "store: %s: %s" url (alist-get 'message failure))))))

(defun arcanechat-app-store ()
  "List the apps of the store, `arcanechat-webxdc-store'; RET there puts one
into the draft of this chat."
  (interactive)
  (let ((chat (current-buffer))
        (account arcanechat--account)
        (buf (get-buffer-create "*ac apps*")))
    (with-current-buffer buf
      (arcanechat-app-store-mode)
      (setq arcanechat--account account arcanechat--store-chat chat)
      (let ((inhibit-read-only t)) (erase-buffer) (insert (propertize "Loading the apps…\n" 'face 'shadow))))
    (pop-to-buffer buf)
    (with-current-buffer buf (arcanechat-app-store-refresh))
    buf))

(defun arcanechat-app-store-refresh ()
  "Load the store's index again."
  (interactive)
  (let ((buf (current-buffer)))
    (arcanechat--http-bytes
     arcanechat--account arcanechat-webxdc-store
     (lambda (bytes)
       (arcanechat--in buf
         (setq arcanechat--store-apps
               (json-parse-string (decode-coding-string bytes 'utf-8) :object-type 'alist :array-type 'list
                                  :null-object nil :false-object nil))
         (unless arcanechat--store-icons (setq arcanechat--store-icons (make-hash-table :test #'equal)))
         (arcanechat--store-print)
         (arcanechat--store-fetch-icons)))
     (lambda (failure)
       (arcanechat--in buf
         (let ((inhibit-read-only t))
           (erase-buffer)
           (insert (format "Could not load %s: %s\n" arcanechat-webxdc-store (alist-get 'message failure)))))))))

(defun arcanechat--store-author (app)
  "Return who made APP: the owner in its source address, else the start of its id."
  (let ((source (or (alist-get 'source_code_url app) "")))
    (if (string-match "\\`https?://[^/]+/\\([^/]+\\)" source) (match-string 1 source)
      (car (split-string (or (alist-get 'app_id app) "?") "-")))))

(defun arcanechat--store-cell (app)
  "Return the cell showing APP: its icon, name and the first line of its
description, as the chat shows apps."
  (arcanechat--app-card (or (alist-get 'name app) (alist-get 'app_id app) "?")
                       (truncate-string-to-width (car (split-string (or (alist-get 'description app) "") "\n"))
                                                 48 nil nil "…")
                       (gethash (alist-get 'app_id app) arcanechat--store-icons) nil "  "))

(defun arcanechat--store-columns (cell)
  "How many columns CELL takes on the screen: its card's, or its text's."
  (or (get-text-property 0 'arcanechat-columns cell) (string-width cell)))

(defun arcanechat--store-print-entry (id cols)
  "Insert the row of the app ID with the cells COLS, the next ones at the
columns of the header: a card is wider or narrower than its text."
  (let ((beg (point)) (x 0) (format tabulated-list-format))
    (insert (make-string tabulated-list-padding ?\s))
    (setq x tabulated-list-padding)
    (dotimes (i (length cols))
      (let ((cell (aref cols i)) (width (nth 1 (aref format i))))
        (insert cell)
        (unless (= i (1- (length cols)))
          (setq x (+ x width 1))
          (insert (propertize " " 'display `(space :align-to ,x))))))
    (insert "\n")
    (add-text-properties beg (point) `(tabulated-list-id ,id tabulated-list-entry ,cols))))

(defun arcanechat--store-print ()
  "Show the apps, narrowed to the search, the newest first."
  (let* ((apps (seq-filter (lambda (app)
                             (or (null arcanechat--store-query)
                                 (cl-some (lambda (field)
                                            (string-match-p (regexp-quote arcanechat--store-query)
                                                            (or (alist-get field app) "")))
                                          '(name description category app_id))))
                           ;; dates in ISO 8601 sort as strings
                           (sort (copy-sequence arcanechat--store-apps)
                                 (lambda (a b) (string> (or (alist-get 'date a) "") (or (alist-get 'date b) ""))))))
         (rows (mapcar (lambda (app) (list (alist-get 'app_id app)
                                           (vector (arcanechat--store-cell app)
                                                   (arcanechat--store-author app)
                                                   (or (alist-get 'category app) ""))))
                       apps))
         (width (apply #'max 20 (mapcar (lambda (r) (arcanechat--store-columns (aref (cadr r) 0))) rows))))
    (setq tabulated-list-format (vector (list "App" width nil) '("Author" 20 nil) '("Category" 0 nil))
          tabulated-list-printer #'arcanechat--store-print-entry
          tabulated-list-entries rows
          mode-name (format "ArcaneChat apps[%d%s]" (length rows)
                            (if arcanechat--store-query (concat " " arcanechat--store-query) "")))
    (tabulated-list-init-header)
    (arcanechat--print-keeping-place)))

(defun arcanechat--store-fetch-icons ()
  "Fetch the icons not fetched yet; the list is drawn anew as they come."
  (let ((buf (current-buffer)))
    (when (arcanechat--images-p)
      (dolist (app arcanechat--store-apps)
        (let ((id (alist-get 'app_id app)) (rel (alist-get 'icon_relname app)))
          (when (and rel (not (gethash id arcanechat--store-icons)))
            (arcanechat--http-bytes arcanechat--account (arcanechat--store-url rel)
                                   (lambda (bytes)
                                     (arcanechat--in buf
                                       (puthash id bytes arcanechat--store-icons)
                                       ;; once for a burst of icons
                                       (unless arcanechat--store-timer
                                         (setq arcanechat--store-timer
                                               (run-at-time 0.3 nil (lambda ()
                                                                      (arcanechat--in buf
                                                                        (setq arcanechat--store-timer nil)
                                                                        (arcanechat--store-print)))))))))))))))

(defun arcanechat--store-app-at-point ()
  (let ((id (or (tabulated-list-get-id) (user-error "No app here"))))
    (seq-find (lambda (app) (equal (alist-get 'app_id app) id)) arcanechat--store-apps)))

(defun arcanechat-app-store-search (query)
  "Show only the apps whose name, description or category has QUERY; empty for all."
  (interactive (list (read-string "Search apps (empty shows all): ")))
  (setq arcanechat--store-query (unless (string-empty-p (string-trim query)) (string-trim query)))
  (arcanechat--store-print))

(defun arcanechat-app-store-info ()
  "Show all about the app on this line."
  (interactive)
  (let* ((app (arcanechat--store-app-at-point))
         (bytes (and arcanechat--store-icons (gethash (alist-get 'app_id app) arcanechat--store-icons)))
         (icon (and bytes (arcanechat--images-p)
                    (ignore-errors (create-image bytes nil t :height (- (* 2 (frame-char-height)) 4)
                                                 :ascent 'center)))))
    (arcanechat--with-text-buffer (format "*ac app: %s*" (alist-get 'name app))
      ;; the icon as big as in the list, in front of the name
      (when icon (insert-image icon) (insert " "))
      (insert (propertize (or (alist-get 'name app) "?") 'face 'bold) "\n\n"
              (or (alist-get 'description app) "") "\n\n")
      (dolist (field `(("Version" . ,(alist-get 'tag_name app))
                       ("Date" . ,(let ((date (alist-get 'date app)))
                                    (if (and date (string-match "\\`\\([0-9-]+\\)T\\([0-9:]+\\)" date))
                                        (concat (match-string 1 date) " " (match-string 2 date)) date)))
                       ("Size" . ,(and (alist-get 'size app) (file-size-human-readable (alist-get 'size app))))
                       ("Category" . ,(alist-get 'category app))
                       ("Author" . ,(arcanechat--store-author app))
                       ("Source code" . ,(alist-get 'source_code_url app))))
        (when (cdr field)
          (insert (propertize (format "%-12s" (car field)) 'face 'shadow) (cdr field) "\n"))))))

(defun arcanechat-app-store-attach ()
  "Download the app on this line and put it into the draft of the chat."
  (interactive)
  (let* ((app (arcanechat--store-app-at-point))
         (chat arcanechat--store-chat)
         (name (or (alist-get 'name app) "app"))
         (file (expand-file-name (file-name-nondirectory (or (alist-get 'url app) (alist-get 'cache_relname app)))
                                 (make-temp-file "arcanechat-app-" t)))
         (store (current-buffer))
         (done (lambda (bytes)
                 (let ((coding-system-for-write 'no-conversion)) (write-region bytes nil file nil 'silent))
                 (if (not (buffer-live-p chat))
                     (message "The chat is closed; %s is in %s" name file)
                   (with-current-buffer chat
                     (arcanechat--set-attachment (cons file (file-name-nondirectory file)) nil "Webxdc"))
                   (arcanechat--in store (quit-window))
                   (pop-to-buffer chat)
                   ;; at the end of the input, as after attaching a file
                   (goto-char (point-max))
                   (message "%s waits above the prompt; RET sends it" name)))))
    (unless (buffer-live-p chat) (user-error "The chat is closed"))
    (message "Downloading %s…" name)
    ;; the store's own copy first, else where the app is released
    (arcanechat--http-bytes arcanechat--account (arcanechat--store-url (alist-get 'cache_relname app)) done
                           (lambda (_)
                             (arcanechat--http-bytes arcanechat--account (alist-get 'url app) done
                                                    (lambda (failure)
                                                      (message "Could not download %s: %s" name
                                                               (alist-get 'message failure))))))))

;;;; Message info

(defun arcanechat-message-info ()
  "Show what core knows of the message at point: when it was sent and
received, its state, its ids and the relays it passed."
  (interactive)
  (let ((info (arcanechat-call-sync "get_message_info" arcanechat--account (arcanechat--msg-at-point))))
    (arcanechat--with-text-buffer "*ac message info*" (insert info))))

;;;; Encryption info

(defun arcanechat--without-addresses (text)
  "Return TEXT with each address cut to its relay; no address is shown."
  (replace-regexp-in-string "[^][ \t\n()<>@,;:\"]+@\\([^][ \t\n()<>@,;:\"]+\\)" "\\1" text))

(defun arcanechat--show-encryption-info (account contact &optional chat)
  "Show how messages with CONTACT of ACCOUNT, or in CHAT, are encrypted.
That is the fingerprints and the relays, or for a chat its members'."
  (let* ((info (if chat (arcanechat-call-sync "get_chat_encryption_info" account chat)
                 (arcanechat-call-sync "get_contact_encryption_info" account contact)))
         (name (or (if chat (alist-get 'name (arcanechat-call-sync "get_basic_chat_info" account chat))
                     (alist-get 'displayName (arcanechat-call-sync "get_contact" account contact)))
                   "?")))
    (arcanechat--with-text-buffer (format "*ac encryption: %s*" name)
      (insert (arcanechat--without-addresses info)))))

(defun arcanechat-contacts-encryption-info ()
  "Show how the messages with the contact on this line are encrypted.
That works in every list of contacts: the contacts, the members of a
chat, those to add, who reacted or read."
  (interactive)
  (pcase-let ((`(,account . ,contact) (arcanechat--contact-at-point)))
    (arcanechat--show-encryption-info account contact)))

;;;; Photos from the camera

(defun arcanechat-take-photo (&optional test)
  "Take a photo with the camera, in a window of its own, to send as an image:
Take Photo there, then Attach puts it above the prompt, or Retake.  TEST
takes a made up picture instead of the camera's and attaches it, for tests."
  (interactive)
  (let ((buf (current-buffer))
        (file (expand-file-name (format-time-string "photo_%Y-%m-%d_%H-%M-%S.jpg")
                                (make-temp-file "arcanechat-photo-" t))))
    (arcanechat--start-window
     "ac-photo" file
     `((mode . "photo") (title . ,(format "Photo for %s" (alist-get 'name arcanechat--info)))
       ,@(when test '((test . t))))
     (lambda (_proc line) (arcanechat--in buf (arcanechat--photo-message line)))
     #'ignore)))

(defun arcanechat--photo-message (line)
  "Act on LINE from the camera window: attach the photo taken, or say why not."
  (let ((m (condition-case nil (json-parse-string line :object-type 'alist) (error nil))))
    (pcase (alist-get 'op m)
      ("photo"
       (let ((file (alist-get 'file m)))
         (arcanechat--set-attachment (cons file (file-name-nondirectory file)) nil "Image")
         (goto-char (point-max))
         (message "The photo waits above the prompt; RET sends it")))
      ("cancelled" (message "No photo taken"))
      ("error" (message "No photo: %s" (alist-get 'text m)))
      (_ (arcanechat--log "photo: %s" line)))))

;;;; Voice messages

(defvar-local arcanechat--recording nil "The recording of a voice message for this chat, its process.")

(defun arcanechat-record-voice (&optional test-tone test-pause)
  "Record a voice message for this chat in a small window; Send there sends it.
Pause there leaves out what comes until Resume.  It is recorded as AAC in
.m4a, which every Delta Chat client plays, and answers the message being replied
to, if any.  TEST-TONE, seconds, records a tone instead of the microphone,
and TEST-PAUSE, (AT LENGTH) in seconds, pauses it, for tests."
  (interactive)
  (when (and (processp arcanechat--recording) (process-live-p arcanechat--recording)) (user-error "Recording already; the window has Send and Cancel"))
  (let* ((buf (current-buffer))
         (file (expand-file-name (format-time-string "voice-message_%Y-%m-%d_%H-%M-%S.m4a")
                                 (make-temp-file "arcanechat-voice-" t))))
    (setq arcanechat--recording
          (arcanechat--start-window
           "ac-voice" file
           `((mode . "record") (title . ,(format "Voice message to %s" (alist-get 'name arcanechat--info)))
             ,@(when test-tone `((test_tone . ,test-tone)))
             ,@(when test-pause `((test_pause . ,(vconcat test-pause)))))
           (lambda (_proc line) (arcanechat--in buf (arcanechat--voice-message line)))
           #'ignore))))

(defun arcanechat--voice-message (line)
  "Act on LINE from the recording window: send what was recorded, or say why not."
  (let ((m (condition-case nil (json-parse-string line :object-type 'alist) (error nil))))
    ;; done, whatever the window still does while it goes
    (when (member (alist-get 'op m) '("recorded" "cancelled" "error")) (setq arcanechat--recording nil))
    (pcase (alist-get 'op m)
      ("recorded"
       (progn
         (arcanechat--send-file (alist-get 'file m)
                               `((viewtype . "Voice")
                                 ,@(when arcanechat--quote `((quotedMessageId . ,arcanechat--quote)))))
         (setq arcanechat--quote nil arcanechat--quote-info nil)
         (arcanechat--draw-prompt)
         (message "Sent the voice message, %d seconds" (round (/ (or (alist-get 'duration m) 0) 1000.0)))))
      ("cancelled" (message "No voice message sent"))
      ("paused" (message "Recording paused; Resume goes on"))
      ("resumed" (message "Recording again"))
      ("error" (message "No voice message: %s" (alist-get 'text m)))
      ((or "loaded" "console" "closed") nil)
      (_ (arcanechat--log "voice: %s" line)))))

;;;; Sharing a contact

(defvar arcanechat-contact-pick-mode-map (make-sparse-keymap) "Keymap of `arcanechat-contact-pick-mode'.")

(let ((map arcanechat-contact-pick-mode-map))
  (set-keymap-parent map tabulated-list-mode-map)
  (define-key map (kbd "E") #'arcanechat-contacts-encryption-info)
  (define-key map (kbd "RET") #'arcanechat-contact-pick))

(define-derived-mode arcanechat-contact-pick-mode tabulated-list-mode "ArcaneChat share contact"
  "Contacts to share in a chat; RET attaches the one on the line as a vCard.
\\{arcanechat-contact-pick-mode-map}"
  (setq tabulated-list-padding 1))

(defvar-local arcanechat--pick-chat nil "The chat buffer the picked contact goes to.")

(defun arcanechat-attach-contact ()
  "Choose a contact to share in this chat; its vCard waits above the prompt."
  (interactive)
  (let* ((chat (current-buffer))
         (account arcanechat--account)
         ;; DC_GCL_ADD_SELF, to share my own contact too
         (contacts (arcanechat-call-sync "get_contacts" account 2 :null))
         (buf (get-buffer-create (format "*ac share contact: %s*" (alist-get 'name arcanechat--info)))))
    (unless contacts (user-error "No contacts yet"))
    (with-current-buffer buf
      (arcanechat-contact-pick-mode)
      (setq arcanechat--account account arcanechat--pick-chat chat)
      (arcanechat--fill-contacts "Contact" contacts)
      (tabulated-list-print))
    (pop-to-buffer buf)
    (message "RET attaches the contact on the line")
    buf))

(defun arcanechat-contact-pick ()
  "Attach the vCard of the contact on this line to the chat, and go there."
  (interactive)
  (let* ((contact (or (tabulated-list-get-id) (user-error "No contact here")))
         (account arcanechat--account)
         (chat arcanechat--pick-chat)
         (vcard (arcanechat-call-sync "make_vcard" account (vector contact)))
         (name (arcanechat--entry-column "Contact"))
         (file (expand-file-name (concat (replace-regexp-in-string "[/\\\0:*?\"<>|]" "_" name) ".vcf")
                                 (make-temp-file "arcanechat-vcard-" t))))
    (unless (buffer-live-p chat) (user-error "The chat is closed"))
    (let ((coding-system-for-write 'utf-8-unix)) (write-region vcard nil file nil 'silent))
    (let ((parsed (car (arcanechat-call-sync "parse_vcard" file))))
      (quit-window t)
      (pop-to-buffer chat)
      (with-current-buffer chat
        (arcanechat--set-attachment (cons file (file-name-nondirectory file)) (or parsed `((displayName . ,name))))
        (goto-char (point-max))))))

;;;; The contact list

(defvar arcanechat-contacts-mode-map (make-sparse-keymap) "Keymap of `arcanechat-contacts-mode'.")

(let ((map arcanechat-contacts-mode-map))
  (set-keymap-parent map tabulated-list-mode-map)
  (define-key map (kbd "RET") #'arcanechat-contacts-open)
  (define-key map (kbd "TAB") #'arcanechat-list-toggle-profile)
  (define-key map (kbd "<backtab>") #'arcanechat-list-toggle-all-profiles)
  (define-key map (kbd "g") #'arcanechat-contacts-refresh)
  (define-key map (kbd "/") #'arcanechat-contacts-search)
  (define-key map (kbd "B") #'arcanechat-contacts-toggle-blocked)
  (define-key map (kbd "b") #'arcanechat-contacts-block)
  (define-key map (kbd "E") #'arcanechat-contacts-encryption-info)
  (define-key map (kbd "i") #'arcanechat-contact-profile)
  (define-key map (kbd "q") #'arcanechat-contacts-quit))

(defvar-local arcanechat--contacts-query nil "What the contact list is narrowed to.")
(defvar-local arcanechat--contacts-blocked nil "Whether the contact list shows the blocked ones.")

(define-derived-mode arcanechat-contacts-mode tabulated-list-mode "ArcaneChat contacts"
  "The contacts of all ArcaneChat profiles; RET opens the chat with one.
\\{arcanechat-contacts-mode-map}"
  (setq tabulated-list-padding 1)
  (setq-local revert-buffer-function (lambda (&rest _) (arcanechat-contacts-refresh))))

(defvar-local arcanechat--contacts-loaded nil
  "The contacts last loaded, each (ACCOUNT . CONTACTS), so that hiding and
showing a profile asks the server for nothing.")

(defun arcanechat--contact-section (account contacts columns images several collapsed)
  "Return the entries of the CONTACTS of ACCOUNT in COLUMNS.
With SEVERAL profiles a header goes over them, and COLLAPSED leaves them out;
with IMAGES, a column of contact images goes in front of the names."
  (append (when several
            (list (arcanechat--section-header
                   (car account)
                   (arcanechat--profile-header account images collapsed
                                              (arcanechat--count-of (length contacts) "%d contact" "%d contacts"))
                   columns)))
          (unless (and several collapsed)
            (mapcar (lambda (contact)
                      (list (cons (car account) (alist-get 'id contact)) (arcanechat--contact-cells contact images)))
                    contacts))))

(defun arcanechat--contact-at-point ()
  "Return (ACCOUNT . CONTACT) of this line; a profile header is refused.
Only the contact list has both in its lines, the others the contact."
  (let ((id (or (tabulated-list-get-id) (user-error "No contact here"))))
    (cond ((integerp id) (cons arcanechat--account id))
          ((not (derived-mode-p 'arcanechat-contacts-mode)) (user-error "No contact here"))
          ((keywordp (car id)) (user-error "That is a profile, not a contact"))
          (t id))))

(defun arcanechat--contacts-of (account query blocked k)
  "Call K with the contacts of ACCOUNT that the list shows.
Those are the BLOCKED ones or the others, matching QUERY."
  (if (not blocked)
      ;; DC_GCL_ADD_SELF: myself at the end, RET there opens Saved messages
      (arcanechat--call-k "get_contacts" (list account 2 (or query :null)) k)
    ;; core searches only the unblocked ones, so the blocked are searched here
    (arcanechat--call-k
     "get_blocked_contacts" (list account)
     (lambda (contacts)
       (funcall k (seq-filter (lambda (contact)
                                (or (null query)
                                    (cl-some (lambda (field)
                                               (string-match-p (regexp-quote query) (or (alist-get field contact) "")))
                                             '(displayName address))))
                              contacts))))))

(defun arcanechat--contacts-mode-name ()
  (setq mode-name (concat "ArcaneChat contacts"
                          (when arcanechat--contacts-blocked "[blocked]")
                          (when arcanechat--contacts-query (format "[%s]" arcanechat--contacts-query)))))

(defun arcanechat-contacts-toggle-blocked ()
  "Show only the blocked contacts, or the others again."
  (interactive)
  (setq arcanechat--contacts-blocked (not arcanechat--contacts-blocked))
  (arcanechat--contacts-mode-name)
  (arcanechat-contacts-refresh))

(defun arcanechat-contacts-block ()
  "Block the contact on this line, after asking; unblock it if it is blocked."
  (interactive)
  (pcase-let* ((`(,account . ,contact) (arcanechat--contact-at-point))
               (name (arcanechat--entry-column "Contact")))
    (when (eql contact 1) (user-error "That is you"))
    (cond (arcanechat--contacts-blocked
           (arcanechat-call-sync "unblock_contact" account contact)
           (message "Unblocked %s" name))
          ((y-or-n-p (format "No messages from %s will reach you: block them? " name))
           (arcanechat-call-sync "block_contact" account contact)
           (message "Blocked %s" name)))
    (arcanechat-contacts-refresh)))

(defun arcanechat-contacts-refresh ()
  "Load the contact list again, from all profiles at once."
  (interactive)
  (let ((buf (current-buffer))
        (accounts (arcanechat--accounts))
        (query arcanechat--contacts-query)
        (blocked arcanechat--contacts-blocked))
    (arcanechat--gather
     (mapcar (lambda (account) (lambda (k) (arcanechat--contacts-of (car account) query blocked k))) accounts)
     (lambda (lists)
       (arcanechat--in buf
         (setq arcanechat--contacts-loaded (cl-mapcar #'cons accounts lists))
         (arcanechat--print-contacts))))))

(defun arcanechat--print-contacts ()
  "Show the contacts last loaded."
  (let* ((accounts (mapcar #'car arcanechat--contacts-loaded))
         (several (cdr accounts))
         (images (arcanechat--list-images-p))
         (format (arcanechat--contact-format "Contact" images))
         (filtered (or arcanechat--contacts-query arcanechat--contacts-blocked))
         (gc-cons-threshold (max gc-cons-threshold 50000000)))
    (setq tabulated-list-format format
          tabulated-list-printer #'arcanechat--list-print-entry
          arcanechat--list-colors (and several (arcanechat--profile-colors accounts))
          arcanechat--list-section
          (and several
               (lambda (id collapsed)
                 (let ((loaded (seq-find (lambda (l) (eql (caar l) id)) arcanechat--contacts-loaded)))
                   (arcanechat--contact-section (car loaded) (cdr loaded) (length format) images t collapsed)))))
    (setq tabulated-list-entries
          (if several
              (arcanechat--sections (mapcar (lambda (l) (cons (caar l) (cdr l))) arcanechat--contacts-loaded) filtered)
            (arcanechat--contact-section (caar arcanechat--contacts-loaded) (cdar arcanechat--contacts-loaded)
                                        (length format) images nil nil)))
    (tabulated-list-init-header)
    (arcanechat--print-keeping-place)))

(defun arcanechat-contacts ()
  "Show the contacts of all profiles; RET on one opens the chat with it."
  (interactive)
  (arcanechat-start)
  (let ((buf (get-buffer-create "*arcanechat contacts*")))
    (with-current-buffer buf
      (unless (derived-mode-p 'arcanechat-contacts-mode) (arcanechat-contacts-mode))
      (arcanechat-contacts-refresh))
    (pop-to-buffer-same-window buf)
    buf))

(defun arcanechat-contacts-search (query)
  "Show only the contacts matching QUERY; an empty QUERY shows all."
  (interactive (list (read-string "Search contacts (empty shows all): ")))
  (setq arcanechat--contacts-query (unless (string-empty-p (string-trim query)) (string-trim query)))
  (arcanechat--contacts-mode-name)
  (arcanechat-contacts-refresh))

(defun arcanechat-contacts-quit ()
  "End a search or the blocked contacts, back to all; with all shown, close
the contact list."
  (interactive)
  (if (not (or arcanechat--contacts-query arcanechat--contacts-blocked))
      (arcanechat-close)
    (setq arcanechat--contacts-query nil arcanechat--contacts-blocked nil)
    (arcanechat--contacts-mode-name)
    (arcanechat-contacts-refresh)))

(defun arcanechat-contacts-open ()
  "Open the chat with the contact on this line, making it if needed.
On a profile header, hide or show its contacts."
  (interactive)
  (if (keywordp (car-safe (tabulated-list-get-id)))
      (arcanechat-list-toggle-profile)
    (pcase-let ((`(,account . ,contact) (arcanechat--contact-at-point)))
      (arcanechat-open-chat account (arcanechat-call-sync "create_chat_by_contact_id" account contact)))))

;;;; The profile of a chat or a contact

(defvar arcanechat-chat-profile-mode-map (make-sparse-keymap) "Keymap of `arcanechat-chat-profile-mode'.")

(let ((map arcanechat-chat-profile-mode-map))
  (set-keymap-parent map tabulated-list-mode-map)
  (define-key map (kbd "E") #'arcanechat-chat-profile-encryption-info)
  (define-key map (kbd "RET") #'arcanechat-chat-profile-open)
  (define-key map (kbd "i") #'arcanechat-contact-profile)
  (define-key map (kbd "I") #'arcanechat-chat-profile-invite-link)
  (define-key map (kbd "d") #'arcanechat-chat-profile-remove)
  (define-key map (kbd "a") #'arcanechat-chat-profile-add)
  (define-key map (kbd "g") #'arcanechat-chat-profile-refresh))

(define-derived-mode arcanechat-chat-profile-mode tabulated-list-mode "ArcaneChat profile"
  "The profile of a group or channel: its image, name and description, then
its members.  For a contact, or a one-to-one chat, it is the contact's:
image, name, bio and the chats in common.  RET on the image opens it, on
a member or chat that chat; i shows the profile of a member.
\\{arcanechat-chat-profile-mode-map}"
  (setq tabulated-list-padding 1
        tabulated-list-printer #'arcanechat--list-print-entry)
  (setq-local revert-buffer-function (lambda (&rest _) (arcanechat-chat-profile-refresh))))

(defvar-local arcanechat--profile-contact nil "The contact whose profile this is, if it is one's.")

(defun arcanechat--show-profile (account chat contact name)
  "Show the profile NAME of CHAT of ACCOUNT, or of its CONTACT."
  (let ((buf (get-buffer-create (format "*ac profile: %s*" name))))
    (with-current-buffer buf
      (arcanechat-chat-profile-mode)
      (setq arcanechat--account account arcanechat--chat chat arcanechat--profile-contact contact)
      (arcanechat-chat-profile-refresh))
    (pop-to-buffer buf)
    buf))

(defun arcanechat-chat-profile ()
  "Show the profile of this chat, with the members of a group or channel;
for a one-to-one chat that is the contact's."
  (interactive)
  (arcanechat--show-profile arcanechat--account arcanechat--chat nil (alist-get 'name arcanechat--info)))

(defun arcanechat-contact-profile ()
  "Show the profile of the contact on this line: its image, name, bio and the
chats in common, whether or not there is a chat with it."
  (interactive)
  (pcase-let ((`(,account . ,contact) (arcanechat--contact-at-point)))
    (when (eql contact 1) (user-error "That is you"))
    (arcanechat--show-profile account nil contact
                             (alist-get 'displayName (arcanechat-call-sync "get_contact" account contact)))))

(defun arcanechat--chat-profile-top (name file color subtitle about section &optional title)
  "Return the lines over the list in a profile: the image FILE, or the first
letter of NAME on COLOR, TITLE or NAME, SUBTITLE and the text ABOUT it,
then the title SECTION of the list."
  (let* ((name (or name ""))
         (letter (arcanechat--first-letter name))
         (avatar (or (and (or file letter)
                          (ignore-errors (arcanechat--avatar-image 5 :file file :letter letter :color color)))
                     (and file "[image]"))))
    (cl-flet ((line (kind text) (list (list :top kind) (vector text))))
      (append (when avatar (list (line 'avatar avatar)))
              (list (line 'name (propertize (or title name) 'face 'bold)))
              (when subtitle (list (line 'subtitle (propertize subtitle 'face 'arcanechat-header-detail))))
              (unless (string-empty-p (or about ""))
                (list (line 'gap "")
                      ;; each line filled on its own, so that the lines of it stay
                      (line 'about (mapconcat (lambda (text)
                                                (with-temp-buffer
                                                  (insert text)
                                                  (let ((fill-column (max 20 (- (window-width) 2))))
                                                    (fill-region (point-min) (point-max)))
                                                  (buffer-string)))
                                              (split-string about "\n") "\n"))))
              (when section (list (line 'gap "") (line 'section (propertize section 'face 'bold))))))))

(defun arcanechat-chat-profile-refresh ()
  "Load the profile again."
  (interactive)
  (let* ((account arcanechat--account) (chat arcanechat--chat)
         (full (and chat (arcanechat-call-sync "get_full_chat_by_id" account chat)))
         (type (alist-get 'chatType full))
         (ids (alist-get 'contactIds full))
         (id (or arcanechat--profile-contact
                 (and (equal type "Single") (not (alist-get 'isSelfTalk full))
                      (not (alist-get 'isDeviceChat full)) (car (remq 1 ids)))))
         (contact (and id (arcanechat-call-sync "get_contact" account id))))
    (setq arcanechat--info full arcanechat--profile-contact id)
    (if contact
        (let* ((images (arcanechat--list-images-p))
               (chats (arcanechat-call-sync "get_chatlist_entries" account :null :null id))
               (items (and chats (arcanechat-call-sync "get_chatlist_items_by_entries" account (vconcat chats)))))
          (setq tabulated-list-format (arcanechat--chatlist-format images)
                tabulated-list-entries
                (append (arcanechat--chat-profile-top
                         (alist-get 'displayName contact) (alist-get 'profileImage contact) (alist-get 'color contact)
                         (arcanechat--subtitle (or full '((chatType . "Single") (canSend . t))) contact)
                         (alist-get 'status contact) (if chats "Chats in common" "No chats in common")
                         (and full (arcanechat--title (cons (cons 'name (alist-get 'displayName contact)) full))))
                        (arcanechat--chatlist-entries nil (list (list (list account) chats items)) images))
                arcanechat--avatar (alist-get 'profileImage contact)))
      (if (member type '("Group" "OutBroadcast"))
          (let ((contacts (and ids (arcanechat-call-sync "get_contacts_by_ids" account (vconcat ids)))))
            (arcanechat--fill-contacts "Member" (mapcar (lambda (id) (arcanechat--lookup contacts id)) ids)))
        (setq tabulated-list-format [("" 0 nil)] tabulated-list-entries nil))
      (setq tabulated-list-entries
            (append (arcanechat--chat-profile-top
                     (alist-get 'name full) (alist-get 'profileImage full) (alist-get 'color full)
                     (arcanechat--subtitle full nil)
                     (and (arcanechat--described-p full) (arcanechat-call-sync "get_chat_description" account chat))
                     (pcase type ("Group" "Members") ("OutBroadcast" "Subscribers"))
                     (arcanechat--title full))
                    tabulated-list-entries)
            arcanechat--avatar (alist-get 'profileImage full)))
    (setq header-line-format nil)
    (arcanechat--print-keeping-place)))

(defun arcanechat-chat-profile-open ()
  "Open what is on this line: the chat image as a file, the chat with a
member, or a chat in common."
  (interactive)
  (let ((id (tabulated-list-get-id)))
    (cond ((equal id '(:top avatar))
           (funcall arcanechat-open-file-function (or arcanechat--avatar (user-error "No image to open"))))
          ((keywordp (car-safe id)))
          ((consp id) (arcanechat-open-chat (car id) (cdr id)))
          ((eql id 1) (user-error "That is you"))
          (id (arcanechat-open-chat arcanechat--account
                                   (arcanechat-call-sync "create_chat_by_contact_id" arcanechat--account id))))))

(defun arcanechat-chat-profile-remove ()
  "Remove the member on this line, or those in the region but me, from the
group or channel, after asking."
  (interactive)
  (let* ((ids (if (use-region-p)
                  (or (remq 1 (seq-filter #'integerp (arcanechat--region-ids)))
                      (user-error "No member in the region but you"))
                (let ((contact (tabulated-list-get-id)))
                  (unless (integerp contact) (user-error "No member here"))
                  (when (eql contact 1) (user-error "That is you; C-c C-q in the chat leaves it"))
                  (list contact))))
         (names (string-join (mapcar (lambda (id) (arcanechat--entry-column "Member" (cadr (assq id tabulated-list-entries))))
                                     ids)
                             ", ")))
    (when (y-or-n-p (format "Remove %s from this chat? " names))
      (deactivate-mark)
      (arcanechat--user-errors
        (dolist (id ids)
          (arcanechat-call-sync "remove_contact_from_chat" arcanechat--account arcanechat--chat id)))
      (message "Removed %s" names)
      (arcanechat-chat-profile-refresh))))

(defun arcanechat-chat-profile-invite-link ()
  "Show the invite QR code of the group or channel of this profile."
  (interactive)
  (arcanechat--chat-invite arcanechat--account
                          (or arcanechat--chat (user-error "Only groups and your own channels have an invite link"))))

(defun arcanechat-chat-profile-encryption-info ()
  "Show how the messages with the member on this line are encrypted, or
elsewhere those with the contact of the profile: its fingerprints and
relays, or in its group or channel, those of all members."
  (interactive)
  (cond ((integerp (tabulated-list-get-id)) (arcanechat-contacts-encryption-info))
        (arcanechat--profile-contact (arcanechat--show-encryption-info arcanechat--account arcanechat--profile-contact))
        (t (arcanechat--show-encryption-info arcanechat--account nil arcanechat--chat))))

(defun arcanechat--list-images-p ()
  "Whether the lists show small images in front of the names."
  (and arcanechat-list-avatars (arcanechat--svg-p)))

(defun arcanechat--contact-format (title images &optional last)
  "Return the columns of a list of contacts, the names under TITLE, then the
column LAST, Seen if nil.  With IMAGES, contact images go in front."
  (vconcat (when images '(("" 2 nil))) `((,title 30 nil) (,(or last "Seen") 0 nil))))

(defun arcanechat--contact-cells (contact images)
  "Return the columns showing CONTACT; with IMAGES, its image in front."
  (vconcat (when images
             (list (or (arcanechat--list-avatar `((avatarPath . ,(alist-get 'profileImage contact))
                                                 (name . ,(alist-get 'displayName contact))
                                                 (color . ,(alist-get 'color contact))))
                       "")))
           (arcanechat--contact-row contact)))

(defun arcanechat--column-index (title)
  "The position of the column TITLE in this list."
  (cl-position title tabulated-list-format :key #'car :test #'equal))

(defun arcanechat--entry-column (title &optional entry)
  "Return the text of the column TITLE on this line, or of ENTRY, without
properties."
  (substring-no-properties (aref (or entry (tabulated-list-get-entry)) (arcanechat--column-index title))))

(defun arcanechat--fill-contacts (title contacts &optional last last-of)
  "Make this list show CONTACTS, an image in front if lists show them, the
names under TITLE, then when they were seen, or the column LAST with what
LAST-OF says for a contact.  Each line's id is the contact's."
  (let ((images (arcanechat--list-images-p)))
    (setq tabulated-list-format (arcanechat--contact-format title images last)
          tabulated-list-entries
          (mapcar (lambda (c)
                    (let ((cells (arcanechat--contact-cells c images)))
                      (when last-of (aset cells (1- (length cells)) (or (funcall last-of c) "")))
                      (list (alist-get 'id c) cells)))
                  contacts))
    (tabulated-list-init-header)))

(defun arcanechat--contact-row (contact)
  "Return the name and status columns showing CONTACT."
  (let ((name (or (alist-get 'displayName contact) "?"))
        (color (alist-get 'color contact)))
    (vector (if color (propertize name 'face `(:foreground ,color :weight bold)) name)
            (propertize (or (arcanechat--subtitle '((chatType . "Single") (canSend . t)) contact) "")
                        'face 'shadow))))

;;;; The media of a chat

(defcustom arcanechat-thumbnail-size 120
  "The side of the square thumbnails of the images of a chat, in pixels."
  :type 'natnum)

(defvar arcanechat-media-mode-map (make-sparse-keymap) "Keymap of `arcanechat-media-mode'.")

(let ((map arcanechat-media-mode-map))
  (define-key map (kbd "RET") #'arcanechat-media-open)
  (define-key map (kbd "C-c C-x") #'arcanechat-open-attachment-externally)
  (define-key map (kbd "j") #'arcanechat-media-goto-message)
  (define-key map (kbd "C-c C-j") #'arcanechat-media-goto-message)
  (define-key map (kbd "n") #'arcanechat-media-next)
  (define-key map (kbd "p") #'arcanechat-media-previous)
  (define-key map (kbd "C-c C-s") #'arcanechat-save-attachment)
  (define-key map (kbd "s") #'arcanechat-save-attachment)
  (define-key map (kbd "C-c C-k") #'arcanechat-media-delete)
  (define-key map (kbd "d") #'arcanechat-media-delete)
  (define-key map (kbd "C-c M-W") #'arcanechat-media-copy-image)
  (define-key map (kbd "w") #'arcanechat-media-copy-image))

(define-derived-mode arcanechat-media-mode special-mode "ArcaneChat media"
  "The images, stickers, videos, audio, apps or files of a chat.
RET opens one, an app it runs; \\<arcanechat-media-mode-map>\\[arcanechat-open-attachment-externally] opens it in its application,
j goes to its message in the chat.  s saves the file at point, or those
in the region, d deletes them.
\\{arcanechat-media-mode-map}"
  (setq-local nobreak-char-display nil)
  ;; the region shows on the files themselves, not as a band across the lines
  (setq-local face-remapping-alist (cons '(region . arcanechat-media-no-region) face-remapping-alist))
  (add-hook 'post-command-hook #'arcanechat--media-highlight nil t))

(defconst arcanechat--media-kinds
  '((?i "images" "Image" "Gif") (?s "stickers" "Sticker") (?v "videos" "Video") (?a "audio" "Audio" "Voice")
    (?x "apps" "Webxdc") (?f "files" "File"))
  "The kinds of media, each a key, its name and up to three view types.")

(defun arcanechat-media (&optional kind)
  "Show the images, stickers, videos, audio, apps or files of this chat.
KIND, one of `arcanechat--media-kinds', is asked with one key.
Images and stickers are square thumbnails, apps their cards, the others
the name, size and time of each file."
  (interactive)
  (arcanechat--media arcanechat--account arcanechat--chat (alist-get 'name arcanechat--info) kind))

(defun arcanechat-list-media (&optional kind)
  "Show the images, stickers, videos, audio, apps or files of all chats of
the profile on this line, KIND asked with one key, as `arcanechat-media'
does for a chat."
  (interactive)
  (let ((account (arcanechat--list-profile-at-point)))
    (arcanechat--media account nil
                      (arcanechat--profile-name account)
                      kind)))

(defvar-local arcanechat--media-shown nil
  "The kind and the messages of this media list, as (KIND . MSGS).")

(defvar-local arcanechat--media-apps nil
  "The name, summary and icon of each app of this media list, by message id.")

(defvar-local arcanechat--media-width nil "The width this media list was drawn for.")

(defvar-local arcanechat--media-thumb-at nil
  "Where each thumbnail of this media list wanted is, by its file: positions.")

(defvar-local arcanechat--media-thumbs nil
  "The process making the thumbnails of this media list.")

(defvar-local arcanechat--media-thumbs-sent nil
  "The files whose thumbnails the process was asked for and has not made yet.")

(defvar-local arcanechat--media-redraw nil "The timer that draws this media list anew.")

(defconst arcanechat--media-first 300
  "How many of the newest media a list shows before core has the others ready.")

(defun arcanechat--media (account chat title kind)
  "Show the media of KIND of CHAT of ACCOUNT, or of all its chats for nil.
TITLE names the buffer."
  (let* ((kind (or kind (assq (car (read-multiple-choice
                                     "Show"
                                     (append (mapcar (lambda (k) (list (car k) (cadr k))) arcanechat--media-kinds)
                                             '((?c "cancel")))))
                              arcanechat--media-kinds)
                   (user-error "Cancelled")))
         (types (cddr kind))
         (ids (arcanechat-call-sync "get_chat_media" account (or chat :null) (car types)
                                   (or (nth 1 types) :null) (or (nth 2 types) :null)))
         ;; core gives them oldest first; the newest come first here, and
         ;; the first of them are shown before core has the others ready
         (newest (reverse ids))
         (first (seq-take newest arcanechat--media-first))
         (rest (nthcdr arcanechat--media-first newest))
         (msgs (and ids (arcanechat-call-sync "get_messages" account (vconcat first))))
         (buf (get-buffer-create (format "*ac %s: %s*" (cadr kind) title))))
    (unless ids (user-error "No %s in %s" (cadr kind) (if chat "this chat" title)))
    (with-current-buffer buf
      (when (processp arcanechat--media-thumbs) (delete-process arcanechat--media-thumbs))
      (arcanechat-media-mode)
      (setq arcanechat--account account arcanechat--chat chat
            arcanechat--media-shown
            (cons kind (delq nil (mapcar (lambda (id) (arcanechat--lookup msgs id)) first)))
            arcanechat--media-apps (make-hash-table))
      (add-hook 'window-size-change-functions #'arcanechat--media-resized nil t))
    (pop-to-buffer buf)
    (arcanechat--media-draw buf (get-buffer-window buf))
    (when rest
      (arcanechat-call "get_messages" (list account (vconcat rest))
                      (lambda (more)
                        (when (buffer-live-p buf)
                          (with-current-buffer buf
                            (nconc arcanechat--media-shown
                                   (delq nil (mapcar (lambda (id) (arcanechat--lookup more id)) rest))))
                          (arcanechat--media-draw buf (get-buffer-window buf))))))
    buf))

(defun arcanechat--media-resized (window)
  "Draw the media list in WINDOW anew when the window got wider or narrower:
the thumbnails on a line and the cards of the apps fit it."
  (let ((buf (window-buffer window)))
    (unless (or (eql (window-body-width window) (buffer-local-value 'arcanechat--media-width buf))
                (buffer-local-value 'arcanechat--media-redraw buf))
      ;; after redisplay, which runs this: a buffer changed in the middle
      ;; of it can stay on the screen as it was
      (with-current-buffer buf
        (setq arcanechat--media-redraw
              (run-at-time 0 nil (lambda ()
                                   (when (buffer-live-p buf)
                                     (with-current-buffer buf (setq arcanechat--media-redraw nil))
                                     (when (window-live-p window)
                                       (arcanechat--media-draw buf window))))))))))

(defun arcanechat--media-at (pos)
  "The file at POS or the first after it, or nil."
  (or (get-text-property pos 'arcanechat-msg)
      (when-let* ((match (save-excursion (goto-char pos) (text-property-search-forward 'arcanechat-msg))))
        (prop-match-value match))))

(defun arcanechat--media-find (id)
  "Where the file ID starts, or nil."
  (save-excursion
    (goto-char (point-min))
    (when-let* ((match (text-property-search-forward 'arcanechat-msg id t)))
      (prop-match-beginning match))))

(defun arcanechat--media-draw (buf window)
  "Draw the media list BUF for the width of WINDOW.  Each window on it stays
on its files: the one at its top, under its heading if it is the first of
it, and the one point is on."
  (with-current-buffer buf
    (let* ((inhibit-read-only t)
           ;; thousands of images make much garbage at once
           (gc-cons-threshold (max gc-cons-threshold (* 64 1024 1024)))
           (kind (car arcanechat--media-shown))
           (msgs (cdr arcanechat--media-shown))
           (here (get-text-property (point) 'arcanechat-msg))
           (all (get-buffer-window-list buf nil t))
           (windows
            (mapcar (lambda (w)
                      ;; a window just split off has no start of its own yet:
                      ;; the start of the one it came from, on the same point
                      (let ((start (if (> (window-start w) (point-min)) (window-start w)
                                     (apply #'max (point-min)
                                            (mapcar #'window-start
                                                    (seq-filter (lambda (v) (eql (window-point v) (window-point w)))
                                                                all))))))
                        (list w (arcanechat--media-at start) (get-text-property (window-point w) 'arcanechat-msg))))
                    all))
           (width (if window (window-body-width window) 80)))
      (setq arcanechat--media-width width
            arcanechat--media-thumb-at (list nil))
      (erase-buffer)
      ;; under a heading for when they were sent: Today, ..., August, 2026
      (dolist (group (seq-group-by (lambda (msg) (arcanechat--media-period (alist-get 'timestamp msg))) msgs))
        (insert (propertize (concat (car group) "\n") 'face 'arcanechat-media-period))
        (pcase (car kind)
          ((or ?i ?s) (with-selected-window (or window (selected-window)) (arcanechat--insert-thumbnails (cdr group))))
          (?x (dolist (msg (cdr group))
                ;; the time at the right edge, the card cut to fit before it
                (let ((time (arcanechat--time (alist-get 'timestamp msg))))
                  (insert (arcanechat--media-item
                           msg (arcanechat--media-app-card arcanechat--account msg (- width (string-width time) 3))
                           (propertize " " 'display `(space :align-to (- right ,(1+ (string-width time))))))
                          "\n"))))
          (_ (dolist (msg (cdr group))
               (insert (arcanechat--media-item msg (arcanechat--media-file-line msg)) "\n")))))
      (goto-char (point-min))
      ;; on the file it was on, or the first, not its heading
      (when-let* ((match (if here (text-property-search-forward 'arcanechat-msg here t)
                           (text-property-search-forward 'arcanechat-msg))))
        (goto-char (prop-match-beginning match)))
      (dolist (w windows)
        (let ((top (and (cadr w) (arcanechat--media-find (cadr w))))
              (on (and (nth 2 w) (arcanechat--media-find (nth 2 w)))))
          (set-window-start (car w)
                            (if (not top) (point-min)
                              (save-excursion
                                (goto-char top)
                                (forward-line 0)
                                ;; the heading over the first of its files
                                (when (and (not (bobp))
                                           (eq (get-text-property (1- (point)) 'face) 'arcanechat-media-period))
                                  (forward-line -1))
                                (point))))
          (set-window-point (car w) (or on (point)))))
      (arcanechat--media-highlight)
      (arcanechat--make-thumbs buf))))

(defun arcanechat--media-props (msg)
  "Return the text properties that make the commands on files work on MSG."
  `(arcanechat-msg ,(alist-get 'id msg) arcanechat-media-chat ,(alist-get 'chatId msg)
                  arcanechat-file ,(alist-get 'file msg)
                  arcanechat-file-name ,(alist-get 'fileName msg)
                  arcanechat-external ,(arcanechat--external-p msg)
                  arcanechat-app ,(equal (alist-get 'viewType msg) "Webxdc")))

(defun arcanechat--external-p (msg)
  "Whether the file of MSG opens in its application: video and audio do,
which Emacs cannot play."
  (and (member (alist-get 'viewType msg) '("Video" "Audio" "Voice")) t))

(defface arcanechat-media-focus '((t :background "#1e90ff"))
  "The frame around the image or card at point in a media list; its background.")

(defface arcanechat-media-current '((t :inherit highlight :extend t))
  "The line of the file at point in a media list.")

(defface arcanechat-media-no-region '((t))
  "Nothing: what the region looks like in a media list, which marks the files.")

(defface arcanechat-media-selected
  '((((background dark)) :background "#2d5a9a" :extend t) (t :background "#a9c8f0" :extend t))
  "The files in the region of a media list; its background tints images.")

(defun arcanechat--media-mark-image (image focus selected)
  "Return IMAGE, an SVG image, tinted if SELECTED and framed if FOCUS."
  (let* ((data (plist-get (cdr image) :data))
         (num (lambda (attr) (and (string-match (concat attr "=\"\\([0-9.]+\\)") data)
                                  (string-to-number (match-string 1 data)))))
         (w (funcall num "width")) (h (funcall num "height"))
         (color (lambda (face fallback) (let ((c (face-background face nil t)))
                                          (if (and c (not (equal c "unspecified-bg"))) c fallback))))
         (marks (concat
                 (when selected
                   (format (concat "<rect x=\"0\" y=\"0\" width=\"%s\" height=\"%s\" fill=\"%s\" opacity=\"0.5\"/>"
                                   "<rect x=\"1\" y=\"1\" width=\"%s\" height=\"%s\" fill=\"none\" stroke=\"%s\" stroke-width=\"2\"/>")
                           w h (funcall color 'arcanechat-media-selected "#a9c8f0")
                           (- w 2) (- h 2) (funcall color 'arcanechat-media-focus "#1e90ff")))
                 ;; a thick frame with a white line inside, seen on dark and light images
                 (when focus
                   (format (concat "<rect x=\"2\" y=\"2\" width=\"%s\" height=\"%s\" fill=\"none\" stroke=\"%s\" stroke-width=\"4\"/>"
                                   "<rect x=\"4.5\" y=\"4.5\" width=\"%s\" height=\"%s\" fill=\"none\" stroke=\"white\" stroke-width=\"1\"/>")
                           (- w 4) (- h 4) (funcall color 'arcanechat-media-focus "#1e90ff") (- w 9) (- h 9))))))
    (if (not (and w h (string-match "</svg>[[:space:]]*\\'" data))) image
      (cons 'image (plist-put (copy-sequence (cdr image)) :data
                              (concat (substring data 0 (match-beginning 0)) marks "</svg>"))))))

(defun arcanechat--media-highlight ()
  "Show which file is at point and which are in the region: thumbnails
framed and tinted, the lines of the others highlighted."
  (remove-overlays (point-min) (point-max) 'arcanechat-media-mark t)
  (let ((here (or (get-text-property (point) 'arcanechat-msg)
                  (and (> (point) (point-min)) (get-text-property (1- (point)) 'arcanechat-msg))))
        (region (and (use-region-p) (cons (region-beginning) (region-end))))
        match)
    (save-excursion
      (goto-char (point-min))
      (while (setq match (text-property-search-forward 'arcanechat-msg nil (lambda (_ v) v)))
        (let* ((beg (prop-match-beginning match)) (end (prop-match-end match))
               (focus (eql (prop-match-value match) here))
               (selected (and region (< beg (cdr region)) (> end (car region))))
               ;; only thumbnails are framed; a card is a line, as a file is
               (image (and (memq (car (car arcanechat--media-shown)) '(?i ?s)) (get-text-property beg 'display))))
          (when (or focus selected)
            ;; a line to its end, across the window
            (let ((ov (make-overlay beg (if (and (not (eq (car-safe image) 'image)) (eql (char-after end) ?\n))
                                            (1+ end) end))))
              (overlay-put ov 'arcanechat-media-mark t)
              (overlay-put ov 'priority 100)
              (if (eq (car-safe image) 'image)
                  (overlay-put ov 'display (arcanechat--media-mark-image image focus selected))
                (overlay-put ov 'face (if selected 'arcanechat-media-selected 'arcanechat-media-current))))))))))

(defun arcanechat-media-delete (everyone)
  "Delete the message of the file at point, or of those in the region.
With prefix argument EVERYONE, delete them for all members."
  (interactive "P")
  (when-let* ((ids (arcanechat--delete-messages everyone)))
    (setcdr arcanechat--media-shown
            (seq-remove (lambda (msg) (memql (alist-get 'id msg) ids)) (cdr arcanechat--media-shown)))
    (arcanechat--media-draw (current-buffer) (get-buffer-window (current-buffer)))))

(defface arcanechat-media-period '((t :inherit header-line :weight bold :extend t))
  "The headings of the media lists, like Today or August, 2026, across the line.")

(defun arcanechat--media-period (timestamp &optional now)
  "Return the heading for media sent at TIMESTAMP, as of NOW or the current time:
Today, Yesterday, Last week, This month, Last month, then the month, like
August, 2026."
  (let* ((now (or now (current-time)))
         (days (- (time-to-days now) (time-to-days timestamp)))
         (months (lambda (time) (let ((d (decode-time time))) (+ (* 12 (decoded-time-year d))
                                                                  (decoded-time-month d)))))
         (back (- (funcall months now) (funcall months timestamp))))
    (cond ((<= days 0) "Today")
          ((= days 1) "Yesterday")
          ((<= days 7) "Last week")
          ((= back 0) "This month")
          ((= back 1) "Last month")
          (t (let ((system-time-locale "C")) (format-time-string "%B, %Y" timestamp))))))

(defun arcanechat--media-item (msg text &optional space)
  "Return the line of MSG in a media list: TEXT, then the time it was sent.
SPACE goes between them, two spaces if nil."
  (let ((line (concat text (or space "  ") (propertize (arcanechat--time (alist-get 'timestamp msg)) 'face 'arcanechat-time))))
    (add-text-properties 0 (length line) (arcanechat--media-props msg) line)
    line))

(defun arcanechat--media-file-line (msg)
  ;; cut and padded to the same width, for the sizes and dates to line up
  (format "%s %6s" (truncate-string-to-width (or (alist-get 'fileName msg) "file") 40 nil ?\s "…")
          (file-size-human-readable (or (alist-get 'fileBytes msg) 0))))

(defun arcanechat--media-app-card (account msg columns)
  "Return the card of the app MSG of ACCOUNT, as the chat shows it, its name
and summary cut to fit COLUMNS."
  (let ((id (alist-get 'id msg)))
    (apply #'arcanechat--app-card
           (append (or (gethash id arcanechat--media-apps)
                       (puthash id (arcanechat--app-info account id (alist-get 'fileName msg)) arcanechat--media-apps))
                   (list columns)))))

(defcustom arcanechat-thumbnails t
  "Whether the thumbnails of the media lists are made once and kept.
They are small square files in the directory thumbnails next to the
profiles, made by the Python of `arcanechat-webxdc-python', which reads a
photo at a fraction of its size.  Without them, or without that Python,
every thumbnail on the screen is drawn from the whole photo."
  :type 'boolean)

(defun arcanechat--thumb-file (file)
  "Where the thumbnail of the image FILE is kept, or nil without them."
  (when (and arcanechat-thumbnails arcanechat-config-dir)
    (expand-file-name (format "%s-%d" (md5 file) arcanechat-thumbnail-size)
                      (expand-file-name "thumbnails" arcanechat-config-dir))))

(defun arcanechat--thumb-image (file &optional side)
  "Return a square thumbnail drawing the image FILE, or a gray square for nil,
SIDE pixels wide, `arcanechat-thumbnail-size' if nil.
The SVG is written out as text, which makes thousands of them quickly."
  (let ((side (or side arcanechat-thumbnail-size)))
    (if (not file)
        (create-image (format "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"%d\" height=\"%d\"><rect x=\"0\" y=\"0\" width=\"%d\" height=\"%d\" fill=\"#808080\" fill-opacity=\"0.3\"/></svg>"
                              side side side side)
                      'svg t :ascent 'center :scale 1)
      ;; the middle of the image, cut to a square; the image is referred
      ;; to, not copied into the SVG, which stays small however big it is
      (create-image (format "<svg xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\" width=\"%d\" height=\"%d\"><image xlink:href=\"%s\" x=\"0\" y=\"0\" width=\"%d\" height=\"%d\" preserveAspectRatio=\"xMidYMid slice\"/></svg>"
                            side side (url-hexify-string (file-name-nondirectory file)) side side)
                    'svg t :ascent 'center :scale 1 :base-uri file))))

(defvar-local arcanechat--media-images nil
  "The thumbnail images of this media list, by file, kept for its redraws.")

(defun arcanechat--thumb-cached (file)
  "The thumbnail image of FILE, nil for a gray square, made once for this list;
drawn again, the same image is in Emacs's image cache already.  Each call
returns a copy of its own: two characters side by side with the same
object as their display show as one image."
  (unless arcanechat--media-images (setq arcanechat--media-images (make-hash-table :test #'equal)))
  (copy-sequence (or (gethash file arcanechat--media-images)
                     (puthash file (arcanechat--thumb-image file) arcanechat--media-images))))

(defun arcanechat--insert-thumbnails (msgs)
  "Insert the images MSGS as square thumbnails, as many on a line as fit.
A thumbnail not made yet is a gray square until it is."
  (let* ((side arcanechat-thumbnail-size)
         (images (arcanechat--images-p t))
         (per-line (max 1 (/ (window-body-width nil t) side)))
         (n 0))
    (if (not images)
        (dolist (msg msgs) (insert (arcanechat--media-item msg (arcanechat--media-file-line msg)) "\n"))
      (require 'svg)
      (dolist (msg msgs)
        (let* ((file (alist-get 'file msg))
               (thumb (arcanechat--thumb-file file))
               (ready (and thumb (file-exists-p thumb))))
          (when (and thumb (not ready))
            (push (point) (alist-get file (car arcanechat--media-thumb-at) nil nil #'equal)))
          (insert (apply #'propertize "#"
                         'display (arcanechat--thumb-cached (cond (ready thumb) (thumb nil) (t file)))
                         'help-echo (format "%s, %s" (or (alist-get 'fileName msg) "image")
                                            (arcanechat--time (alist-get 'timestamp msg)))
                         (arcanechat--media-props msg))
                  ;; side by side, with no space between them
                  (if (zerop (% (cl-incf n) per-line)) "\n" ""))))
      (unless (bolp) (insert "\n")))))

(defun arcanechat--make-thumbs (buf)
  "Have the thumbnails BUF waits for made, newest first, each shown when done.
Without a Python for them, the images themselves are drawn instead."
  (with-current-buffer buf
    (unless (and (processp arcanechat--media-thumbs) (process-live-p arcanechat--media-thumbs))
      (setq arcanechat--media-thumbs nil
            ;; what a helper gone was asked for, the next one is
            arcanechat--media-thumbs-sent (make-hash-table :test #'equal)))
    ;; those asked for already, before the list was drawn anew, come anyway
    (let ((wanted (seq-remove (lambda (w) (gethash (car w) arcanechat--media-thumbs-sent))
                              (reverse (car arcanechat--media-thumb-at))))
          (python nil))
      (when (and wanted (not arcanechat--media-thumbs))
        (if (not (setq python (ignore-errors (arcanechat--webxdc-python))))
            (dolist (w wanted) (arcanechat--thumb-done buf (car w) nil))
          (setq arcanechat--media-thumbs
                (make-process
                 :name "dc-thumbs" :connection-type 'pipe :coding 'utf-8-unix :noquery t
                 :command (append python (list (arcanechat--webxdc-helper-file) "-"
                                               (arcanechat--json-text `((mode . "thumbs")
                                                                 (side . ,arcanechat-thumbnail-size)))))
                 :stderr (get-buffer-create " *arcanechat-app-stderr*")
                 :filter (arcanechat--line-filter
                          (lambda (_proc line)
                            (let ((m (ignore-errors (json-parse-string line :object-type 'alist
                                                                       :false-object nil))))
                              (when (equal (alist-get 'op m) "thumb")
                                (arcanechat--thumb-done buf (alist-get 'src m)
                                                       (and (alist-get 'ok m) (alist-get 'dst m)))))))))
          (add-hook 'kill-buffer-hook (lambda () (when (processp arcanechat--media-thumbs)
                                                   (delete-process arcanechat--media-thumbs)))
                    nil t)))
      (when arcanechat--media-thumbs
        (dolist (w wanted)
          (puthash (car w) t arcanechat--media-thumbs-sent)
          (process-send-string arcanechat--media-thumbs
                               (concat (json-serialize `((src . ,(car w)) (dst . ,(arcanechat--thumb-file (car w)))))
                                       "\n")))))))

(defun arcanechat--thumb-done (buf file thumb)
  "Show THUMB, the thumbnail made of FILE, in the media list BUF; nil THUMB
means none could be made, and FILE itself is drawn."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (let ((inhibit-read-only t) marked)
        (remhash file arcanechat--media-thumbs-sent)
        (dolist (pos (alist-get file (car arcanechat--media-thumb-at) nil nil #'equal))
          (when (equal (get-text-property pos 'arcanechat-file) file)
            (put-text-property pos (1+ pos) 'display (arcanechat--thumb-cached (or thumb file)))
            (when (seq-some (lambda (o) (overlay-get o 'arcanechat-media-mark)) (overlays-at pos))
              (setq marked t))))
        (setf (alist-get file (car arcanechat--media-thumb-at) nil t #'equal) nil)
        (when marked (arcanechat--media-highlight))))))

(defun arcanechat-media-open ()
  "Open the file at point, a video or audio in its application, or run the app."
  (interactive)
  (cond ((get-text-property (point) 'arcanechat-app) (arcanechat-open-app))
        ((get-text-property (point) 'arcanechat-external) (arcanechat-open-attachment-externally))
        ((get-text-property (point) 'arcanechat-file)
         (funcall arcanechat-open-file-function (get-text-property (point) 'arcanechat-file)))
        (t (user-error "Nothing here"))))

(defun arcanechat-media-copy-image ()
  "Copy the image at point to the clipboard, as \\[arcanechat-copy-image] in a chat."
  (interactive)
  (let ((file (get-text-property (point) 'arcanechat-file)))
    (unless (and file (arcanechat--image-file-p file)) (user-error "No image here"))
    (arcanechat--copy-image file)))

(defun arcanechat-media-goto-message ()
  "Go to the message of the file at point in its chat."
  (interactive)
  (let ((id (or (get-text-property (point) 'arcanechat-msg) (user-error "Nothing here")))
        (account arcanechat--account)
        ;; from the media of all chats, the chat of the message
        (chat (or (get-text-property (point) 'arcanechat-media-chat) arcanechat--chat)))
    (with-current-buffer (arcanechat-open-chat account chat)
      (arcanechat--goto-message id))))

(defun arcanechat-media-next ()
  "Go to the next file."
  (interactive)
  (let* ((here (get-text-property (point) 'arcanechat-msg))
         (match (text-property-search-forward 'arcanechat-msg nil (lambda (_ v) (and v (not (eql v here)))))))
    (when match (goto-char (prop-match-beginning match)))))

(defun arcanechat-media-previous ()
  "Go to the previous file."
  (interactive)
  (let ((match (text-property-search-backward 'arcanechat-msg)))
    (when match (goto-char (prop-match-beginning match)))))

;;;; Who reacted

(defvar arcanechat-reactions-mode-map (make-sparse-keymap) "Keymap of `arcanechat-reactions-mode'.")

(let ((map arcanechat-reactions-mode-map))
  (set-keymap-parent map tabulated-list-mode-map)
  (define-key map (kbd "E") #'arcanechat-contacts-encryption-info)
  (define-key map (kbd "RET") #'arcanechat-reactions-open))

(define-derived-mode arcanechat-reactions-mode tabulated-list-mode "ArcaneChat reactions"
  "Who reacted to a message, with what; RET opens the chat with one.
\\{arcanechat-reactions-mode-map}"
  (setq tabulated-list-padding 1))

(defun arcanechat-reactions ()
  "Show who reacted to the message at point, and with what.
Core keeps no time for a reaction, so the list does not say when."
  (interactive)
  (let* ((account arcanechat--account)
         (reactions (or (arcanechat-call-sync "get_message_reactions" account (arcanechat--msg-at-point))
                        (user-error "No reactions to this message")))
         (by-contact (mapcar (lambda (entry) (cons (string-to-number (symbol-name (car entry))) (cadr entry)))
                             (alist-get 'reactionsByContact reactions)))
         (order (mapcar (lambda (r) (alist-get 'emoji r)) (alist-get 'reactions reactions)))
         (contacts (and by-contact (arcanechat-call-sync "get_contacts_by_ids" account
                                                        (vconcat (mapcar #'car by-contact)))))
         (buf (get-buffer-create "*ac reactions*")))
    (with-current-buffer buf
      (arcanechat-reactions-mode)
      (setq arcanechat--account account)
      (arcanechat--fill-contacts "Contact" (mapcar (lambda (entry) (arcanechat--lookup contacts (car entry))) by-contact)
                                "Reaction" (lambda (c) (alist-get (alist-get 'id c) by-contact)))
      ;; in the order of the reactions under the message, then by name
      (let ((rank (lambda (e) (or (cl-position (arcanechat--entry-column "Reaction" (cadr e)) order :test #'equal) 99)))
            (name (lambda (e) (downcase (arcanechat--entry-column "Contact" (cadr e))))))
        (setq tabulated-list-entries
              (sort tabulated-list-entries
                    (lambda (a b) (let ((ra (funcall rank a)) (rb (funcall rank b)))
                                    (or (< ra rb) (and (= ra rb) (string< (funcall name a) (funcall name b)))))))))
      (tabulated-list-print))
    (pop-to-buffer buf)
    buf))

(defun arcanechat-read-receipts ()
  "Show who read my message at point, and when, the first reader first."
  (interactive)
  (let* ((account arcanechat--account)
         (receipts (or (arcanechat-call-sync "get_message_read_receipts" account (arcanechat--msg-at-point))
                       (user-error "No one has read this message yet, or no one says so")))
         (receipts (sort (copy-sequence receipts)
                         (lambda (a b) (< (alist-get 'timestamp a) (alist-get 'timestamp b)))))
         (contacts (arcanechat-call-sync "get_contacts_by_ids" account
                                        (vconcat (mapcar (lambda (r) (alist-get 'contactId r)) receipts))))
         (images (arcanechat--list-images-p))
         (buf (get-buffer-create "*ac read by*")))
    (with-current-buffer buf
      ;; RET opens the chat with a reader, as with reactions
      (arcanechat-reactions-mode)
      (setq arcanechat--account account mode-name "ArcaneChat read by")
      (setq tabulated-list-format (vconcat (when images '(("" 2 nil))) '(("Contact" 30 nil) ("Read" 0 nil)))
            tabulated-list-entries
            (mapcar (lambda (r)
                      (let ((id (alist-get 'contactId r)))
                        (list id (vconcat (seq-take (arcanechat--contact-cells (arcanechat--lookup contacts id) images)
                                                    (if images 2 1))
                                          (list (format-time-string "%F %H:%M" (alist-get 'timestamp r)))))))
                    receipts))
      (tabulated-list-init-header)
      (tabulated-list-print))
    (pop-to-buffer buf)
    buf))

(defun arcanechat-reactions-open ()
  "Open the chat with the one who reacted, or read, on this line."
  (interactive)
  (let ((contact (or (tabulated-list-get-id) (user-error "No one here"))))
    (arcanechat-open-chat arcanechat--account (arcanechat-call-sync "create_chat_by_contact_id" arcanechat--account contact))))

;;;; Picking contacts to add

(defvar arcanechat-picker-mode-map (make-sparse-keymap) "Keymap of `arcanechat-picker-mode'.")

(let ((map arcanechat-picker-mode-map))
  (set-keymap-parent map tabulated-list-mode-map)
  (define-key map (kbd "E") #'arcanechat-contacts-encryption-info)
  (define-key map (kbd "m") #'arcanechat-picker-mark)
  (define-key map (kbd "u") #'arcanechat-picker-unmark)
  (define-key map (kbd "RET") #'arcanechat-picker-add)
  (define-key map (kbd "x") #'arcanechat-picker-add))

(define-derived-mode arcanechat-picker-mode tabulated-list-mode "ArcaneChat add"
  "Contacts to add to a chat.
m marks, u unmarks, RET adds the marked ones or the one at point.
\\{arcanechat-picker-mode-map}"
  (setq tabulated-list-padding 2))

(defvar-local arcanechat--picker-marked nil "The contact ids marked in the picker.")
(defvar-local arcanechat--picker-profile nil "The chat profile buffer the picker adds to.")

(defun arcanechat-chat-profile-add ()
  "Pick contacts to add to this group or channel, several at once with m."
  (interactive)
  (let* ((account arcanechat--account) (chat arcanechat--chat)
         (profile (and (derived-mode-p 'arcanechat-chat-profile-mode) (current-buffer)))
         (full (arcanechat-call-sync "get_full_chat_by_id" account chat))
         (members (alist-get 'contactIds full))
         (name (alist-get 'name full)))
    (unless (member (alist-get 'chatType full) '("Group" "OutBroadcast"))
      (user-error "Only groups and your own channels take members"))
    (let ((candidates (seq-remove (lambda (c) (memql (alist-get 'id c) members))
                                  (arcanechat-call-sync "get_contacts" account 0 :null))))
      (unless candidates (user-error "All your contacts are in this chat already"))
      (let ((buf (get-buffer-create (format "*ac add to: %s*" name))))
        (with-current-buffer buf
          (arcanechat-picker-mode)
          (setq arcanechat--account account arcanechat--chat chat arcanechat--picker-profile profile)
          (arcanechat--fill-contacts "Contact" candidates)
          (tabulated-list-print))
        (pop-to-buffer buf)
        (message "m marks, u unmarks, RET adds")
        buf))))

(defun arcanechat-picker-mark ()
  "Mark the contact on this line to be added, and go to the next."
  (interactive)
  (when-let* ((id (tabulated-list-get-id)))
    (cl-pushnew id arcanechat--picker-marked)
    (tabulated-list-put-tag "*" t)))

(defun arcanechat-picker-unmark ()
  "Unmark the contact on this line, and go to the next."
  (interactive)
  (when-let* ((id (tabulated-list-get-id)))
    (setq arcanechat--picker-marked (delete id arcanechat--picker-marked))
    (tabulated-list-put-tag " " t)))

(defun arcanechat-picker-add ()
  "Add the marked contacts to the chat, or the one at point when none is marked."
  (interactive)
  (let* ((ids (or (reverse arcanechat--picker-marked)
                  (list (or (tabulated-list-get-id) (user-error "No contact here")))))
         (names (mapcar (lambda (id) (arcanechat--entry-column "Contact" (cadr (assq id tabulated-list-entries))))
                        ids))
         (account arcanechat--account) (chat arcanechat--chat) (profile arcanechat--picker-profile)
         failed)
    (dolist (id ids)
      (condition-case err
          (arcanechat-call-sync "add_contact_to_chat" account chat id)
        (error (push (error-message-string err) failed))))
    (quit-window t)
    (when (buffer-live-p profile)
      (with-current-buffer profile (arcanechat-chat-profile-refresh)))
    (if failed
        (message "Not all added: %s" (string-join failed "; "))
      (message "Added %s" (string-join names ", ")))))

;;;###autoload
(defun arcanechat (&optional ask)
  "Start ArcaneChat and show the chat list.
With prefix argument ASK, ask for deltachat-rpc-server and the directory
of arcanechat.el first, offering the ones set, and use them for this
session only, as to open other profiles for a while; ArcaneChat running
on another directory is closed for it."
  (interactive "P")
  (when ask (arcanechat--ask-for-this-session))
  (arcanechat--maybe-network)
  (arcanechat-list))

(defvar arcanechat--apps)

(defun arcanechat--ask-for-this-session ()
  "Ask for the server program and the directory of arcanechat.el, for this session."
  (let* ((current (ignore-errors (arcanechat--server-program)))
         (program (expand-file-name
                   (read-file-name "deltachat-rpc-server: " (and current (file-name-directory current))
                                   current t (and current (file-name-nondirectory current)))))
         (old (and arcanechat-config-dir (file-name-as-directory (expand-file-name arcanechat-config-dir))))
         (dir (file-name-as-directory
               (expand-file-name
                (read-directory-name "Directory for ArcaneChat in Emacs: "
                                     (or old (file-name-as-directory (locate-user-emacs-file "arcanechat")))
                                     old)))))
    (unless (and (file-executable-p program) (not (file-directory-p program)) (arcanechat--runs-p program))
      (user-error "%s does not run as deltachat-rpc-server" program))
    (when (and (process-live-p arcanechat--process)
               (not (and (equal dir old) (equal program current))))
      (unless (yes-or-no-p (format "Close ArcaneChat on %s to open %s? " (abbreviate-file-name (or old "?"))
                                   (abbreviate-file-name dir)))
        (user-error "Cancelled"))
      (arcanechat--close-everything))
    ;; for this session: nothing is saved
    (setq arcanechat-rpc-server program
          arcanechat-config-dir dir)))

(defun arcanechat--close-everything ()
  "Stop the server and close what shows its profiles: chats, lists, apps."
  (arcanechat-quit)
  (maphash (lambda (_key proc) (when (processp proc) (delete-process proc))) arcanechat--apps)
  (clrhash arcanechat--apps)
  (dolist (buf (buffer-list))
    (when (string-prefix-p "arcanechat-" (symbol-name (buffer-local-value 'major-mode buf)))
      (kill-buffer buf)))
  (clrhash arcanechat--buffers)
  (clrhash arcanechat--account-infos)
  (setq arcanechat--accounts nil))

;;;; The keys of a buffer
;;
;; ? (C-c ? in a chat, where ? is typed) shows the keys of the buffer, as
;; magit does: each with the start of the documentation of its command.
;; The next key runs its command and closes them.

(defvar arcanechat--key-maps nil "The keymaps of the modes of arcanechat.el.")

(defun arcanechat--key-description (command)
  "The start of the documentation of COMMAND, as a short description."
  (let* ((doc (or (ignore-errors (documentation command)) ""))
         (line (car (split-string doc "\n")))
         (short (string-trim (car (split-string line "[,;.:(]"))))
         ;; where it acts goes without saying; NAME stands for a name
         (short (replace-regexp-in-string " on this line\\| at point\\| of this buffer" "" short))
         (short (let ((case-fold-search nil))
                  (replace-regexp-in-string "\\b[A-Z][A-Z]+\\b" #'downcase short t))))
    (if (string-empty-p short) (symbol-name command)
      (truncate-string-to-width (concat (downcase (substring short 0 1)) (substring short 1)) 42 nil nil "…"))))

(defun arcanechat--keys-of (map &optional prefix)
  "The keys of MAP after PREFIX that run a command, as (KEYS . COMMAND),
those of a parent map of arcanechat.el too, not of the modes it builds on."
  (let (keys)
    (map-keymap-internal
     (lambda (event binding)
       (let ((seq (vconcat prefix (vector event))))
         (cond ((and (symbolp event) (string-match-p "mouse\\|menu-bar\\|tool-bar\\|remap" (symbol-name event))))
               ((keymapp binding) (setq keys (append (arcanechat--keys-of binding seq) keys)))
               ((and (symbolp binding) (commandp binding)
                     (not (memq binding '(arcanechat-keys undefined ignore))))
                (push (cons seq binding) keys)))))
     map)
    (let ((parent (keymap-parent map)))
      (when (and parent (seq-some (lambda (sym) (eq (symbol-value sym) parent)) arcanechat--key-maps))
        (setq keys (append keys (arcanechat--keys-of parent prefix)))))
    keys))

(defun arcanechat-keys ()
  "Show the keys of this buffer, each with what it does; the next key runs
its command, \\[keyboard-quit] closes them."
  (interactive)
  (let* ((keys (cl-remove-duplicates (arcanechat--keys-of (current-local-map))
                                     :test (lambda (a b) (equal (car a) (car b))) :from-end t))
         ;; one entry for a command with several keys: "j, C-c C-j"
         (entries
          (let (by)
            (dolist (k keys)
              (let ((cell (assq (cdr k) by)))
                (if cell (setcdr cell (append (cdr cell) (list (car k))))
                  (push (list (cdr k) (car k)) by))))
            (mapcar (lambda (e)
                      (cons (mapconcat #'key-description
                                       (seq-sort-by #'length #'< (cdr e)) ", ")
                            (arcanechat--key-description (car e))))
                    (nreverse by))))
         (key-width (min 18 (apply #'max 1 (mapcar (lambda (e) (string-width (car e))) entries))))
         (width (+ key-width 2 (apply #'max 1 (mapcar (lambda (e) (string-width (cdr e))) entries)) 3))
         (columns (max 1 (/ (- (frame-width) 2) width)))
         (rows (ceiling (length entries) (float columns)))
         (buf (get-buffer-create "*ac keys*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        ;; placed by alignment, as the boxed keys are wider than their text
        (cl-flet ((to (column) (propertize " " 'display `(space :align-to ,column))))
          (dotimes (row rows)
            (dotimes (col columns)
              (when-let* ((e (nth (+ row (* col rows)) entries)))
                (insert (to (* col width))
                        (propertize (truncate-string-to-width (car e) key-width nil nil "…")
                                    'face 'help-key-binding)
                        (to (+ (* col width) key-width 2))
                        (cdr e))))
            (insert "\n")))
        (goto-char (point-min)))
      (setq buffer-read-only t mode-line-format nil cursor-type nil))
    (let ((window (display-buffer buf '((display-buffer-in-side-window) (side . bottom)
                                        (window-height . fit-window-to-buffer)))))
      ;; the next key goes to this buffer as always, and closes them
      (set-transient-map (make-sparse-keymap) nil
                         (lambda () (when (window-live-p window) (delete-window window))
                           (when (buffer-live-p buf) (kill-buffer buf)))))))

(defun arcanechat--bind-keys-key ()
  "Bind ? to `arcanechat-keys' in every mode of arcanechat.el; in chats, where
? is typed, \\<arcanechat-chat-mode-map>\\[arcanechat-keys]."
  (setq arcanechat--key-maps
        (let (maps)
          (mapatoms (lambda (sym) (when (and (boundp sym) (keymapp (symbol-value sym))
                                             (string-match-p "\\`arcanechat-.*-mode-map\\'" (symbol-name sym)))
                                    (push sym maps))))
          maps))
  (dolist (sym arcanechat--key-maps)
    (define-key (symbol-value sym) (kbd "C-c ?") #'arcanechat-keys)
    (unless (eq sym 'arcanechat-chat-mode-map)
      (define-key (symbol-value sym) (kbd "?") #'arcanechat-keys))))

(arcanechat--bind-keys-key)

;; q closes these buffers for good, not only their windows; the chat list
;; stays, as it holds the connection
(dolist (map (list arcanechat-text-mode-map arcanechat-pinned-mode-map arcanechat-found-mode-map
                   arcanechat-relays-mode-map arcanechat-proxies-mode-map arcanechat-config-mode-map
                   arcanechat-qr-mode-map arcanechat-app-store-mode-map arcanechat-contact-pick-mode-map
                   arcanechat-chat-profile-mode-map arcanechat-media-mode-map
                   arcanechat-reactions-mode-map arcanechat-picker-mode-map))
  (define-key map (kbd "q") #'arcanechat-close))

(provide 'arcanechat)
;;; arcanechat.el ends here
