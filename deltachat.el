;;; deltachat.el --- Delta Chat client on top of deltachat-rpc-server  -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))
;; Keywords: comm, chat

;;; Commentary:

;; Chat with Delta Chat from Emacs.  `deltachat' starts
;; deltachat-rpc-server as a subprocess on an accounts directory,
;; shows the chats of all its profiles in a list, and opens one
;; buffer per chat in which RET sends what is typed after the prompt.
;;
;; The profile is usually set up beforehand, for example by
;; `deltachat-import-backup' with a backup exported from another device,
;; `deltachat-add-second-device' with the QR code text of a phone,
;; or `deltachat-create-profile' for a fresh profile on a chatmail relay.
;;
;; deltachat-rpc-server is taken from the `exec-path', and the accounts
;; directory is asked for on the first start, unless they are set:
;;
;;   (setq deltachat-rpc-server "~/.local/bin/deltachat-rpc-server"
;;         deltachat-accounts-dir "~/.local/share/deltachat-emacs")
;;
;; An accounts directory can be open in one process only, so Emacs needs
;; one of its own, not the one Delta Chat Desktop uses.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'button)
(require 'tabulated-list)
(require 'text-property-search)
(require 'dom)
(declare-function svg-create "svg")
(declare-function svg-rectangle "svg")
(declare-function svg-embed "svg")
(declare-function svg-text "svg")
(declare-function svg-image "svg")

(defgroup deltachat nil
  "Delta Chat in Emacs."
  :group 'comm
  :prefix "deltachat-")

(defcustom deltachat-rpc-server nil
  "The deltachat-rpc-server program, a name on variable `exec-path' or a file name.
nil is deltachat-rpc-server on the `exec-path'."
  :type '(choice (const :tag "deltachat-rpc-server on the exec-path" nil) string))

(defcustom deltachat-accounts-dir nil
  "The accounts directory deltachat-rpc-server opens.
It holds the profiles, and only one process at a time can use it.
nil asks for it on the first start, and offers to save the answer."
  :type '(choice (const :tag "Ask" nil) directory))

(defcustom deltachat-history 50
  "How many messages a chat buffer shows when it opens."
  :type 'natnum)

(defcustom deltachat-prompt "> "
  "The prompt in front of the input in a chat buffer."
  :type 'string)

(defcustom deltachat-notify t
  "Whether arriving messages show a desktop notification.
They do when their chat is not on screen or Emacs has no focus, and
never for muted chats.  Without a notification service on D-Bus, the
message shows in the echo area instead."
  :type 'boolean)

(defcustom deltachat-notify-sound nil
  "The sound a notification asks for, an XDG sound name; nil for none."
  :type '(choice (const :tag "No sound" nil)
                 (const :tag "Default message sound" "message-new-instant")
                 (string :tag "XDG sound name")))

(defcustom deltachat-enter-sends t
  "Whether RET in the input sends it.
Otherwise RET starts a new line, and C-RET sends."
  :type 'boolean)

(defcustom deltachat-color-text t
  "Whether message text is drawn in the color of its sender.
Quotes then take the color of their author.  Names are always
in their contact color."
  :type 'boolean)

(defcustom deltachat-list-avatars t
  "Whether the chat list shows each chat's image, or its letter, in front of it.
Only in a graphical Emacs; the images are one line high."
  :type 'boolean)

(defcustom deltachat-show-images t
  "Whether images show inline, where Emacs can display them."
  :type 'boolean)

(defcustom deltachat-image-max-width 320
  "The largest width of an inline image, in pixels."
  :type 'natnum)

(defcustom deltachat-webxdc-python nil
  "The Python that runs apps (webxdc) in a window, a program and its arguments.
It needs PySide6, the Qt for Python with its web engine:
`pip install PySide6'.  nil takes python3 or python if it has PySide6,
else `uv run --with PySide6 python', which fetches PySide6 the first time."
  :type '(choice (const :tag "Find one" nil) (repeat string)))

(defcustom deltachat-image-max-height 250
  "The largest height of an inline image, in pixels."
  :type 'natnum)

(defcustom deltachat-open-file-function #'view-file-other-window
  "The function that opens an attachment, called with its file name.
The file lives in the profile's blob directory, so it is opened for viewing."
  :type 'function)

(defcustom deltachat-external-open-command
  (pcase system-type
    ('darwin "open")
    ((or 'windows-nt 'ms-dos 'cygwin) nil)
    (_ "xdg-open"))
  "The program that opens a file in the system's application for it.
nil uses the Windows shell's open action."
  :type '(choice string (const :tag "Windows shell" nil)))

(defcustom deltachat-timeout 60
  "Seconds to wait for an answer of deltachat-rpc-server."
  :type 'number)

(defvar deltachat-incoming-message-functions nil
  "Functions called with ACCOUNT, CHAT and MESSAGE when a message arrives.
MESSAGE is the alist core returns for `get_message'.")

(defface deltachat-time '((t :inherit shadow))
  "Face of the time in front of a message.")

(defface deltachat-self '((t :inherit font-lock-keyword-face :weight bold))
  "Face of a name that core sent no color for.")

(defface deltachat-info '((t :inherit shadow :slant italic))
  "Face of info messages, like a member joining.")

(defface deltachat-quote '((t :inherit font-lock-comment-face))
  "Face of a quoted message.")

(defface deltachat-failed '((t :inherit error))
  "Face of a message that could not be sent.")

(defface deltachat-prompt '((t :inherit minibuffer-prompt))
  "Face of the prompt.")

(defface deltachat-app-summary '((t :inherit shadow :height 0.85))
  "Face of the line under the name of an app in a chat, like \"3 votes\".")

(defface deltachat-draft
  '((((class color) (min-colors 88) (background light)) :background "grey93" :extend t)
    (((class color) (min-colors 88) (background dark)) :background "grey20" :extend t)
    (t :inherit secondary-selection :extend t))
  "Face of what waits above the prompt: the reply, the file, a contact request.")

(defface deltachat-separator '((t :inherit shadow :underline t :extend t))
  "Face of the line between the messages and what is being written.")

(defface deltachat-fresh '((t :inherit bold))
  "Face of chats with new messages in the chat list.")

(defface deltachat-header-detail '((t))
  "Face of the subtitle and the pinned message over a chat.
It has the color of the chat's name, so that it reads in a terminal too.")

(defface deltachat-marked '((t :inherit region))
  "Face of marked chats in the chat list.")

;;;; JSON-RPC over the pipes of deltachat-rpc-server
;;
;; One JSON object per line each way.  Callbacks run from the process
;; filter, so they never wait for another answer; events are handled
;; from a timer, where waiting is allowed.

(defvar deltachat--process nil)
(defvar deltachat--next-id 0)
(defvar deltachat--pending (make-hash-table))
(defvar deltachat--partial nil "Chunks of an unfinished line, newest first.")
(defvar deltachat--events nil)
(defvar deltachat--draining nil)
(defvar deltachat--core-version nil)
(defvar deltachat--quitting nil)
(defvar deltachat--activity nil
  "Chats with messages not seen yet, as ((ACCOUNT . CHAT) NAME . COUNT).")
(defvar deltachat--accounts)
(defvar deltachat--buffers)
(defvar deltachat--chat-names)
(defvar deltachat--generation)

(defun deltachat--log (format &rest args)
  "Append a line made from FORMAT and ARGS to the *deltachat-log* buffer."
  (with-current-buffer (get-buffer-create "*deltachat-log*")
    (goto-char (point-max))
    (insert (format-time-string "%T ") (apply #'format format args) "\n")))

(defun deltachat--parse (line)
  (json-parse-string line :object-type 'alist :array-type 'list
                     :null-object nil :false-object nil))

(defun deltachat--filter (_proc string)
  "Split the server's output STRING into lines and handle each."
  ;; a long answer comes in many chunks; only a chunk with a newline is joined
  (if (not (string-search "\n" string))
      (push string deltachat--partial)
    (let ((data (apply #'concat (nreverse (cons string deltachat--partial)))) (start 0) end)
      (while (setq end (string-search "\n" data start))
        (when (> end start)
          (deltachat--handle-line (substring data start end)))
        (setq start (1+ end)))
      (setq deltachat--partial (and (< start (length data)) (list (substring data start)))))))

(defun deltachat--handle-line (line)
  (let* ((reply (condition-case nil (deltachat--parse line)
                  (error (deltachat--log "unparsable: %s" line) nil)))
         (id (alist-get 'id reply))
         (callbacks (and id (gethash id deltachat--pending))))
    (when callbacks
      (remhash id deltachat--pending)
      (condition-case err
          (if-let* ((failure (alist-get 'error reply)))
              (funcall (cdr callbacks) failure)
            (funcall (car callbacks) (alist-get 'result reply)))
        (error (deltachat--log "callback of request %s failed: %S" id err))))))

(defun deltachat--report (failure)
  (message "Delta Chat: %s" (alist-get 'message failure)))

(defun deltachat-call (method params &optional callback errback)
  "Call METHOD with the list PARAMS, then CALLBACK with the result.
ERRBACK gets the error object.  JSON arrays in PARAMS are vectors,
null is :null and false is :false."
  (unless (process-live-p deltachat--process)
    (user-error "Delta Chat is not running, start it with M-x deltachat"))
  ;; nil would go out as {}, never what a caller means
  (when (memq nil params)
    (error "Delta Chat %s: nil in parameters %S" method params))
  (let ((id (cl-incf deltachat--next-id)))
    (puthash id (cons (or callback #'ignore) (or errback #'deltachat--report))
             deltachat--pending)
    (process-send-string
     deltachat--process
     (concat (json-serialize `((jsonrpc . "2.0") (id . ,id) (method . ,method)
                               (params . ,(vconcat params))))
             "\n"))
    id))

(defun deltachat--stderr-tail ()
  (if-let* ((buf (get-buffer " *deltachat-stderr*")))
      (with-current-buffer buf
        (string-trim (buffer-substring-no-properties
                      (save-excursion (goto-char (point-max)) (forward-line -3) (point))
                      (point-max))))
    ""))

(defun deltachat-call-sync (method &rest params)
  "Call METHOD with PARAMS and return its result, waiting for it.
Not for use in callbacks of `deltachat-call'."
  (let (done result failure)
    (deltachat-call method params
                    (lambda (r) (setq result r done t))
                    (lambda (e) (setq failure e done t)))
    (let ((deadline (+ (float-time) deltachat-timeout)))
      (while (and (not done) (process-live-p deltachat--process)
                  (< (float-time) deadline))
        (accept-process-output deltachat--process 0.05)))
    (cond (failure (error "Delta Chat %s: %s" method (alist-get 'message failure)))
          ((not (process-live-p deltachat--process))
           (error "Delta Chat %s: deltachat-rpc-server exited: %s"
                  method (deltachat--stderr-tail)))
          ((not done) (error "Delta Chat %s: no answer in %s seconds" method deltachat-timeout)))
    result))

(defun deltachat--call-k (method params k)
  "Call METHOD with PARAMS, then K with the result, or with nil after an error."
  (deltachat-call method params k (lambda (failure) (deltachat--report failure) (funcall k nil))))

(defun deltachat--gather (thunks done)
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

(defmacro deltachat--in (buf &rest body)
  "Run BODY in BUF if it is still live."
  (declare (indent 1))
  `(when (buffer-live-p ,buf) (with-current-buffer ,buf ,@body)))

(defun deltachat--lookup (map id)
  "Return the value of the numeric key ID in the JSON object MAP."
  (alist-get (intern (number-to-string id)) map))

(defun deltachat--sentinel (proc event)
  (deltachat--log "deltachat-rpc-server: %s" (string-trim event))
  ;; the end of a server is reported late at times, when a new one already
  ;; runs and has requests waiting; those are none of the old one's business
  (when (and (eq proc deltachat--process) (not (process-live-p proc)))
    (let ((failure `((message . ,(format "deltachat-rpc-server exited: %s"
                                         (deltachat--stderr-tail))))))
      ;; on a deliberate quit nobody waits for the requests still open
      (unless deltachat--quitting
        (maphash (lambda (_id callbacks) (ignore-errors (funcall (cdr callbacks) failure)))
                 deltachat--pending)))
    (clrhash deltachat--pending)
    (unless deltachat--quitting
      (message "Delta Chat stopped: %s" (deltachat--stderr-tail)))
    (force-mode-line-update t)))

;;;; Events

(defun deltachat--poll-events ()
  "Keep one get_next_event_batch request waiting for events."
  (when (process-live-p deltachat--process)
    (deltachat-call "get_next_event_batch" nil
                    (lambda (events)
                      (setq deltachat--events (append deltachat--events events))
                      (run-at-time 0 nil #'deltachat--drain-events)
                      (deltachat--poll-events))
                    (lambda (failure) (deltachat--log "events: %S" failure)))))

(defun deltachat--drain-events ()
  ;; waiting for an answer runs timers, so a second drain could start inside the first
  (unless deltachat--draining
    (let ((deltachat--draining t))
      (while deltachat--events
        (let ((event (pop deltachat--events)))
          (condition-case err
              (deltachat--handle-event (alist-get 'contextId event) (alist-get 'event event))
            (error (deltachat--log "event %S failed: %S" event err))))))))

(defvar deltachat--dirty (make-hash-table :test #'equal)
  "Chats whose buffer needs updating.
Maps (ACCOUNT . CHAT) to message ids, or to t for all of them.")
(defvar deltachat--dirty-info nil "Chats, as (ACCOUNT . CHAT), whose name or state changed.")
(defvar deltachat--arrived nil "Arrived messages as (ACCOUNT CHAT ID), newest first.")
(defvar deltachat--list-stale nil "Whether the chat list needs loading again.")
(defvar deltachat--flush-timer nil)

(defun deltachat--schedule ()
  "Fetch what the events made stale soon, once for a burst of events."
  (unless deltachat--flush-timer
    (setq deltachat--flush-timer (run-at-time 0.05 nil #'deltachat--flush))))

(defun deltachat--dirty-message (account chat id)
  "Note that message ID of CHAT changed; ID or CHAT 0 stands for all."
  (if (or (null chat) (zerop chat))
      (maphash (lambda (key _) (when (eql (car key) account) (puthash key t deltachat--dirty)))
               deltachat--buffers)
    (let* ((key (cons account chat)) (old (gethash key deltachat--dirty)))
      (when (and (gethash key deltachat--buffers) (not (eq old t)))
        (puthash key (if (or (null id) (zerop id)) t (cons id old)) deltachat--dirty)))))

(defun deltachat--handle-event (account event)
  "Note what EVENT of ACCOUNT changed, without waiting for the server."
  (let ((chat (alist-get 'chatId event)) (msg (alist-get 'msgId event)))
    (pcase (alist-get 'kind event)
      ("IncomingMsg"
       (push (list account chat msg) deltachat--arrived)
       ;; the line over the chat changes too: when the contact was seen, and
       ;; a new description, which core can store after its ChatModified
       (when (deltachat--chat-buffer account chat)
         (cl-pushnew (cons account chat) deltachat--dirty-info :test #'equal))
       (deltachat--dirty-message account chat msg)
       (setq deltachat--list-stale t)
       (deltachat--schedule))
      ((or "MsgsChanged" "MsgDelivered" "MsgFailed" "MsgRead" "ReactionsChanged"
           "IncomingReaction" "MsgDeleted")
       (deltachat--dirty-message account chat msg)
       (setq deltachat--list-stale t)
       (deltachat--schedule))
      ("WebxdcRealtimeData"
       (deltachat--app-send account msg `((op . "realtime") (data . ,(vconcat (alist-get 'data event))))))
      ("WebxdcStatusUpdate"
       (deltachat--app-send account msg '((op . "updates")))
       ;; the app's summary may have changed; the event does not say in which chat
       (maphash (lambda (key buf)
                  (when (and (eql (car key) account) (buffer-live-p buf)
                             (with-current-buffer buf (deltachat--message-region msg)))
                    (deltachat--dirty-message account (cdr key) msg)
                    (deltachat--schedule)))
                deltachat--buffers))
      ("ChatModified"
       (cl-pushnew (cons account chat) deltachat--dirty-info :test #'equal)
       (setq deltachat--list-stale t)
       (deltachat--schedule))
      ((or "ChatlistChanged" "ChatlistItemChanged" "MsgsNoticed" "ChatDeleted")
       (setq deltachat--list-stale t)
       (deltachat--schedule))
      ("ContactsChanged"
       (maphash (lambda (key _) (when (eql (car key) account)
                                  (cl-pushnew key deltachat--dirty-info :test #'equal)))
                deltachat--buffers)
       (deltachat--schedule))
      ("AccountsChanged"
       (setq deltachat--accounts nil deltachat--list-stale t)
       (deltachat--schedule))
      ("ConnectivityChanged" (force-mode-line-update t))
      ((or "Error" "ErrorSelfNotInGroup")
       (deltachat--log "error: %s" (alist-get 'msg event))
       (message "Delta Chat: %s" (alist-get 'msg event)))
      ("Warning" (deltachat--log "warning: %s" (alist-get 'msg event))))))

(defun deltachat--flush ()
  "Ask the server for what the events since the last flush made stale."
  (setq deltachat--flush-timer nil)
  (let ((dirty deltachat--dirty) (info deltachat--dirty-info)
        (arrived (reverse deltachat--arrived)))
    (setq deltachat--dirty (make-hash-table :test #'equal)
          deltachat--dirty-info nil deltachat--arrived nil)
    (when (process-live-p deltachat--process)
      (condition-case err
          (progn
            (maphash (lambda (key ids)
                       (when-let* ((buf (deltachat--chat-buffer (car key) (cdr key))))
                         (if (eq ids t)
                             (deltachat--render-async buf)
                           (deltachat--update-async buf (sort (delete-dups ids) #'<)))))
                     dirty)
            (dolist (key info)
              (when-let* ((buf (deltachat--chat-buffer (car key) (cdr key))))
                (deltachat--load-info-async buf)))
            (when arrived (deltachat--arrivals arrived))
            (when deltachat--list-stale (deltachat--refresh-list-async)))
        (error (deltachat--log "flush failed: %S" err))))))

;;;; Starting and stopping

(defun deltachat--maybe-network ()
  "Tell core the network may have changed, so it reconnects now instead of later."
  (when (process-live-p deltachat--process)
    (deltachat-call "maybe_network" nil)))

(defvar deltachat--last-tick nil "When `deltachat--tick' last ran.")
(defvar deltachat--tick-timer nil)

(defun deltachat--tick (&optional now)
  "Run every 30 seconds; when it runs much later, the machine slept, so reconnect.
NOW is the time to take as the present."
  (let ((now (or now (float-time))))
    (when (and deltachat--last-tick (> (- now deltachat--last-tick) 90))
      (deltachat--maybe-network))
    (setq deltachat--last-tick now)))

(defun deltachat--server-program ()
  (let* ((program (or deltachat-rpc-server "deltachat-rpc-server"))
         ;; a bare name is looked up on the exec-path, not in this directory
         (name (and (file-name-directory program) (expand-file-name program))))
    (or (and name (file-executable-p name) (not (file-directory-p name)) name)
        (and (not name) (executable-find program))
        (user-error "Cannot find %s, install it or set `deltachat-rpc-server'" program))))

(defun deltachat--accounts-dir ()
  "Return `deltachat-accounts-dir', asking for it when it is not set."
  (or deltachat-accounts-dir
      (let ((dir (expand-file-name
                  (read-directory-name "Accounts directory for Delta Chat (a new one, not Desktop's): "
                                       (file-name-as-directory (locate-user-emacs-file "deltachat"))))))
        (setq deltachat-accounts-dir dir)
        (when (y-or-n-p (format "Keep %s as `deltachat-accounts-dir' for next time? " dir))
          (customize-save-variable 'deltachat-accounts-dir dir))
        dir)))

(defun deltachat-start ()
  "Start deltachat-rpc-server on `deltachat-accounts-dir', unless it runs."
  (interactive)
  (unless (process-live-p deltachat--process)
    (let ((program (deltachat--server-program))
          (process-environment
           (cons (concat "DC_ACCOUNTS_PATH=" (expand-file-name (deltachat--accounts-dir)))
                 process-environment))
          (stderr (get-buffer-create " *deltachat-stderr*")))
      (with-current-buffer stderr (erase-buffer))
      (setq deltachat--partial nil deltachat--events nil deltachat--accounts nil)
      (clrhash deltachat--pending)
      (setq deltachat--process
            ;; the chat list holds the connection, so killing it or Emacs asks first
            (make-process :name "deltachat-rpc-server" :command (list program)
                          :buffer (deltachat--list-buffer)
                          :connection-type 'pipe :coding 'utf-8-unix
                          :stderr stderr :filter #'deltachat--filter
                          :sentinel #'deltachat--sentinel))
      (when-let* ((errproc (get-buffer-process stderr)))
        (set-process-query-on-exit-flag errproc nil))
      (let ((info (deltachat-call-sync "get_system_info")))
        (setq deltachat--core-version (alist-get 'deltachat_core_version info)))
      (deltachat-call-sync "start_io_for_all_accounts")
      (deltachat--poll-events)
      (setq deltachat--last-tick (float-time))
      (unless deltachat--tick-timer
        (setq deltachat--tick-timer (run-at-time 30 30 #'deltachat--tick)))
      (add-hook 'kill-emacs-hook #'deltachat-quit)
      (add-function :after after-focus-change-function #'deltachat--focus-changed)
      (unless (member '(:eval (deltachat--mode-line)) global-mode-string)
        (setq global-mode-string
              (append (or global-mode-string '("")) '((:eval (deltachat--mode-line))))))))
  deltachat--process)

(defun deltachat-quit ()
  "Stop deltachat-rpc-server, which closes the profiles cleanly."
  (interactive)
  (when (process-live-p deltachat--process)
    (maphash (lambda (_key buf) (when (buffer-live-p buf)
                                  (with-current-buffer buf (deltachat--save-draft))))
             deltachat--buffers)
    (setq deltachat--quitting t)
    (ignore-errors
      (let ((deltachat-timeout 5))
        (deltachat-call-sync "stop_io_for_all_accounts")))
    (ignore-errors (process-send-eof deltachat--process))
    (let ((deadline (+ (float-time) 5)))
      (while (and (process-live-p deltachat--process) (< (float-time) deadline))
        (accept-process-output deltachat--process 0.05)))
    (when (process-live-p deltachat--process)
      (delete-process deltachat--process))
    (when deltachat--flush-timer (cancel-timer deltachat--flush-timer))
    (when deltachat--tick-timer (cancel-timer deltachat--tick-timer))
    (setq deltachat--tick-timer nil)
    (setq deltachat--quitting nil deltachat--flush-timer nil deltachat--activity nil
          deltachat--arrived nil deltachat--dirty-info nil deltachat--list-stale nil)
    (clrhash deltachat--dirty)
    (clrhash deltachat--chat-names)
    (force-mode-line-update t)))

;;;; Profiles

(defvar deltachat--accounts nil
  "The configured profiles as a list of (ID . NAME), nil until loaded.")

(defun deltachat--accounts ()
  (or deltachat--accounts
      (setq deltachat--accounts
            (cl-loop for id in (deltachat-call-sync "get_all_account_ids")
                     for info = (deltachat-call-sync "get_account_info" id)
                     when (equal (alist-get 'kind info) "Configured")
                     collect (cons id (deltachat--account-name id info))))))

(defvar deltachat--account-infos (make-hash-table)
  "The account info of each profile, for its color and image.")

(defvar deltachat--muted-profiles (make-hash-table)
  "The profiles whose \"is_muted\" config was last seen set.")

(defun deltachat--account-name (id info)
  (puthash id info deltachat--account-infos)
  (or (alist-get 'displayName info) (format "profile %d" id)))

(defun deltachat--with-accounts (fn)
  "Call FN with the configured profiles, loading them without waiting."
  (if deltachat--accounts
      (funcall fn deltachat--accounts)
    (deltachat--call-k
     "get_all_account_ids" nil
     (lambda (ids)
       (deltachat--gather
        (mapcar (lambda (id) (lambda (k) (deltachat--call-k "get_account_info" (list id) k))) ids)
        (lambda (infos)
          (setq deltachat--accounts
                (cl-loop for id in ids for info in infos
                         when (equal (alist-get 'kind info) "Configured")
                         collect (cons id (deltachat--account-name id info))))
          (funcall fn deltachat--accounts)))))))

(defvar-local deltachat--account nil)

(defun deltachat--context-account ()
  "Return the profile of the line in the chat list, or of this buffer, or nil."
  (if (derived-mode-p 'deltachat-list-mode)
      (let ((id (tabulated-list-get-id)))
        (if (keywordp (car-safe id)) (cadr id) (car-safe id)))
    deltachat--account))

(defun deltachat--read-account (&optional prompt)
  "Return the id of a profile, asking with PROMPT when there are several.
An empty answer takes the profile of the line in the chat list,
or of this buffer."
  (let* ((accounts (deltachat--accounts))
         (choices (mapcar (lambda (a) (format "%d %s" (car a) (cdr a))) accounts))
         (here (assq (deltachat--context-account) accounts))
         (default (and here (format "%d %s" (car here) (cdr here)))))
    (cond ((null accounts) (user-error "No profile in %s yet" (deltachat--accounts-dir)))
          ((null (cdr accounts)) (caar accounts))
          (t (string-to-number
              (completing-read (format-prompt (or prompt "Profile") (and here (cdr here)))
                               choices nil t nil nil default))))))

(defun deltachat--new-account (setup)
  "Add a profile, call SETUP with its id, start it and return the id.
A profile whose setup fails is removed again."
  (deltachat-start)
  (let ((account (deltachat-call-sync "add_account")))
    (condition-case err
        (let ((deltachat-timeout (max deltachat-timeout 600)))
          (funcall setup account))
      (error (ignore-errors (deltachat-call-sync "remove_account" account))
             (signal (car err) (cdr err))))
    (deltachat-call-sync "start_io" account)
    (setq deltachat--accounts nil)
    (deltachat--chatlist-changed)
    account))

(defun deltachat-add-profile (qr name &optional avatar)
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
    (prog1 (deltachat--new-account
            (lambda (account)
              (deltachat-call-sync "set_config" account "displayname" name)
              (when avatar (deltachat-call-sync "set_config" account "selfavatar" avatar))
              (deltachat-call-sync "init_transports" account (if (string-empty-p qr) :null qr))))
      (message "Made the profile %s" name))))

(defun deltachat-create-profile (relay name)
  "Create a new profile called NAME on the chatmail RELAY, like nine.testrun.org."
  (interactive "sChatmail relay: \nsYour name: ")
  (deltachat--new-account
   (lambda (account)
     (deltachat-call-sync "set_config" account "displayname" name)
     (deltachat-call-sync "add_transport_from_qr" account (concat "dcaccount:" relay)))))

(defun deltachat-import-backup (file &optional passphrase)
  "Add the profile from the backup FILE that another device exported.
PASSPHRASE is that of an encrypted backup.
This becomes a second device of that profile."
  (interactive "fBackup file: ")
  (deltachat--new-account
   (lambda (account)
     (deltachat-call-sync "import_backup" account (expand-file-name file)
                          (or passphrase :null)))))

(defun deltachat-add-second-device (qr)
  "Receive the profile that another device offers with the QR code text QR.
On the other device choose \"Add Second Device\" and copy the QR code text."
  (interactive "sQR code text from \"Add Second Device\": ")
  (deltachat--new-account
   (lambda (account) (deltachat-call-sync "get_backup" account (string-trim qr)))))

(defun deltachat-invite-link (account)
  "Copy the invite link of ACCOUNT, which others open to chat with it."
  (interactive (list (deltachat--read-account)))
  (let ((link (deltachat-call-sync "get_chat_securejoin_qr_code" account :null)))
    (kill-new link)
    (message "Copied invite link: %s" link)
    link))

(defun deltachat-join (account link)
  "Open the invite LINK of a contact or group with ACCOUNT, and open the chat."
  (interactive (list (deltachat--read-account) (read-string "Invite link: ")))
  (let ((chat (deltachat-call-sync "secure_join" account (string-trim link))))
    (deltachat--chatlist-changed)
    (when (called-interactively-p 'any)
      (deltachat-open-chat account chat))
    chat))

;;;; Chat buffers

(defvar deltachat--buffers (make-hash-table :test #'equal)
  "Chat buffers by (ACCOUNT . CHAT).")

(defvar deltachat--chat-names (make-hash-table :test #'equal)
  "Chat names by (ACCOUNT . CHAT), as far as seen.")

(defvar-local deltachat--generation 0
  "Counts the loads of a buffer, so that only the newest one fills it.")

(defvar-local deltachat--chat nil)
(defvar-local deltachat--info nil "The full chat info of the buffer's chat.")
(defvar-local deltachat--prompt-marker nil)
(defvar-local deltachat--input-marker nil)
(defvar-local deltachat--attachment nil
  "The file to send with the next message, as (FILE . NAME).
It shows above the prompt.")
(defvar-local deltachat--read-counts nil
  "How many have read each of my messages in a group or channel, by id.")
(defvar-local deltachat--counts-wanted nil "The messages whose read count to ask for.")
(defvar deltachat--redrawing nil
  "Non-nil while a message is drawn anew for what was fetched after drawing it.")
(defvar-local deltachat--webxdc nil
  "For each app message by id, (INFO . ICON): its webxdc info and icon bytes.")
(defvar-local deltachat--webxdc-wanted nil "The app messages whose info to ask for.")
(defvar-local deltachat--attachment-vcard nil
  "When the file to send is a contact's vCard, that contact as core parsed it.")
(defvar-local deltachat--quote nil "The message id the next message replies to.")
(defvar-local deltachat--quote-info nil
  "What the reply above the prompt shows, as (AUTHOR COLOR TEXT).")
(defvar-local deltachat--count nil)
(defvar-local deltachat--description nil "The description of a group or channel.")

(defvar deltachat-chat-mode-map (make-sparse-keymap) "Keymap of `deltachat-chat-mode'.")

;; bound outside the defvar, so that loading a new version updates them
(let ((map deltachat-chat-mode-map))
  (define-key map (kbd "RET") #'deltachat-return)
  (define-key map (kbd "C-<return>") #'deltachat-control-return)
  (define-key map (kbd "S-<return>") #'newline)
  ;; a terminal sends RET for S-RET and C-RET
  (define-key map (kbd "M-RET") #'newline)
  (define-key map (kbd "C-c C-r") #'deltachat-reply)
  (define-key map (kbd "C-c C-u") #'deltachat-cancel-reply)
  (define-key map (kbd "C-c M-r") #'deltachat-reply-privately)
  (define-key map (kbd "C-c C-a") #'deltachat-attach)
  (define-key map (kbd "C-c C-e") #'deltachat-react)
  (define-key map (kbd "C-c C-w") #'deltachat-edit)
  (define-key map (kbd "C-c C-k") #'deltachat-delete)
  (define-key map (kbd "C-c C-o") #'deltachat-open-attachment)
  (define-key map (kbd "C-c C-s") #'deltachat-save-attachment)
  (define-key map (kbd "C-c C-x") #'deltachat-open-attachment-externally)
  (define-key map (kbd "C-c C-d") #'deltachat-download)
  (define-key map (kbd "C-c C-p") #'deltachat-load-more)
  (define-key map (kbd "C-c C-y") #'deltachat-accept)
  (define-key map (kbd "C-c C-l") #'deltachat-list)
  (define-key map (kbd "C-c C-q") #'deltachat-leave-chat)
  (define-key map (kbd "C-c C-n") #'deltachat-members)
  (define-key map (kbd "C-c C-v") #'deltachat-chat-settings)
  (define-key map (kbd "C-c C-b") #'deltachat-pinned-list)
  (define-key map (kbd "C-c C-j") #'deltachat-pinned-next)
  (define-key map (kbd "C-c C-t") #'deltachat-pin)
  (define-key map (kbd "C-c C-f") #'deltachat-forward)
  (define-key map (kbd "C-c M-f") #'deltachat-share)
  (define-key map (kbd "C-c M-y") #'deltachat-paste-image)
  (define-key map (kbd "C-c M-a") #'deltachat-attach-contact)
  (define-key map (kbd "C-c C-z") #'deltachat-open-app)
  (define-key map [remap yank] #'deltachat-yank)
  (define-key map (kbd "C-c C-m") #'deltachat-mark-message)
  (define-key map (kbd "C-c C-/") #'deltachat-search-messages)
  ;; a terminal sends C-_ for C-/
  (define-key map (kbd "C-c C-_") #'deltachat-search-messages)
  (define-key map (kbd "C-c C-SPC") #'deltachat-next-unread))

(define-derived-mode deltachat-chat-mode text-mode "DC"
  "Major mode of a Delta Chat chat.
Type after the prompt and press RET to send.
\\{deltachat-chat-mode-map}"
  ;; % in a chat name or description is no mode line escape
  ;; the name on the tab line, so that the header line under it can show
  ;; the pinned messages
  (setq-local tab-line-format '(:eval (deltachat--header-display)))
  (setq-local header-line-format nil)
  ;; revert-buffer draws the chat anew, keeping the input
  (setq-local revert-buffer-function (lambda (&rest _) (deltachat--load-info) (deltachat--render)))
  (visual-line-mode 1)
  ;; the no-break spaces of the reactions look like spaces
  (setq-local nobreak-char-display nil)
  ;; M-x yank-media pastes an image from the clipboard as the file to send
  (when (fboundp 'yank-media-handler)
    (yank-media-handler "image/.*" #'deltachat--yank-image))
  (add-hook 'window-buffer-change-functions #'deltachat--shown nil t)
  (add-hook 'kill-buffer-hook #'deltachat--forget nil t))

(defvar-local deltachat--deleted nil "Whether the buffer's chat was deleted.")

(defun deltachat--forget ()
  (unless deltachat--deleted (deltachat--save-draft))
  (remhash (cons deltachat--account deltachat--chat) deltachat--buffers))

(defun deltachat--chat-buffer (account chat &optional create)
  "Return the buffer of CHAT of ACCOUNT, making it if CREATE."
  (let ((buf (gethash (cons account chat) deltachat--buffers)))
    (cond ((buffer-live-p buf) buf)
          (create
           (let* ((header (deltachat--wait-for
                           (lambda (k) (deltachat--fetch-header account chat k))))
                  (buf (generate-new-buffer
                        (format "*dc: %s*" (alist-get 'name (plist-get header :info))))))
             (puthash (cons account chat) buf deltachat--buffers)
             (with-current-buffer buf
               (deltachat-chat-mode)
               (setq deltachat--account account deltachat--chat chat
                     deltachat--count deltachat-history)
               (deltachat--set-header header)
               (deltachat--render)
               (deltachat--load-draft))
             buf)))))

(defun deltachat-open-chat (account chat)
  "Show the buffer of CHAT of ACCOUNT."
  (let ((buf (deltachat--chat-buffer account chat t)))
    (pop-to-buffer-same-window buf)
    (deltachat--seen buf)
    buf))

(defun deltachat--wait-for (start)
  "Call START with a continuation, wait until it is called, return its value.
Not for use in callbacks of `deltachat-call'."
  (let (done value (deadline (+ (float-time) deltachat-timeout)))
    (funcall start (lambda (v) (setq value v done t)))
    (while (and (not done) (process-live-p deltachat--process) (< (float-time) deadline))
      (accept-process-output deltachat--process 0.05))
    (unless done (error "Delta Chat: no answer in %s seconds" deltachat-timeout))
    value))

;;;; The line over a chat

(defvar-local deltachat--subtitle nil
  "What the line over a chat says under its name, like \"3 members\".")
(defvar-local deltachat--avatar nil "The image file of the chat, if it has one.")
(defvar-local deltachat--header-cache nil "The last drawn header as (KEY . IMAGE).")
(defvar-local deltachat--pinned nil "The pinned messages of the chat, most recent first.")
(defvar-local deltachat--pinned-index 0
  "Which pinned message the banner shows, 0 the most recent.")

(defun deltachat--described-p (info)
  "Whether the chat of INFO can have a description: groups and channels."
  (member (alist-get 'chatType info) '("Group" "OutBroadcast" "InBroadcast")))

(defun deltachat--fetch-header (account chat k)
  "Fetch what the line over CHAT shows, then call K with it as a plist.
The plist has :info, the full chat, :description, :subtitle, :avatar,
and :pinned, the pinned messages most recent first."
  (deltachat--call-k
   "get_full_chat_by_id" (list account chat)
   (lambda (full)
     (let* ((members (alist-get 'contactIds full))
            (single (and full (equal (alist-get 'chatType full) "Single")
                         (not (alist-get 'isSelfTalk full)) (not (alist-get 'isDeviceChat full))
                         members)))
       (deltachat--gather
        (list (lambda (k2) (if single
                               (deltachat--call-k "get_contact" (list account (car members)) k2)
                             (funcall k2 nil)))
              (lambda (k2) (if (deltachat--described-p full)
                               (deltachat--call-k "get_chat_description" (list account chat) k2)
                             (funcall k2 nil)))
              (lambda (k2) (deltachat--fetch-pinned account chat k2)))
        (lambda (results)
          (funcall k (list :info full :description (cadr results)
                           :subtitle (and full (deltachat--subtitle full (car results)))
                           :avatar (alist-get 'profileImage full)
                           :pinned (nth 2 results)))))))))

(defun deltachat--fetch-pinned (account chat k)
  "Call K with the pinned messages of CHAT, most recent first."
  (deltachat--call-k
   "get_pinned_messages" (list account chat)
   (lambda (ids)
     (if (null ids)
         (funcall k nil)
       (deltachat--call-k "get_messages" (list account (vconcat ids))
                          ;; core lists them oldest first
                          (lambda (msgs) (funcall k (delq nil (mapcar (lambda (id) (deltachat--lookup msgs id))
                                                                      (reverse ids))))))))))

(defun deltachat--set-header (header)
  "Take HEADER from `deltachat--fetch-header' for this buffer."
  (when-let* ((info (plist-get header :info)))
    (setq deltachat--info info
          deltachat--description (plist-get header :description)
          deltachat--subtitle (plist-get header :subtitle)
          deltachat--avatar (plist-get header :avatar)
          deltachat--pinned (plist-get header :pinned)
          deltachat--pinned-index (if (< deltachat--pinned-index (length deltachat--pinned))
                                      deltachat--pinned-index 0)
          header-line-format (and deltachat--pinned '(:eval (deltachat--pinned-display))))
    (puthash (cons deltachat--account deltachat--chat) (alist-get 'name info) deltachat--chat-names)
    ;; a contact request shows above the prompt
    (when deltachat--input-marker (deltachat--draw-prompt))
    (force-mode-line-update)))

(defun deltachat--load-info ()
  (deltachat--set-header (deltachat--wait-for
                          (lambda (k) (deltachat--fetch-header deltachat--account deltachat--chat k)))))

(defun deltachat--load-info-async (buf)
  (with-current-buffer buf
    (deltachat--fetch-header deltachat--account deltachat--chat
                             (lambda (header) (deltachat--in buf (deltachat--set-header header))))))

;;;; Pinned messages

(defun deltachat--summary (msg)
  "Return the author and first line of MSG, as a pinned message shows."
  (let* ((text (alist-get 'text msg))
         (what (if (and text (not (string-empty-p text))) (deltachat--first-line text 200)
                 (format "[%s]" (or (alist-get 'fileName msg) (alist-get 'viewType msg))))))
    (format "%s: %s" (if (eql (alist-get 'fromId msg) 1) "me"
                       (or (alist-get 'overrideSenderName msg)
                           (alist-get 'displayName (alist-get 'sender msg)) "?"))
            what)))

(defun deltachat--pinned-banner (&optional width)
  "Return the banner of the pinned messages, cut to WIDTH.
It reads like \"1/4 | Alice: text\", 1 being the most recent."
  (when deltachat--pinned
    (deltachat--fit (format "%d/%d | %s" (1+ deltachat--pinned-index) (length deltachat--pinned)
                            (deltachat--summary (nth deltachat--pinned-index deltachat--pinned)))
                    (or width (window-width)))))

(defvar deltachat-pinned-banner-map
  (let ((map (make-sparse-keymap)))
    (define-key map [header-line mouse-1] #'deltachat-pinned-next)
    map)
  "Keymap of the banner of the pinned messages.")

(defun deltachat--pinned-display ()
  (when-let* ((banner (deltachat--pinned-banner (1- (window-width)))))
    (propertize (string-replace "%" "%%" banner)
                'face 'deltachat-header-detail 'mouse-face 'highlight 'keymap deltachat-pinned-banner-map
                'help-echo "go to this message, C-c C-j too; C-c C-b shows them all")))

(defun deltachat--goto-message (id)
  "Put point on message ID, loading older messages if it is not shown yet."
  (unless (deltachat--message-region id)
    (let* ((all (deltachat-call-sync "get_message_ids" deltachat--account deltachat--chat :false :false))
           (from-end (length (memql id all))))
      (when (> from-end deltachat--count)
        (setq deltachat--count from-end)
        (deltachat--render))))
  (if-let* ((region (deltachat--message-region id)))
      (progn (goto-char (car region))
             (dolist (w (get-buffer-window-list (current-buffer) nil t))
               (set-window-point w (point))))
    (message "That message is not in this chat any more")))

(defun deltachat-pinned-next (&optional event)
  "Go to the pinned message the banner shows, then let it show the next older one.
After the oldest comes the newest again.  EVENT is the click on the banner."
  (interactive (list last-nonmenu-event))
  (with-current-buffer (if (mouse-event-p event) (window-buffer (posn-window (event-start event)))
                         (current-buffer))
    (when deltachat--pinned
      (deltachat--goto-message (alist-get 'id (nth deltachat--pinned-index deltachat--pinned)))
      (setq deltachat--pinned-index (mod (1+ deltachat--pinned-index) (length deltachat--pinned)))
      (force-mode-line-update))))

(defvar deltachat-pinned-mode-map (make-sparse-keymap) "Keymap of `deltachat-pinned-mode'.")

(let ((map deltachat-pinned-mode-map))
  (define-key map (kbd "RET") #'deltachat-pinned-goto))

(define-derived-mode deltachat-pinned-mode special-mode "Delta Chat pinned"
  "The pinned messages of a chat, drawn as in the chat; RET goes to one there.
\\{deltachat-pinned-mode-map}"
  (visual-line-mode 1)
  (setq-local nobreak-char-display nil))

(defvar-local deltachat--pinned-chat nil "The chat buffer whose pinned messages these are.")

(defun deltachat-pinned-list ()
  "Show the pinned messages of this chat as the chat shows them, oldest first.
RET on one goes to it in the chat."
  (interactive)
  (unless deltachat--pinned (user-error "No pinned messages in this chat"))
  (let ((chat (current-buffer))
        (account deltachat--account)
        (pinned (reverse deltachat--pinned))
        (buf (get-buffer-create (format "*dc pinned: %s*" (alist-get 'name deltachat--info)))))
    (with-current-buffer buf
      (deltachat-pinned-mode)
      ;; the buttons in the messages, like reactions, act for this account
      (setq deltachat--account account deltachat--pinned-chat chat)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (dolist (msg pinned) (insert (deltachat--format-message msg))))
      (goto-char (point-min)))
    (pop-to-buffer buf)
    buf))

(defun deltachat-pinned-goto ()
  "Go to the pinned message at point in its chat."
  (interactive)
  (let ((id (or (get-text-property (point) 'deltachat-msg) (user-error "No message here")))
        (chat deltachat--pinned-chat))
    (unless (buffer-live-p chat) (user-error "The chat is closed"))
    (pop-to-buffer chat)
    (deltachat--goto-message id)))

(defvar deltachat-search-mode-map (make-sparse-keymap) "Keymap of `deltachat-search-mode'.")

(let ((map deltachat-search-mode-map))
  (define-key map (kbd "/") #'deltachat-search-again))

(define-derived-mode deltachat-search-mode deltachat-pinned-mode "Delta Chat found"
  "The messages of a chat matching a search, drawn as in the chat.
RET goes to one there, / searches again.
\\{deltachat-search-mode-map}")

(defun deltachat-search-messages (query)
  "Show the messages of this chat matching QUERY, oldest first.
RET on one goes to it in the chat, / searches again."
  (interactive (list (read-string "Search messages: ")))
  (let* ((query (string-trim query))
         (chat (current-buffer))
         (account deltachat--account)
         (ids (if (string-empty-p query) (user-error "Nothing to search for")
                (deltachat-call-sync "search_messages" account query deltachat--chat)))
         (msgs (and ids (deltachat-call-sync "get_messages" account (vconcat ids))))
         (found (sort (delq nil (mapcar (lambda (id) (deltachat--lookup msgs id)) ids))
                      (lambda (a b)
                        (let ((ta (or (alist-get 'timestamp a) 0)) (tb (or (alist-get 'timestamp b) 0)))
                          (or (< ta tb) (and (= ta tb) (< (alist-get 'id a) (alist-get 'id b))))))))
         (buf (get-buffer-create (format "*dc search: %s*" (alist-get 'name deltachat--info)))))
    (unless found (user-error "No message here matches %s" query))
    (with-current-buffer buf
      (deltachat-search-mode)
      (setq deltachat--account account deltachat--pinned-chat chat
            mode-name (format "Delta Chat found[%s: %d]" query (length found)))
      (let ((inhibit-read-only t) (case-fold-search t))
        (erase-buffer)
        (dolist (msg found) (insert (deltachat--format-message msg)))
        (goto-char (point-min))
        (while (search-forward query nil t)
          (overlay-put (make-overlay (match-beginning 0) (match-end 0)) 'face 'match)))
      (goto-char (point-min)))
    (pop-to-buffer buf)
    buf))

(defun deltachat-search-again (query)
  "Search the chat of these messages for QUERY instead."
  (interactive (list (read-string "Search messages: ")))
  (let ((chat deltachat--pinned-chat) (old (current-buffer)))
    (unless (buffer-live-p chat) (user-error "The chat is closed"))
    (with-current-buffer chat (deltachat-search-messages query))
    (unless (eq old (window-buffer)) (kill-buffer old))))

(defvar deltachat-found-mode-map (make-sparse-keymap) "Keymap of `deltachat-found-mode'.")

(let ((map deltachat-found-mode-map))
  (define-key map (kbd "RET") #'deltachat-found-goto)
  (define-key map (kbd "/") #'deltachat-list-search-messages)
  (define-key map (kbd "s") #'deltachat-list-search-messages))

(define-derived-mode deltachat-found-mode special-mode "Delta Chat found"
  "The messages of all chats of all profiles matching a search.
RET goes to one in its chat, / searches again.
\\{deltachat-found-mode-map}"
  (visual-line-mode 1)
  (setq-local nobreak-char-display nil))

(defun deltachat-list-search-messages (query)
  "Show the messages of all chats of all profiles matching QUERY.
They come by profile, then by chat, the chat with the newest match first;
RET on one goes to it in its chat."
  (interactive (list (read-string "Search all messages: ")))
  (let* ((query (if (string-empty-p (string-trim query)) (user-error "Nothing to search for") (string-trim query)))
         (accounts (deltachat--accounts))
         (results (mapcar (lambda (account)
                            (let ((ids (deltachat-call-sync "search_messages" (car account) query :null)))
                              (list account (length ids)
                                    (and ids (deltachat-call-sync "get_messages" (car account) (vconcat ids)))
                                    ids)))
                          accounts))
         (total (apply #'+ (mapcar #'cadr results)))
         ;; core gives at most 1000 per profile
         (more (seq-some (lambda (r) (>= (cadr r) 1000)) results))
         (buf (get-buffer-create "*dc search*")))
    (when (zerop total) (user-error "No message matches %s" query))
    (with-current-buffer buf
      (deltachat-found-mode)
      (setq mode-name (format "Delta Chat found[%s: %d%s]" query total (if more "+" "")))
      (let ((inhibit-read-only t) (case-fold-search t))
        (erase-buffer)
        (pcase-dolist (`(,account ,count ,msgs ,ids) results)
          (when (> count 0)
            (when (cdr accounts)
              (let ((color (alist-get 'color (gethash (car account) deltachat--account-infos))))
                (insert (propertize (cdr account) 'face (if color `(:foreground ,color :weight bold) 'bold)) "\n")))
            (let ((chats (seq-group-by (lambda (m) (alist-get 'chatId m))
                                       (delq nil (mapcar (lambda (id) (deltachat--lookup msgs id)) ids))))
                  (newest (lambda (c) (apply #'max (mapcar (lambda (m) (or (alist-get 'timestamp m) 0)) (cdr c))))))
              (dolist (chat (sort chats (lambda (a b) (> (funcall newest a) (funcall newest b)))))
                (insert (propertize (deltachat--chat-name (car account) (car chat)) 'face 'bold) "\n")
                (dolist (msg (sort (cdr chat) (lambda (a b) (< (or (alist-get 'timestamp a) 0)
                                                               (or (alist-get 'timestamp b) 0)))))
                  (let ((start (point)))
                    (insert (deltachat--format-message msg))
                    ;; buttons would act for another profile; RET goes to the message
                    (remove-list-of-text-properties start (point) '(button category keymap action mouse-face))
                    (put-text-property start (point) 'deltachat-found (list (car account) (car chat)))))))))
        (goto-char (point-min))
        (while (search-forward query nil t)
          (overlay-put (make-overlay (match-beginning 0) (match-end 0)) 'face 'match)))
      (goto-char (point-min)))
    (pop-to-buffer buf)
    buf))

(defun deltachat--chat-name (account chat)
  "Return the name of CHAT of ACCOUNT, asking core once."
  (or (gethash (cons account chat) deltachat--chat-names)
      (puthash (cons account chat)
               (or (alist-get 'name (deltachat-call-sync "get_basic_chat_info" account chat)) "?")
               deltachat--chat-names)))

(defun deltachat-found-goto ()
  "Go to the message at point in its chat."
  (interactive)
  (pcase-let ((`(,account ,chat) (or (get-text-property (point) 'deltachat-found) (user-error "No message here")))
              (id (get-text-property (point) 'deltachat-msg)))
    (deltachat-open-chat account chat)
    (deltachat--goto-message id)))

(defun deltachat-pin ()
  "Pin the message at point, or unpin it if it is pinned."
  (interactive)
  (let* ((id (deltachat--msg-at-point))
         (pinned (alist-get 'isPinned (deltachat--fetch deltachat--account id))))
    (deltachat-call-sync "set_pinned_message_state" deltachat--account id (if pinned :false t))
    (message (if pinned "Unpinned" "Pinned"))
    (deltachat--load-info)))

(defun deltachat--count-of (n one other)
  (format (if (= n 1) one other) n))

(defun deltachat--last-seen (seen &optional now)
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
           (deltachat--count-of (floor age (* 31 86400)) "Seen %d month ago" "Seen %d months ago"))
          (t "Seen a long time ago"))))

(defun deltachat--subtitle (full contact &optional now)
  "Return the line under the name of the chat FULL, as ArcaneChat words it.
CONTACT is the other side of a one-to-one chat, NOW the time to count from."
  (let ((members (alist-get 'contactIds full)))
    (pcase (alist-get 'chatType full)
      ("Mailinglist" "Mailing list")
      ("InBroadcast" "Channel")
      ("OutBroadcast" (deltachat--count-of (length members) "%d subscriber" "%d subscribers"))
      ("Group" (if (or (cdr members) (memql 1 members))
                   (deltachat--count-of (length members) "%d member" "%d members")
                 "…"))
      (_ (cond ((alist-get 'isSelfTalk full) "Messages to Self")
               ((alist-get 'isDeviceChat full) "Locally generated messages")
               ;; an invitation still on its way
               ((and (not (alist-get 'canSend full)) (not (alist-get 'isContactRequest full))) nil)
               ((or (null contact) (eql (alist-get 'id contact) 1)) nil)
               ((alist-get 'isBlocked contact) "You blocked the contact")
               ((alist-get 'isBot contact) "bot")
               ((equal (alist-get 'freshness contact) "RecentlySeen") "Seen recently")
               (t (deltachat--last-seen (or (alist-get 'lastSeen contact) 0) now)))))))

(defun deltachat--one-line (text)
  (and text (string-trim (replace-regexp-in-string "[ \t]*\n[ \t\n]*" " " text))))

(defun deltachat--fit (text room)
  "Cut TEXT to ROOM columns, ending it in … when cut."
  (if (<= (string-width text) room)
      text
    (concat (string-trim-right (truncate-string-to-width text (max 0 (1- room)))) "…")))

(defun deltachat--header-line (&optional width)
  "Return the one line over a chat, cut to fit WIDTH.
It holds the chat's name, the subtitle and the description of a group
or channel.  WIDTH is the window's width by default."
  (let* ((head (propertize (or (alist-get 'name deltachat--info) "") 'face 'bold))
         (room (- (or width (window-width)) (string-width head) 2))
         (rest (string-join (seq-remove #'string-empty-p
                                        (delq nil (list deltachat--subtitle
                                                        (deltachat--one-line deltachat--description))))
                            " | ")))
    (if (or (string-empty-p rest) (< room 2))
        head
      (concat head "  " (propertize (deltachat--fit rest room) 'face 'deltachat-header-detail)))))

(defun deltachat--header-display ()
  "Return what the header line shows: a drawn header or the text line."
  (or (and (display-images-p) (image-type-available-p 'svg)
           (ignore-errors (deltachat--header-image)))
      (string-replace "%" "%%" (deltachat--header-line))))

(defun deltachat--mime (file)
  (pcase (downcase (or (file-name-extension file) ""))
    ((or "jpg" "jpeg") "image/jpeg") ("gif" "image/gif") ("webp" "image/webp") (_ "image/png")))

(defun deltachat--color (face attribute)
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

(defun deltachat--svg-text (text)
  "Encode TEXT for an SVG text node, non-ASCII characters as references."
  (mapconcat (lambda (c)
               (pcase c (?& "&amp;") (?< "&lt;") (?> "&gt;")
                      (_ (if (< c 128) (string c) (format "&#%d;" c)))))
             text ""))

(cl-defun deltachat--draw-avatar (svg x y side &key file data color letter family)
  "Draw a SIDE pixels square avatar into SVG at X, Y.
It is the image FILE, or the image DATA, cut to a square, or else LETTER
in white on COLOR."
  (cond (file
         (svg-embed svg file (deltachat--mime file) nil :x x :y y :width side :height side
                    :preserveAspectRatio "xMidYMid slice"))
        (data
         (svg-embed svg data (deltachat--mime-of-data data) t :x x :y y :width side :height side
                    :preserveAspectRatio "xMidYMid slice"))
        ((and color letter)
         (let ((size (round (* 0.55 side))))
           (svg-rectangle svg x y side side :fill color)
           (dom-append-child
            svg (dom-node 'text `((x . ,(+ x (/ side 2)))
                                  ;; centered by hand, older renderers lack dominant-baseline
                                  (y . ,(+ y (/ side 2) (round (* 0.36 size))))
                                  (text-anchor . "middle")
                                  (font-family . ,(or family (deltachat--color 'default :family)))
                                  (font-size . ,size) (font-weight . "bold") (fill . "#ffffff"))
                          (deltachat--svg-text letter)))))))

(defun deltachat--mime-of-data (data)
  (cond ((string-prefix-p "\x89PNG" data) "image/png")
        ((string-prefix-p "GIF8" data) "image/gif")
        ((string-prefix-p "RIFF" data) "image/webp")
        (t "image/jpeg")))

(defun deltachat--first-letter (name)
  (and name (not (string-empty-p name)) (upcase (substring name 0 1))))

(defun deltachat--avatar-image (&rest args)
  "Return a string showing an avatar as high as two lines, or nil without images.
ARGS are the keys of `deltachat--draw-avatar'."
  (when (and deltachat-show-images (display-images-p) (image-type-available-p 'svg))
    (require 'svg)
    (let* ((side (- (* 2 (frame-char-height)) 4))
           (svg (svg-create side side)))
      (apply #'deltachat--draw-avatar svg 0 0 side args)
      (propertize " " 'display (svg-image svg :ascent 'center :scale 1)))))

(defun deltachat--vcard-line (msg)
  "Return the contact that MSG shares as a vCard: avatar, name, [Start Chat]."
  (let* ((contact (alist-get 'vcardContact msg))
         (name (alist-get 'displayName contact))
         (file (alist-get 'file msg))
         (picture (alist-get 'profileImage contact))
         (avatar (ignore-errors
                   (deltachat--avatar-image
                    :data (and picture (base64-decode-string picture))
                    :color (alist-get 'color contact) :letter (deltachat--first-letter name)))))
    (concat (when avatar (concat avatar " "))
            (propertize (or name "?") 'face 'bold)
            " "
            (make-text-button "[Start Chat]" nil
                              'action (lambda (_) (deltachat-start-chat-from-vcard file))))))

(defun deltachat-start-chat-from-vcard (file)
  "Add the contact of the vCard FILE and open the chat with it."
  (let* ((account deltachat--account)
         (contact (car (deltachat-call-sync "import_vcard" account file)))
         (chat (and contact (deltachat-call-sync "create_chat_by_contact_id" account contact))))
    (unless chat (user-error "No contact in this vCard"))
    (deltachat-open-chat account chat)))

(defun deltachat--header-image ()
  "Return the header drawn two lines high.
It shows the avatar, the name, and under it the subtitle and description."
  (require 'svg)
  (let* ((line (frame-char-height))
         (char (frame-char-width))
         (height (* 2 line))
         (width (window-pixel-width))
         (avatar (and deltachat--avatar (file-readable-p deltachat--avatar) deltachat--avatar))
         (name (or (alist-get 'name deltachat--info) ""))
         ;; without an image, the first letter on the chat's color, as other clients do
         (color (and (not avatar) (not (string-empty-p name)) (alist-get 'color deltachat--info)))
         (letter (and color (deltachat--first-letter name)))
         (side (- height 4))
         (left (if (or avatar letter) (+ height 6) 4))
         (room (max 4 (/ (- width left 4) char)))
         (title (deltachat--fit name room))
         ;; "3 members | the description", cut to the line
         (subtitle (let ((parts (seq-remove #'string-empty-p
                                            (delq nil (list deltachat--subtitle
                                                            (deltachat--one-line deltachat--description))))))
                     (and parts (deltachat--fit (string-join parts " | ") room))))
         (fg (deltachat--color 'tab-line :foreground))
         (bg (deltachat--color 'tab-line :background))
         (detail (if (stringp (face-attribute 'deltachat-header-detail :foreground nil t))
                     (deltachat--color 'deltachat-header-detail :foreground)
                   fg))
         (family (deltachat--color 'default :family))
         ;; a monospace glyph is about 0.6 of the font size wide; older SVG
         ;; renderers ignore textLength, so the size alone has to fit the columns
         (size (min (or (and (fboundp 'font-info)
                             (ignore-errors (aref (funcall #'font-info (face-font 'default)) 2)))
                        (round (* 0.8 line)))
                    (floor char 0.6)))
         (key (list width height avatar color letter title subtitle fg bg detail family)))
    (if (equal key (car deltachat--header-cache))
        (cdr deltachat--header-cache)
      (let ((svg (svg-create width height)))
        (svg-rectangle svg 0 0 width height :fill bg)
        (deltachat--draw-avatar svg 3 2 side :file avatar :color color :letter letter :family family)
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
                                     (deltachat--svg-text text))))))
          (let ((y1 (round (* 0.78 line))) (y2 (+ line (round (* 0.78 line)))))
            (put title 0 y1 fg t)
            (put subtitle 0 y2 detail)))
        (let ((image (svg-image svg :ascent 'center :scale 1)))
          (setq deltachat--header-cache (cons key (propertize " " 'display image)))
          (cdr deltachat--header-cache))))))

(defun deltachat--render ()
  "Fill the buffer with the last messages of its chat, waiting for them."
  (let* ((all (deltachat-call-sync "get_message_ids" deltachat--account deltachat--chat
                                   :false :false))
         (ids (last all deltachat--count))
         (msgs (and ids (deltachat-call-sync "get_messages" deltachat--account (vconcat ids)))))
    (cl-incf deltachat--generation)
    (deltachat--fill all ids msgs)))

(defun deltachat--render-async (buf)
  "Fill BUF with the last messages of its chat once the server sent them."
  (with-current-buffer buf
    (let ((account deltachat--account) (chat deltachat--chat) (count deltachat--count)
          (generation (cl-incf deltachat--generation)))
      (cl-flet ((fill (all ids msgs)
                  (deltachat--in buf
                    (when (= generation deltachat--generation)
                      (deltachat--fill all ids msgs)))))
        (deltachat--call-k
         "get_message_ids" (list account chat :false :false)
         (lambda (all)
           (let ((ids (last all count)))
             (if (null ids)
                 (fill all ids nil)
               (deltachat--call-k "get_messages" (list account (vconcat ids))
                                  (lambda (msgs) (fill all ids msgs)))))))))))

(defvar-local deltachat--marked nil "The ids of the marked messages of this chat.")

(defun deltachat--fill (all ids msgs)
  "Show the messages IDS, out of ALL of the chat, from the map MSGS.
The input stays as it is."
  (let* ((inhibit-read-only t)
         (input (if deltachat--input-marker
                    (buffer-substring-no-properties deltachat--input-marker (point-max))
                  ""))
         ;; where point is in the input, here and in every window on the buffer
         (offset (lambda (pos) (and deltachat--input-marker (>= pos deltachat--input-marker)
                                    (- pos deltachat--input-marker))))
         (here (funcall offset (point)))
         (windows (mapcar (lambda (w) (cons w (funcall offset (window-point w))))
                          (get-buffer-window-list (current-buffer) nil t))))
    (erase-buffer)
    (when (> (length all) (length ids))
      (insert (propertize (format "-- %d older messages, C-c C-p shows more --\n"
                                  (- (length all) (length ids)))
                          'face 'deltachat-info 'read-only t 'front-sticky '(read-only))))
    (dolist (id ids)
      (let ((msg (deltachat--lookup msgs id)))
        (when (equal (alist-get 'kind msg) "message")
          (insert (deltachat--format-message msg)))))
    (setq deltachat--prompt-marker (point-marker)
          deltachat--input-marker (point-marker))
    (set-marker-insertion-type deltachat--prompt-marker t)
    (deltachat--draw-prompt)
    (save-excursion (goto-char (point-max)) (insert input))
    (goto-char (if here (+ deltachat--input-marker here) (point-max)))
    (dolist (w windows)
      (set-window-point (car w) (if (cdr w) (+ deltachat--input-marker (cdr w)) (point-max))))
    (setq deltachat--marked (seq-filter (lambda (id) (memql id ids)) deltachat--marked))
    (deltachat--show-msg-marks)
    (set-buffer-modified-p nil)
    (when deltachat--counts-wanted (deltachat--fetch-read-counts))
    (when deltachat--webxdc-wanted (deltachat--fetch-webxdc))))

(defun deltachat--draw-prompt ()
  "Draw what is between the messages and the input.
That is a contact request, the reply and the file waiting to be sent,
if any, and the prompt.  Point inside it, as on a [Discard] button,
goes to the end of the input."
  (let* ((inhibit-read-only t)
         (start (marker-position deltachat--prompt-marker))
         ;; at the very start of the input counts too: the new lines would push it
         ;; in front of them
         (inside (and (>= (point) start) (<= (point) deltachat--input-marker))))
    (save-excursion
      (delete-region start deltachat--input-marker)
      (goto-char start)
      ;; a line across the window under the messages
      (insert (propertize " " 'display '(space :align-to right) 'face 'deltachat-separator
                          'deltachat-separator t)
              (propertize "\n" 'deltachat-separator t))
      (insert (deltachat--on-draft-background
               (concat (when (alist-get 'isContactRequest deltachat--info) (deltachat--request-line))
                       (when deltachat--quote (apply #'deltachat--reply-line deltachat--quote-info))
                       (when deltachat--attachment
                         (if deltachat--attachment-vcard
                             (deltachat--vcard-attachment-line deltachat--attachment-vcard)
                           (deltachat--attachment-line (car deltachat--attachment) (cdr deltachat--attachment)))))))
      (insert (propertize deltachat-prompt 'face 'deltachat-prompt 'font-lock-face 'deltachat-prompt
                          'field 'prompt))
      (add-text-properties start (point) '(read-only t front-sticky (read-only) rear-nonsticky t))
      (set-marker deltachat--prompt-marker start)
      (set-marker deltachat--input-marker (point)))
    (when inside (goto-char (point-max)))
    (set-buffer-modified-p nil)))

(defun deltachat--on-draft-background (string)
  "Return STRING with the face `deltachat-draft' under its own faces.
Buttons keep their look, and font lock leaves it all alone."
  (let ((pos 0) next)
    (while (< pos (length string))
      (setq next (next-single-property-change pos 'category string (length string)))
      (when (and (get-text-property pos 'button string) (not (get-text-property pos 'face string)))
        (put-text-property pos next 'face 'button string))
      (setq pos next)))
  (add-face-text-property 0 (length string) 'deltachat-draft t string)
  (deltachat--lock-faces string))

(defun deltachat--request-line ()
  "Return the line offering to accept a contact request.
Its other button blocks a one-to-one request or deletes a group one."
  (concat (propertize "Contact Request " 'face 'warning)
          (make-text-button "[Accept]" nil 'action (lambda (_) (deltachat-accept)))
          " "
          (if (equal (alist-get 'chatType deltachat--info) "Single")
              (make-text-button "[Block]" nil 'action (lambda (_) (deltachat--refuse-request)))
            (make-text-button "[Delete]" nil 'action (lambda (_) (deltachat--refuse-request))))
          "\n"))

(defun deltachat--refuse-request ()
  "Refuse a contact request after asking.
A one-to-one request is blocked with its contact, a group one deleted."
  (let ((name (alist-get 'name deltachat--info))
        (single (equal (alist-get 'chatType deltachat--info) "Single"))
        (account deltachat--account) (chat deltachat--chat))
    (when (y-or-n-p (if single (format "Block %s? No messages from them will reach you. " name)
                      (format "Delete the chat %s and its messages? " name)))
      (deltachat-call-sync (if single "block_chat" "delete_chat") account chat)
      (setq deltachat--deleted t)
      (kill-buffer)
      (deltachat--chatlist-changed))))

(defvar deltachat-quote-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'deltachat-goto-quote)
    (define-key map [mouse-1] #'deltachat-goto-quote)
    map)
  "Keymap on a quote, which leads to the quoted message.")

(defun deltachat--quote-link (text id chat)
  "Return TEXT as a link to message ID of CHAT; without ID, just TEXT."
  (if (not id)
      text
    (let ((text (copy-sequence text)))
      (add-text-properties 0 (length text)
                           `(deltachat-quote-msg ,id deltachat-quote-chat ,chat
                                                 keymap ,deltachat-quote-map mouse-face highlight
                                                 help-echo "go to the quoted message")
                           text)
      text)))

(defun deltachat-goto-quote (&optional event)
  "Go to the message quoted at point, or where EVENT clicked.
A message quoted from another chat opens that chat."
  (interactive (list last-nonmenu-event))
  (let* ((posn (and (mouse-event-p event) (event-start event)))
         (buf (if posn (window-buffer (posn-window posn)) (current-buffer)))
         (pos (if posn (posn-point posn) (point))))
    (with-current-buffer buf
      (let ((id (get-text-property pos 'deltachat-quote-msg))
            (chat (or (get-text-property pos 'deltachat-quote-chat) deltachat--chat)))
        (unless id (user-error "No quoted message here"))
        (if (eql chat deltachat--chat)
            (deltachat--goto-message id)
          (with-current-buffer (deltachat-open-chat deltachat--account chat)
            (deltachat--goto-message id)))))))

(defun deltachat--reply-line (author color text &optional chat)
  "Return the line showing the message the next one replies to.
AUTHOR, COLOR and TEXT describe it, CHAT is where it is if not here;
[Discard] after it cancels the reply."
  (concat (deltachat--quote-link
           (concat (deltachat--tint "> " color 'deltachat-quote)
                   (when author
                     (concat (deltachat--name author color) (deltachat--tint ": " color 'deltachat-quote)))
                   (deltachat--tint (deltachat--first-line text 60) color 'deltachat-quote))
           deltachat--quote (or chat deltachat--chat))
          " "
          (make-text-button "[Discard]" nil 'action (lambda (_) (deltachat-cancel-reply)))
          "\n"))

(defun deltachat--set-quote (id &optional info)
  "Make the next message a reply to message ID, shown above the prompt.
nil ID means no reply.  INFO is (AUTHOR COLOR TEXT CHAT), CHAT being
where the message is; without INFO, the message is fetched for them."
  (setq deltachat--quote id
        deltachat--quote-info
        (and id (or info
                    (let* ((msg (deltachat--fetch deltachat--account id))
                           (sender (alist-get 'sender msg))
                           (text (alist-get 'text msg)))
                      (list (if (eql (alist-get 'fromId msg) 1) "me"
                              (or (alist-get 'overrideSenderName msg) (alist-get 'displayName sender)))
                            (alist-get 'color sender)
                            (if (and text (not (string-empty-p text))) text
                              (or (alist-get 'fileName msg) ""))
                            (alist-get 'chatId msg))))))
  (deltachat--draw-prompt))

(defun deltachat--image-file-p (file)
  (member (downcase (or (file-name-extension file) "")) '("png" "jpg" "jpeg" "gif" "webp")))

(defun deltachat--attachment-line (file name)
  "Return the lines showing FILE, called NAME, as waiting to be sent."
  (let* ((size (if (file-exists-p file) (file-size-human-readable (file-attribute-size (file-attributes file))) "?"))
         (thumb (and deltachat-show-images (display-images-p) (deltachat--image-file-p file)
                     (ignore-errors
                       (create-image file nil nil :max-height (* 4 (frame-char-height))
                                     :max-width (* 12 (frame-char-width)))))))
    (concat
     (when thumb (propertize (concat (propertize " " 'display thumb) "\n") 'deltachat-opens file))
     (propertize "to send: " 'face 'deltachat-time 'deltachat-opens file)
     (make-text-button (format "[file %s %s]" name size) nil
                       'action (lambda (_) (funcall deltachat-open-file-function file)))
     " "
     (make-text-button "[Discard]" nil 'action (lambda (_) (deltachat-discard-attachment)))
     "\n")))

(defun deltachat--vcard-attachment-line (contact)
  "Return the line showing the vCard of CONTACT as waiting to be sent."
  (let* ((name (alist-get 'displayName contact))
         (picture (alist-get 'profileImage contact))
         (avatar (ignore-errors
                   (deltachat--avatar-image :data (and picture (base64-decode-string picture))
                                            :color (alist-get 'color contact)
                                            :letter (deltachat--first-letter name)))))
    (concat (propertize "contact to send: " 'face 'deltachat-time)
            (when avatar (concat avatar " "))
            (propertize (or name "?") 'face 'bold)
            " "
            (make-text-button "[Discard]" nil 'action (lambda (_) (deltachat-discard-attachment)))
            "\n")))

(defun deltachat--set-attachment (attachment &optional vcard)
  "Make ATTACHMENT, (FILE . NAME), the file to send; VCARD is its contact
when it is a vCard to show as one."
  (setq deltachat--attachment attachment
        deltachat--attachment-vcard (and attachment vcard))
  (deltachat--draw-prompt))

(defun deltachat-paste-image ()
  "Attach the image on the clipboard, like a screenshot or an image
copied from a web page; RET sends it with the text typed."
  (interactive)
  (let ((found (seq-some (lambda (type)
                           (let ((data (ignore-errors (gui-get-selection 'CLIPBOARD type))))
                             (and (stringp data) (> (length data) 0) (cons type data))))
                         '(image/png image/jpeg image/gif image/webp))))
    (unless found (user-error "No image on the clipboard"))
    (deltachat--yank-image (car found) (cdr found))))

(defun deltachat--bytes (data)
  "Return DATA from the clipboard as the bytes it stands for.
X hands them over as a string of characters up to 255, or of raw bytes,
which written as they are would come out as UTF-8."
  (if (not (multibyte-string-p data)) data
    (apply #'unibyte-string
           (mapcar (lambda (c) (cond ((< c 256) c)
                                     ((eq (char-charset c) 'eight-bit) (- c #x3fff00))
                                     (t (error "Not image data: character %d" c))))
                   data))))

(defun deltachat-yank (&optional arg)
  "Paste as `yank' does; when the clipboard holds an image and no text,
like after a screenshot, attach the image instead.  ARG goes to `yank'."
  (interactive "*P")
  (if (and (not arg) (display-graphic-p) (deltachat--clipboard-image-only-p))
      (deltachat-paste-image)
    (yank arg)))

(defun deltachat--clipboard-image-only-p ()
  "Whether the clipboard offers an image and no text."
  (let ((targets (append (ignore-errors (gui-get-selection 'CLIPBOARD 'TARGETS)) nil)))
    (and (seq-some (lambda (target) (string-prefix-p "image/" (symbol-name target))) targets)
         (not (seq-some (lambda (target) (memq target '(UTF8_STRING STRING TEXT COMPOUND_TEXT text/plain
                                                        text/plain\;charset=utf-8)))
                        targets)))))

(defun deltachat--yank-image (type data)
  "Attach the image DATA of the mime TYPE, written to a file of its own."
  (let* ((ext (pcase type ('image/jpeg "jpg") ('image/gif "gif") ('image/webp "webp") (_ "png")))
         (file (expand-file-name (format-time-string (concat "pasted-%Y%m%d-%H%M%S." ext))
                                 (make-temp-file "deltachat-paste-" t)))
         (coding-system-for-write 'no-conversion))
    (write-region (deltachat--bytes data) nil file nil 'silent)
    (deltachat--set-attachment (cons file (file-name-nondirectory file)))
    (goto-char (point-max))
    (message "The image waits above the prompt; RET sends it")))

(defun deltachat-discard-attachment ()
  "Do not send the file waiting above the prompt."
  (interactive)
  (deltachat--set-attachment nil))

(defun deltachat-load-more ()
  "Show more of the older messages."
  (interactive)
  (setq deltachat--count (+ deltachat--count deltachat-history))
  (save-excursion (deltachat--render)))

(defun deltachat--time (timestamp)
  (format-time-string
   (if (equal (format-time-string "%F" timestamp) (format-time-string "%F")) "%H:%M" "%F %H:%M")
   timestamp))

(defun deltachat--state-mark (msg &optional readers)
  "Return the mark of my message MSG: sending, delivered, read or failed.
READERS, when known, is how many have read it, as groups and channels say."
  (when (eql (alist-get 'fromId msg) 1)
    (pcase (alist-get 'state msg)
      ((or 18 20) " …")
      (24 (propertize " ✗" 'face 'deltachat-failed))
      (26 " ✓")
      (28 (if (and readers (> readers 0)) (format " ✓✓ %d" readers) " ✓✓")))))


(defun deltachat--readers (msg)
  "Return how many have read my message MSG in this group or channel, if known.
Drawn here, the count is asked for, and the message drawn anew when it changed."
  (when (and (eql (alist-get 'fromId msg) 1) (eql (alist-get 'state msg) 28)
             (derived-mode-p 'deltachat-chat-mode)
             (member (alist-get 'chatType deltachat--info) '("Group" "OutBroadcast")))
    (unless deltachat--redrawing (push msg deltachat--counts-wanted))
    (and deltachat--read-counts (gethash (alist-get 'id msg) deltachat--read-counts))))

(defun deltachat--fetch-read-counts ()
  "Ask for the read counts wanted, drawing anew the messages whose count changed."
  (let ((buf (current-buffer)) (wanted deltachat--counts-wanted))
    (setq deltachat--counts-wanted nil)
    (dolist (msg wanted)
      (let ((id (alist-get 'id msg)))
        (deltachat--call-k
         "get_message_read_receipt_count" (list deltachat--account id)
         (lambda (n)
           (deltachat--in buf
             (unless deltachat--read-counts (setq deltachat--read-counts (make-hash-table)))
             (unless (eql n (gethash id deltachat--read-counts))
               (puthash id n deltachat--read-counts)
               (when (deltachat--message-region id)
                 (let ((deltachat--redrawing t)) (deltachat--put-message id msg)))))))))))

(defun deltachat--first-line (text width)
  (truncate-string-to-width (car (split-string (or text "") "\n")) width nil nil "…"))

(defun deltachat--attachment (msg)
  "Return the line describing the file of MSG, nil if it has none."
  (if (and (equal (alist-get 'viewType msg) "Vcard") (alist-get 'vcardContact msg)
           (equal (alist-get 'downloadState msg) "Done"))
      (deltachat--vcard-line msg)
    (deltachat--file-line msg)))

(defun deltachat--webxdc-card (msg)
  "Return the card of the app MSG: its icon, its name and its summary.
In a graphical Emacs it is drawn as one image two lines high, like the
header, over the text \"NAME SUMMARY\"; until the info is there, the file
stands in for it."
  (let* ((cached (and deltachat--webxdc (gethash (alist-get 'id msg) deltachat--webxdc)))
         (info (car cached)))
    (unless deltachat--redrawing (push msg deltachat--webxdc-wanted))
    (if (not info)
        (deltachat--file-button msg)
      (let* ((name (or (alist-get 'name info) "?"))
             (summary (alist-get 'summary info))
             (summary (if (and summary (not (string-empty-p summary))) summary "App"))
             (image (and deltachat-show-images (display-images-p) (image-type-available-p 'svg)
                         (ignore-errors (deltachat--card-image (cdr cached) name summary)))))
        (if image
            (propertize (concat name " " summary) 'display image)
          (concat (propertize name 'face 'bold) "\n" (propertize summary 'face 'deltachat-app-summary)))))))

(defun deltachat--card-image (icon title subtitle)
  "Return an image two lines high: ICON, image bytes or nil, then TITLE in bold
and SUBTITLE smaller and gray under it, in the colors of the text."
  (require 'svg)
  (let* ((line (frame-char-height))
         (char (frame-char-width))
         (height (* 2 line))
         (side (- height 4))
         (left (if icon (+ side 8) 0))
         (small 0.85)
         (width (+ left 4 (* char (max (string-width title) (ceiling (* small (string-width subtitle)))))))
         (family (deltachat--color 'default :family))
         (size (min (or (and (fboundp 'font-info)
                             (ignore-errors (aref (funcall #'font-info (face-font 'default)) 2)))
                        (round (* 0.8 line)))
                    (floor char 0.6)))
         (svg (svg-create width height)))
    (when icon
      (svg-embed svg icon (deltachat--mime-of-data icon) t :x 2 :y 2 :width side :height side
                 :preserveAspectRatio "xMidYMid slice"))
    (cl-flet ((put (text y fill scale &optional bold)
                (dom-append-child
                 svg (dom-node 'text `((x . ,left) (y . ,y)
                                       (textLength . ,(round (* scale (string-width text) char)))
                                       (lengthAdjust . "spacingAndGlyphs")
                                       (font-family . ,family) (font-size . ,(round (* scale size)))
                                       (fill . ,fill) ,@(when bold '((font-weight . "bold"))))
                               (deltachat--svg-text text)))))
      (put title (round (* 0.8 line)) (deltachat--color 'default :foreground) 1 t)
      (put subtitle (+ line (round (* 0.75 line))) (deltachat--color 'shadow :foreground) small))
    (svg-image svg :ascent 'center :scale 1)))

(defun deltachat--fetch-webxdc ()
  "Ask for the info, and once for the icon, of the app messages drawn;
draw anew those that changed."
  (let ((buf (current-buffer)) (wanted deltachat--webxdc-wanted) (account deltachat--account))
    (setq deltachat--webxdc-wanted nil)
    (dolist (msg wanted)
      (let ((id (alist-get 'id msg)))
        (deltachat--call-k
         "get_webxdc_info" (list account id)
         (lambda (info)
           (deltachat--in buf
             (unless deltachat--webxdc (setq deltachat--webxdc (make-hash-table)))
             (let* ((old (gethash id deltachat--webxdc))
                    (store (lambda (icon)
                             (deltachat--in buf
                               (unless (equal (cons info icon) old)
                                 (puthash id (cons info icon) deltachat--webxdc)
                                 (when (deltachat--message-region id)
                                   (let ((deltachat--redrawing t)) (deltachat--put-message id msg))))))))
               (if (or (cdr old) (not (alist-get 'icon info)) (not (display-images-p)))
                   (funcall store (cdr old))
                 (deltachat--call-k "get_webxdc_blob" (list account id (alist-get 'icon info))
                                    (lambda (data)
                                      (funcall store (ignore-errors (deltachat--base64-bytes data))))))))))))))

(defun deltachat--base64-bytes (data)
  "Return the bytes of DATA, base64 that may lack its padding."
  (base64-decode-string (concat data (make-string (% (- 4 (% (length data) 4)) 4) ?=))))

(defun deltachat--file-button (msg)
  "Return the button opening the file of MSG."
  (let ((file (alist-get 'file msg)))
    (make-text-button (format "[%s %s %s]"
                              (if (equal (alist-get 'viewType msg) "Webxdc") "app" "file")
                              (or (alist-get 'fileName msg) "file")
                              (file-size-human-readable (or (alist-get 'fileBytes msg) 0)))
                      nil 'action (lambda (_) (funcall deltachat-open-file-function file)))))

(defun deltachat--file-line (msg)
  "Return the line describing the file of MSG, nil if it has none."
  (let ((name (or (alist-get 'fileName msg) "file"))
        (size (file-size-human-readable (or (alist-get 'fileBytes msg) 0)))
        (file (alist-get 'file msg)))
    (pcase (alist-get 'downloadState msg)
      ((or "Available" "Failure")
       (format "[%s %s not downloaded, C-c C-d downloads]" name size))
      ("InProgress" (format "[%s %s downloading]" name size))
      (_ (when file
           (concat
            (if (and (equal (alist-get 'viewType msg) "Webxdc") (derived-mode-p 'deltachat-chat-mode))
                (deltachat--webxdc-card msg)
              (deltachat--file-button msg))
            (when-let* (((member (alist-get 'viewType msg) '("Image" "Gif" "Sticker")))
                        ((and deltachat-show-images (display-images-p)))
                        (image (ignore-errors
                                 (create-image file nil nil :max-width deltachat-image-max-width
                                               :max-height deltachat-image-max-height))))
              (concat "\n" (propertize " " 'display image)))))))))

(defun deltachat--name (name color)
  "Return NAME in the contact COLOR that core chose, like other clients show it.
Without COLOR, NAME gets the face `deltachat-self'."
  (propertize name 'face (if color `(:foreground ,color :weight bold) 'deltachat-self)))

(defun deltachat--tint (text color &optional face)
  "Return TEXT in COLOR if `deltachat-color-text' is on, else in FACE."
  (cond ((and deltachat-color-text color) (propertize text 'face `(:foreground ,color)))
        (face (propertize text 'face face))
        (t text)))

(defun deltachat--lock-faces (string)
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

(defun deltachat--reaction-button (id reaction)
  "Return a button for REACTION to message ID.
It reacts the same, or takes my reaction back if it is mine."
  (let ((emoji (alist-get 'emoji reaction))
        (mine (alist-get 'isFromSelf reaction)))
    (make-text-button (format "[%s\u00a0%d]" emoji (alist-get 'count reaction)) nil
                      'face (if mine '(bold button) 'button)
                      'help-echo (if mine "take my reaction back" (format "react with %s too" emoji))
                      'action (lambda (_)
                                ;; one reaction per person, so a new one replaces mine
                                (deltachat-call-sync "send_reaction" deltachat--account id
                                                     (if mine [] (vector emoji)))))))

(defun deltachat--format-message (msg)
  "Return the text showing MSG, ending in a newline, with its id as property."
  (let* ((id (alist-get 'id msg))
         (self (eql (alist-get 'fromId msg) 1))
         (sender (alist-get 'sender msg))
         (name (if self "me" (or (alist-get 'overrideSenderName msg)
                                 (alist-get 'displayName sender) "?")))
         (color (alist-get 'color sender))
         (text (or (alist-get 'text msg) ""))
         (quoted (alist-get 'quote msg))
         (reactions (alist-get 'reactions (alist-get 'reactions msg)))
         (file (deltachat--attachment msg))
         (body (string-join (delq nil (list (unless (string-empty-p text) (deltachat--tint text color))
                                            file))
                            "\n"))
         ;; an app's card starts a line of its own, its icon two lines high
         (body (if (and (equal (alist-get 'viewType msg) "Webxdc") (string-empty-p text) file)
                   (concat "\n" body)
                 body))
         (head (propertize (concat (deltachat--time (alist-get 'timestamp msg)) " ")
                           'face 'deltachat-time))
         (out
          (if (alist-get 'isInfo msg)
              (concat head (propertize (concat "-- " text) 'face 'deltachat-info))
            (concat
             head
             (deltachat--name name color)
             ": "
             (when (alist-get 'isForwarded msg) (propertize "Forwarded\n  " 'face 'deltachat-info))
             (when quoted
               (let ((qcolor (alist-get 'authorDisplayColor quoted)))
                 (concat
                  "\n  "
                  (deltachat--quote-link
                   (concat
                    (deltachat--tint "> " qcolor 'deltachat-quote)
                    (when-let* ((author (alist-get 'authorDisplayName quoted)))
                      (concat (deltachat--name author qcolor) (deltachat--tint ": " qcolor 'deltachat-quote)))
                    (deltachat--tint (deltachat--first-line (alist-get 'text quoted) 60) qcolor 'deltachat-quote))
                   (and (equal (alist-get 'kind quoted) "WithMessage") (alist-get 'messageId quoted))
                   (alist-get 'chatId quoted))
                  "\n  ")))
             (replace-regexp-in-string "\n" "\n  " body)
             (when (alist-get 'isEdited msg) (propertize " (edited)" 'face 'deltachat-time))
             (deltachat--state-mark msg (deltachat--readers msg))
             ;; on a line of their own, with no-break spaces in and between
             ;; the buttons, so that a list too long wraps between them
             (when reactions
               (concat "\n  " (mapconcat (lambda (r) (deltachat--reaction-button id r)) reactions "\u00a0")))
             (when-let* ((err (and self (eql (alist-get 'state msg) 24) (alist-get 'error msg))))
               (propertize (concat "\n  not sent: " err) 'face 'deltachat-failed))))))
    (setq out (deltachat--lock-faces (concat out "\n")))
    (add-text-properties 0 (length out)
                         `(deltachat-msg ,id deltachat-out ,self deltachat-file ,(alist-get 'file msg)
                                         deltachat-app ,(and (equal (alist-get 'viewType msg) "Webxdc")
                                                             (equal (alist-get 'downloadState msg) "Done")
                                                             (alist-get 'file msg) t)
                                         deltachat-file-name ,(alist-get 'fileName msg)
                                         ;; what RET anywhere on the message opens;
                                         ;; a shared contact has its own button
                                         deltachat-opens ,(and (not (equal (alist-get 'viewType msg) "Vcard"))
                                                               (equal (alist-get 'downloadState msg) "Done")
                                                               (alist-get 'file msg))
                                         read-only t front-sticky (read-only))
                         out)
    out))

(defun deltachat--message-region (id)
  "Return (BEG . END) of the message ID in the current buffer, or nil."
  (save-excursion
    (goto-char (point-min))
    (when-let* ((match (text-property-search-forward 'deltachat-msg id t)))
      (cons (prop-match-beginning match) (prop-match-end match)))))

(defun deltachat--put-message (id msg &optional shown)
  "Show MSG, the message ID of this buffer's chat, in place; nil MSG removes it.
SHOWN is the list of the chat's message ids, asked for when not given."
  (let* ((inhibit-read-only t)
         (region (deltachat--message-region id))
         (show (and msg (equal (alist-get 'kind msg) "message")
                    (eql (alist-get 'chatId msg) deltachat--chat)
                    ;; core sends reactions and the like as hidden messages
                    (or region
                        (memql id (or shown (deltachat-call-sync "get_message_ids" deltachat--account
                                                                 deltachat--chat :false :false)))))))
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
          (goto-char (if region (car region) deltachat--prompt-marker))
          (insert (deltachat--format-message msg))
          (setq end (point))))
      (when (and region end)
        (let ((back (lambda (off) (min (+ (car region) off) (1- end)))))
          (when here (goto-char (funcall back here)))
          (dolist (w windows) (set-window-point (car w) (funcall back (cdr w)))))))
    (when (or deltachat--marked (overlays-in (point-min) (point-max)))
      (unless show (setq deltachat--marked (delq id deltachat--marked)))
      (deltachat--show-msg-marks))
    (set-buffer-modified-p nil)
    (when deltachat--counts-wanted (deltachat--fetch-read-counts))
    (when deltachat--webxdc-wanted (deltachat--fetch-webxdc))))

(defun deltachat--fetch (account id)
  (deltachat--lookup (deltachat-call-sync "get_messages" account (vector id)) id))

(defun deltachat--update-async (buf ids)
  "Show the messages IDS of the chat in BUF anew once the server sent them."
  (with-current-buffer buf
    (let ((account deltachat--account) (chat deltachat--chat))
      (deltachat--call-k
       "get_message_ids" (list account chat :false :false)
       (lambda (shown)
         (deltachat--call-k
          "get_messages" (list account (vconcat ids))
          (lambda (msgs)
            (deltachat--in buf
              (dolist (id ids)
                (deltachat--put-message id (deltachat--lookup msgs id) (or shown '(0))))))))))))

(defun deltachat--visible-p (buf)
  (and buf (get-buffer-window buf t)))

(defun deltachat--seen (buf &optional ids)
  "Tell core that the user saw the messages IDS of the chat in BUF.
Without IDS, all messages in the buffer count."
  (with-current-buffer buf
    (let ((account deltachat--account) (chat deltachat--chat))
      (unless ids
        (save-excursion
          (goto-char (point-min))
          (let (match)
            (while (setq match (text-property-search-forward 'deltachat-msg nil nil))
              (unless (get-text-property (prop-match-beginning match) 'deltachat-out)
                (push (prop-match-value match) ids))))))
      (setq deltachat--activity (assoc-delete-all (cons account chat) deltachat--activity))
      (force-mode-line-update t)
      (deltachat--close-notification account chat)
      (deltachat-call "marknoticed_chat" (list account chat))
      (when ids (deltachat-call "markseen_msgs" (list account (vconcat (delete-dups ids))))))))

(defun deltachat--shown (window)
  ;; the buffer-local hook also runs for the window this buffer just left
  (let ((buf (window-buffer window)))
    (when (buffer-local-value 'deltachat--chat buf)
      (deltachat--seen buf))))

;;;; Arriving messages and activity

(defun deltachat--arrivals (arrived)
  "Fetch the ARRIVED messages, each (ACCOUNT CHAT ID), and take note of them."
  (dolist (account (delete-dups (mapcar #'car arrived)))
    (let ((mine (seq-filter (lambda (a) (eql (car a) account)) arrived)))
      (deltachat--call-k "get_messages" (list account (vconcat (mapcar #'cl-third mine)))
                         (lambda (msgs)
                           (dolist (a mine)
                             (when-let* ((msg (deltachat--lookup msgs (cl-third a))))
                               (deltachat--arrived account (cl-second a) msg))))))))

(defun deltachat--focused-p (buf)
  "Whether BUF is on screen in a frame that has the focus."
  (when-let* ((window (deltachat--visible-p buf)))
    (not (null (frame-focus-state (window-frame window))))))

(defun deltachat--arrived (account chat msg)
  (let ((buf (deltachat--chat-buffer account chat)))
    (if (deltachat--focused-p buf)
        (deltachat--seen buf (list (alist-get 'id msg)))
      (deltachat--count-activity account chat msg))
    (with-demoted-errors "Delta Chat incoming message hook: %S"
      (run-hook-with-args 'deltachat-incoming-message-functions account chat msg))))

(defun deltachat--count-activity (account chat msg)
  "Count MSG as not seen in CHAT, and notify about it if wanted."
  (let* ((key (cons account chat))
         (entry (assoc key deltachat--activity))
         (name (or (cadr entry) (gethash key deltachat--chat-names)))
         (announce (lambda (_name)
                     (force-mode-line-update t)
                     (when deltachat-notify
                       (deltachat--notify account chat msg (cddr (assoc key deltachat--activity)))))))
    (setq deltachat--activity
          (cons (cons key (cons (or name "?") (1+ (if entry (cddr entry) 0))))
                (assoc-delete-all key deltachat--activity)))
    (if name
        (funcall announce name)
      (deltachat--call-k "get_basic_chat_info" (list account chat)
                         (lambda (info)
                           (let ((name (or (alist-get 'name info) "?")))
                             (puthash key name deltachat--chat-names)
                             (when-let* ((entry (assoc key deltachat--activity)))
                               (setcar (cdr entry) name))
                             (funcall announce name)))))))

(defvar deltachat--dbus 'unknown "Whether a notification service answers on D-Bus.")

(defun deltachat--dbus-p ()
  "Whether desktop notifications can be shown; asked once, as ement.el does."
  (when (eq deltachat--dbus 'unknown)
    (setq deltachat--dbus
          (ignore-errors
            (and (featurep 'dbusbind) (require 'dbus nil t) (require 'notifications nil t)
                 (dbus-get-unique-name :session)
                 ;; with no service, Emacs would wait 25 seconds for an answer
                 (dbus-ping :session "org.freedesktop.Notifications" 2000)
                 t))))
  deltachat--dbus)

(defvar deltachat--notifications (make-hash-table :test #'equal)
  "The notification shown for each chat, (ACCOUNT . CHAT) to its id.")

(declare-function notifications-notify "notifications")
(declare-function dbus-ping "dbus")
(declare-function dbus-get-unique-name "dbusbind.c")
(declare-function notifications-close-notification "notifications")

(defun deltachat--markup-escape (text)
  (replace-regexp-in-string "[&<>]" (lambda (c) (pcase c ("&" "&amp;") ("<" "&lt;") (_ "&gt;"))) text))

(defun deltachat--notify (account chat msg count)
  "Notify about MSG in CHAT of ACCOUNT, the COUNTth not seen there.
One notification per chat, updated in place; none for a muted chat
or a muted profile.  A failing notification never stops the handling
of the message."
  (deltachat--call-k
   "get_config" (list account "is_muted")
   (lambda (muted)
     (if (equal muted "1") (puthash account t deltachat--muted-profiles)
       (remhash account deltachat--muted-profiles)
       (deltachat--notify-unmuted account chat msg count)))))

(defun deltachat--notify-unmuted (account chat msg count)
  "Notify about MSG in CHAT of ACCOUNT, a profile not muted."
  (deltachat--call-k
   "get_basic_chat_info" (list account chat)
   (lambda (info)
     (with-demoted-errors "Delta Chat notification: %S"
       (unless (or (null info) (alist-get 'isMuted info))
         (let* ((key (cons account chat))
                (sender (or (alist-get 'overrideSenderName msg)
                            (alist-get 'displayName (alist-get 'sender msg)) "?"))
                (title (if (equal (alist-get 'chatType info) "Single") sender
                         (format "%s in %s" sender (alist-get 'name info))))
                (text (alist-get 'text msg))
                (body (concat (if (and text (not (string-empty-p text))) (deltachat--first-line text 200)
                                (format "[%s]" (or (alist-get 'fileName msg) (alist-get 'viewType msg))))
                              (when (and count (> count 1)) (format " (%d new)" count)))))
           (cond
            ((deltachat--dbus-p)
             (puthash key
                      (notifications-notify
                       :title title :body (deltachat--markup-escape body) :app-name "Delta Chat"
                       :app-icon (alist-get 'profileImage info) :category "im.received"
                       :replaces-id (gethash key deltachat--notifications)
                       :sound-name deltachat-notify-sound
                       :actions '("default" "Open")
                       :on-action (lambda (_id _action) (deltachat--open-from-notification account chat))
                       :on-close (lambda (id _reason)
                                   (when (eql (gethash key deltachat--notifications) id)
                                     (remhash key deltachat--notifications))))
                      deltachat--notifications))
            ;; tests and scripts run without a display, and want no messages
            ((not noninteractive) (message "%s: %s" title body)))))))))

(defun deltachat--open-from-notification (account chat)
  "Open CHAT of ACCOUNT, as a click on its notification asks, and focus Emacs."
  (let ((buf (deltachat-open-chat account chat)))
    (when-let* ((window (get-buffer-window buf t)))
      (select-frame-set-input-focus (window-frame window)))))

(defun deltachat--close-notification (account chat)
  "Close the notification of CHAT of ACCOUNT, once its messages are seen."
  (when-let* ((id (gethash (cons account chat) deltachat--notifications)))
    (remhash (cons account chat) deltachat--notifications)
    (when (deltachat--dbus-p)
      (ignore-errors (notifications-close-notification id)))))

(defun deltachat--focus-changed ()
  "When Emacs gets the focus, the chats on screen count as seen."
  (maphash (lambda (_key buf) (when (and (buffer-live-p buf) (deltachat--focused-p buf)
                                         (assoc (with-current-buffer buf (cons deltachat--account deltachat--chat))
                                                deltachat--activity))
                                (deltachat--seen buf)))
           deltachat--buffers))

(defun deltachat--mode-line ()
  (when deltachat--activity
    (concat " dc["
            (mapconcat (lambda (a) (format "%s:%d" (truncate-string-to-width (cadr a) 12) (cddr a)))
                       deltachat--activity ",")
            "]")))

(defun deltachat-next-unread ()
  "Show the chat that most recently got a message not seen yet."
  (interactive)
  (if-let* ((key (caar deltachat--activity)))
      (deltachat-open-chat (car key) (cdr key))
    (message "No new messages")))

;;;; Commands in a chat buffer

(defun deltachat--show-msg-marks ()
  "Highlight the marked messages."
  (remove-overlays (point-min) (point-max) 'deltachat-mark t)
  (dolist (id deltachat--marked)
    (when-let* ((region (deltachat--message-region id)))
      (let ((o (make-overlay (car region) (cdr region))))
        (overlay-put o 'deltachat-mark t)
        (overlay-put o 'face 'deltachat-marked)))))

(defun deltachat-mark-message (unmark-all)
  "Mark the message at point for the next commands, or unmark it, and go on.
With an active region, that goes for the messages in it; with prefix
argument UNMARK-ALL, all messages are unmarked."
  (interactive "P")
  (let ((ids (cond (unmark-all nil)
                   ((use-region-p) (prog1 (deltachat--msgs-in (region-beginning) (region-end)) (deactivate-mark)))
                   (t (list (deltachat--msg-at-point))))))
    (if unmark-all (setq deltachat--marked nil)
      (let ((unmark (and ids (seq-every-p (lambda (id) (memql id deltachat--marked)) ids))))
        (dolist (id ids)
          (setq deltachat--marked (delq id deltachat--marked))
          (unless unmark (push id deltachat--marked)))
        (when (= (length ids) 1)
          (goto-char (cdr (deltachat--message-region (car ids)))))))
    (deltachat--show-msg-marks)
    (message (if deltachat--marked
                 (format "%s marked; C-u C-c C-m unmarks all"
                         (deltachat--count-of (length deltachat--marked) "%d message" "%d messages"))
               "No message marked"))))

(defun deltachat--msg-targets ()
  "Return the ids of the messages a command acts on, oldest first.
That is the marked messages, else those in the active region, else the
message at point."
  (cond (deltachat--marked
         (sort (copy-sequence deltachat--marked)
               (lambda (a b) (< (or (car (deltachat--message-region a)) 0) (or (car (deltachat--message-region b)) 0)))))
        ((use-region-p) (or (deltachat--msgs-in (region-beginning) (region-end))
                            (user-error "No message in the region")))
        (t (list (deltachat--msg-at-point)))))

(defun deltachat--msg-at-point ()
  (or (get-text-property (point) 'deltachat-msg)
      (and (> (point) (point-min)) (get-text-property (1- (point)) 'deltachat-msg))
      (user-error "No message here")))

(defun deltachat--send (data)
  "Send the MessageData alist DATA to this buffer's chat and show it.
The quote and the waiting file go with it, and the draft is gone."
  (let* ((data (if deltachat--quote (cons `(quotedMessageId . ,deltachat--quote) data) data))
         (data (if deltachat--attachment
                   (append `((file . ,(car deltachat--attachment))
                             (filename . ,(cdr deltachat--attachment)))
                           (when deltachat--attachment-vcard '((viewtype . "Vcard")))
                           data)
                 data))
         (id (deltachat-call-sync "send_msg" deltachat--account deltachat--chat data)))
    (setq deltachat--quote nil deltachat--quote-info nil)
    (deltachat--set-attachment nil)
    (deltachat-call "remove_draft" (list deltachat--account deltachat--chat))
    (deltachat--put-message id (deltachat--fetch deltachat--account id))
    id))

(defun deltachat--take-input ()
  (prog1 (string-trim (buffer-substring-no-properties deltachat--input-marker (point-max)))
    (delete-region deltachat--input-marker (point-max))))

(defun deltachat-return ()
  "Send the input, or start a new line in it if `deltachat-enter-sends' is nil.
Above it, open the file of the message at point, or go to the quoted message."
  (interactive)
  (cond ((>= (point) deltachat--input-marker)
         (if deltachat-enter-sends (deltachat-send-input) (newline)))
        ((get-text-property (point) 'deltachat-quote-msg) (deltachat-goto-quote))
        ((get-text-property (point) 'deltachat-app) (deltachat-open-app))
        ((get-text-property (point) 'deltachat-opens)
         (funcall deltachat-open-file-function (get-text-property (point) 'deltachat-opens)))))

(defun deltachat-control-return ()
  "Send the input; above it, go to the input."
  (interactive)
  (if (>= (point) deltachat--input-marker) (deltachat-send-input) (goto-char (point-max))))

(defun deltachat-send-input ()
  "Send what is typed after the prompt."
  (interactive)
  (let ((text (string-trim (buffer-substring-no-properties deltachat--input-marker (point-max)))))
    (when (and (string-empty-p text) (not deltachat--attachment)) (user-error "Nothing to send"))
    (deltachat--send (unless (string-empty-p text) `((text . ,text))))
    (deltachat--take-input)))

(defun deltachat-attach (file)
  "Put FILE above the prompt, to be sent with the next message.
RET sends it with the text typed; its [Discard] button takes it back."
  (interactive "fAttach file: ")
  (let ((file (expand-file-name file)))
    (unless (file-readable-p file) (user-error "Cannot read %s" file))
    (deltachat--set-attachment (cons file (file-name-nondirectory file)))
    ;; ready to type the text that goes with it
    (goto-char (point-max))))

;;;; Chat settings

(defconst deltachat--timers
  '((?o "off" 0) (?m "5 minutes" 300) (?h "1 hour" 3600) (?d "1 day" 86400)
    (?w "1 week" 604800) (?f "5 weeks" 3024000) (?y "1 year" 31536000))
  "The disappearing message timers offered, as (KEY LABEL SECONDS).")

(defun deltachat--timer-label (seconds)
  (if (memql seconds '(0 nil)) "off"
    (format "after %s" (or (cadr (seq-find (lambda (timer) (eql (nth 2 timer) seconds)) deltachat--timers))
                           (format "%d seconds" seconds)))))

(defun deltachat-chat-settings ()
  "Change the name, the description or the disappearing messages of this chat.
In a one-to-one chat, the name is the contact's."
  (interactive)
  (let* ((info deltachat--info)
         (name (alist-get 'name info))
         (single (equal (alist-get 'chatType info) "Single"))
         (what (car (read-multiple-choice
                     (format "Change %s (disappearing messages %s):" name
                             (deltachat--timer-label (alist-get 'ephemeralTimer info)))
                     (append '((?n "name"))
                             (when (member (alist-get 'chatType info) '("Group" "OutBroadcast"))
                               '((?d "description")))
                             '((?t "disappearing messages") (?c "cancel")))))))
    (condition-case err
        (pcase what
          (?n (let ((new (string-trim (read-string (if single "Name (empty for their own): " "Name: ")
                                                   name))))
                ;; for a contact the name is my alias, and an empty one takes it away
                (when (and (string-empty-p new) (not single)) (user-error "A name cannot be empty"))
                (if single
                    ;; the other one, never me
                    (deltachat-call-sync "change_contact_name" deltachat--account
                                         (car (remq 1 (alist-get 'contactIds info))) new)
                  (deltachat-call-sync "set_chat_name" deltachat--account deltachat--chat new))))
          (?d (deltachat-call-sync "set_chat_description" deltachat--account deltachat--chat
                                   (string-trim (read-string "Description: " deltachat--description))))
          (?t (when-let* ((timer (assq (car (read-multiple-choice "Messages disappear"
                                                                  (mapcar (lambda (timer) (list (car timer) (cadr timer)))
                                                                          deltachat--timers)))
                                       deltachat--timers)))
                (deltachat-call-sync "set_chat_ephemeral_timer" deltachat--account deltachat--chat
                                     (nth 2 timer)))))
      (error (user-error "%s" (error-message-string err))))
    (when (memq what '(?n ?d ?t))
      (deltachat--load-info)
      (deltachat--chatlist-changed))))

;;;; Leaving and deleting chats

(defun deltachat--leave (account chat)
  "Ask whether to leave CHAT of ACCOUNT, delete it too, or neither, and do it.
A chat that cannot be left, like a one-to-one chat, can only be deleted."
  (let* ((full (deltachat-call-sync "get_full_chat_by_id" account chat))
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
      (deltachat-call-sync "leave_group" account chat))
    (when (eq answer ?d)
      (deltachat-call-sync "delete_chat" account chat)
      (when-let* ((buf (deltachat--chat-buffer account chat)))
        (with-current-buffer buf (setq deltachat--deleted t))
        (kill-buffer buf)))
    (deltachat--chatlist-changed)
    answer))

(defun deltachat-leave-chat ()
  "Leave this group, or delete this chat, after asking."
  (interactive)
  (deltachat--leave deltachat--account deltachat--chat))

(defun deltachat-list-leave ()
  "Leave the group on this line, or delete the chat, after asking.
With marked chats, or chats in the active region, that goes for all of them."
  (interactive)
  (let ((targets (deltachat--list-targets)))
    (if (cdr targets) (deltachat--leave-several targets)
      (deltachat--leave (caar targets) (cdar targets)))))

(defun deltachat--leave-several (targets)
  "Ask once whether to leave the groups among TARGETS, delete all, or neither.
TARGETS are (ACCOUNT . CHAT); chats that cannot be left can only be deleted."
  (let* ((leavable (seq-filter (lambda (c)
                                 (let ((full (deltachat-call-sync "get_full_chat_by_id" (car c) (cdr c))))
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
      (dolist (c leavable) (deltachat-call-sync "leave_group" (car c) (cdr c))))
    (when (eq answer ?d)
      (dolist (c targets)
        (deltachat-call-sync "delete_chat" (car c) (cdr c))
        (when-let* ((buf (deltachat--chat-buffer (car c) (cdr c))))
          (with-current-buffer buf (setq deltachat--deleted t))
          (kill-buffer buf))))
    (when (memq answer '(?l ?d))
      (message "%s %d chats" (if (eq answer ?d) "Deleted" "Left the groups among") (length targets)))
    (deltachat--chatlist-changed)
    answer))

;;;; Drafts

(defun deltachat--save-draft ()
  "Keep the input, the quote and the waiting file as the chat's draft in core.
Without any of them, the chat has no draft."
  (when (and deltachat--chat deltachat--input-marker (process-live-p deltachat--process))
    (let ((text (string-trim (buffer-substring-no-properties deltachat--input-marker (point-max)))))
      (ignore-errors
        (let ((deltachat-timeout 5))
          (if (and (string-empty-p text) (not deltachat--attachment) (not deltachat--quote))
              (deltachat-call-sync "remove_draft" deltachat--account deltachat--chat)
            (deltachat-call-sync "misc_set_draft" deltachat--account deltachat--chat
                                 (if (string-empty-p text) :null text)
                                 (or (car deltachat--attachment) :null)
                                 (or (cdr deltachat--attachment) :null)
                                 (or deltachat--quote :null)
                                 (if deltachat--attachment-vcard "Vcard" :null))))))))

(defun deltachat--load-draft ()
  "Put the chat's draft from core into the input.
Its quote and file become the reply and the waiting file."
  (when-let* ((draft (deltachat-call-sync "get_draft" deltachat--account deltachat--chat)))
    (let ((quoted (alist-get 'quote draft)))
      (when (equal (alist-get 'kind quoted) "WithMessage")
        (deltachat--set-quote (alist-get 'messageId quoted)
                              (list (alist-get 'authorDisplayName quoted)
                                    (alist-get 'authorDisplayColor quoted)
                                    (or (alist-get 'text quoted) "")
                                    (alist-get 'chatId quoted)))))
    (let ((file (alist-get 'file draft)))
      (deltachat--set-attachment (and file (cons file (or (alist-get 'fileName draft)
                                                          (file-name-nondirectory file))))
                                 (and (equal (alist-get 'viewType draft) "Vcard")
                                      (alist-get 'vcardContact draft))))
    (let ((inhibit-read-only t))
      (delete-region deltachat--input-marker (point-max))
      (save-excursion (goto-char (point-max)) (insert (or (alist-get 'text draft) ""))))
    (goto-char (point-max))
    (set-buffer-modified-p nil)))

(defun deltachat-reply ()
  "Make the next message a reply to the message at point."
  (interactive)
  (deltachat--set-quote (deltachat--msg-at-point))
  (goto-char (point-max)))

(defun deltachat-reply-privately ()
  "Reply to the message at point in the one-to-one chat with its sender.
That chat opens with the message as its reply; in a one-to-one chat
this is a plain reply."
  (interactive)
  (let* ((id (deltachat--msg-at-point))
         (from (alist-get 'fromId (deltachat--fetch deltachat--account id))))
    (when (eql from 1) (user-error "That is my own message"))
    (if (equal (alist-get 'chatType deltachat--info) "Single")
        (deltachat-reply)
      (let ((chat (deltachat-call-sync "create_chat_by_contact_id" deltachat--account from)))
        (with-current-buffer (deltachat-open-chat deltachat--account chat)
          (deltachat--set-quote id)
          (goto-char (point-max)))))))

(defun deltachat-cancel-reply ()
  "Send the next message without quote."
  (interactive)
  (deltachat--set-quote nil))

(defun deltachat-react (reaction)
  "React with REACTION to the message at point; an empty one takes mine back."
  (interactive (list (read-string "Reaction (empty removes): " nil nil "👍")))
  (deltachat-call-sync "send_reaction" deltachat--account (deltachat--msg-at-point)
                       (if (string-empty-p reaction) [] (vector reaction))))

(defun deltachat-edit (text)
  "Replace the text of my message at point with TEXT, for everyone."
  (interactive
   (let ((id (deltachat--msg-at-point)))
     (unless (get-text-property (point) 'deltachat-out) (user-error "Only my own messages can be edited"))
     (list (read-string "Edit: " (alist-get 'text (deltachat--fetch deltachat--account id))))))
  (deltachat-call-sync "send_edit_request" deltachat--account (deltachat--msg-at-point) text))

(defun deltachat-delete (everyone)
  "Delete the message at point here, or the marked ones, or those in the region.
With prefix argument EVERYONE, delete them for all members.
In the input, and above it, without marks or a region, clear what is
being written instead."
  (interactive "P")
  (if (and (>= (point) deltachat--prompt-marker) (not deltachat--marked) (not (use-region-p)))
      (deltachat-clear-draft)
    (deltachat--delete-messages everyone)))

(defun deltachat-clear-draft ()
  "Clear what is being written: the text, to the kill ring, the reply and the file."
  (interactive)
  (let ((inhibit-read-only t))
    (when (> (point-max) deltachat--input-marker) (kill-region deltachat--input-marker (point-max))))
  (setq deltachat--quote nil deltachat--quote-info nil)
  (deltachat--set-attachment nil)
  (goto-char (point-max))
  (message "Cleared; C-y brings the text back"))

(defun deltachat--delete-messages (everyone)
  "Delete the messages `deltachat-delete' acts on; EVERYONE for all members."
  (let* ((ids (deltachat--msg-targets))
         (what (if (cdr ids) (format "these %d messages" (length ids)) "this message")))
    (when (yes-or-no-p (if everyone (format "Delete %s for everyone? " what) (format "Delete %s here? " what)))
      (condition-case err
          (deltachat-call-sync (if everyone "delete_messages_for_all" "delete_messages")
                               deltachat--account (vconcat ids))
        (error (user-error "%s" (error-message-string err))))
      (deactivate-mark)
      (dolist (id ids) (deltachat--put-message id nil)))))

(defun deltachat--file-at-point ()
  (or (get-text-property (point) 'deltachat-file)
      (user-error "This message has no file")))

(defun deltachat-open-attachment ()
  "Open the file of the message at point."
  (interactive)
  (funcall deltachat-open-file-function (deltachat--file-at-point)))

(declare-function w32-shell-execute "w32fns.c")

(defun deltachat-open-attachment-externally ()
  "Open the file of the message at point in the system's application for it.
The file is copied under its real name first, since core keeps it under another."
  (interactive)
  (let* ((blob (deltachat--file-at-point))
         (name (or (get-text-property (point) 'deltachat-file-name) (file-name-nondirectory blob)))
         (copy (expand-file-name (file-name-nondirectory name) (make-temp-file "deltachat-" t))))
    (copy-file blob copy)
    (if deltachat-external-open-command
        (call-process deltachat-external-open-command nil 0 nil copy)
      (w32-shell-execute "open" copy))
    (message "Opened %s" name)))

(defun deltachat-save-attachment (target)
  "Copy the file of the message at point to TARGET.
With marked messages, or messages in the region, their files go into the
directory TARGET under their names."
  (interactive
   (let ((ids (deltachat--msg-targets)))
     (if (cdr ids)
         (list (read-directory-name "Save the files to directory: "))
       (let ((msg (deltachat--fetch deltachat--account (car ids))))
         (unless (alist-get 'file msg) (user-error "This message has no file"))
         (list (read-file-name "Save to: " nil nil nil (alist-get 'fileName msg)))))))
  (let ((ids (deltachat--msg-targets)))
    (if (cdr ids)
        (deltachat--save-files ids target)
      (let ((file (deltachat--file-at-point)))
        (copy-file file (if (file-directory-p target)
                            (expand-file-name (file-name-nondirectory file) target)
                          target)
                   1)))))

(defun deltachat--save-files (ids dir)
  "Copy the files of the messages IDS into DIR under their names, numbering
a name already taken."
  (let* ((msgs (deltachat-call-sync "get_messages" deltachat--account (vconcat ids)))
         (files (delq nil (mapcar (lambda (id)
                                    (let ((msg (deltachat--lookup msgs id)))
                                      (when (alist-get 'file msg)
                                        (cons (alist-get 'file msg)
                                              (file-name-nondirectory (or (alist-get 'fileName msg)
                                                                          (alist-get 'file msg)))))))
                                  ids))))
    (unless files (user-error "None of these messages has a file"))
    (make-directory dir t)
    (pcase-dolist (`(,blob . ,name) files)
      (let ((target (expand-file-name name dir)) (n 1))
        (while (file-exists-p target)
          (setq target (expand-file-name (format "%s (%d)%s" (file-name-sans-extension name) (cl-incf n)
                                                 (if (file-name-extension name) (concat "." (file-name-extension name)) ""))
                                         dir)))
        (copy-file blob target)))
    (deactivate-mark)
    (message "Saved %s to %s" (deltachat--count-of (length files) "%d file" "%d files") dir)))

(defun deltachat-download ()
  "Download the full message at point, for files not fetched automatically."
  (interactive)
  (deltachat-call-sync "download_full_message" deltachat--account (deltachat--msg-at-point)))

(defun deltachat-accept ()
  "Accept the contact request of this chat."
  (interactive)
  (deltachat-call-sync "accept_chat" deltachat--account deltachat--chat)
  (deltachat--load-info))

;;;; The chat list

(defvar deltachat-list-mode-map (make-sparse-keymap) "Keymap of `deltachat-list-mode'.")

;; bound outside the defvar, so that loading a new version updates them
(let ((map deltachat-list-mode-map))
  (set-keymap-parent map tabulated-list-mode-map)
  (define-key map (kbd "RET") #'deltachat-list-open-or-toggle)
  (define-key map (kbd "TAB") #'deltachat-list-toggle-profile)
  (define-key map (kbd "R") #'deltachat-list-relays)
  (define-key map (kbd "D") #'deltachat-list-delete-profile)
  (define-key map (kbd "+") #'deltachat-add-profile)
  (define-key map (kbd "C") #'deltachat-list-config)
  (define-key map (kbd "g") #'deltachat-list-refresh)
  (define-key map (kbd "a") #'deltachat-list-accept)
  (define-key map (kbd "j") #'deltachat-join)
  (define-key map (kbd "i") #'deltachat-invite-link)
  (define-key map (kbd "u") #'deltachat-list-toggle-unread)
  (define-key map (kbd "l") #'deltachat-list-leave)
  (define-key map (kbd "A") #'deltachat-list-toggle-archived)
  (define-key map (kbd "c") #'deltachat-contacts)
  (define-key map (kbd "n") #'deltachat-new-chat)
  (define-key map (kbd "e") #'deltachat-list-archive)
  (define-key map (kbd "m") #'deltachat-list-mute)
  (define-key map (kbd "M") #'deltachat-list-mute-profile)
  (define-key map (kbd "p") #'deltachat-list-pin)
  (define-key map (kbd "r") #'deltachat-list-toggle-read)
  (define-key map (kbd "*") #'deltachat-list-mark)
  (define-key map (kbd "s") #'deltachat-list-search-messages)
  (define-key map (kbd "U") #'deltachat-list-unmark-all)
  (define-key map (kbd "I") #'deltachat-list-chat-invite-link)
  (define-key map (kbd "/") #'deltachat-list-search)
  (define-key map (kbd "C-c C-SPC") #'deltachat-next-unread))

(define-derived-mode deltachat-list-mode tabulated-list-mode "Delta Chat"
  "The chats of all Delta Chat profiles.
\\{deltachat-list-mode-map}"
  (setq tabulated-list-padding 1)
  (setq-local revert-buffer-function (lambda (&rest _) (deltachat--maybe-network) (deltachat-list-refresh)))
  (add-hook 'window-buffer-change-functions #'deltachat--list-shown nil t)
  (add-hook 'kill-buffer-hook #'deltachat--list-killed nil t)
  (setq mode-line-process '(:eval (unless (process-live-p deltachat--process) " stopped"))))

(defun deltachat--chatlist-changed ()
  "Load the chat list again soon."
  (setq deltachat--list-stale t)
  (deltachat--schedule))

(defvar-local deltachat--list-query nil
  "The query the chat list shows the chats of, like \"is:unread\"; nil for all.")

(defun deltachat-list-toggle-unread ()
  "Show only the chats with unread messages, or all chats again."
  (interactive)
  (deltachat--set-list-query (unless (equal deltachat--list-query "is:unread") "is:unread")))

(defun deltachat-list-search (query)
  "Show only the chats matching QUERY; an empty QUERY shows all chats."
  (interactive (list (read-string "Search chats (empty shows all): ")))
  (deltachat--set-list-query (unless (string-empty-p (string-trim query)) (string-trim query))))

(defvar-local deltachat--list-archived nil
  "Whether the chat list shows the archived chats instead of the others.")

;; core ignores the archived flag when there is a query, so the archived
;; view and a query replace each other instead of adding up
(defun deltachat--set-list-query (query &optional archived)
  (with-current-buffer (get-buffer-create "*deltachat*")
    (setq deltachat--list-query query
          deltachat--list-archived (and archived (not query)))
    (setq mode-name (cond (deltachat--list-archived "Delta Chat[archived]")
                          ((null query) "Delta Chat")
                          ((equal query "is:unread") "Delta Chat[unread]")
                          (t (format "Delta Chat[%s]" query))))
    (force-mode-line-update)
    (deltachat-list-refresh)))

(defun deltachat-list-toggle-archived ()
  "Show only the archived chats, or the other chats again."
  (interactive)
  (deltachat--set-list-query nil (not deltachat--list-archived)))

(defun deltachat-new-chat ()
  "Create a group or a channel, asking which with one key, and open it.
A new group then offers the contacts to add."
  (interactive)
  (let ((kind (car (read-multiple-choice "New" '((?g "group") (?c "channel") (?x "cancel"))))))
    (when (memq kind '(?g ?c))
      (let* ((account (deltachat--read-account))
             (name (string-trim (read-string (if (eq kind ?g) "Group name: " "Channel name: ")))))
        (when (string-empty-p name) (user-error "A chat needs a name"))
        (let ((chat (if (eq kind ?g)
                        (deltachat-call-sync "create_group_chat" account name :false)
                      (deltachat-call-sync "create_broadcast" account name))))
          (deltachat--chatlist-changed)
          (with-current-buffer (deltachat-open-chat account chat)
            (if (eq kind ?c)
                (message "Channel %s made; I in the chat list copies its invite link" name)
              ;; members right away, as other clients ask for them
              (condition-case nil
                  (with-current-buffer (deltachat-members) (deltachat-members-add))
                (user-error (message "Group %s made; C-c C-n, then a, adds members" name))))))))))

(defun deltachat-list-chat-invite-link ()
  "Copy the invite link of the group or channel on this line."
  (interactive)
  (pcase-let* ((`(,account . ,chat) (deltachat--list-chat-at-point))
               (full (deltachat-call-sync "get_full_chat_by_id" account chat))
               (name (alist-get 'name full)))
    ;; core still makes a link for a group I left, which could let nobody in
    (when (and (equal (alist-get 'chatType full) "Group") (not (alist-get 'selfInGroup full)))
      (user-error "You left %s, so you cannot invite to it" name))
    ;; which chats have a link at all, core knows: it refuses the others
    (let ((link (condition-case nil
                    (deltachat-call-sync "get_chat_securejoin_qr_code" account chat)
                  (error nil))))
      (when (or (null link) (string-empty-p link))
        (user-error "%s has no invite link; groups and your own channels have one" name))
      (kill-new link)
      (message "Copied invite link of %s: %s" name link))))

(defun deltachat--list-name (targets)
  "Name the chats TARGETS for a message: the name of one, or how many."
  (if (cdr targets) (format "%d chats" (length targets))
    (alist-get 'name (deltachat-call-sync "get_basic_chat_info" (caar targets) (cdar targets)))))

(defun deltachat-list-mute ()
  "Mute the marked chats, or the chat on this line, for a time asked for
with one key.  When all are muted, they are unmuted."
  (interactive)
  (let* ((targets (deltachat--list-targets))
         (name (deltachat--list-name targets))
         (duration
          (if (seq-every-p (lambda (c) (alist-get 'isMuted (deltachat-call-sync "get_basic_chat_info" (car c) (cdr c))))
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
      (dolist (c targets) (deltachat-call-sync "set_chat_mute_duration" (car c) (cdr c) duration))
      (message "%s %s" (if (equal (alist-get 'kind duration) "NotMuted") "Unmuted" "Muted") name)
      (deltachat-list-refresh))))

(defun deltachat--list-set-visibility (field visibility done undone)
  "Give the marked chats, or the chat on this line, VISIBILITY.
When all already have it, as their FIELD says, they get \"Normal\" back.
DONE and UNDONE are the words for the message."
  (let* ((targets (deltachat--list-targets))
         (name (deltachat--list-name targets))
         (undo (seq-every-p (lambda (c) (alist-get field (deltachat-call-sync "get_basic_chat_info" (car c) (cdr c))))
                            targets)))
    (dolist (c targets)
      (deltachat-call-sync "set_chat_visibility" (car c) (cdr c) (if undo "Normal" visibility)))
    (message "%s %s" (if undo undone done) name)
    (deltachat-list-refresh)))

(defun deltachat-list-pin ()
  "Pin the marked chats, or the chat on this line, to the top of the list.
When all are pinned, they are unpinned."
  (interactive)
  (deltachat--list-set-visibility 'pinned "Pinned" "Pinned" "Unpinned"))

(defun deltachat-list-toggle-read ()
  "Mark the marked chats, or the chat on this line, read if one has
new messages, else unread."
  (interactive)
  (let* ((targets (deltachat--list-targets))
         (fresh (seq-some (lambda (c) (> (or (deltachat-call-sync "get_fresh_msg_cnt" (car c) (cdr c)) 0) 0))
                          targets)))
    (dolist (c targets)
      (if (not fresh)
          (deltachat-call-sync "markfresh_chat" (car c) (cdr c))
        (deltachat-call-sync "marknoticed_chat" (car c) (cdr c))
        (setq deltachat--activity (assoc-delete-all c deltachat--activity))
        (deltachat--close-notification (car c) (cdr c))))
    (force-mode-line-update t)
    (message "Marked %s %s" (deltachat--list-name targets) (if fresh "read" "unread"))
    (deltachat-list-refresh)))

(defun deltachat-list-archive ()
  "Archive the marked chats, or the chat on this line.
When all are archived, they are unarchived."
  (interactive)
  (deltachat--list-set-visibility 'archived "Archived" "Archived" "Unarchived"))

(defvar-local deltachat--list-marks nil "The marked chats, each (ACCOUNT . CHAT).")

(defun deltachat--list-chats-in (beg end)
  "Return the chats on the lines from BEG to END."
  (save-excursion
    (goto-char beg)
    (let (ids)
      (while (< (point) end)
        (let ((id (tabulated-list-get-id)))
          (when (and id (not (keywordp (car id)))) (push id ids)))
        (forward-line 1))
      (nreverse ids))))

(defun deltachat--list-targets ()
  "Return the chats a command in the chat list acts on.
That is the marked chats, else those in the active region, else the chat
on this line."
  (cond (deltachat--list-marks (reverse deltachat--list-marks))
        ((use-region-p)
         (or (deltachat--list-chats-in (save-excursion (goto-char (region-beginning)) (line-beginning-position))
                                       (region-end))
             (user-error "No chat in the region")))
        (t (list (deltachat--list-chat-at-point)))))

(defun deltachat-list-mark ()
  "Mark the chat on this line for the next commands, or unmark it, and go on.
On a profile header, that goes for all its chats shown;
with an active region, for the chats in it."
  (interactive)
  (let* ((id (or (tabulated-list-get-id) (user-error "No chat here")))
         (ids (cond ((use-region-p)
                     (prog1 (deltachat--list-chats-in (save-excursion (goto-char (region-beginning))
                                                                      (line-beginning-position))
                                                      (region-end))
                       (deactivate-mark)))
                    ((keywordp (car id))
                     (seq-filter (lambda (i) (eql (car i) (cadr id)))
                                 (deltachat--list-chats-in (point-min) (point-max))))
                    (t (list id))))
         (unmark (and ids (seq-every-p (lambda (i) (member i deltachat--list-marks)) ids))))
    (dolist (i ids)
      (setq deltachat--list-marks (delete i deltachat--list-marks))
      (unless unmark (push i deltachat--list-marks)))
    (deltachat--list-show-marks)
    (unless (keywordp (car id)) (forward-line 1))))

(defun deltachat-list-unmark-all ()
  "Unmark all chats."
  (interactive)
  (setq deltachat--list-marks nil)
  (deltachat--list-show-marks))

(defun deltachat--list-show-marks ()
  "Show the marks on the chats in the list, and forget those no longer there."
  (remove-overlays (point-min) (point-max) 'deltachat-mark t)
  (let ((shown (deltachat--list-chats-in (point-min) (point-max))))
    (setq deltachat--list-marks (seq-filter (lambda (i) (member i shown)) deltachat--list-marks)))
  (save-excursion
    (goto-char (point-min))
    (while (not (eobp))
      (when (member (tabulated-list-get-id) deltachat--list-marks)
        (let ((line (make-overlay (line-beginning-position) (line-end-position)))
              (tag (make-overlay (point) (1+ (point)))))
          (overlay-put line 'deltachat-mark t)
          (overlay-put line 'face 'deltachat-marked)
          (overlay-put tag 'deltachat-mark t)
          (overlay-put tag 'display "*")))
      (forward-line 1))))

(defun deltachat--list-chat-at-point ()
  "Return (ACCOUNT . CHAT) of the line in the chat list.
A profile header is refused."
  (let ((id (or (tabulated-list-get-id) (user-error "No chat here"))))
    (when (keywordp (car id)) (user-error "That is a profile, not a chat"))
    id))

(defvar-local deltachat--list-collapsed nil "The profiles whose chats the list hides.")
(defvar-local deltachat--list-last nil "The last ACCOUNTS and LISTS printed, for toggling.")
(defvar-local deltachat--list-colors nil "The color of each profile, as an alist.")
(defvar-local deltachat--list-section nil
  "A function of a profile and whether it is collapsed, returning its entries.
That is its header line, and unless collapsed the lines under it.")

(defun deltachat-list-toggle-profile ()
  "Hide the chats of the profile on this line, or show them again."
  (interactive)
  (let* ((id (or (tabulated-list-get-id) (user-error "No chat here")))
         (account (if (keywordp (car id)) (cadr id) (car id))))
    (setq deltachat--list-collapsed
          (if (memql account deltachat--list-collapsed) (delq account deltachat--list-collapsed)
            (cons account deltachat--list-collapsed)))
    (when deltachat--list-section (deltachat--redraw-section account))
    ;; the cursor on the header of that profile
    (goto-char (point-min))
    (while (and (not (equal (tabulated-list-get-id) (list :profile account))) (zerop (forward-line 1))))
    (dolist (w (get-buffer-window-list (current-buffer) nil t)) (set-window-point w (point)))))

(defun deltachat--redraw-section (account)
  "Draw the lines of the profile ACCOUNT anew, and only those.
With thousands of lines, printing all of them again takes seconds."
  (let* ((inhibit-read-only t)
         (gc-cons-threshold (max gc-cons-threshold 50000000))
         (new (funcall deltachat--list-section account (memql account deltachat--list-collapsed)))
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
    (when (derived-mode-p 'deltachat-list-mode) (deltachat--list-show-marks))
    (set-buffer-modified-p nil)))

(defun deltachat--list-profile-at-point ()
  "Return the profile of the line in the chat list.
Without a line, ask which."
  (let ((id (tabulated-list-get-id)))
    (cond ((keywordp (car-safe id)) (cadr id))
          (id (car id))
          (t (deltachat--read-account)))))

(defvar deltachat-relays-mode-map (make-sparse-keymap) "Keymap of `deltachat-relays-mode'.")

(let ((map deltachat-relays-mode-map))
  (define-key map (kbd "a") #'deltachat-relays-add)
  (define-key map (kbd "d") #'deltachat-relays-remove)
  (define-key map (kbd "g") #'deltachat-relays-refresh))

(define-derived-mode deltachat-relays-mode special-mode "Delta Chat relays"
  "The relays of a profile; a adds one, d removes the one at point.
\\{deltachat-relays-mode-map}"
  (setq-local revert-buffer-function (lambda (&rest _) (deltachat-relays-refresh))))

(defun deltachat-relays-refresh ()
  "Load the relays of this profile again."
  (interactive)
  (let ((inhibit-read-only t)
        (line (line-number-at-pos))
        ;; these come with their passwords, which are never shown
        (transports (deltachat-call-sync "list_transports" deltachat--account)))
    (erase-buffer)
    (dolist (transport transports)
      (let ((addr (alist-get 'addr transport)))
        (insert (propertize (format "%-28s %s" (cadr (split-string addr "@")) addr) 'deltachat-relay addr)
                "\n")))
    (goto-char (point-min))
    (forward-line (1- (min line (max 1 (length transports)))))))

(defun deltachat--relays-buffer (account)
  "Return the buffer listing the relays of ACCOUNT, filled."
  (let* ((name (or (alist-get account (deltachat--accounts)) (format "profile %d" account)))
         (buf (get-buffer-create (format "*dc relays: %s*" name))))
    (with-current-buffer buf
      (deltachat-relays-mode)
      (setq deltachat--account account)
      (deltachat-relays-refresh))
    buf))

(defun deltachat-list-relays ()
  "Show the relays of the profile on this line; there a adds one, d removes one."
  (interactive)
  (let ((buf (deltachat--relays-buffer (deltachat--list-profile-at-point))))
    (pop-to-buffer buf)
    buf))

(defun deltachat-relays-add (relay)
  "Add RELAY to this profile: a domain, or a dcaccount: or dclogin: code."
  (interactive (list (read-string "Relay to add, a domain or a dcaccount: code: ")))
  (let* ((relay (string-trim relay))
         (qr (if (string-match-p ":" relay) relay (concat "dcaccount:" relay))))
    (when (string-empty-p relay) (user-error "No relay given"))
    (message "Adding the relay %s…" relay)
    (condition-case err
        (let ((deltachat-timeout (max deltachat-timeout 600)))
          (deltachat-call-sync "add_transport_from_qr" deltachat--account qr))
      (error (user-error "%s" (error-message-string err))))
    (message "Added the relay %s" relay)
    (deltachat-relays-refresh)))

(defun deltachat-relays-remove ()
  "Remove the relay at point from this profile, after asking.
Core keeps the last one."
  (interactive)
  (let ((addr (or (get-text-property (line-beginning-position) 'deltachat-relay)
                  (user-error "No relay here"))))
    (when (y-or-n-p (format "Remove the relay %s (%s)? " (cadr (split-string addr "@")) addr))
      (condition-case err
          (deltachat-call-sync "delete_transport" deltachat--account addr)
        (error (user-error "%s" (error-message-string err))))
      (message "Removed the relay %s" addr)
      (deltachat-relays-refresh))))

(defvar deltachat-config-mode-map (make-sparse-keymap) "Keymap of `deltachat-config-mode'.")

(let ((map deltachat-config-mode-map))
  (set-keymap-parent map tabulated-list-mode-map)
  (define-key map (kbd "RET") #'deltachat-config-edit)
  (define-key map (kbd "e") #'deltachat-config-edit)
  (define-key map (kbd "v") #'deltachat-config-reveal)
  (define-key map (kbd "g") #'deltachat-config-refresh))

(define-derived-mode deltachat-config-mode tabulated-list-mode "Delta Chat config"
  "The configuration of a profile; RET changes the value at point.
\\{deltachat-config-mode-map}"
  (setq tabulated-list-padding 1)
  (setq-local revert-buffer-function (lambda (&rest _) (deltachat-config-refresh))))

(defvar-local deltachat--config-shown nil "The secret keys shown, not hidden.")
(defvar-local deltachat--config-values nil "The values last loaded, as an alist.")

(defun deltachat--config-secret-p (key)
  "Whether the value of KEY is a password or such, hidden unless asked for."
  (string-match-p "\\(?:_pw\\|password\\|token\\|proxy_url\\)\\'" key))

(defun deltachat-config-refresh ()
  "Load the configuration of this profile again."
  (interactive)
  (let* ((keys (remove "sys.config_keys"
                       (split-string (or (deltachat-call-sync "get_config" deltachat--account "sys.config_keys") ""))))
         (values (and keys (deltachat-call-sync "batch_get_config" deltachat--account (vconcat keys)))))
    (setq deltachat--config-values values)
    (setq tabulated-list-format [("Key" 34 t) ("Value" 0 nil)])
    (setq tabulated-list-entries
          (mapcar (lambda (key)
                    (let ((value (alist-get (intern key) values)))
                      (list key (vector key
                                        (cond ((null value) (propertize "unset" 'face 'shadow))
                                              ((and (deltachat--config-secret-p key)
                                                    (not (member key deltachat--config-shown))
                                                    (not (string-empty-p value)))
                                               (propertize "********" 'face 'shadow))
                                              (t (replace-regexp-in-string "\n" " " value)))))))
                  keys))
    (tabulated-list-init-header)
    (deltachat--print-keeping-place)))

(defun deltachat--config-buffer (account)
  "Return the buffer with the configuration of ACCOUNT, filled."
  (let* ((name (or (alist-get account (deltachat--accounts)) (format "profile %d" account)))
         (buf (get-buffer-create (format "*dc config: %s*" name))))
    (with-current-buffer buf
      (deltachat-config-mode)
      (setq deltachat--account account)
      (deltachat-config-refresh))
    buf))

(defun deltachat-list-config ()
  "Show the configuration of the profile on this line; RET there changes a value."
  (interactive)
  (let ((buf (deltachat--config-buffer (deltachat--list-profile-at-point))))
    (pop-to-buffer buf)
    buf))

(defun deltachat-config-reveal ()
  "Show the hidden value at point, or hide it again."
  (interactive)
  (let ((key (or (tabulated-list-get-id) (user-error "No key here"))))
    (setq deltachat--config-shown (if (member key deltachat--config-shown)
                                      (delete key deltachat--config-shown)
                                    (cons key deltachat--config-shown)))
    (deltachat-config-refresh)))

(defun deltachat-config-edit ()
  "Change the value of the key at point; empty unsets it, after asking."
  (interactive)
  (let* ((key (or (tabulated-list-get-id) (user-error "No key here")))
         (current (alist-get (intern key) deltachat--config-values))
         (value (if (deltachat--config-secret-p key)
                    (read-passwd (format "New %s (empty unsets): " key))
                  (read-string (format "%s (empty unsets): " key) current))))
    (when (or (not (string-empty-p value)) (y-or-n-p (format "Unset %s? " key)))
      (condition-case err
          (deltachat-call-sync "set_config" deltachat--account key
                               (if (string-empty-p value) :null value))
        (error (user-error "%s" (error-message-string err))))
      (message "%s %s" (if (string-empty-p value) "Unset" "Changed") key)
      (deltachat-config-refresh))))

(defun deltachat-list-delete-profile ()
  "Delete the profile on this line from this device, after asking.
All its chats and messages go with it."
  (interactive)
  (let* ((account (deltachat--list-profile-at-point))
         (name (or (alist-get account (deltachat--accounts)) (format "profile %d" account))))
    (when (yes-or-no-p (format "Delete the profile %s with all its chats and messages from this device?  \
It cannot be undone. " name))
      (deltachat-call-sync "remove_account" account)
      ;; its chats are gone, so their buffers keep no drafts
      (maphash (lambda (key buf)
                 (when (and (eql (car key) account) (buffer-live-p buf))
                   (with-current-buffer buf (setq deltachat--deleted t))
                   (kill-buffer buf)))
               deltachat--buffers)
      (remhash account deltachat--account-infos)
      (setq deltachat--accounts nil
            deltachat--list-collapsed (delq account deltachat--list-collapsed))
      (message "Deleted the profile %s" name)
      (deltachat-list-refresh))))

(defun deltachat-list-mute-profile ()
  "Mute the profile on this line, so that it shows no notifications, or unmute it."
  (interactive)
  (let* ((account (deltachat--list-profile-at-point))
         (name (or (alist-get account (deltachat--accounts)) (format "profile %d" account)))
         (mute (not (equal (deltachat-call-sync "get_config" account "is_muted") "1"))))
    (deltachat-call-sync "set_config" account "is_muted" (if mute "1" "0"))
    (if (not mute) (remhash account deltachat--muted-profiles)
      (puthash account t deltachat--muted-profiles)
      (maphash (lambda (key _id) (when (eql (car key) account) (deltachat--close-notification account (cdr key))))
               (copy-hash-table deltachat--notifications)))
    (message "%s the profile %s" (if mute "Muted" "Unmuted") name)
    (deltachat-list-refresh)))

(defun deltachat-list-open-or-toggle ()
  "Open the chat on this line; on a profile header, hide or show its chats."
  (interactive)
  (if (keywordp (car-safe (tabulated-list-get-id)))
      (deltachat-list-toggle-profile)
    (deltachat-list-open)))

(defun deltachat--list-print-entry (id cols)
  "Print the chat list line ID with COLS.
That is a profile header, or a chat with its profile's bar in front."
  (if (keywordp (car id))
      (let ((start (point)))
        (insert (aref cols 0) "\n")
        (add-text-properties start (point) `(tabulated-list-id ,id tabulated-list-entry ,cols)))
    (let ((start (point))
          (color (alist-get (car id) deltachat--list-colors)))
      (tabulated-list-print-entry id cols)
      (when color
        (save-excursion
          (goto-char start)
          (delete-char 1)
          (insert (propertize "▌" 'face `(:foreground ,color)
                              'tabulated-list-id id 'tabulated-list-entry cols)))))))

(defun deltachat--list-header (account ids items images collapsed)
  "Return the header line of the profile ACCOUNT, over its chats IDS with ITEMS.
With IMAGES, its avatar shows; COLLAPSED says its chats are hidden."
  (let ((chats (seq-count (lambda (id) (equal (alist-get 'kind (deltachat--lookup items id)) "ChatListItem")) ids))
        (fresh (apply #'+ (mapcar (lambda (id) (or (alist-get 'freshMessageCounter (deltachat--lookup items id)) 0))
                                  ids))))
    (deltachat--profile-header account images collapsed
                               (concat (deltachat--count-of chats "%d chat" "%d chats")
                                       (when (> fresh 0) (format ", %d new" fresh))))))

(defun deltachat--profile-header (account images collapsed counts)
  "Return the header line of the profile ACCOUNT, saying COUNTS in gray.
With IMAGES, its avatar shows; COLLAPSED says what is under it is hidden."
  (let* ((info (gethash (car account) deltachat--account-infos))
         (color (alist-get 'color info))
         (muted (gethash (car account) deltachat--muted-profiles))
         (avatar (and images (deltachat--list-avatar `((avatarPath . ,(alist-get 'profileImage info))
                                                       (name . ,(cdr account)) (color . ,color))))))
    (concat (if collapsed "▸ " "▾ ")
            (when avatar (concat avatar " "))
            (propertize (cdr account) 'face (cond (muted 'shadow) (color `(:foreground ,color :weight bold))
                                                  (t 'bold)))
            (when muted (propertize " (muted)" 'face 'shadow))
            "  "
            (propertize counts 'face 'shadow))))

(defun deltachat--refresh-list-async (&optional buf)
  "Load the chat list again if it is on screen, else when it shows next.
With BUF, a list to forward to, load that one."
  (let* ((buf (or buf (get-buffer "*deltachat*")))
         (forward (and buf (buffer-local-value 'deltachat--forward buf))))
    (unless forward (setq deltachat--list-stale (and buf (not (deltachat--visible-p buf)))))
    (when (and buf (or forward (not deltachat--list-stale)))
      (let ((query (or (buffer-local-value 'deltachat--list-query buf) :null))
            ;; DC_GCL_FOR_FORWARDING | DC_GCL_NO_SPECIALS, or DC_GCL_ARCHIVED_ONLY
            (flags (cond (forward 10) ((buffer-local-value 'deltachat--list-archived buf) 1) (t :null))))
      (deltachat--with-accounts
       (lambda (accounts)
         (deltachat--gather
          (mapcar (lambda (account)
                    (lambda (k)
                      (deltachat--call-k
                       "get_config" (list (car account) "is_muted")
                       (lambda (muted)
                         (if (equal muted "1") (puthash (car account) t deltachat--muted-profiles)
                           (remhash (car account) deltachat--muted-profiles))
                         (deltachat--call-k
                          "get_chatlist_entries" (list (car account) flags query :null)
                          (lambda (ids)
                            (if (null ids)
                                (funcall k (list account nil nil))
                              (deltachat--call-k "get_chatlist_items_by_entries"
                                                 (list (car account) (vconcat ids))
                                                 (lambda (items)
                                                   (funcall k (list account
                                                                    (if forward (deltachat--forwardable ids items) ids)
                                                                    items)))))))))))
                  accounts)
          (lambda (lists) (deltachat--print-list accounts lists buf)))))))))

(defun deltachat--forwardable (ids items)
  "Return the chats among IDS, with ITEMS, that messages can be forwarded to.
Core leaves out most others, but not when searching."
  (seq-remove (lambda (id)
                (let ((item (deltachat--lookup items id)))
                  (or (alist-get 'isContactRequest item) (alist-get 'isDeviceTalk item)
                      (equal (alist-get 'chatType item) "InBroadcast")
                      (and (equal (alist-get 'chatType item) "Group") (not (alist-get 'isSelfInGroup item))))))
              ids))

(defun deltachat--print-list (accounts lists &optional buf)
  "Show the chat LISTS, each (ACCOUNT IDS ITEMS), of ACCOUNTS in BUF, the chat list
by default."
  (deltachat--in (or buf (get-buffer "*deltachat*"))
    (setq deltachat--list-last (list accounts lists))
    (let* ((images (and deltachat-list-avatars (display-images-p) (image-type-available-p 'svg)))
           (format (vconcat '(("New" 4 nil :right-align t))
                            (when images '(("" 2 nil)))
                            '(("Chat" 28 nil) ("Last message" 0 nil))))
           (several (cdr accounts))
           (filtered (or deltachat--list-query deltachat--list-archived)))
      (setq tabulated-list-format format
            tabulated-list-printer #'deltachat--list-print-entry
            deltachat--list-colors
            (and several (mapcar (lambda (a) (cons (car a) (alist-get 'color (gethash (car a) deltachat--account-infos))))
                                 accounts)))
      ;; with several profiles, each gets a header over its chats
      (setq deltachat--list-section
            (and several
                 (lambda (account collapsed)
                   (pcase-let ((`(,acc ,ids ,items) (seq-find (lambda (l) (eql (caar l) account)) lists)))
                     (cons (list (list :profile account)
                                 (vconcat (list (deltachat--list-header acc ids items images collapsed))
                                          (make-list (1- (length format)) "")))
                           (unless collapsed
                             (deltachat--chatlist-entries nil (list (list acc ids items)) images)))))))
      (setq tabulated-list-entries
            (if (not several)
                (deltachat--chatlist-entries nil lists images)
              (cl-loop for (account ids) in lists
                       unless (and filtered (null ids))
                       append (funcall deltachat--list-section (car account)
                                       (memql (car account) deltachat--list-collapsed))))))
    (tabulated-list-init-header)
    (let ((gc-cons-threshold (max gc-cons-threshold 50000000)))
      (deltachat--print-keeping-place))
    (deltachat--list-show-marks)))

(defun deltachat--print-keeping-place ()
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

(defun deltachat--list-shown (window)
  (when (and deltachat--list-stale (eq (window-buffer window) (get-buffer "*deltachat*")))
    (deltachat--refresh-list-async)))

(defvar deltachat--list-images (make-hash-table :test #'equal)
  "The small images of the chat list, made once each.")

(defun deltachat--list-avatar (item)
  "Return the chat image of the chat list ITEM, one line high, or nil.
Without an image the chat's letter on its color stands in.  Each is made
once; Emacs decodes an image only when its line shows."
  (when (and deltachat-list-avatars (display-images-p) (image-type-available-p 'svg))
    (let* ((side (frame-char-height))
           (file (alist-get 'avatarPath item))
           (color (alist-get 'color item))
           (letter (deltachat--first-letter (alist-get 'name item)))
           (key (if file (list file side) (list color letter side))))
      (when (or file (and color letter))
        (or (gethash key deltachat--list-images)
            (puthash key
                     (propertize "  " 'display
                                 (if file
                                     (create-image file nil nil :max-height side :max-width side :ascent 'center)
                                   (require 'svg)
                                   (let ((svg (svg-create side side)))
                                     (deltachat--draw-avatar svg 0 0 side :color color :letter letter)
                                     (svg-image svg :ascent 'center :scale 1))))
                     deltachat--list-images))))))

(defun deltachat--chatlist-entries (several lists &optional images)
  "Return the tabulated list entries of LISTS.
With SEVERAL profiles, the first column names the profile; with IMAGES,
a column of chat images goes in front of the names."
  (let (entries)
    (pcase-dolist (`(,account ,ids ,items) lists)
      (progn
        (dolist (id ids)
          (let ((item (deltachat--lookup items id)))
            (when (equal (alist-get 'kind item) "ChatListItem")
              (let* ((fresh (or (alist-get 'freshMessageCounter item) 0))
                     (face (cond ((alist-get 'isMuted item) 'shadow) ((> fresh 0) 'deltachat-fresh)))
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
                (puthash (cons (car account) id) (alist-get 'name item) deltachat--chat-names)
                (push (list (cons (car account) id)
                            (vconcat
                             (when several (list (cdr account)))
                             (list (if (> fresh 0) (propertize (number-to-string fresh) 'face face) ""))
                             (when images (list (or (deltachat--list-avatar item) "")))
                             (list (if name-face (propertize name 'face name-face) name)
                                   (propertize (replace-regexp-in-string "\n" " " summary) 'face 'shadow))))
                      entries)))))))
    (nreverse entries)))

(defun deltachat-list-refresh ()
  "Load the chat list again.
Called by hand, it first tells core that the network may have changed,
as after waking up, so that it reconnects right away."
  (interactive)
  (when (called-interactively-p 'any) (deltachat--maybe-network))
  (setq deltachat--list-stale t)
  (deltachat--refresh-list-async))

(defun deltachat--list-buffer ()
  "Return the chat list buffer, which holds the connection to the server."
  (let ((buf (get-buffer-create "*deltachat*")))
    (with-current-buffer buf
      (unless (derived-mode-p 'deltachat-list-mode) (deltachat-list-mode)))
    buf))

(defun deltachat--list-killed ()
  "Stop the server cleanly when the buffer holding it goes."
  (when (and (processp deltachat--process) (process-live-p deltachat--process)
             (eq (process-buffer deltachat--process) (current-buffer)))
    (deltachat-quit)))

(defun deltachat-list ()
  "Show the chats of all profiles."
  (interactive)
  (deltachat-start)
  (let ((buf (deltachat--list-buffer)))
    (pop-to-buffer-same-window buf)
    (deltachat-list-refresh)
    (unless (deltachat--accounts)
      (message "No profile in %s: M-x deltachat-import-backup, deltachat-add-second-device or deltachat-create-profile"
               deltachat-accounts-dir))
    buf))

(defun deltachat-list-open ()
  "Open the chat on this line."
  (interactive)
  (pcase-let ((`(,account . ,chat) (deltachat--list-chat-at-point)))
    (deltachat-open-chat account chat)))

(defun deltachat-list-accept ()
  "Accept the contact request on this line."
  (interactive)
  (pcase-let ((`(,account . ,chat) (deltachat--list-chat-at-point)))
    (deltachat-call-sync "accept_chat" account chat)
    (deltachat-list-refresh)))

;;;; Forwarding

(defvar-local deltachat--forward nil
  "In a list to forward to, (ACCOUNT . IDS): the messages IDS of ACCOUNT.")

(defvar deltachat-forward-mode-map (make-sparse-keymap) "Keymap of `deltachat-forward-mode'.")

(let ((map deltachat-forward-mode-map))
  (set-keymap-parent map tabulated-list-mode-map)
  (define-key map (kbd "RET") #'deltachat-forward-here)
  (define-key map (kbd "TAB") #'deltachat-list-toggle-profile)
  (define-key map (kbd "/") #'deltachat-forward-search)
  (define-key map (kbd "g") #'deltachat-forward-refresh)
  (define-key map (kbd "q") #'deltachat-forward-cancel))

(define-derived-mode deltachat-forward-mode tabulated-list-mode "Delta Chat forward"
  "The chats of all profiles to forward messages to.
\\{deltachat-forward-mode-map}"
  (setq tabulated-list-padding 1))

(defun deltachat--msgs-in (beg end)
  "Return the ids of the messages from BEG to END, oldest first."
  (let ((pos beg) ids)
    (while (< pos end)
      (let ((id (get-text-property pos 'deltachat-msg)))
        (when (and id (not (memql id ids))) (push id ids)))
      (setq pos (next-single-property-change pos 'deltachat-msg nil end)))
    (nreverse ids)))

(defun deltachat-forward ()
  "Forward the message at point, or the marked ones, or those in the region.
The chat is chosen in a list of the chats of all profiles that can be
written to; RET there forwards.  Return that list."
  (interactive)
  (prog1 (deltachat--forward-list deltachat--account (deltachat--msg-targets))
    (deactivate-mark)))

(defun deltachat--forward-list (account ids)
  "Show the chats to forward the messages IDS of ACCOUNT to, and return them."
  (let ((buf (get-buffer-create "*dc forward*")))
    (with-current-buffer buf
      (deltachat-forward-mode)
      (setq deltachat--forward (cons account ids)
            mode-name (format "Forward %s" (deltachat--count-of (length ids) "%d message" "%d messages"))))
    (pop-to-buffer buf)
    (deltachat--refresh-list-async buf)
    (message "RET on a chat forwards there, / searches, q cancels")
    buf))

(defvar-local deltachat--share nil
  "In a list to share to, the message whose text and file go into the draft.")

(defun deltachat-share ()
  "Share the message at point: its text and file become the draft of a chat.
The chat is chosen as for forwarding; nothing is sent until RET there."
  (interactive)
  (let* ((msg (deltachat--fetch deltachat--account (deltachat--msg-at-point)))
         (text (alist-get 'text msg)))
    (unless (or (alist-get 'file msg) (and text (not (string-empty-p text))))
      (user-error "This message has neither text nor a file"))
    (let ((buf (deltachat-forward)))
      (with-current-buffer buf
        (setq deltachat--share msg mode-name "Share 1 message"))
      (message "RET on a chat puts the message into its draft, / searches, q cancels")
      buf)))

(defun deltachat--share-into (buf msg)
  "Put the text and the file of MSG into the input of the chat BUF.
Text typed there already stays, the shared text after it."
  (with-current-buffer buf
    (let ((text (alist-get 'text msg)))
      (goto-char (point-max))
      (when (and text (not (string-empty-p text)))
        (unless (= (point) deltachat--input-marker) (insert "\n"))
        (insert text))
      (when (alist-get 'file msg)
        (deltachat--set-attachment (cons (alist-get 'file msg)
                                         (or (alist-get 'fileName msg) (file-name-nondirectory (alist-get 'file msg))))
                                   (and (equal (alist-get 'viewType msg) "Vcard") (alist-get 'vcardContact msg))))
      (goto-char (point-max)))))

(defun deltachat-forward-here ()
  "Forward the messages to the chat on this line, and open it.
Sharing puts the message into the draft there instead."
  (interactive)
  (pcase-let* ((`(,account . ,chat) (deltachat--list-chat-at-point))
               (`(,from . ,ids) deltachat--forward)
               (share deltachat--share)
               (full (deltachat-call-sync "get_full_chat_by_id" account chat)))
    (unless (eq (alist-get 'canSend full) t) (user-error "Cannot write to %s" (alist-get 'name full)))
    (if share
        (progn
          (quit-window t)
          (deltachat--share-into (deltachat-open-chat account chat) share)
          (message "Shared into the draft of %s; RET sends it" (alist-get 'name full)))
      (if (eql account from)
          (deltachat-call-sync "forward_messages" from (vconcat ids) chat)
        (deltachat-call-sync "forward_messages_to_account" from (vconcat ids) account chat))
      (quit-window t)
      (deltachat-open-chat account chat)
      (message "Forwarded %s to %s" (deltachat--count-of (length ids) "%d message" "%d messages")
               (alist-get 'name full)))))

(defun deltachat-forward-search (query)
  "Show only the chats matching QUERY; an empty QUERY shows all chats."
  (interactive (list (read-string "Search chats (empty shows all): ")))
  (setq deltachat--list-query (unless (string-empty-p (string-trim query)) (string-trim query)))
  (deltachat--refresh-list-async (current-buffer)))

(defun deltachat-forward-refresh ()
  "Load the chats to forward to again."
  (interactive)
  (deltachat--refresh-list-async (current-buffer)))

(defun deltachat-forward-cancel ()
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

(defconst deltachat--webxdc-helper "# deltachat-webxdc.py -- runs one webxdc app of deltachat.el in a window.
#
# Started by Emacs as: python deltachat-webxdc.py APP.xdc CONFIG-JSON
# It shows the app in a sandboxed Qt WebEngine view: the files come from
# the zip under the webxdc: scheme, every other request is blocked, and
# WebRTC has no way out.  The webxdc API is a script in the page that
# talks to this program over a web channel, and this program to Emacs over
# stdin and stdout, one JSON object per line; Emacs talks to core.
#
# Written without double quotes and backslashes, so that it can live in
# an Emacs Lisp string.

import base64, json, mimetypes, os, sys, threading, zipfile

NL = chr(10)
# WebRTC may only go through the proxy, which is not there
CHROMIUM = ['--webrtc-ip-handling-policy=disable_non_proxied_udp', '--force-webrtc-ip-handling-policy',
            '--proxy-server=socks5://127.0.0.1:9', '--proxy-bypass-list=<-loopback>']

from PySide6.QtCore import QByteArray, QBuffer, QFile, QIODevice, QObject, QUrl, Signal, Slot
from PySide6.QtNetwork import QNetworkProxy
from PySide6.QtWebChannel import QWebChannel
from PySide6.QtWebEngineCore import (QWebEnginePage, QWebEngineProfile, QWebEngineScript,
                                     QWebEngineSettings, QWebEngineUrlRequestInterceptor,
                                     QWebEngineUrlRequestJob, QWebEngineUrlScheme,
                                     QWebEngineUrlSchemeHandler)
from PySide6.QtWebEngineWidgets import QWebEngineView
from PySide6.QtWidgets import QApplication, QFileDialog, QMainWindow

ALLOWED = ('webxdc', 'data', 'blob')
# a second wall after the interceptor; Q is the single quote CSP needs
Q = bytes([39])
CSP = b'default-src webxdc: data: blob: ' + Q + b'unsafe-inline' + Q + b' ' + Q + b'unsafe-eval' + Q


class Page(QWebEnginePage):
    # what the app logs goes to Emacs, for its log and for tests
    def javaScriptConsoleMessage(self, level, text, line, source):
        emit({'op': 'console', 'text': text})

# WebRTC could reach the internet past everything else, so it goes, in every frame
NO_WEBRTC = '''
(function () {
  var names = ['RTCPeerConnection', 'webkitRTCPeerConnection', 'RTCDataChannel', 'RTCIceCandidate',
               'RTCSessionDescription', 'RTCRtpSender', 'RTCRtpReceiver', 'RTCRtpTransceiver',
               'RTCIceTransport', 'RTCDtlsTransport', 'RTCSctpTransport', 'RTCCertificate',
               'RTCEncodedAudioFrame', 'RTCEncodedVideoFrame', 'RTCRtpScriptTransform'];
  function scrub(w) {
    try {
      if (!w || w.__noWebrtc) return;
      names.forEach(function (name) {
        try { Object.defineProperty(w, name, {value: undefined, writable: false, configurable: false}); }
        catch (e) {}
      });
      Object.defineProperty(w, '__noWebrtc', {value: true});
      w.open = function () { return null; };
      for (var i = 0; i < w.length; i++) scrub(w[i]);
    } catch (e) {}
  }
  scrub(window);
  // frames without a document of their own, like about:blank, get no user
  // scripts; every way the page can add one scrubs the frames right after
  function scrubAll() { for (var i = 0; i < window.length; i++) scrub(window[i]); }
  function wrap(proto, name) {
    var d = Object.getOwnPropertyDescriptor(proto, name);
    if (!d) return;
    if (typeof d.value === 'function') {
      var f = d.value;
      d.value = function () { var r = f.apply(this, arguments); scrubAll(); return r; };
    } else if (d.set) {
      var set = d.set;
      d.set = function (v) { set.call(this, v); scrubAll(); };
    }
    Object.defineProperty(proto, name, d);
  }
  [[Node.prototype, ['appendChild', 'insertBefore', 'replaceChild']],
   [Element.prototype, ['append', 'prepend', 'after', 'before', 'replaceWith', 'replaceChildren',
                        'insertAdjacentElement', 'insertAdjacentHTML', 'innerHTML', 'outerHTML',
                        'setHTMLUnsafe']],
   [ShadowRoot.prototype, ['innerHTML', 'setHTMLUnsafe']],
   [Document.prototype, ['write', 'writeln', 'append', 'prepend', 'replaceChildren']],
   [Range.prototype, ['insertNode', 'surroundContents']]].forEach(function (pair) {
     pair[1].forEach(function (name) { wrap(pair[0], name); });
  });
  ['contentWindow', 'contentDocument'].forEach(function (name) {
    var d = Object.getOwnPropertyDescriptor(HTMLIFrameElement.prototype, name);
    var get = d.get;
    d.get = function () { var r = get.call(this); scrubAll(); return r; };
    Object.defineProperty(HTMLIFrameElement.prototype, name, d);
  });
  new MutationObserver(scrubAll).observe(document, {childList: true, subtree: true});
})();
'''

SHIM = '''
(function () {
  var config = CONFIG_JSON, bridge = null, queue = [], pending = {}, next = 1;
  var listener = null, serial = 0, fetching = null, again = false, realtime = null;
  function post(m) { if (bridge) bridge.send(JSON.stringify(m)); else queue.push(m); }
  function call(op, args) {
    return new Promise(function (resolve, reject) {
      var id = next++; pending[id] = [resolve, reject]; args.op = op; args.id = id; post(args);
    });
  }
  function fetchUpdates() {
    if (!listener) return Promise.resolve();
    if (fetching) { again = true; return fetching; }
    fetching = call('getUpdates', {serial: serial}).then(function (updates) {
      updates.forEach(function (u) { serial = u.serial; listener(u); });
      fetching = null;
      if (again) { again = false; return fetchUpdates(); }
    });
    return fetching;
  }
  function toBase64(bytes) {
    var s = ''; for (var i = 0; i < bytes.length; i++) s += String.fromCharCode(bytes[i]);
    return btoa(s);
  }
  function fromBase64(b64) {
    var s = atob(b64), bytes = new Uint8Array(s.length);
    for (var i = 0; i < s.length; i++) bytes[i] = s.charCodeAt(i);
    return bytes;
  }
  new QWebChannel(qt.webChannelTransport, function (channel) {
    bridge = channel.objects.bridge;
    bridge.deliver.connect(function (text) {
      var m = JSON.parse(text);
      if (m.op === 'result' && pending[m.id]) {
        var p = pending[m.id]; delete pending[m.id];
        if (m.error) p[1](new Error(m.error)); else p[0](m.result);
      } else if (m.op === 'updates') { fetchUpdates(); }
      else if (m.op === 'realtime' && realtime) { realtime(new Uint8Array(m.data)); }
    });
    queue.forEach(function (m) { bridge.send(JSON.stringify(m)); }); queue = [];
  });
  window.webxdc = {
    selfAddr: config.selfAddr,
    selfName: config.selfName,
    sendUpdateInterval: 1000,
    sendUpdateMaxSize: 128000,
    setUpdateListener: function (cb, startSerial) {
      listener = cb; serial = startSerial || 0; return fetchUpdates();
    },
    sendUpdate: function (update, descr) {
      post({op: 'sendUpdate', update: update, descr: descr || ''});
    },
    sendToChat: function (content) {
      var file = content.file;
      function send(b64) {
        return call('sendToChat', {text: content.text || null,
                                   file: file ? {name: file.name, base64: b64} : null});
      }
      if (!file) return send(null);
      if (file.base64 !== undefined) return send(file.base64);
      if (file.plainText !== undefined) return send(toBase64(new TextEncoder().encode(file.plainText)));
      return file.blob.arrayBuffer().then(function (b) { return send(toBase64(new Uint8Array(b))); });
    },
    importFiles: function (filter) {
      return call('importFiles', {filter: filter || {}}).then(function (files) {
        return files.map(function (f) { return new File([fromBase64(f.base64)], f.name); });
      });
    },
    joinRealtimeChannel: function () {
      post({op: 'joinRealtime'});
      return {
        setListener: function (cb) { realtime = cb; },
        send: function (data) { post({op: 'sendRealtime', data: Array.from(data)}); },
        leave: function () { realtime = null; post({op: 'leaveRealtime'}); }
      };
    }
  };
})();
'''


def emit(message):
    sys.stdout.write(json.dumps(message) + NL)
    sys.stdout.flush()


class Files(QWebEngineUrlSchemeHandler):
    # the files of the app, from its zip
    def __init__(self, path, parent):
        super().__init__(parent)
        self.zip = zipfile.ZipFile(path)

    def requestStarted(self, job):
        name = job.requestUrl().path().lstrip('/') or 'index.html'
        if name == 'webxdc.js':
            # the API is in the page already, before the app runs
            data, mime = b'', 'text/javascript'
        else:
            try:
                data = self.zip.read(name)
            except KeyError:
                job.fail(QWebEngineUrlRequestJob.Error.UrlNotFound)
                return
            mime = mimetypes.guess_type(name)[0] or 'application/octet-stream'
        # inherited by frames without a document of their own, like about:blank
        job.setAdditionalResponseHeaders({QByteArray(b'Content-Security-Policy'): [QByteArray(CSP)]})
        buffer = QBuffer(job)
        buffer.setData(QByteArray(data))
        buffer.open(QIODevice.OpenModeFlag.ReadOnly)
        job.reply(QByteArray(mime.encode()), buffer)


class Sandbox(QWebEngineUrlRequestInterceptor):
    # nothing leaves the app: no internet, no local files
    def interceptRequest(self, info):
        if info.requestUrl().scheme() not in ALLOWED:
            info.block(True)


class Bridge(QObject):
    deliver = Signal(str)
    from_emacs = Signal(str)

    def __init__(self, window):
        super().__init__()
        self.window = window
        self.from_emacs.connect(self.handle)

    @Slot(str)
    def send(self, text):
        message = json.loads(text)
        if message.get('op') == 'importFiles':
            self.deliver.emit(json.dumps({'op': 'result', 'id': message['id'],
                                          'result': self.import_files(message.get('filter', {}))}))
        else:
            emit(message)

    def import_files(self, filter):
        patterns = ' '.join('*' + e if e.startswith('.') else e
                            for e in (filter.get('extensions') or filter.get('mimeTypes') or []))
        if filter.get('multiple'):
            names = QFileDialog.getOpenFileNames(self.window, 'Import', '', patterns)[0]
        else:
            name = QFileDialog.getOpenFileName(self.window, 'Import', '', patterns)[0]
            names = [name] if name else []
        files = []
        for name in names:
            with open(name, 'rb') as f:
                files.append({'name': os.path.basename(name),
                              'base64': base64.b64encode(f.read()).decode()})
        return files

    @Slot(str)
    def handle(self, line):
        message = json.loads(line)
        if message.get('op') == 'raise':
            self.window.show()
            self.window.raise_()
            self.window.activateWindow()
        elif message.get('op') == 'close':
            self.window.close()
        else:
            self.deliver.emit(line)


def read_emacs(bridge):
    for line in sys.stdin:
        if line.strip():
            bridge.from_emacs.emit(line.strip())
    # Emacs went away
    bridge.from_emacs.emit(json.dumps({'op': 'close'}))


def main():
    path, config = sys.argv[1], json.loads(sys.argv[2])
    scheme = QWebEngineUrlScheme(b'webxdc')
    scheme.setSyntax(QWebEngineUrlScheme.Syntax.Host)
    scheme.setFlags(QWebEngineUrlScheme.Flag.SecureScheme)
    QWebEngineUrlScheme.registerScheme(scheme)
    # the Chromium switches go on the command line, where Qt WebEngine reads them
    app = QApplication(sys.argv[:1] + CHROMIUM)
    # whatever finds a way past the interceptor meets a proxy that is not there
    QNetworkProxy.setApplicationProxy(QNetworkProxy(QNetworkProxy.ProxyType.Socks5Proxy, '127.0.0.1', 9))

    profile = QWebEngineProfile(config['profile'], app)
    profile.setPersistentStoragePath(config['storage'])
    profile.setHttpCacheType(QWebEngineProfile.HttpCacheType.NoCache)
    sandbox = Sandbox(profile)
    profile.setUrlRequestInterceptor(sandbox)
    files = Files(path, profile)
    profile.installUrlSchemeHandler(b'webxdc', files)

    qwebchannel = QFile(':/qtwebchannel/qwebchannel.js')
    qwebchannel.open(QIODevice.OpenModeFlag.ReadOnly)
    script = QWebEngineScript()
    script.setName('webxdc')
    script.setSourceCode(bytes(qwebchannel.readAll()).decode() +
                         SHIM.replace('CONFIG_JSON', json.dumps({'selfAddr': config['selfAddr'],
                                                                 'selfName': config['selfName']})))
    script.setInjectionPoint(QWebEngineScript.InjectionPoint.DocumentCreation)
    script.setWorldId(QWebEngineScript.ScriptWorldId.MainWorld)
    script.setRunsOnSubFrames(False)
    profile.scripts().insert(script)
    guard = QWebEngineScript()
    guard.setName('no-webrtc')
    guard.setSourceCode(NO_WEBRTC)
    guard.setInjectionPoint(QWebEngineScript.InjectionPoint.DocumentCreation)
    guard.setWorldId(QWebEngineScript.ScriptWorldId.MainWorld)
    guard.setRunsOnSubFrames(True)
    profile.scripts().insert(guard)

    window = QMainWindow()
    window.setWindowTitle(config['title'])
    window.resize(480, 720)
    view = QWebEngineView(window)
    page = Page(profile, view)
    settings = page.settings()
    settings.setAttribute(QWebEngineSettings.WebAttribute.LocalContentCanAccessRemoteUrls, False)
    settings.setAttribute(QWebEngineSettings.WebAttribute.LocalContentCanAccessFileUrls, False)
    settings.setAttribute(QWebEngineSettings.WebAttribute.PluginsEnabled, False)
    settings.setAttribute(QWebEngineSettings.WebAttribute.DnsPrefetchEnabled, False)
    bridge = Bridge(window)
    channel = QWebChannel(page)
    channel.registerObject('bridge', bridge)
    page.setWebChannel(channel)
    view.setPage(page)
    window.setCentralWidget(view)
    page.loadFinished.connect(lambda ok: emit({'op': 'loaded', 'ok': ok}))
    view.load(QUrl('webxdc://app/index.html'))
    window.show()
    threading.Thread(target=read_emacs, args=(bridge,), daemon=True).start()
    code = app.exec()
    # the page and the profile go before the application
    del view, page
    sys.exit(code)


main()
"
  "The Python program that runs one app; see its first lines.")

(defvar deltachat--apps (make-hash-table :test #'equal)
  "The running apps, (ACCOUNT . MSG) to their process.")

(defvar deltachat--webxdc-helper-file nil "Where the helper was written for this session.")
(defvar deltachat--webxdc-python-found nil "The Python found to run apps, once looked for.")

(defun deltachat--webxdc-python ()
  "Return the command running the helper, looking for one the first time."
  (or deltachat-webxdc-python
      deltachat--webxdc-python-found
      (setq deltachat--webxdc-python-found
            (or (seq-some (lambda (name)
                            (when-let* ((python (executable-find name)))
                              (and (eql 0 (call-process python nil nil nil "-c"
                                                        "import PySide6.QtWebEngineWidgets"))
                                   (list python))))
                          '("python3" "python"))
                (when-let* ((uv (executable-find "uv")))
                  (list uv "run" "--quiet" "--no-project" "--with" "PySide6" "python"))
                (user-error "Apps need Python with PySide6: pip install PySide6, or install uv")))))

(defun deltachat--webxdc-helper-file ()
  (unless (and deltachat--webxdc-helper-file (file-exists-p deltachat--webxdc-helper-file))
    (setq deltachat--webxdc-helper-file
          (make-temp-file "deltachat-webxdc-" nil ".py" deltachat--webxdc-helper)))
  deltachat--webxdc-helper-file)

(defun deltachat-open-app ()
  "Run the app (webxdc) of the message at point in a window of its own.
It runs already, its window comes to the front."
  (interactive)
  (let* ((account deltachat--account)
         (msg (deltachat--msg-at-point))
         (key (cons account msg))
         (proc (gethash key deltachat--apps)))
    (if (and (processp proc) (process-live-p proc))
        (deltachat--app-send account msg '((op . "raise")))
      (let* ((data (deltachat--fetch account msg))
             (file (or (alist-get 'file data) (user-error "This message has no app")))
             (info (deltachat-call-sync "get_webxdc_info" account msg))
             (title (string-join (delq nil (list (alist-get 'name info)
                                                 (let ((doc (alist-get 'document info)))
                                                   (and doc (not (string-empty-p doc)) doc))))
                                 " - "))
             (config `((title . ,title)
                       (selfAddr . ,(alist-get 'selfAddr info))
                       (selfName . ,(or (deltachat-call-sync "get_config" account "displayname")
                                        (alist-get 'selfAddr info)))
                       (profile . ,(format "webxdc-%d-%d" account msg))
                       (storage . ,(expand-file-name (format "webxdc/%d-%d" account msg)
                                                     (deltachat--accounts-dir)))))
             (command (append (deltachat--webxdc-python)
                              (list (deltachat--webxdc-helper-file) file (json-serialize config))))
             (partial nil))
        (setq proc (make-process
                    :name (format "dc-app %s" title) :command command :connection-type 'pipe
                    :coding 'utf-8-unix :noquery t
                    :stderr (get-buffer-create " *deltachat-app-stderr*")
                    :filter (lambda (_proc string)
                              (let ((data (concat partial string)) (start 0) end)
                                (while (setq end (string-search "\n" data start))
                                  (when (> end start)
                                    (deltachat--app-message account msg (substring data start end)))
                                  (setq start (1+ end)))
                                (setq partial (substring data start))))
                    :sentinel (lambda (proc _event)
                                (unless (process-live-p proc)
                                  (when (eq (gethash key deltachat--apps) proc) (remhash key deltachat--apps))
                                  (ignore-errors (deltachat-call "leave_webxdc_realtime" (list account msg)))))))
        (puthash key proc deltachat--apps)
        (message "Starting %s%s" title
                 (if (member "--with" (deltachat--webxdc-python))
                     "; the first time, uv fetches PySide6, which takes a while" ""))
        proc))))

(defun deltachat--app-send (account msg message)
  "Send MESSAGE, an alist, to the app MSG of ACCOUNT if it runs."
  (let ((proc (gethash (cons account msg) deltachat--apps)))
    (when (and (processp proc) (process-live-p proc))
      (process-send-string proc (concat (if (stringp message) message (json-serialize message)) "\n")))))

(defun deltachat--app-message (account msg line)
  "Act on LINE from the app MSG of ACCOUNT: a call of the webxdc API."
  (let* ((m (condition-case nil
                (json-parse-string line :object-type 'alist :array-type 'array
                                   :null-object :null :false-object :false)
              (error nil)))
         (op (alist-get 'op m))
         (id (alist-get 'id m))
         (reply (lambda (result) (deltachat--app-send account msg `((op . "result") (id . ,id) (result . ,result))))))
    (pcase op
      ("sendUpdate"
       (deltachat-call "send_webxdc_status_update"
                       (list account msg (json-serialize (alist-get 'update m))
                             (let ((d (alist-get 'descr m))) (if (stringp d) d :null)))))
      ("getUpdates"
       (deltachat-call "get_webxdc_status_updates" (list account msg (alist-get 'serial m))
                       ;; core hands over the updates as JSON text, passed on as it is
                       (lambda (json)
                         (deltachat--app-send account msg (format "{\"op\":\"result\",\"id\":%d,\"result\":%s}"
                                                                  id json)))))
      ("sendToChat" (deltachat--app-send-to-chat account m) (funcall reply t))
      ("joinRealtime" (deltachat-call "send_webxdc_realtime_advertisement" (list account msg)))
      ("sendRealtime" (deltachat-call "send_webxdc_realtime_data" (list account msg (alist-get 'data m))))
      ("leaveRealtime" (deltachat-call "leave_webxdc_realtime" (list account msg)))
      ("console" (deltachat--log "app %d: %s" msg (alist-get 'text m)))
      (_ (deltachat--log "app %d: %s" msg line)))))

(defun deltachat--app-send-to-chat (account m)
  "Let the user choose a chat whose draft gets the text and file the app M sends."
  (let* ((file (alist-get 'file m))
         (text (alist-get 'text m))
         (path (when (and (consp file) (stringp (alist-get 'name file)))
                 (let ((path (expand-file-name (file-name-nondirectory (alist-get 'name file))
                                               (make-temp-file "deltachat-app-" t))))
                   (let ((coding-system-for-write 'no-conversion))
                     (write-region (base64-decode-string (alist-get 'base64 file)) nil path nil 'silent))
                   path)))
         (shared `((text . ,(and (stringp text) text)) (file . ,path)
                   (fileName . ,(and path (file-name-nondirectory path))))))
    (with-current-buffer (deltachat--forward-list account nil)
      (setq deltachat--share shared mode-name "Share from the app"))
    (select-frame-set-input-focus (selected-frame))
    (message "RET on a chat puts what the app sends into its draft, q cancels")))

;;;; Sharing a contact

(defvar deltachat-contact-pick-mode-map (make-sparse-keymap) "Keymap of `deltachat-contact-pick-mode'.")

(let ((map deltachat-contact-pick-mode-map))
  (set-keymap-parent map tabulated-list-mode-map)
  (define-key map (kbd "RET") #'deltachat-contact-pick))

(define-derived-mode deltachat-contact-pick-mode tabulated-list-mode "Delta Chat share contact"
  "Contacts to share in a chat; RET attaches the one on the line as a vCard.
\\{deltachat-contact-pick-mode-map}"
  (setq tabulated-list-padding 1))

(defvar-local deltachat--pick-chat nil "The chat buffer the picked contact goes to.")

(defun deltachat-attach-contact ()
  "Choose a contact to share in this chat; its vCard waits above the prompt."
  (interactive)
  (let* ((chat (current-buffer))
         (account deltachat--account)
         (images (deltachat--list-images-p))
         ;; DC_GCL_ADD_SELF, to share my own contact too
         (contacts (deltachat-call-sync "get_contacts" account 2 :null))
         (buf (get-buffer-create (format "*dc share contact: %s*" (alist-get 'name deltachat--info)))))
    (unless contacts (user-error "No contacts yet"))
    (with-current-buffer buf
      (deltachat-contact-pick-mode)
      (setq deltachat--account account deltachat--pick-chat chat)
      (setq tabulated-list-format (deltachat--contact-format "Contact" images)
            tabulated-list-entries
            (mapcar (lambda (c) (list (alist-get 'id c) (deltachat--contact-cells c images))) contacts))
      (tabulated-list-init-header)
      (tabulated-list-print))
    (pop-to-buffer buf)
    (message "RET attaches the contact on the line")
    buf))

(defun deltachat-contact-pick ()
  "Attach the vCard of the contact on this line to the chat, and go there."
  (interactive)
  (let* ((contact (or (tabulated-list-get-id) (user-error "No contact here")))
         (account deltachat--account)
         (chat deltachat--pick-chat)
         (vcard (deltachat-call-sync "make_vcard" account (vector contact)))
         (name (deltachat--entry-column "Contact"))
         (file (expand-file-name (concat (replace-regexp-in-string "[/\\\0:*?\"<>|]" "_" name) ".vcf")
                                 (make-temp-file "deltachat-vcard-" t))))
    (unless (buffer-live-p chat) (user-error "The chat is closed"))
    (let ((coding-system-for-write 'utf-8-unix)) (write-region vcard nil file nil 'silent))
    (let ((parsed (car (deltachat-call-sync "parse_vcard" file))))
      (quit-window t)
      (pop-to-buffer chat)
      (with-current-buffer chat
        (deltachat--set-attachment (cons file (file-name-nondirectory file)) (or parsed `((displayName . ,name))))
        (goto-char (point-max))))))

;;;; The contact list

(defvar deltachat-contacts-mode-map (make-sparse-keymap) "Keymap of `deltachat-contacts-mode'.")

(let ((map deltachat-contacts-mode-map))
  (set-keymap-parent map tabulated-list-mode-map)
  (define-key map (kbd "RET") #'deltachat-contacts-open)
  (define-key map (kbd "TAB") #'deltachat-list-toggle-profile)
  (define-key map (kbd "g") #'deltachat-contacts-refresh)
  (define-key map (kbd "/") #'deltachat-contacts-search)
  (define-key map (kbd "B") #'deltachat-contacts-toggle-blocked)
  (define-key map (kbd "b") #'deltachat-contacts-block))

(defvar-local deltachat--contacts-query nil "What the contact list is narrowed to.")
(defvar-local deltachat--contacts-blocked nil "Whether the contact list shows the blocked ones.")

(define-derived-mode deltachat-contacts-mode tabulated-list-mode "Delta Chat contacts"
  "The contacts of all Delta Chat profiles; RET opens the chat with one.
\\{deltachat-contacts-mode-map}"
  (setq tabulated-list-padding 1)
  (setq-local revert-buffer-function (lambda (&rest _) (deltachat-contacts-refresh))))

(defvar-local deltachat--contacts-loaded nil
  "The contacts last loaded, each (ACCOUNT . CONTACTS), so that hiding and
showing a profile asks the server for nothing.")

(defun deltachat--contact-section (account contacts columns images several collapsed)
  "Return the entries of the CONTACTS of ACCOUNT in COLUMNS.
With SEVERAL profiles a header goes over them, and COLLAPSED leaves them out;
with IMAGES, a column of contact images goes in front of the names."
  (append (when several
            (list (list (list :profile (car account))
                        (vconcat (list (deltachat--profile-header
                                        account images collapsed
                                        (deltachat--count-of (length contacts) "%d contact" "%d contacts")))
                                 (make-list (1- columns) "")))))
          (unless (and several collapsed)
            (mapcar (lambda (contact)
                      (list (cons (car account) (alist-get 'id contact)) (deltachat--contact-cells contact images)))
                    contacts))))

(defun deltachat--contact-at-point ()
  "Return (ACCOUNT . CONTACT) of this line; a profile header is refused."
  (let ((id (or (tabulated-list-get-id) (user-error "No contact here"))))
    (when (keywordp (car id)) (user-error "That is a profile, not a contact"))
    id))

(defun deltachat--contacts-of (account query blocked k)
  "Call K with the contacts of ACCOUNT that the list shows.
Those are the BLOCKED ones or the others, matching QUERY."
  (if (not blocked)
      ;; DC_GCL_ADD_SELF: myself at the end, RET there opens Saved messages
      (deltachat--call-k "get_contacts" (list account 2 (or query :null)) k)
    ;; core searches only the unblocked ones, so the blocked are searched here
    (deltachat--call-k
     "get_blocked_contacts" (list account)
     (lambda (contacts)
       (funcall k (seq-filter (lambda (contact)
                                (or (null query)
                                    (cl-some (lambda (field)
                                               (string-match-p (regexp-quote query) (or (alist-get field contact) "")))
                                             '(displayName address))))
                              contacts))))))

(defun deltachat--contacts-mode-name ()
  (setq mode-name (concat "Delta Chat contacts"
                          (when deltachat--contacts-blocked "[blocked]")
                          (when deltachat--contacts-query (format "[%s]" deltachat--contacts-query)))))

(defun deltachat-contacts-toggle-blocked ()
  "Show only the blocked contacts, or the others again."
  (interactive)
  (setq deltachat--contacts-blocked (not deltachat--contacts-blocked))
  (deltachat--contacts-mode-name)
  (deltachat-contacts-refresh))

(defun deltachat-contacts-block ()
  "Block the contact on this line, after asking; unblock it if it is blocked."
  (interactive)
  (pcase-let* ((`(,account . ,contact) (deltachat--contact-at-point))
               (name (deltachat--entry-column "Contact")))
    (when (eql contact 1) (user-error "That is you"))
    (cond (deltachat--contacts-blocked
           (deltachat-call-sync "unblock_contact" account contact)
           (message "Unblocked %s" name))
          ((y-or-n-p (format "Block %s? No messages from them will reach you. " name))
           (deltachat-call-sync "block_contact" account contact)
           (message "Blocked %s" name)))
    (deltachat-contacts-refresh)))

(defun deltachat-contacts-refresh ()
  "Load the contact list again, from all profiles at once."
  (interactive)
  (let ((buf (current-buffer))
        (accounts (deltachat--accounts))
        (query deltachat--contacts-query)
        (blocked deltachat--contacts-blocked))
    (deltachat--gather
     (mapcar (lambda (account) (lambda (k) (deltachat--contacts-of (car account) query blocked k))) accounts)
     (lambda (lists)
       (deltachat--in buf
         (setq deltachat--contacts-loaded (cl-mapcar #'cons accounts lists))
         (deltachat--print-contacts))))))

(defun deltachat--print-contacts ()
  "Show the contacts last loaded."
  (let* ((accounts (mapcar #'car deltachat--contacts-loaded))
         (several (cdr accounts))
         (images (deltachat--list-images-p))
         (format (deltachat--contact-format "Contact" images))
         (filtered (or deltachat--contacts-query deltachat--contacts-blocked))
         (gc-cons-threshold (max gc-cons-threshold 50000000)))
    (setq tabulated-list-format format
          tabulated-list-printer #'deltachat--list-print-entry
          deltachat--list-colors
          (and several
               (mapcar (lambda (a) (cons (car a) (alist-get 'color (gethash (car a) deltachat--account-infos))))
                       accounts))
          deltachat--list-section
          (and several
               (lambda (id collapsed)
                 (let ((loaded (seq-find (lambda (l) (eql (caar l) id)) deltachat--contacts-loaded)))
                   (deltachat--contact-section (car loaded) (cdr loaded) (length format) images t collapsed)))))
    (setq tabulated-list-entries
          (cl-loop for (account . contacts) in deltachat--contacts-loaded
                   unless (and several filtered (null contacts))
                   append (deltachat--contact-section account contacts (length format) images several
                                                      (memql (car account) deltachat--list-collapsed))))
    (tabulated-list-init-header)
    (deltachat--print-keeping-place)))

(defun deltachat-contacts ()
  "Show the contacts of all profiles; RET on one opens the chat with it."
  (interactive)
  (deltachat-start)
  (let ((buf (get-buffer-create "*deltachat contacts*")))
    (with-current-buffer buf
      (unless (derived-mode-p 'deltachat-contacts-mode) (deltachat-contacts-mode))
      (deltachat-contacts-refresh))
    (pop-to-buffer-same-window buf)
    buf))

(defun deltachat-contacts-search (query)
  "Show only the contacts matching QUERY; an empty QUERY shows all."
  (interactive (list (read-string "Search contacts (empty shows all): ")))
  (setq deltachat--contacts-query (unless (string-empty-p (string-trim query)) (string-trim query)))
  (deltachat--contacts-mode-name)
  (deltachat-contacts-refresh))

(defun deltachat-contacts-open ()
  "Open the chat with the contact on this line, making it if needed.
On a profile header, hide or show its contacts."
  (interactive)
  (if (keywordp (car-safe (tabulated-list-get-id)))
      (deltachat-list-toggle-profile)
    (pcase-let ((`(,account . ,contact) (deltachat--contact-at-point)))
      (deltachat-open-chat account (deltachat-call-sync "create_chat_by_contact_id" account contact)))))

;;;; The member list of a group or channel

(defvar deltachat-members-mode-map (make-sparse-keymap) "Keymap of `deltachat-members-mode'.")

(let ((map deltachat-members-mode-map))
  (set-keymap-parent map tabulated-list-mode-map)
  (define-key map (kbd "RET") #'deltachat-members-open)
  (define-key map (kbd "d") #'deltachat-members-remove)
  (define-key map (kbd "a") #'deltachat-members-add)
  (define-key map (kbd "g") #'deltachat-members-refresh))

(define-derived-mode deltachat-members-mode tabulated-list-mode "Delta Chat members"
  "The members of a group or channel; RET opens the chat with one, d removes one.
\\{deltachat-members-mode-map}"
  (setq tabulated-list-padding 1)
  (setq-local revert-buffer-function (lambda (&rest _) (deltachat-members-refresh))))

(defun deltachat-members ()
  "Show the members of this group or channel."
  (interactive)
  (unless (member (alist-get 'chatType deltachat--info) '("Group" "OutBroadcast"))
    (user-error "Only groups and your own channels have a member list"))
  (let ((account deltachat--account) (chat deltachat--chat)
        (buf (get-buffer-create (format "*dc members: %s*" (alist-get 'name deltachat--info)))))
    (with-current-buffer buf
      (deltachat-members-mode)
      (setq deltachat--account account deltachat--chat chat)
      (deltachat-members-refresh))
    (pop-to-buffer buf)
    buf))

(defun deltachat-members-refresh ()
  "Load the member list again."
  (interactive)
  (let* ((full (deltachat-call-sync "get_full_chat_by_id" deltachat--account deltachat--chat))
         (ids (alist-get 'contactIds full))
         (contacts (and ids (deltachat-call-sync "get_contacts_by_ids" deltachat--account (vconcat ids))))
         (images (deltachat--list-images-p)))
    (setq tabulated-list-format (deltachat--contact-format "Member" images))
    (setq tabulated-list-entries
          (mapcar (lambda (id) (list id (deltachat--contact-cells (deltachat--lookup contacts id) images))) ids))
    (tabulated-list-init-header)
    (deltachat--print-keeping-place)))

(defun deltachat-members-open ()
  "Open the chat with the member on this line."
  (interactive)
  (let ((contact (or (tabulated-list-get-id) (user-error "No member here"))))
    (when (eql contact 1) (user-error "That is you"))
    (deltachat-open-chat deltachat--account
                         (deltachat-call-sync "create_chat_by_contact_id" deltachat--account contact))))

(defun deltachat-members-remove ()
  "Remove the member on this line from the group or channel, after asking."
  (interactive)
  (let* ((contact (or (tabulated-list-get-id) (user-error "No member here")))
         (name (deltachat--entry-column "Member")))
    (when (eql contact 1) (user-error "That is you; C-c C-q in the chat leaves it"))
    (when (y-or-n-p (format "Remove %s from this chat? " name))
      (condition-case err
          (deltachat-call-sync "remove_contact_from_chat" deltachat--account deltachat--chat contact)
        (error (user-error "%s" (error-message-string err))))
      (message "Removed %s" name)
      (deltachat-members-refresh))))

(defun deltachat--list-images-p ()
  "Whether the lists show small images in front of the names."
  (and deltachat-list-avatars (display-images-p) (image-type-available-p 'svg)))

(defun deltachat--contact-format (title images)
  "Return the columns of a list of contacts, the names under TITLE.
With IMAGES, a column of contact images goes in front."
  (vconcat (when images '(("" 2 nil))) `((,title 30 nil) ("Seen" 0 nil))))

(defun deltachat--contact-cells (contact images)
  "Return the columns showing CONTACT; with IMAGES, its image in front."
  (vconcat (when images
             (list (or (deltachat--list-avatar `((avatarPath . ,(alist-get 'profileImage contact))
                                                 (name . ,(alist-get 'displayName contact))
                                                 (color . ,(alist-get 'color contact))))
                       "")))
           (deltachat--contact-row contact)))

(defun deltachat--entry-column (title)
  "Return the text of the column TITLE on this line, without properties."
  (substring-no-properties
   (aref (tabulated-list-get-entry) (cl-position title tabulated-list-format :key #'car :test #'equal))))

(defun deltachat--contact-row (contact)
  "Return the name and status columns showing CONTACT."
  (let ((name (or (alist-get 'displayName contact) "?"))
        (color (alist-get 'color contact)))
    (vector (if color (propertize name 'face `(:foreground ,color :weight bold)) name)
            (propertize (or (deltachat--subtitle '((chatType . "Single") (canSend . t)) contact) "")
                        'face 'shadow))))

;;;; Picking contacts to add

(defvar deltachat-picker-mode-map (make-sparse-keymap) "Keymap of `deltachat-picker-mode'.")

(let ((map deltachat-picker-mode-map))
  (set-keymap-parent map tabulated-list-mode-map)
  (define-key map (kbd "m") #'deltachat-picker-mark)
  (define-key map (kbd "u") #'deltachat-picker-unmark)
  (define-key map (kbd "RET") #'deltachat-picker-add)
  (define-key map (kbd "x") #'deltachat-picker-add))

(define-derived-mode deltachat-picker-mode tabulated-list-mode "Delta Chat add"
  "Contacts to add to a chat.
m marks, u unmarks, RET adds the marked ones or the one at point.
\\{deltachat-picker-mode-map}"
  (setq tabulated-list-padding 2))

(defvar-local deltachat--picker-marked nil "The contact ids marked in the picker.")
(defvar-local deltachat--picker-members nil "The member list buffer the picker adds to.")

(defun deltachat-members-add ()
  "Pick contacts to add to this group or channel, several at once with m."
  (interactive)
  (let* ((account deltachat--account) (chat deltachat--chat) (members-buf (current-buffer))
         (members (mapcar #'car tabulated-list-entries))
         (candidates (seq-remove (lambda (c) (memql (alist-get 'id c) members))
                                 (deltachat-call-sync "get_contacts" account 0 :null)))
         (name (alist-get 'name (deltachat-call-sync "get_full_chat_by_id" account chat))))
    (unless candidates (user-error "All your contacts are in this chat already"))
    (let ((buf (get-buffer-create (format "*dc add to: %s*" name))))
      (with-current-buffer buf
        (deltachat-picker-mode)
        (setq deltachat--account account deltachat--chat chat deltachat--picker-members members-buf)
        (let ((images (deltachat--list-images-p)))
          (setq tabulated-list-format (deltachat--contact-format "Contact" images))
          (setq tabulated-list-entries
                (mapcar (lambda (c) (list (alist-get 'id c) (deltachat--contact-cells c images))) candidates)))
        (tabulated-list-init-header)
        (tabulated-list-print))
      (pop-to-buffer buf)
      (message "m marks, u unmarks, RET adds")
      buf)))

(defun deltachat-picker-mark ()
  "Mark the contact on this line to be added, and go to the next."
  (interactive)
  (when-let* ((id (tabulated-list-get-id)))
    (cl-pushnew id deltachat--picker-marked)
    (tabulated-list-put-tag "*" t)))

(defun deltachat-picker-unmark ()
  "Unmark the contact on this line, and go to the next."
  (interactive)
  (when-let* ((id (tabulated-list-get-id)))
    (setq deltachat--picker-marked (delete id deltachat--picker-marked))
    (tabulated-list-put-tag " " t)))

(defun deltachat-picker-add ()
  "Add the marked contacts to the chat, or the one at point when none is marked."
  (interactive)
  (let* ((ids (or (reverse deltachat--picker-marked)
                  (list (or (tabulated-list-get-id) (user-error "No contact here")))))
         (names (mapcar (lambda (id) (substring-no-properties (aref (cadr (assq id tabulated-list-entries)) 0)))
                        ids))
         (account deltachat--account) (chat deltachat--chat) (members deltachat--picker-members)
         failed)
    (dolist (id ids)
      (condition-case err
          (deltachat-call-sync "add_contact_to_chat" account chat id)
        (error (push (error-message-string err) failed))))
    (quit-window t)
    (when (buffer-live-p members)
      (with-current-buffer members (deltachat-members-refresh)))
    (if failed
        (message "Not all added: %s" (string-join failed "; "))
      (message "Added %s" (string-join names ", ")))))

;;;###autoload
(defun deltachat ()
  "Start Delta Chat and show the chat list."
  (interactive)
  (deltachat--maybe-network)
  (deltachat-list))

(provide 'deltachat)
;;; deltachat.el ends here
