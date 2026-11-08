;;; arcanechat-qt.el --- The Qt windows of arcanechat.el: calls, voice, photos  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of arcanechat.el, which loads it: the Python with PySide6 that
;; runs the windows, and with it calls, voice messages, photos and the
;; thumbnails of the media lists.
;; arcanechat-webview.py shows web views (apps, calls, a message's HTML),
;; arcanechat-qt.py the rest (voice messages, photos, thumbnails).

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'arcanechat-rpc)
(require 'arcanechat-chat)

;; defined in the other files of arcanechat.el
(defvar arcanechat--account)
(declare-function arcanechat--file "arcanechat")

;;;; The Python with PySide6, and its windows

(defcustom arcanechat-python nil
  "The Python that runs the windows, a program and its arguments: apps,
calls and messages in web views, voice messages, photos and thumbnails.
It needs PySide6, the Qt for Python with its web engine:
`pip install PySide6'.  nil takes python3 or python if it has PySide6,
else `uv run --with PySide6 python', which fetches PySide6 the first time."
  :type '(choice (const :tag "Find one" nil) (repeat string))
  :group 'arcanechat)

(defvar arcanechat--python-found nil "The Python found to run apps, once looked for.")

(defun arcanechat--python ()
  "Return the command running the helper, looking for one the first time."
  (or arcanechat-python
      arcanechat--python-found
      (setq arcanechat--python-found
            (or (seq-some (lambda (name)
                            (when-let* ((python (executable-find name)))
                              (and (eql 0 (call-process python nil nil nil "-c"
                                                        "import PySide6.QtWebEngineWidgets"))
                                   (list python))))
                          '("python3" "python"))
                (when-let* ((uv (executable-find "uv")))
                  (list uv "run" "--quiet" "--no-project" "--with" "PySide6" "python"))
                (user-error "Apps need Python with PySide6: pip install PySide6, or install uv")))))

(defun arcanechat--webview-helper-file ()
  "The Python program that runs one app or call, records a voice message,
or makes thumbnails."
  (arcanechat--file "arcanechat-webview.py"))

(defun arcanechat--qt-helper-file ()
  "The Python program that records a voice message, takes a photo, or makes
thumbnails, with Qt and no web view."
  (arcanechat--file "arcanechat-qt.py"))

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
A voice message or a photo (mode record or photo in CONFIG) is
arcanechat-qt.py's, the rest, in a web view, arcanechat-webview.py's.
ON-LINE gets the process and each line it writes, ON-EXIT the process
when it ended."
  (prog1 (make-process
          :name name :connection-type 'pipe :coding 'utf-8-unix :noquery t
          :command (append (arcanechat--python)
                           (list (if (member (alist-get 'mode config) '("record" "photo"))
                                     (arcanechat--qt-helper-file)
                                   (arcanechat--webview-helper-file))
                                 file (arcanechat--json-text config)))
          :stderr (get-buffer-create " *arcanechat-app-stderr*")
          :filter (arcanechat--line-filter on-line)
          :sentinel (lambda (proc _event) (unless (process-live-p proc) (funcall on-exit proc))))
    (message "Starting %s%s" (alist-get 'title config)
             (if (member "--with" (arcanechat--python))
                 "; the first time, uv fetches PySide6, which takes a while" ""))))

;;;; Thumbnails

(defun arcanechat--thumbs-process (side on-done)
  "Start the maker of thumbnails SIDE pixels square, or return nil without
a Python for it.  ON-DONE gets each image file asked for and the thumbnail
made of it, or nil when none could be made."
  (when-let* ((python (ignore-errors (arcanechat--python))))
    (make-process
     :name "ac-thumbs" :connection-type 'pipe :coding 'utf-8-unix :noquery t
     :command (append python (list (arcanechat--qt-helper-file) "-"
                                   (arcanechat--json-text `((mode . "thumbs") (side . ,side)))))
     :stderr (get-buffer-create " *arcanechat-app-stderr*")
     :filter (arcanechat--line-filter
              (lambda (_proc line)
                (let ((m (ignore-errors (json-parse-string line :object-type 'alist :false-object nil))))
                  (when (equal (alist-get 'op m) "thumb")
                    (funcall on-done (alist-get 'src m) (and (alist-get 'ok m) (alist-get 'dst m))))))))))

(defun arcanechat--thumbs-make (proc file thumb)
  "Have PROC, from `arcanechat--thumbs-process', make THUMB of the image FILE."
  (process-send-string proc (concat (json-serialize `((src . ,file) (dst . ,thumb))) "\n")))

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
  :type '(choice (const :tag "A tone" nil) file)
  :group 'arcanechat)

(defcustom arcanechat-call-windows t
  "Whether an incoming call opens its window to answer it.
Never for a muted chat or a muted profile."
  :type 'boolean
  :group 'arcanechat)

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

(provide 'arcanechat-qt)
;;; arcanechat-qt.el ends here
