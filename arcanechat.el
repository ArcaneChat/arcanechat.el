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
;; arcanechat-rpc.el is its connection to the server, in JSON-RPC;
;; arcanechat-chat.el has the chat buffers, arcanechat-chatlist.el the
;; chat list, what it opens for a profile, and forwarding.
;; arcanechat-contacts.el has the contacts: the contact list, the profiles
;; of chats and contacts, adding members, who reacted, sharing a contact.
;; arcanechat-apps.el runs the apps and has the map and the app store.
;; arcanechat-qt.el runs the Qt windows, and has calls, voice messages,
;; photos and the making of thumbnails.
;; arcanechat-media.el lists the media of a chat or profile.
;; Next to arcanechat.el lie the files it comes with: arcanechat-webview.py,
;; which shows apps, calls and a message's HTML in web views,
;; arcanechat-qt.py, which records voice messages, takes photos and makes
;; thumbnails, arcanechat-call.html, the calls web app, and maps.xdc, the
;; maps app.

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
(require 'arcanechat-rpc)

(defconst arcanechat--dir (file-name-directory (or load-file-name buffer-file-name default-directory))
  "The directory of arcanechat.el, where the files that come with it lie.")

(defun arcanechat--file (name)
  "Return the file NAME that comes with arcanechat.el, next to it."
  (let ((file (expand-file-name name arcanechat--dir)))
    (if (file-readable-p file) file
      (user-error "%s is not next to arcanechat.el; the README says how to install all its files" name))))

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

(defcustom arcanechat-open-file-function #'view-file-other-window
  "The function that opens an attachment, called with its file name.
The file lives in the profile's blob directory, so it is opened for viewing."
  :type 'function)

(defface arcanechat-time '((t :inherit shadow))
  "Face of the time in front of a message.")

(defface arcanechat-header-detail '((t))
  "Face of the subtitle and the pinned message over a chat.
It has the color of the chat's name, so that it reads in a terminal too.")

(defface arcanechat-marked '((t :inherit region))
  "Face of marked chats in the chat list.")

(require 'arcanechat-chat)
(require 'arcanechat-chatlist)
(require 'arcanechat-contacts)
(require 'arcanechat-qt)
(require 'arcanechat-apps)
(require 'arcanechat-media)

;;;; What the events touch

(defvar arcanechat--events nil)
(defvar arcanechat--draining nil)
(defvar arcanechat--core-version nil)
(defvar arcanechat--activity nil
  "Chats with messages not seen yet, as ((ACCOUNT . CHAT) NAME . COUNT).")
(defvar arcanechat--accounts)
(defvar arcanechat--buffers)
(defvar arcanechat--chat-names)
(defvar arcanechat--generation)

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

(defvar arcanechat--muted-profiles (make-hash-table)
  "The profiles whose \"is_muted\" config was last seen set.")

(defun arcanechat--account-name (id info)
  (puthash id info arcanechat--account-infos)
  (or (alist-get 'displayName info) (format "profile %d" id)))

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
