;;; arcanechat-chat.el --- The chat buffers of arcanechat.el  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of arcanechat.el, which loads it.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'button)
(require 'text-property-search)
(require 'dom)
(require 'url-util)
(require 'dnd)
(require 'arcanechat-rpc)


;; defined in the other files of arcanechat.el
(defvar arcanechat--account)
(defvar arcanechat--activity)
(defvar arcanechat--muted-profiles)
(defvar arcanechat-open-file-function)
(declare-function arcanechat--app-card "arcanechat-apps")
(declare-function arcanechat--app-info "arcanechat-apps")
(declare-function arcanechat--app-name "arcanechat-apps")
(declare-function arcanechat--app-summary "arcanechat-apps")
(declare-function arcanechat--chatlist-changed "arcanechat-chatlist")
(declare-function arcanechat--external-p "arcanechat-media")
(declare-function arcanechat--open-app "arcanechat-apps")
(declare-function arcanechat--start-window "arcanechat-qt")
(declare-function arcanechat--thumb-file "arcanechat-media")
(declare-function arcanechat--thumb-image "arcanechat-media")
(declare-function arcanechat-answer-call "arcanechat-qt")
(declare-function arcanechat-app-store "arcanechat-apps")
(declare-function arcanechat-attach-contact "arcanechat-contacts")
(declare-function arcanechat-chat-profile "arcanechat-contacts")
(declare-function arcanechat-clone-chat "arcanechat-chatlist")
(declare-function arcanechat-forward "arcanechat-chatlist")
(declare-function arcanechat-media "arcanechat-media")
(declare-function arcanechat-open-app "arcanechat-apps")
(declare-function arcanechat-open-map "arcanechat-apps")
(declare-function arcanechat-reactions "arcanechat-contacts")
(declare-function arcanechat-read-receipts "arcanechat-contacts")
(declare-function arcanechat-record-voice "arcanechat-qt")
(declare-function arcanechat-share "arcanechat-chatlist")
(declare-function arcanechat-start-call "arcanechat-qt")
(declare-function arcanechat-take-photo "arcanechat-qt")
(declare-function svg-create "svg")
(declare-function svg-embed "svg")
(declare-function svg-image "svg")
(declare-function svg-rectangle "svg")

;;;; Settings and faces of chats

(defcustom arcanechat-history 50
  "How many messages a chat buffer shows when it opens."
  :type 'natnum
  :group 'arcanechat)

(defcustom arcanechat-prompt "> "
  "The prompt in front of the input in a chat buffer."
  :type 'string
  :group 'arcanechat)

(defcustom arcanechat-notify t
  "Whether arriving messages show a desktop notification.
They do when their chat is not on screen or Emacs has no focus, and
never for muted chats.  Without a notification service on D-Bus, the
message shows in the echo area instead."
  :type 'boolean
  :group 'arcanechat)

(defcustom arcanechat-notify-sound nil
  "The sound a notification asks for, an XDG sound name; nil for none."
  :type '(choice (const :tag "No sound" nil)
                 (const :tag "Default message sound" "message-new-instant")
                 (string :tag "XDG sound name"))
  :group 'arcanechat)

(defcustom arcanechat-enter-sends t
  "Whether RET in the input sends it.
Otherwise RET starts a new line, and C-RET sends."
  :type 'boolean
  :group 'arcanechat)

(defcustom arcanechat-color-text t
  "Whether message text is drawn in the color of its sender.
Quotes then take the color of their author.  Names are always
in their contact color."
  :type 'boolean
  :group 'arcanechat)

(defcustom arcanechat-show-images t
  "Whether images show inline, where Emacs can display them."
  :type 'boolean
  :group 'arcanechat)

(defcustom arcanechat-image-max-width 320
  "The largest width of an inline image, in pixels."
  :type 'natnum
  :group 'arcanechat)

(defcustom arcanechat-image-max-height 250
  "The largest height of an inline image, in pixels."
  :type 'natnum
  :group 'arcanechat)

(defcustom arcanechat-external-open-command
  (pcase system-type
    ('darwin "open")
    ((or 'windows-nt 'ms-dos 'cygwin) nil)
    (_ "xdg-open"))
  "The program that opens a file in the system's application for it.
nil uses the Windows shell's open action."
  :type '(choice string (const :tag "Windows shell" nil))
  :group 'arcanechat)

(defvar arcanechat-incoming-message-functions nil
  "Functions called with ACCOUNT, CHAT and MESSAGE when a message arrives.
MESSAGE is the alist core returns for `get_message'.")

(defface arcanechat-self '((t :inherit font-lock-keyword-face :weight bold))
  "Face of a name that core sent no color for."
  :group 'arcanechat)

(defface arcanechat-info '((t :inherit shadow :slant italic))
  "Face of info messages, like a member joining."
  :group 'arcanechat)

(defface arcanechat-quote '((t :inherit font-lock-comment-face))
  "Face of a quoted message."
  :group 'arcanechat)

(defface arcanechat-failed '((t :inherit error))
  "Face of a message that could not be sent."
  :group 'arcanechat)

(defface arcanechat-prompt '((t :inherit minibuffer-prompt))
  "Face of the prompt."
  :group 'arcanechat)

(defface arcanechat-draft
  '((((class color) (min-colors 88) (background light)) :background "grey93" :extend t)
    (((class color) (min-colors 88) (background dark)) :background "grey20" :extend t)
    (t :inherit secondary-selection :extend t))
  "Face of what waits above the prompt: the reply, the file, a contact request."
  :group 'arcanechat)

(defface arcanechat-separator '((t :inherit shadow :underline t :extend t))
  "Face of the line between the messages and what is being written."
  :group 'arcanechat)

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

(defun arcanechat--msgs-in (beg end)
  "Return the ids of the messages from BEG to END, oldest first."
  (let ((pos beg) ids)
    (while (< pos end)
      (let ((id (get-text-property pos 'arcanechat-msg)))
        (when (and id (not (memql id ids))) (push id ids)))
      (setq pos (next-single-property-change pos 'arcanechat-msg nil end)))
    (nreverse ids)))

(defun arcanechat-message-info ()
  "Show what core knows of the message at point: when it was sent and
received, its state, its ids and the relays it passed."
  (interactive)
  (let ((info (arcanechat-call-sync "get_message_info" arcanechat--account (arcanechat--msg-at-point))))
    (arcanechat--with-text-buffer "*ac message info*" (insert info))))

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
other programs, web pages included."
  (interactive)
  (let* ((msg (arcanechat--fetch arcanechat--account (arcanechat--msg-at-point)))
         (file (alist-get 'file msg)))
    (unless (and file (member (alist-get 'viewType msg) '("Image" "Gif" "Sticker")))
      (user-error "This message has no image"))
    (arcanechat--copy-image file)))

;; Firefox hands a web page a pasted image only as image/png or as a file,
;; so a JPEG offered as image/jpeg alone pastes nothing there.  Emacs owns
;; the clipboard itself and offers the image both as its type, for image
;; programs, and as the file it is in, which pages get as a file; text it
;; refuses, where xclip answered every request with the image bytes.
(defvar arcanechat--clipboard-image nil
  "The (TYPE BYTES URI) of the image Emacs offers on the clipboard.")

(defun arcanechat--convert-image (selection type value)
  "Hand the clipboard image to a program asking for it as TYPE;
SELECTION and VALUE as in `selection-converter-alist'."
  (ignore selection)
  (pcase-let ((`(,image ,bytes ,uri) arcanechat--clipboard-image))
    (and (eq value 'arcanechat-image)
         (cond ((eq type image) (cons type bytes))
               ((eq type 'text/uri-list) (cons type uri))))))

(defun arcanechat--convert-targets (selection type value)
  "List the image and its file alone while the clipboard holds a copied image."
  (if (eq value 'arcanechat-image)
      (vector 'TARGETS 'TIMESTAMP (car arcanechat--clipboard-image) 'text/uri-list)
    (xselect-convert-to-targets selection type value)))

(defun arcanechat--own-image (file)
  "Offer the image FILE on the clipboard from Emacs, as an image and a file."
  (let ((type (intern (arcanechat--mime file))))
    (setq arcanechat--clipboard-image
          (list type
                (with-temp-buffer
                  (set-buffer-multibyte nil)
                  (insert-file-contents-literally file)
                  (buffer-string))
                (encode-coding-string
                 (concat "file://" (url-hexify-string (expand-file-name file) url-path-allowed-chars) "\r\n")
                 'utf-8)))
    (dolist (conv `((TARGETS . arcanechat--convert-targets) (,type . arcanechat--convert-image)
                    (text/uri-list . arcanechat--convert-image)))
      (unless (eq (alist-get (car conv) selection-converter-alist) (cdr conv))
        (push conv selection-converter-alist)))
    (gui-set-selection 'CLIPBOARD 'arcanechat-image)))

(defun arcanechat--copy-image (file)
  "Put the image FILE on the clipboard: from Emacs in a graphical frame,
else with wl-copy or xclip."
  (let ((mime (arcanechat--mime file))
        (wl-copy (and (getenv "WAYLAND_DISPLAY") (executable-find "wl-copy")))
        (xclip (and (getenv "DISPLAY") (executable-find "xclip"))))
    ;; wl-copy and xclip keep the image on the clipboard after they return
    (cond ((memq window-system '(x pgtk)) (arcanechat--own-image file))
          (wl-copy (call-process wl-copy file 0 nil "--type" mime))
          (xclip (call-process xclip nil 0 nil "-selection" "clipboard" "-t" mime "-i" file))
          (t (user-error "Copying an image needs a graphical frame, or wl-copy or xclip")))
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

(provide 'arcanechat-chat)
;;; arcanechat-chat.el ends here
