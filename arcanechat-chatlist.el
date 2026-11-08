;;; arcanechat-chatlist.el --- The chat list, profiles and forwarding of arcanechat.el  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of arcanechat.el, which loads it.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'tabulated-list)
(require 'arcanechat-rpc)
(require 'arcanechat-chat)


;; defined in the other files of arcanechat.el
(defvar arcanechat--account)
(defvar arcanechat--account-infos)
(defvar arcanechat--accounts)
(defvar arcanechat--activity)
(defvar arcanechat--muted-profiles)
(declare-function arcanechat--account-name "arcanechat")
(declare-function arcanechat--accounts "arcanechat")
(declare-function arcanechat--accounts-path "arcanechat")
(declare-function arcanechat--maybe-network "arcanechat")
(declare-function arcanechat--new-account "arcanechat")
(declare-function arcanechat--read-account "arcanechat")
(declare-function arcanechat--schedule "arcanechat")
(declare-function arcanechat--show-profile "arcanechat-contacts")
(declare-function arcanechat-chat-profile "arcanechat-contacts")
(declare-function arcanechat-chat-profile-add "arcanechat-contacts")
(declare-function arcanechat-contacts "arcanechat-contacts")
(declare-function arcanechat-list-map "arcanechat-apps")
(declare-function arcanechat-list-media "arcanechat-media")
(declare-function arcanechat-quit "arcanechat")
(declare-function arcanechat-start "arcanechat")
(declare-function svg-create "svg")
(declare-function svg-image "svg")

;;;; Settings of the chat list

(defface arcanechat-fresh '((t :inherit bold))
  "Face of chats with new messages in the chat list."
  :group 'arcanechat)

(defvar arcanechat--connectivity (make-hash-table) "The connectivity of each profile, as core last said.")

(defcustom arcanechat-list-avatars t
  "Whether the chat list shows each chat's image, or its letter, in front of it.
Only in a graphical Emacs; the images are one line high."
  :type 'boolean
  :group 'arcanechat)

(defvar arcanechat--list-stale nil "Whether the chat list needs loading again.")

(defun arcanechat--list-images-p ()
  "Whether the lists show small images in front of the names."
  (and arcanechat-list-avatars (arcanechat--svg-p)))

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

(defun arcanechat-list-leave ()
  "Leave the group on this line, or delete the chat, after asking.
With marked chats, or chats in the active region, that goes for all of them."
  (interactive)
  (let ((targets (arcanechat--list-targets)))
    (if (cdr targets) (arcanechat--leave-several targets)
      (arcanechat--leave (caar targets) (cdar targets)))))

;;;; Messages of all chats found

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

;;;; Profiles from the chat list: relays, proxies, config, QR codes, backups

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

(defun arcanechat-join (account link)
  "Open the invite LINK of a contact or group with ACCOUNT, and open the chat."
  (interactive (list (arcanechat--read-account) (read-string "Invite link: ")))
  (let ((chat (arcanechat-call-sync "secure_join" account (string-trim link))))
    (arcanechat--chatlist-changed)
    (when (called-interactively-p 'any)
      (arcanechat-open-chat account chat))
    chat))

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

(provide 'arcanechat-chatlist)
;;; arcanechat-chatlist.el ends here
