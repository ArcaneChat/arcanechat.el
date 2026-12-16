;;; arcanechat-contacts.el --- The contacts of arcanechat.el  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of arcanechat.el, which loads it: the contact list, the profiles
;; of chats and contacts, adding members, who reacted, sharing a contact
;; and how messages with a contact are encrypted.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'tabulated-list)
(require 'arcanechat-rpc)
(require 'arcanechat-chat)
(require 'arcanechat-chatlist)

;; defined in the other files of arcanechat.el
(defvar arcanechat--account)
(defvar arcanechat-open-file-function)
(declare-function arcanechat--accounts "arcanechat")
(declare-function arcanechat-start "arcanechat")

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

;;;; Sharing a contact

(defvar arcanechat-contact-pick-mode-map (make-sparse-keymap) "Keymap of `arcanechat-contact-pick-mode'.")

(let ((map arcanechat-contact-pick-mode-map))
  (set-keymap-parent map tabulated-list-mode-map)
  (define-key map (kbd "E") #'arcanechat-contacts-encryption-info)
  (define-key map (kbd "i") #'arcanechat-contact-profile)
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
chats in common, whether or not there is a chat with it.  On a chat, as
among the chats in common, show the profile of that chat."
  (interactive)
  (let ((id (tabulated-list-get-id)))
    (if (and (derived-mode-p 'arcanechat-chat-profile-mode) (consp id) (not (keywordp (car id))))
        (arcanechat--show-profile (car id) (cdr id) nil (arcanechat--chat-name (car id) (cdr id)))
      (pcase-let ((`(,account . ,contact) (arcanechat--contact-at-point)))
        (when (eql contact 1) (user-error "That is you"))
        (arcanechat--show-profile account nil contact
                                 (alist-get 'displayName (arcanechat-call-sync "get_contact" account contact)))))))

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

;;;; Who reacted

(defvar arcanechat-reactions-mode-map (make-sparse-keymap) "Keymap of `arcanechat-reactions-mode'.")

(let ((map arcanechat-reactions-mode-map))
  (set-keymap-parent map tabulated-list-mode-map)
  (define-key map (kbd "E") #'arcanechat-contacts-encryption-info)
  (define-key map (kbd "i") #'arcanechat-contact-profile)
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
  (define-key map (kbd "i") #'arcanechat-contact-profile)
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

(provide 'arcanechat-contacts)
;;; arcanechat-contacts.el ends here
