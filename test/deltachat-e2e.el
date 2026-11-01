;;; deltachat-e2e.el --- deltachat.el against a real server and relay  -*- lexical-binding: t; -*-

;;; Commentary:

;; Two fresh profiles in one accounts directory chat with each other
;; through a chatmail relay, everything driven through the buffers.
;; DELTACHAT_RPC_SERVER names the server, DELTACHAT_TEST_RELAY the relay.

;;; Code:

(require 'ert)
(require 'deltachat)

(defvar deltachat-e2e-relay (or (getenv "DELTACHAT_TEST_RELAY") "_cm2.localchat"))

(defun deltachat-e2e--server ()
  (or (getenv "DELTACHAT_RPC_SERVER") "deltachat-rpc-server"))

(defun deltachat-e2e--wait (what pred &optional seconds)
  "Wait up to SECONDS for PRED to return non-nil, failing with WHAT."
  (let ((deadline (+ (float-time) (or seconds 60))) value)
    (while (and (not (setq value (funcall pred))) (< (float-time) deadline))
      (accept-process-output nil 0.1))
    (unless value (ert-fail (format "timed out waiting for %s" what)))
    value))

(defun deltachat-e2e--has (buf regexp)
  (with-current-buffer buf
    (save-excursion (goto-char (point-min)) (re-search-forward regexp nil t))))

(defun deltachat-e2e--chat-named (account name)
  (let* ((ids (deltachat-call-sync "get_chatlist_entries" account :null :null :null))
         (items (and ids (deltachat-call-sync "get_chatlist_items_by_entries" account (vconcat ids)))))
    (cl-loop for id in ids
             for item = (deltachat--lookup items id)
             when (equal (alist-get 'name item) name) return id)))

(defun deltachat-e2e--in-list (list profile chat)
  "Put point of the chat LIST on CHAT in the section of PROFILE; nil if not there."
  (with-current-buffer list
    (goto-char (point-min))
    (and (re-search-forward (format "^[▾▸] .*%s  " (regexp-quote profile)) nil t)
         (let ((end (save-excursion (if (re-search-forward "^[▾▸] " nil t) (match-beginning 0) (point-max)))))
           (when (re-search-forward (format "^▌.*%s" (regexp-quote chat)) end t)
             (beginning-of-line)
             t)))))

(defun deltachat-e2e--goto (buf regexp)
  "Put point of BUF on the message matching REGEXP."
  (with-current-buffer buf
    (goto-char (point-min))
    (re-search-forward regexp)
    (goto-char (match-beginning 0))))

(defmacro deltachat-e2e--with-dir (&rest body)
  (declare (indent 0))
  `(let* ((dir (make-temp-file "deltachat-e2e" t))
          ;; never the desktop of whoever runs the tests; the notification test
          ;; makes a D-Bus session of its own
          (deltachat-notify nil)
          (deltachat-config-dir dir)
          (deltachat-rpc-server (deltachat-e2e--server)))
     (unwind-protect
         ;; a rare failure at startup gave no clue, so a failing test shows what the server said
         (condition-case err (progn ,@body)
           ((error ert-test-failed)
            (message "server process %S, stderr: %s\nlog:\n%s" deltachat--process (deltachat--stderr-tail)
                     (if (get-buffer "*deltachat-log*")
                         (with-current-buffer "*deltachat-log*" (buffer-string)) ""))
            (signal (car err) (cdr err))))
       (deltachat-quit)
       (dolist (buf (buffer-list))
         (when (string-prefix-p "*dc: " (buffer-name buf)) (kill-buffer buf)))
       (delete-directory dir t))))

(ert-deftest deltachat-e2e-the-chat-list-holds-the-connection ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let ((proc deltachat--process) (list (get-buffer "*deltachat*")) asked answer)
      (should (eq (process-buffer proc) list))
      (should (process-query-on-exit-flag proc))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (prompt) (push prompt asked) answer)))
        ;; killing Emacs asks about it
        (should-not (save-buffers-kill-emacs))
        (should (string-match-p "Active processes exist" (car asked)))
        ;; killing the list asks, and no keeps both
        (setq asked nil)
        (should-not (kill-buffer list))
        (should (string-match-p "running process" (car asked)))
        (should (buffer-live-p list))
        (should (process-live-p proc))
        ;; yes stops the server cleanly, so it releases the accounts directory
        (setq answer t)
        (should (kill-buffer list))
        (should-not (process-live-p proc))
        (should (eq (process-status proc) 'exit))
        (should (= (process-exit-status proc) 0)))
      ;; and it starts again
      (deltachat-start)
      (should (process-live-p deltachat--process)))))

(ert-deftest deltachat-e2e-a-locked-directory-says-so ()
  (deltachat-e2e--with-dir
    (let* ((process-environment (cons (concat "DC_ACCOUNTS_PATH=" (deltachat--accounts-path))
                                      process-environment))
           (other (make-process :name "other" :command (list (deltachat-e2e--server))
                                :connection-type 'pipe :noquery t)))
      (unwind-protect
          (progn
            (deltachat-e2e--wait "the lock" (lambda () (file-exists-p (expand-file-name "accounts.lock" (deltachat--accounts-path)))))
            (accept-process-output nil 0.5)
            (let ((err (should-error (deltachat-start))))
              (should (string-match-p "already running" (error-message-string err)))))
        (delete-process other)))))

;; set while the test body itself calls the server, so its own waiting is not counted
(defvar deltachat-e2e--driving nil)

(defun deltachat-e2e--pair ()
  "Make Alice and Bob, connected, and return (ALICE BOB ALICE-CHAT BOB-CHAT)."
  (let* ((alice (deltachat-create-profile deltachat-e2e-relay "Alice"))
         (bob (deltachat-create-profile deltachat-e2e-relay "Bob"))
         (bob-chat (deltachat-join bob (deltachat-invite-link alice)))
         (alice-chat (deltachat-e2e--wait "the handshake"
                                          (lambda () (deltachat-e2e--chat-named alice "Bob"))
                                          120))
         (contact (car (deltachat-call-sync "get_chat_contacts" bob bob-chat))))
    (deltachat-e2e--wait "Alice's key at Bob"
                         (lambda () (alist-get 'e2eeAvail (deltachat-call-sync "get_contact" bob contact))))
    (list alice bob alice-chat bob-chat)))

(ert-deftest deltachat-e2e-stays-responsive-while-messages-arrive ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (pcase-let* ((`(,alice ,bob ,alice-chat ,bob-chat) (deltachat-e2e--pair))
                 (alice-buf (deltachat--chat-buffer alice alice-chat t))
                 (bob-buf (deltachat--chat-buffer bob bob-chat t))
                 (waited 0) (longest 0)
                 (count (lambda (&rest _) (unless deltachat-e2e--driving (cl-incf waited))))
                 ;; keys wait while Emacs runs a process filter or a timer
                 (timed (lambda (orig &rest args)
                          (let ((start (float-time)))
                            (prog1 (apply orig args)
                              (setq longest (max longest (- (float-time) start))))))))
      (ignore bob-buf)
      (deltachat-list)
      (advice-add 'deltachat-call-sync :before count)
      (advice-add 'deltachat--filter :around timed)
      (advice-add 'deltachat--drain-events :around timed)
      (advice-add 'deltachat--flush :around timed)
      (unwind-protect
          (progn
            (dotimes (i 30)
              (let ((deltachat-e2e--driving t))
                (deltachat-call-sync "misc_send_text_message" bob bob-chat (format "burst %d" i))))
            (deltachat-e2e--wait "the burst at Alice"
                                 (lambda () (deltachat-e2e--has alice-buf "Bob: burst 29")))
            (deltachat-e2e--wait "the list" (lambda () (deltachat-e2e--has (get-buffer "*deltachat*") "burst 29")))
            (accept-process-output nil 1))
        (advice-remove 'deltachat-call-sync count)
        (advice-remove 'deltachat--filter timed)
        (advice-remove 'deltachat--drain-events timed)
        (advice-remove 'deltachat--flush timed))
      (message "longest stretch without reading keys %.4fs, %d waits for the server" longest waited)
      (should (= waited 0))
      (should (< longest 0.05))
      (should (string-match-p "Bob:30" (or (deltachat--mode-line) ""))))))

(ert-deftest deltachat-e2e-group-description-in-the-header ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (pcase-let* ((`(,alice ,bob ,alice-chat ,_bob-chat) (deltachat-e2e--pair))
                 (bob-contact (car (deltachat-call-sync "get_chat_contacts" alice alice-chat)))
                 (group (deltachat-call-sync "create_group_chat" alice "Summer trip" :false)))
      (deltachat-call-sync "add_contact_to_chat" alice group bob-contact)
      (deltachat-call-sync "set_chat_description" alice group "Where we go and who brings what")
      (deltachat-call-sync "misc_send_text_message" alice group "hello group")
      (let* ((bob-group (deltachat-e2e--wait "the group at Bob"
                                             (lambda () (deltachat-e2e--chat-named bob "Summer trip"))))
             (buf (deltachat-open-chat bob bob-group)))
        (with-current-buffer buf
          (deltachat-e2e--wait "the description at Bob"
                               (lambda () (string-match-p "Where we go and who brings what"
                                                          (deltachat--header-line 100))))
          (let ((line (substring-no-properties (deltachat--header-line 40))))
            (should (string-match-p "\\`Summer trip  2 members | Where we go.*…\\'" line))
            (should (<= (string-width line) 40)))
          ;; core orders group changes by their timestamps, which are in seconds
          ;; and run ahead for messages sent in a row, so a change right after
          ;; them can lose against the earlier one
          (sleep-for 3)
          (deltachat-call-sync "set_chat_description" alice group "Changed plans")
          (deltachat-e2e--wait "the new description at Bob"
                               (lambda () (string-match-p "Summer trip  2 members | Changed plans"
                                                          (deltachat--header-line 100)))))))))

(ert-deftest deltachat-e2e-draft-with-a-file-survives-closing-the-chat ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (pcase-let* ((`(,alice ,bob ,alice-chat ,bob-chat) (deltachat-e2e--pair))
                 (file (make-temp-file "plan" nil ".txt" "the plan\n"))
                 (bob-buf (deltachat--chat-buffer bob bob-chat t)))
      (with-current-buffer (deltachat--chat-buffer alice alice-chat t)
        (goto-char (point-max))
        (insert "not finished yet")
        (deltachat-attach file)
        (kill-buffer))
      ;; core holds the draft, with its own copy of the file
      (let ((draft (deltachat-call-sync "get_draft" alice alice-chat)))
        (should (equal (alist-get 'text draft) "not finished yet"))
        (should (equal (alist-get 'fileName draft) (file-name-nondirectory file))))
      (delete-file file)
      ;; reopening brings text and file back, and RET sends them
      (with-current-buffer (deltachat--chat-buffer alice alice-chat t)
        (should (equal (buffer-substring deltachat--input-marker (point-max)) "not finished yet"))
        (should (string-match-p "to send: \\[file plan" (buffer-string)))
        (goto-char (point-max))
        (deltachat-return))
      (should-not (deltachat-call-sync "get_draft" alice alice-chat))
      (deltachat-e2e--wait "the file at Bob"
                           (lambda () (deltachat-e2e--has bob-buf "not finished yet\n  \\[file plan.*\\.txt "))))))

(ert-deftest deltachat-e2e-start-a-chat-from-a-shared-contact ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (pcase-let* ((`(,alice ,bob ,alice-chat ,bob-chat) (deltachat-e2e--pair))
                 (carol (deltachat-create-profile deltachat-e2e-relay "Carol"))
                 (vcard (make-temp-file "Carol" nil ".vcf"
                                        (deltachat-call-sync "make_vcard" carol [1])))
                 (bob-buf (deltachat--chat-buffer bob bob-chat t)))
      ;; Alice shares Carol's contact with Bob
      (deltachat-call-sync "send_msg" alice alice-chat
                           `((file . ,vcard) (filename . "Carol.vcf") (viewtype . "Vcard")))
      (deltachat-e2e--wait "the contact at Bob"
                           (lambda () (deltachat-e2e--has bob-buf "Carol \\[Start Chat\\]")))
      ;; Start Chat opens Bob's chat with Carol, and she gets what he writes
      (deltachat-e2e--goto bob-buf "\\[Start Chat\\]")
      (with-current-buffer bob-buf (push-button))
      (let ((carol-buf (window-buffer)))
        (should (equal (buffer-name carol-buf) "*dc: Carol*"))
        (with-current-buffer carol-buf
          (goto-char (point-max))
          (insert "hello Carol, Alice sent me your contact")
          (deltachat-return)))
      (let ((at-carol (deltachat-e2e--wait "Bob's chat at Carol"
                                           (lambda () (deltachat-e2e--chat-named carol "Bob")))))
        (deltachat-e2e--wait "Bob's message at Carol"
                             (lambda () (deltachat-e2e--has (deltachat--chat-buffer carol at-carol t)
                                                            "Bob: hello Carol")))))))

(ert-deftest deltachat-e2e-leave-a-group-then-delete-it ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (pcase-let* ((`(,alice ,bob ,alice-chat ,_) (deltachat-e2e--pair))
                 (group (deltachat-call-sync "create_group_chat" alice "Book club" :false))
                 (answer nil) (offered nil))
      (deltachat-call-sync "add_contact_to_chat" alice group
                           (car (deltachat-call-sync "get_chat_contacts" alice alice-chat)))
      (deltachat-call-sync "misc_send_text_message" alice group "welcome")
      (cl-letf (((symbol-function 'read-multiple-choice)
                 (lambda (_prompt choices &rest _) (setq offered (mapcar #'cadr choices))
                   (assq answer choices))))
        (let ((bob-group (deltachat-e2e--wait "the group at Bob"
                                              (lambda () (deltachat-e2e--chat-named bob "Book club")))))
          ;; Bob leaves from the open chat, and Alice's group loses him
          (setq answer ?l)
          (with-current-buffer (deltachat-open-chat bob bob-group) (deltachat-leave-chat))
          (should (equal offered '("leave" "leave & delete" "cancel")))
          (deltachat-e2e--wait "Bob gone from Alice's group"
                               (lambda () (equal (deltachat-call-sync "get_chat_contacts" alice group) '(1))))
          ;; left already, the chat can only be deleted; from the chat list this time
          (setq answer ?d)
          (let ((list (deltachat-list)))
            (deltachat-e2e--wait "the chat list" (lambda () (deltachat-e2e--has list "Book club")))
            (with-current-buffer list
              (goto-char (point-min))
              (should (deltachat-e2e--in-list (current-buffer) "Bob" "Book club"))
              (deltachat-list-leave)))
          (should (equal offered '("delete" "cancel")))
          (should-not (deltachat-e2e--chat-named bob "Book club"))
          (should-not (deltachat--chat-buffer bob bob-group)))))))

(ert-deftest deltachat-e2e-open-a-chat-from-the-contact-list ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (pcase-let ((`(,_alice ,bob ,_ ,bob-chat) (deltachat-e2e--pair)))
      (let ((contacts (deltachat-contacts)))
        ;; the contacts come without blocking Emacs, so they show a moment later
        (deltachat-e2e--wait "Alice among Bob's contacts" (lambda () (deltachat-e2e--in-list contacts "Bob" "Alice")))
        ;; Bob himself is in his list too
        (with-current-buffer contacts
          (should (seq-find (lambda (e) (equal (car e) (cons bob 1))) tabulated-list-entries)))
        (with-current-buffer contacts (deltachat-contacts-open)))
      ;; the chat Bob already has with Alice, not a new one
      (should (eq (window-buffer) (deltachat--chat-buffer bob bob-chat)))
      (kill-buffer "*deltachat contacts*"))))

(ert-deftest deltachat-e2e-join-a-group-with-its-copied-link ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (pcase-let* ((`(,alice ,bob ,_ ,_) (deltachat-e2e--pair))
                 (group (deltachat-call-sync "create_group_chat" alice "Hiking" :false))
                 (kill-ring nil))
      (deltachat-call-sync "misc_send_text_message" alice group "trail maps here")
      (let ((list (deltachat-list)))
        (deltachat-e2e--wait "the group in the list" (lambda () (deltachat-e2e--in-list list "Alice" "Hiking")))
        (with-current-buffer list
          (goto-char (point-min))
          (should (deltachat-e2e--in-list (current-buffer) "Alice" "Hiking"))
          ;; v: its profile
          (let ((profile (deltachat-list-chat-profile)))
            (should (deltachat-e2e--has profile "^Hiking\n"))
            (kill-buffer profile))
          (set-buffer list)
          ;; its QR code, where w copies the link
          (with-current-buffer (deltachat-list-chat-invite-link)
            (deltachat-qr-copy)
            (deltachat-close))
          (set-buffer list)
          ;; a one-to-one chat has none
          (goto-char (point-min))
          (should (deltachat-e2e--in-list (current-buffer) "Alice" "Bob "))
          (should-error (deltachat-list-chat-invite-link) :type 'user-error)))
      ;; I in the chat's profile shows the same
      (with-current-buffer (with-current-buffer (deltachat-open-chat alice group) (deltachat-chat-profile))
        (with-current-buffer (deltachat-chat-profile-invite-link)
          (should (string-match-p "Scan this to join Hiking" (buffer-string)))
          (deltachat-close))
        (kill-buffer))
      (deltachat-join bob (car kill-ring))
      (deltachat-e2e--wait "Bob in the group"
                           (lambda () (= 2 (length (deltachat-call-sync "get_chat_contacts" alice group))))
                           60))))

(ert-deftest deltachat-e2e-accept-and-block-contact-requests ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((bob (deltachat-create-profile deltachat-e2e-relay "Bob"))
           (bob-card (deltachat-call-sync "make_vcard" bob [1]))
           (request-from
            (lambda (name)
              ;; a stranger who got Bob's contact writes to him
              (let* ((stranger (deltachat-create-profile deltachat-e2e-relay name))
                     (contact (car (deltachat-call-sync "import_vcard_contents" stranger bob-card))))
                (deltachat-call-sync "misc_send_text_message" stranger
                                     (deltachat-call-sync "create_chat_by_contact_id" stranger contact)
                                     (format "hello from %s" name))
                (deltachat-e2e--wait (format "%s's request at Bob" name)
                                     (lambda () (deltachat-e2e--chat-named bob name)))))))
      (cl-letf (((symbol-function 'y-or-n-p) #'always))
        (let ((buf (deltachat-open-chat bob (funcall request-from "Carol"))))
          (should (deltachat-e2e--has buf "Contact Request \\[Accept\\] \\[Block\\]\n> "))
          (deltachat-e2e--goto buf "\\[Accept\\]")
          (with-current-buffer buf (push-button))
          (should-not (deltachat-e2e--has buf "Contact Request"))
          (should-not (alist-get 'isContactRequest (deltachat-call-sync "get_basic_chat_info" bob
                                                                       (with-current-buffer buf deltachat--chat)))))
        (let* ((chat (funcall request-from "Dave"))
               (buf (deltachat-open-chat bob chat)))
          (deltachat-e2e--goto buf "\\[Block\\]")
          (with-current-buffer buf (push-button))
          (should-not (buffer-live-p buf))
          (should (member "Dave" (mapcar (lambda (c) (alist-get 'displayName c))
                                         (deltachat-call-sync "get_blocked_contacts" bob)))))))))

(ert-deftest deltachat-e2e-remove-a-member-in-the-chat-profile ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (pcase-let* ((`(,alice ,bob ,alice-chat ,_) (deltachat-e2e--pair))
                 (group (deltachat-call-sync "create_group_chat" alice "Choir" :false)))
      (deltachat-call-sync "add_contact_to_chat" alice group
                           (car (deltachat-call-sync "get_chat_contacts" alice alice-chat)))
      (deltachat-call-sync "set_chat_description" alice group "We sing on Tuesdays")
      (deltachat-call-sync "misc_send_text_message" alice group "rehearsal at 7")
      (let ((bob-group (deltachat-e2e--wait "the group at Bob"
                                            (lambda () (deltachat-e2e--chat-named bob "Choir")))))
        (cl-letf (((symbol-function 'y-or-n-p) #'always))
          (with-current-buffer (with-current-buffer (deltachat-open-chat alice group) (deltachat-chat-profile))
            (should (deltachat-e2e--has (current-buffer) "^Choir\n2 members\n\nWe sing on Tuesdays\n\nMembers\n"))
            (should (deltachat-e2e--has (current-buffer) "^ *Me "))
            (should (deltachat-e2e--has (current-buffer) "^ *Bob +Seen"))
            ;; a region over the whole profile removes every member but me
            (goto-char (point-min))
            (set-mark (point))
            (goto-char (point-max))
            (activate-mark)
            (deltachat-chat-profile-remove)
            (should-not (deltachat-e2e--has (current-buffer) "^ *Bob "))
            (kill-buffer)))
        (deltachat-e2e--wait "Bob out of the group, at Bob"
                             (lambda () (not (alist-get 'selfInGroup
                                                        (deltachat-call-sync "get_full_chat_by_id" bob bob-group)))))))))

(ert-deftest deltachat-e2e-chat-profile-of-a-contact ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (pcase-let* ((`(,alice ,bob ,alice-chat ,bob-chat) (deltachat-e2e--pair))
                 (group (deltachat-call-sync "create_group_chat" alice "Choir" :false)))
      (deltachat-call-sync "add_contact_to_chat" alice group
                           (car (deltachat-call-sync "get_chat_contacts" alice alice-chat)))
      (deltachat-call-sync "misc_send_text_message" alice group "rehearsal at 7")
      ;; the bio comes with Bob's next message
      (deltachat-call-sync "set_config" bob "selfstatus" "Bass and tea")
      (deltachat-call-sync "misc_send_text_message" bob bob-chat "hi")
      (with-current-buffer (deltachat-open-chat alice alice-chat)
        (deltachat-e2e--wait "Bob's bio at Alice"
                             (lambda () (equal (alist-get 'status (deltachat-call-sync
                                                                   "get_contact" alice
                                                                   (car (alist-get 'contactIds deltachat--info))))
                                               "Bass and tea")))
        (with-current-buffer (deltachat-chat-profile)
          (should (deltachat-e2e--has (current-buffer) "\\`Bob\n.*\n\nBass and tea\n\nChats in common\n"))
          (should (deltachat-e2e--has (current-buffer) "Choir"))
          (goto-char (point-min))
          (re-search-forward "Choir")
          (deltachat-chat-profile-open)
          (should (equal (list deltachat--account deltachat--chat) (list alice group)))
          ;; i on Bob among the members: his profile again
          (with-current-buffer (deltachat-chat-profile)
            (goto-char (point-min))
            (re-search-forward "^ *Bob ")
            (with-current-buffer (deltachat-contact-profile)
              (should (deltachat-e2e--has (current-buffer) "\\`Bob\n.*\n\nBass and tea\n\nChats in common\n"))
              (kill-buffer))))))))

(ert-deftest deltachat-e2e-disappearing-timer-in-the-title ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (group (deltachat-call-sync "create_group_chat" fay "Notes" :false))
           (buf (deltachat-open-chat fay group)))
      (with-current-buffer buf
        (should-not (string-search "auto-delete" (deltachat--header-line 200)))
        ;; set elsewhere, the event brings it to the open chat
        (deltachat-call-sync "set_chat_ephemeral_timer" fay group 7200)
        (deltachat-e2e--wait "the timer in the title"
                             (lambda () (string-prefix-p "Notes [auto-delete: 2 hours]" (deltachat--header-line 200))))
        (let ((profile (deltachat-chat-profile)))
          (should (deltachat-e2e--has profile "^Notes \\[auto-delete: 2 hours\\]$"))
          (kill-buffer profile))))))

(ert-deftest deltachat-e2e-add-members-with-the-picker ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (pcase-let* ((`(,alice ,bob ,_ ,_) (deltachat-e2e--pair))
                 (carol (deltachat-create-profile deltachat-e2e-relay "Carol"))
                 (group (deltachat-call-sync "create_group_chat" alice "Band" :false)))
      (deltachat-call-sync "import_vcard_contents" alice (deltachat-call-sync "make_vcard" carol [1]))
      ;; i in the contact list: Carol's profile, with no chat with her yet
      (with-current-buffer (deltachat-contacts)
        ;; Alice's Carol, not the profile Carol
        (deltachat-e2e--wait "Carol among Alice's contacts"
                             (lambda ()
                               (goto-char (point-min))
                               (while (not (or (eobp)
                                               (and (eql (car-safe (tabulated-list-get-id)) alice)
                                                    (string-search "Carol" (thing-at-point 'line)))))
                                 (forward-line 1))
                               (not (eobp))))
        (with-current-buffer (deltachat-contact-profile)
          (should (deltachat-e2e--has (current-buffer) "\\`Carol\n\\(.*\n\\)?\nNo chats in common\n"))
          ;; q closes it for good
          (let ((profile (current-buffer)))
            (deltachat-close)
            (should-not (buffer-live-p profile))))
        ;; in the contact list, q ends a search, then closes the list
        (let ((contacts (current-buffer)))
          (deltachat-contacts-search "nothing like this")
          (should (string-match-p "nothing like this" mode-name))
          (deltachat-contacts-quit)
          (should-not (string-match-p "nothing like this" mode-name))
          (should (buffer-live-p contacts))
          (deltachat-contacts-quit)
          (should-not (buffer-live-p contacts))))
      (let ((members (with-current-buffer (deltachat-open-chat alice group) (deltachat-chat-profile))))
        (with-current-buffer (with-current-buffer members (deltachat-chat-profile-add))
          (goto-char (point-min))
          (while (tabulated-list-get-id) (deltachat-picker-mark))
          (deltachat-picker-add))
        (should (deltachat-e2e--has members "^ *Bob "))
        (should (deltachat-e2e--has members "^ *Carol ")))
      (deltachat-call-sync "misc_send_text_message" alice group "first practice on friday")
      (deltachat-e2e--wait "the group at Bob" (lambda () (deltachat-e2e--chat-named bob "Band")))
      (deltachat-e2e--wait "the group at Carol" (lambda () (deltachat-e2e--chat-named carol "Band"))))))

(ert-deftest deltachat-e2e-pinned-messages-at-the-other-side ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (pcase-let* ((`(,alice ,bob ,alice-chat ,bob-chat) (deltachat-e2e--pair))
                 (bob-buf (deltachat--chat-buffer bob bob-chat t))
                 (alice-buf (deltachat--chat-buffer alice alice-chat t)))
      (dolist (n '(1 2 3))
        (with-current-buffer alice-buf
          (goto-char (point-max)) (insert (format "note %d" n)) (deltachat-return)))
      (deltachat-e2e--wait "the notes at Bob" (lambda () (deltachat-e2e--has bob-buf "Alice: note 3")))
      ;; Alice pins note 1, then note 3, with C-c C-t
      (dolist (n '(1 3))
        (deltachat-e2e--goto alice-buf (format "me: note %d" n))
        (with-current-buffer alice-buf (deltachat-pin)))
      ;; core's summary, without the sender
      (with-current-buffer alice-buf
        (should (string-match-p "\\`1/2 | note 3\\'" (deltachat--pinned-banner 80))))
      ;; Bob's banner follows by itself, the last pinned on top
      (deltachat-e2e--wait "the banner at Bob"
                           (lambda () (with-current-buffer bob-buf
                                        (string-match-p "\\`1/2 | note 3\\'"
                                                        (or (deltachat--pinned-banner 80) "")))))
      (deltachat-e2e--goto alice-buf "me: note 3")
      (with-current-buffer alice-buf (deltachat-pin))
      (deltachat-e2e--wait "one pin left at Bob"
                           (lambda () (with-current-buffer bob-buf
                                        (string-match-p "\\`1/1 | note 1\\'"
                                                        (or (deltachat--pinned-banner 80) ""))))))))

(ert-deftest deltachat-e2e-make-a-group-and-a-channel-from-the-list ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (pcase-let* ((`(,alice ,bob ,_ ,_) (deltachat-e2e--pair))
                 (answer ?g) (name "Study group"))
      (cl-letf (((symbol-function 'read-multiple-choice) (lambda (_p choices &rest _) (assq answer choices)))
                ((symbol-function 'read-string) (lambda (&rest _) name))
                ;; two profiles here, the new chats go to Alice's
                ((symbol-function 'deltachat--read-account) (lambda (&rest _) alice)))
        (with-current-buffer (deltachat-list) (deltachat-new-chat))
        ;; the picker came up: add Bob, then write
        (with-current-buffer (window-buffer)
          (should (derived-mode-p 'deltachat-picker-mode))
          (goto-char (point-min))
          (re-search-forward "^ *Bob ")
          (deltachat-picker-add))
        (let ((group (deltachat-e2e--chat-named alice "Study group")))
          (should (equal (length (deltachat-call-sync "get_chat_contacts" alice group)) 2))
          (deltachat-call-sync "misc_send_text_message" alice group "first session tuesday"))
        (deltachat-e2e--wait "the group at Bob" (lambda () (deltachat-e2e--chat-named bob "Study group")))
        (setq answer ?c name "Alice's news")
        (with-current-buffer (deltachat-list) (deltachat-new-chat))
        (should (equal (alist-get 'chatType (deltachat-call-sync "get_basic_chat_info" alice
                                                                 (deltachat-e2e--chat-named alice "Alice's news")))
                       "OutBroadcast"))))))

(ert-deftest deltachat-e2e-reply-privately-and-follow-the-quote-back ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (pcase-let* ((`(,alice ,bob ,alice-chat ,bob-chat) (deltachat-e2e--pair))
                 (group (deltachat-call-sync "create_group_chat" alice "Committee" :false)))
      (deltachat-call-sync "add_contact_to_chat" alice group
                           (car (deltachat-call-sync "get_chat_contacts" alice alice-chat)))
      (deltachat-call-sync "misc_send_text_message" alice group "welcome")
      (let* ((bob-group (deltachat-e2e--wait "the group at Bob"
                                             (lambda () (deltachat-e2e--chat-named bob "Committee"))))
             (alice-group-buf (deltachat--chat-buffer alice group t))
             (bob-private-buf (deltachat--chat-buffer bob bob-chat t)))
        (deltachat-call-sync "misc_send_text_message" bob bob-group "who takes the minutes?")
        (deltachat-e2e--wait "Bob's question in the group at Alice"
                             (lambda () (deltachat-e2e--has alice-group-buf "Bob: who takes the minutes")))
        ;; Alice answers him privately
        (deltachat-e2e--goto alice-group-buf "Bob: who takes")
        (with-current-buffer alice-group-buf (deltachat-reply-privately))
        (with-current-buffer (deltachat--chat-buffer alice alice-chat)
          (should (eq (window-buffer) (current-buffer)))
          (goto-char (point-max))
          (insert "I can do it")
          (deltachat-return))
        ;; Bob gets it in their private chat, quoting the group message
        (deltachat-e2e--wait "the private answer at Bob"
                             (lambda () (deltachat-e2e--has bob-private-buf "who takes the minutes.*\n  I can do it")))
        ;; and the quote takes him to the group, at his question
        (deltachat-e2e--goto bob-private-buf "> .*who takes the minutes")
        (with-current-buffer bob-private-buf (forward-char 4) (deltachat-return))
        (should (eq (window-buffer) (deltachat--chat-buffer bob bob-group)))
        (with-current-buffer (window-buffer)
          (should (string-match-p "me: who takes the minutes" (thing-at-point 'line t))))))))

(ert-deftest deltachat-e2e-chat-settings-reach-the-members ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (pcase-let* ((`(,alice ,bob ,alice-chat ,_) (deltachat-e2e--pair))
                 (group (deltachat-call-sync "create_group_chat" alice "Club" :false))
                 (answers nil))
      (deltachat-call-sync "add_contact_to_chat" alice group
                           (car (deltachat-call-sync "get_chat_contacts" alice alice-chat)))
      (deltachat-call-sync "misc_send_text_message" alice group "hi")
      (let ((bob-group (deltachat-e2e--wait "the group at Bob" (lambda () (deltachat-e2e--chat-named bob "Club")))))
        (cl-letf (((symbol-function 'read-multiple-choice) (lambda (_p choices &rest _) (assq (pop answers) choices)))
                  ((symbol-function 'read-string) (lambda (&rest _) (pop answers))))
          (with-current-buffer (deltachat--chat-buffer alice group t)
            (dolist (change '((?n "Book club") (?d "We read one book a month") (?t ?h)))
              (setq answers change)
              ;; changes too close together can lose against each other in core
              (sleep-for 1.5)
              (deltachat-chat-settings))
            (should (string-prefix-p "Book club" (deltachat--header-line 80))))
          (deltachat-e2e--wait "all three at Bob"
                               (lambda ()
                                 (let ((full (deltachat-call-sync "get_full_chat_by_id" bob bob-group)))
                                   (and (equal (alist-get 'name full) "Book club")
                                        (equal (deltachat-call-sync "get_chat_description" bob bob-group)
                                               "We read one book a month")
                                        (eql (alist-get 'ephemeralTimer full) 3600)))))
          ;; in a one-to-one chat the name is the contact's, only here
          (with-current-buffer (deltachat--chat-buffer alice alice-chat t)
            (setq answers (list ?n "Bobby"))
            (deltachat-chat-settings)
            (should (string-prefix-p "Bobby" (deltachat--header-line 80)))
            ;; an empty name takes the alias away again
            (setq answers (list ?n ""))
            (deltachat-chat-settings)
            (should (string-prefix-p "Bob " (deltachat--header-line 80)))))))))

(ert-deftest deltachat-e2e-profile-relays-and-deletion ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((alice (deltachat-create-profile deltachat-e2e-relay "Alice"))
           (bob (deltachat-create-profile deltachat-e2e-relay "Bob"))
           (list (deltachat-list)))
      (deltachat-e2e--wait "both profiles in the list"
                           (lambda () (and (deltachat-e2e--has list "^▾ .*Alice  ")
                                           (deltachat-e2e--has list "^▾ .*Bob  "))))
      ;; Alice's relays: the one she was made on, and never a password
      (with-current-buffer list
        (goto-char (point-min))
        (re-search-forward "^▾ .*Alice  ")
        (with-current-buffer (deltachat-list-relays)
          (should (string-match-p (concat (regexp-quote deltachat-e2e-relay) " +[^ ]+@"
                                          (regexp-quote deltachat-e2e-relay) "$")
                                  (buffer-string)))
          (should (= 1 (count-lines (point-min) (point-max))))
          (kill-buffer)))
      ;; Bob's profile goes, with a yes, from the list on screen as a user has it
      (pop-to-buffer-same-window list)
      (cl-letf (((symbol-function 'yes-or-no-p) #'always))
        (with-current-buffer list
          (goto-char (point-min))
          (re-search-forward "^▾ .*Bob  ")
          (deltachat-list-delete-profile)))
      (should (equal (deltachat-call-sync "get_all_account_ids") (list alice)))
      (ignore bob)
      (deltachat-e2e--wait "Bob gone from the list" (lambda () (not (deltachat-e2e--has list "Bob")))))))

(defvar deltachat-e2e-relay2 (let ((relay (getenv "DELTACHAT_TEST_RELAY2")))
                                (and relay (not (string-empty-p relay)) relay))
  "A second relay, for adding one to a profile; without it, that part is skipped.")

(ert-deftest deltachat-e2e-add-a-profile-and-its-relays ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((image (make-temp-file "me" nil ".png"))
           (answers (list (concat "dcaccount:" deltachat-e2e-relay) "Carla" image))
           account)
      ;; a small red square
      (with-temp-file image
        (set-buffer-multibyte nil)
        (insert (base64-decode-string "iVBORw0KGgoAAAANSUhEUgAAAAgAAAAICAIAAABLbSncAAAAEUlEQVR4nGM4YWODFTEMLQkAZZlQAVIPr1MAAAAASUVORK5CYII=")))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) (pop answers)))
                ((symbol-function 'read-file-name) (lambda (&rest _) (pop answers)))
                ((symbol-function 'y-or-n-p) #'always))
        (setq account (call-interactively #'deltachat-add-profile))
        ;; name and image are set, and the profile is on the relay it was given
        (should (deltachat-call-sync "is_configured" account))
        (should (equal (deltachat-call-sync "get_config" account "displayname") "Carla"))
        (should (deltachat-call-sync "get_config" account "selfavatar"))
        ;; an invite link brings the inviter's relay
        (setq answers (list (deltachat-invite-link account) "Dora" ""))
        (let ((dora (call-interactively #'deltachat-add-profile)))
          (should (equal (deltachat-call-sync "get_config" dora "displayname") "Dora"))
          (should (string-suffix-p (concat "@" deltachat-e2e-relay)
                                   (alist-get 'addr (car (deltachat-call-sync "list_transports" dora))))))
        ;; adding and removing relays needs a second relay
        (unless deltachat-e2e-relay2 (ert-skip "no second relay, see RELAY2"))
        (with-current-buffer (deltachat--relays-buffer account)
          (should (= 1 (count-lines (point-min) (point-max))))
          (should (string-match-p (concat "^" (regexp-quote deltachat-e2e-relay) " ") (buffer-string)))
          ;; a second relay, then the first one goes
          (setq answers (list deltachat-e2e-relay2))
          (call-interactively #'deltachat-relays-add)
          (should (= 2 (count-lines (point-min) (point-max))))
          (goto-char (point-min))
          (re-search-forward (concat "^" (regexp-quote deltachat-e2e-relay) " "))
          (deltachat-relays-remove)
          (should (= 1 (count-lines (point-min) (point-max))))
          (should (string-match-p (concat "^" (regexp-quote deltachat-e2e-relay2) " ") (buffer-string)))
          ;; the last one stays
          (goto-char (point-min))
          (should-error (deltachat-relays-remove) :type 'user-error)
          (kill-buffer))))))

(ert-deftest deltachat-e2e-profile-config ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((account (deltachat-create-profile deltachat-e2e-relay "Erin"))
           (keys (split-string (deltachat-call-sync "get_config" account "sys.config_keys")))
           (answers nil))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) (pop answers))))
        (with-current-buffer (deltachat--config-buffer account)
          ;; every key core lists but that list itself
          (should (= (length tabulated-list-entries) (1- (length keys))))
          (should-not (assoc "sys.config_keys" tabulated-list-entries))
          (should (string-match-p "^ *displayname +Erin *$" (buffer-string)))
          ;; whatever secrets core holds, none is on screen
          (dolist (key (seq-filter #'deltachat--config-secret-p keys))
            (let ((value (deltachat-call-sync "get_config" account key)))
              (when (and value (> (length value) 3))
                (should-not (string-search value (buffer-string))))))
          ;; a change goes to core
          (goto-char (point-min))
          (while (not (equal (tabulated-list-get-id) "displayname")) (forward-line 1))
          (setq answers (list "Erin B."))
          (deltachat-config-edit)
          (should (equal (deltachat-call-sync "get_config" account "displayname") "Erin B."))
          (should (string-match-p "^ *displayname +Erin B\\. *$" (buffer-string)))
          (kill-buffer))))))

(ert-deftest deltachat-e2e-mute-a-profile ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (gus (deltachat-create-profile deltachat-e2e-relay "Gus"))
           (list (deltachat)))
      (with-current-buffer list
        (deltachat-list-refresh)
        (deltachat-e2e--wait "the list" (lambda () (string-match-p "^▾ .*Gus  " (buffer-string))))
        ;; connected, the headers say nothing about it
        (deltachat-e2e--wait "the profiles connected"
                             (lambda ()
                               (deltachat-list-refresh)
                               (accept-process-output nil 0.2)
                               (and (eql (gethash gus deltachat--connectivity) 4000)
                                    (string-match-p "^▾ .*Gus  [0-9]+ chats?\\(, [0-9]+ new\\)?$" (buffer-string))))
                             60)
        ;; M on Fay's header mutes her in core, and the header says so
        (goto-char (point-min))
        (re-search-forward "^▾ .*Fay  ")
        (deltachat-list-mute-profile)
        (should (equal (deltachat-call-sync "get_config" fay "is_muted") "1"))
        (deltachat-e2e--wait "the muted header" (lambda () (string-match-p "^▾ .*Fay (muted)  " (buffer-string))))
        (should-not (string-match-p "Gus (muted)" (buffer-string)))
        ;; and again unmutes her
        (goto-char (point-min))
        (re-search-forward "^▾ .*Fay (muted)")
        (deltachat-list-mute-profile)
        (should (equal (deltachat-call-sync "get_config" fay "is_muted") "0"))
        (deltachat-e2e--wait "the header" (lambda () (string-match-p "^▾ .*Fay  " (buffer-string))))))))

(ert-deftest deltachat-e2e-mark-a-chat-read-or-unread ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((alice (deltachat-create-profile deltachat-e2e-relay "Alice"))
           (bob (deltachat-create-profile deltachat-e2e-relay "Bob"))
           (bob-chat (deltachat-join bob (deltachat-invite-link alice)))
           (alice-chat (deltachat-e2e--wait "the handshake" (lambda () (deltachat-e2e--chat-named alice "Bob")) 120))
           (list (deltachat)))
      (deltachat-call-sync "accept_chat" alice alice-chat)
      (deltachat-call-sync "misc_send_text_message" bob bob-chat "read me")
      (deltachat-e2e--wait "the message at Alice"
                           (lambda () (> (deltachat-call-sync "get_fresh_msg_cnt" alice alice-chat) 0)) 60)
      (with-current-buffer list
        (deltachat-list-refresh)
        (deltachat-e2e--wait "Bob in the list" (lambda () (deltachat-e2e--in-list list "Alice" "Bob")))
        (deltachat-list-toggle-read)
        (should (= (deltachat-call-sync "get_fresh_msg_cnt" alice alice-chat) 0))
        (deltachat-e2e--in-list list "Alice" "Bob")
        (deltachat-list-toggle-read)
        (should (= (deltachat-call-sync "get_fresh_msg_cnt" alice alice-chat) 1))
        ;; r on Alice's header marks all her chats read
        (goto-char (point-min))
        (re-search-forward "^▾ .*Alice")
        (deltachat-list-toggle-read)
        (should (= (deltachat-call-sync "get_fresh_msg_cnt" alice alice-chat) 0))
        ;; a search with no match, which q ends, back to all chats
        (deltachat-list-search "nothing like this")
        (deltachat-e2e--wait "the empty search" (lambda () (not (string-search "Bob" (buffer-string)))))
        (deltachat-list-quit)
        (should (equal mode-name "Delta Chat"))
        (deltachat-e2e--wait "Bob back in the list" (lambda () (deltachat-e2e--in-list list "Alice" "Bob")))))))

(ert-deftest deltachat-e2e-several-chats-at-once ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (gus (deltachat-create-profile deltachat-e2e-relay "Gus"))
           (groups (mapcar (lambda (name) (deltachat-call-sync "create_group_chat" fay name :false)) '("one" "two")))
           (list (deltachat)))
      (with-current-buffer list
        (deltachat-list-refresh)
        ;; all of Fay's chats in the list, not just the groups
        (deltachat-e2e--wait "the groups" (lambda () (deltachat-e2e--in-list list "Fay" "two")))
        (deltachat-e2e--wait "all of Fay's chats"
                             (lambda ()
                               (deltachat-list-refresh)
                               (accept-process-output nil 0.2)
                               (= (seq-count (lambda (id) (eql (car id) fay)) (deltachat--list-chats-in (point-min) (point-max)))
                                  (length (deltachat-call-sync "get_chatlist_entries" fay :null :null :null)))))
        ;; * on Fay's header marks all her chats, and e archives them in core
        (goto-char (point-min))
        (re-search-forward "^▾ .*Fay  ")
        (deltachat-list-mark)
        ;; all of Fay's chats the list shows: a chat core adds meanwhile is not shown yet
        (should (equal (sort (mapcar #'cdr deltachat--list-marks) #'<)
                       (sort (mapcar #'cdr (seq-filter (lambda (id) (eql (car id) fay))
                                                       (deltachat--list-chats-in (point-min) (point-max))))
                             #'<)))
        (should (cl-subsetp groups (mapcar #'cdr deltachat--list-marks)))
        (should-not (seq-find (lambda (m) (eql (car m) gus)) deltachat--list-marks))
        (deltachat-list-archive)
        (dolist (group groups)
          (should (alist-get 'archived (deltachat-call-sync "get_basic_chat_info" fay group))))
        (should (deltachat-call-sync "get_chatlist_entries" gus :null :null :null))
        ;; archived, they left the list and so the marks
        (deltachat-e2e--wait "the list without them" (lambda () (not (deltachat-e2e--in-list list "Fay" "two"))))
        (should-not deltachat--list-marks)))))

(ert-deftest deltachat-e2e-delete-several-chats ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (groups (mapcar (lambda (name) (deltachat-call-sync "create_group_chat" fay name :false)) '("one" "two")))
           (list (progn (deltachat-create-profile deltachat-e2e-relay "Gus") (deltachat))))
      (with-current-buffer list
        (deltachat-list-refresh)
        (deltachat-e2e--wait "the groups" (lambda () (and (deltachat-e2e--in-list list "Fay" "one")
                                                          (deltachat-e2e--in-list list "Fay" "two"))))
        ;; the name, padded, not "one" in the device message's summary
        (dolist (name '("one  " "two  "))
          (deltachat-e2e--in-list list "Fay" name)
          (deltachat-list-mark))
        (cl-letf (((symbol-function 'read-multiple-choice) (lambda (_prompt options &rest _) (assq ?d options))))
          (deltachat-list-leave))
        (let ((left (deltachat-call-sync "get_chatlist_entries" fay :null :null :null)))
          (dolist (group groups) (should-not (memql group left))))
        (deltachat-e2e--wait "the list without them" (lambda () (not (deltachat-e2e--in-list list "Fay" "one  "))))))))

(ert-deftest deltachat-e2e-another-accounts-dir-for-a-while ()
  "C-u M-x deltachat opens another accounts directory, closing the one open,
and back again; nothing is saved."
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (first deltachat-config-dir)
           (other (expand-file-name "other/" dir))
           (chat (deltachat-open-chat fay (deltachat-call-sync "create_chat_by_contact_id" fay 1)))
           (answer other) saved)
      (cl-letf (((symbol-function 'read-file-name) (lambda (_p _d default &rest _) default))
                ((symbol-function 'read-directory-name) (lambda (&rest _) answer))
                ((symbol-function 'yes-or-no-p) #'always)
                ((symbol-function 'customize-save-variable) (lambda (&rest args) (push args saved))))
        (deltachat '(4))
        ;; the other directory, empty: no Fay, her chat closed
        (should (equal deltachat-config-dir other))
        (should (process-live-p deltachat--process))
        (should-not (buffer-live-p chat))
        (should-not (deltachat--accounts))
        (should (file-directory-p other))
        ;; and back
        (setq answer first)
        (deltachat '(4))
        (should (equal (mapcar #'cdr (deltachat--accounts)) '("Fay")))
        (should-not saved)))))

(ert-deftest deltachat-e2e-app-update-with-emoji ()
  "An app's update with emoji reaches core whole, on any Emacs."
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (self (deltachat-call-sync "create_chat_by_contact_id" fay 1))
           (xdc (expand-file-name "test-app.xdc" (file-name-directory (locate-library "deltachat-e2e"))))
           (app (deltachat-call-sync "send_msg" fay self `((file . ,xdc) (filename . "test-app.xdc")
                                                          (viewtype . "Webxdc")))))
      (deltachat--app-message fay app (concat "{\"op\":\"sendUpdate\",\"update\":{\"payload\":"
                                              "{\"t\":\"Grüße \\ud83d\\ude00\"}},\"descr\":\"\\ud83c\\udf89\"}"))
      (deltachat-e2e--wait "the update in core"
                           (lambda () (string-match-p "Grüße 😀"
                                                      (deltachat-call-sync "get_webxdc_status_updates" fay app 0)))))))

(ert-deftest deltachat-e2e-paste-text-as-a-file ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (self (deltachat-call-sync "create_chat_by_contact_id" fay 1))
           (buf (deltachat-open-chat fay self))
           (kill-ring nil) (interprogram-paste-function nil))
      (kill-new "line one\nline two 😀\n")
      (with-current-buffer buf
        (deltachat-paste-text-file)
        (insert "the log")
        (deltachat-return))
      (let ((msg (deltachat-e2e--wait "the file sent"
                                      (lambda ()
                                        (seq-find (lambda (m) (equal (alist-get 'fileName m) "paste.txt"))
                                                  (mapcar (lambda (id) (deltachat--fetch fay id))
                                                          (deltachat-call-sync "get_message_ids" fay self :false :false))))
                                      30)))
        (should (equal (alist-get 'text msg) "the log"))
        (should (equal (with-temp-buffer (insert-file-contents (alist-get 'file msg)) (buffer-string))
                       "line one\nline two 😀\n"))))))

(ert-deftest deltachat-e2e-the-keys-of-each-buffer ()
  "? shows the keys in the buffers of a profile, the next key closes them."
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (self (deltachat-call-sync "create_chat_by_contact_id" fay 1))
           (notes (expand-file-name "notes.txt" dir)))
      (with-temp-file notes (insert "milk"))
      (deltachat-call-sync "send_msg" fay self `((file . ,notes) (filename . "notes.txt")))
      (let ((chat (deltachat-open-chat fay self)))
        (dolist (buf (list (deltachat-list) chat (with-current-buffer chat (deltachat-media '(?f "files" "File")))
                           (with-current-buffer (deltachat-list) (deltachat-contacts))))
          (with-current-buffer buf
            (let (exit)
              (cl-letf (((symbol-function 'set-transient-map) (lambda (_m _k e) (setq exit e))))
                (deltachat-keys))
              (should (> (length (split-string (with-current-buffer "*dc keys*" (buffer-string)) "\n" t)) 2))
              (funcall exit)
              (should-not (get-buffer "*dc keys*")))))))))

(ert-deftest deltachat-e2e-back-to-a-chat-redrawn-meanwhile ()
  "The chat drawn anew, as core's events have it, while another buffer is in
its window: back there, point is in the input."
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (self (deltachat-call-sync "create_chat_by_contact_id" fay 1))
           (buf (progn (deltachat-call-sync "misc_send_text_message" fay self "one")
                       (deltachat-open-chat fay self)))
           (other (get-buffer-create " other")))
      (deltachat-e2e--wait "the message" (lambda () (deltachat-e2e--has buf "one")))
      (switch-to-buffer buf)
      (goto-char (point-max))
      (insert "half typed")
      (switch-to-buffer other)
      ;; a change to the whole chat: drawn anew
      (deltachat--dirty-message fay self 0)
      (deltachat--flush)
      (deltachat-e2e--wait "the drawing anew" (lambda () (with-current-buffer buf (deltachat-e2e--has buf "one"))))
      (accept-process-output nil 0.5)
      (switch-to-buffer buf)
      (should (>= (point) deltachat--input-marker))
      (should (equal (buffer-substring-no-properties deltachat--input-marker (point)) "half typed"))
      ;; sent, the input empty: a new message refreshes the header, which
      ;; draws the prompt anew, while another buffer is in the window
      (deltachat-return)
      (deltachat-e2e--wait "sent" (lambda () (deltachat-e2e--has buf "half typed")))
      (should (= (point) (point-max)))
      (switch-to-buffer other)
      (cl-pushnew (cons fay self) deltachat--dirty-info :test #'equal)
      (deltachat--flush)
      (accept-process-output nil 0.5)
      (switch-to-buffer buf)
      (should (= (point) (point-max)))
      (kill-buffer other))))

(ert-deftest deltachat-e2e-open-the-pinned-file ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (self (deltachat-call-sync "create_chat_by_contact_id" fay 1))
           (xdc (expand-file-name "test-app.xdc" (file-name-directory (locate-library "deltachat-e2e"))))
           (app (deltachat-call-sync "send_msg" fay self `((file . ,xdc) (filename . "test-app.xdc")
                                                          (viewtype . "Webxdc"))))
           (notes (expand-file-name "notes.txt" dir))
           (doc (progn (with-temp-file notes (insert "milk"))
                       (deltachat-call-sync "send_msg" fay self `((file . ,notes) (filename . "notes.txt")))))
           (buf (progn (deltachat-call-sync "set_pinned_message_state" fay app t)
                       (deltachat-open-chat fay self)))
           opened)
      (cl-letf (((symbol-function 'deltachat--open-app) (lambda (a m) (setq opened (list a m))))
                (deltachat-open-file-function (lambda (f) (setq opened f))))
        (with-current-buffer buf
          (deltachat-e2e--wait "the banner" (lambda () deltachat--pinned))
          (deltachat-pinned-open)
          (should (equal opened (list fay app)))
          ;; the file pinned last shows first
          (deltachat-e2e--goto buf "notes.txt")
          (should (eql (deltachat--msg-at-point) doc))
          (deltachat-pin)
          (deltachat-e2e--wait "both pinned" (lambda () (= (length deltachat--pinned) 2)) 30)
          (setq deltachat--pinned-index 0)
          (deltachat-pinned-open)
          (should (equal (with-temp-buffer (insert-file-contents opened) (buffer-string)) "milk")))))))

(ert-deftest deltachat-e2e-pinned-photo-in-the-banner ()
  "A pinned photo shows as a thumbnail with core's summary, without the
sender and the type."
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (self (deltachat-call-sync "create_chat_by_contact_id" fay 1))
           (image (expand-file-name "sea.png" dir)))
      (with-temp-file image
        (set-buffer-multibyte nil)
        (insert (base64-decode-string "iVBORw0KGgoAAAANSUhEUgAAAAgAAAAICAIAAABLbSncAAAAEUlEQVR4nGM4YWODFTEMLQkAZZlQAVIPr1MAAAAASUVORK5CYII=")))
      (let ((photo (deltachat-call-sync "send_msg" fay self `((file . ,image) (filename . "sea.png")
                                                              (viewtype . "Image") (text . "the beach")))))
        (deltachat-call-sync "set_pinned_message_state" fay photo t)
        (cl-letf (((symbol-function 'display-images-p) #'always)
                  ((symbol-function 'image-type-available-p) #'always)
                  ((symbol-function 'create-image) (lambda (data &rest props) `(image :type svg :data ,data ,@props))))
          (with-current-buffer (deltachat-open-chat fay self)
            (deltachat-e2e--wait "the banner" (lambda () deltachat--pinned))
            (let ((banner (deltachat--pinned-banner 80)))
              (should (equal (substring-no-properties banner) "1/1 |   the beach"))
              (should (eq (car-safe (get-text-property 6 'display banner)) 'image)))))))))

(ert-deftest deltachat-e2e-undo-is-for-the-input ()
  "A message that comes while typing stays when undo takes the typing back."
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (self (deltachat-call-sync "create_chat_by_contact_id" fay 1))
           (buf (deltachat-open-chat fay self)))
      (with-current-buffer buf
        (buffer-enable-undo)
        (goto-char (point-max))
        (insert "half typed") (undo-boundary)
        (deltachat-call-sync "misc_send_text_message" fay self "came meanwhile")
        (deltachat-e2e--wait "the message" (lambda () (deltachat-e2e--has buf "came meanwhile")))
        (goto-char (point-max))
        (setq last-command nil)
        (undo)
        (should (deltachat-e2e--has buf "came meanwhile"))
        (should (equal (buffer-substring-no-properties deltachat--input-marker (point-max)) ""))))))

(ert-deftest deltachat-e2e-copy-the-text ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (self (deltachat-call-sync "create_chat_by_contact_id" fay 1))
           (kill-ring nil) (interprogram-cut-function nil))
      (deltachat-call-sync "misc_send_text_message" fay self "buy milk\nand bread 🍞")
      (let ((buf (deltachat-open-chat fay self)))
        (deltachat-e2e--wait "the message" (lambda () (deltachat-e2e--has buf "buy milk")))
        (with-current-buffer buf
          (deltachat-e2e--goto buf "and bread")
          (deltachat-copy-text)
          (should (equal (current-kill 0) "buy milk\nand bread 🍞")))))))

(ert-deftest deltachat-e2e-save-from-the-forward-list ()
  "s in the list to forward to saves the files of the messages instead."
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (self (deltachat-call-sync "create_chat_by_contact_id" fay 1))
           (a (expand-file-name "a.txt" dir)) (b (expand-file-name "b.txt" dir))
           (out (expand-file-name "out" dir)))
      (with-temp-file a (insert "first"))
      (with-temp-file b (insert "second"))
      (let ((ids (list (deltachat-call-sync "send_msg" fay self `((file . ,a) (filename . "a.txt")))
                       (deltachat-call-sync "send_msg" fay self `((file . ,b) (filename . "b.txt"))))))
        (with-current-buffer (deltachat--forward-list fay ids)
          (deltachat-forward-save out))
        (should (equal (directory-files out nil "txt") '("a.txt" "b.txt")))
        (should (equal (with-temp-buffer (insert-file-contents (expand-file-name "b.txt" out)) (buffer-string))
                       "second"))
        ;; nothing was forwarded
        (should (= 2 (length (deltachat-call-sync "get_message_ids" fay self :false :false))))
        (should-not (get-buffer "*dc forward*"))))))

(ert-deftest deltachat-e2e-forward-across-profiles ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (gus (deltachat-create-profile deltachat-e2e-relay "Gus"))
           (fay-self (deltachat-call-sync "create_chat_by_contact_id" fay 1))
           (gus-self (deltachat-call-sync "create_chat_by_contact_id" gus 1))
           (group (deltachat-call-sync "create_group_chat" fay "plans" :false))
           (text-of (lambda (account chat)
                      (mapcar (lambda (m) (alist-get 'text (cdr m)))
                              (deltachat-call-sync "get_messages" account
                                                   (vconcat (deltachat-call-sync "get_message_ids" account chat
                                                                                 :false :false))))))
           (buf (progn (deltachat-call-sync "misc_send_text_message" fay fay-self "pass it on")
                       (deltachat-open-chat fay fay-self))))
      (deltachat-e2e--wait "the message" (lambda () (deltachat-e2e--has buf "pass it on")))
      (cl-flet ((forward-to (profile chat)
                  (let ((list (with-current-buffer buf (deltachat-e2e--goto buf "pass it on") (deltachat-forward))))
                    (deltachat-e2e--wait "the chats to forward to" (lambda () (deltachat-e2e--in-list list profile chat)))
                    ;; no device chat to forward to
                    (with-current-buffer list
                      (should-not (string-match-p "Device messages" (buffer-string)))
                      (deltachat-e2e--in-list list profile chat)
                      (deltachat-forward-here)))))
        ;; to another profile
        (forward-to "Gus" "Saved messages")
        (deltachat-e2e--wait "the message at Gus" (lambda () (member "pass it on" (funcall text-of gus gus-self))))
        ;; and to a group of the same profile
        (forward-to "Fay" "plans  ")
        (deltachat-e2e--wait "the message in the group" (lambda () (member "pass it on" (funcall text-of fay group))))
        (should (eq (window-buffer) (deltachat--chat-buffer fay group)))
        (deltachat-e2e--wait "the forwarded mark" (lambda () (deltachat-e2e--has (window-buffer) "Forwarded\n  pass it on")))))))

(ert-deftest deltachat-e2e-delete-several-messages ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (self (deltachat-call-sync "create_chat_by_contact_id" fay 1))
           (ids (mapcar (lambda (text) (deltachat-call-sync "misc_send_text_message" fay self text))
                        '("keep this" "drop one" "drop two")))
           (buf (deltachat-open-chat fay self)))
      (deltachat-e2e--wait "the messages" (lambda () (deltachat-e2e--has buf "drop two")))
      (with-current-buffer buf
        (deltachat-e2e--goto buf "drop one")
        (deltachat-mark-message nil)
        (deltachat-e2e--goto buf "drop two")
        (deltachat-mark-message nil)
        (cl-letf (((symbol-function 'yes-or-no-p) #'always))
          (deltachat-delete nil))
        (let ((left (deltachat-call-sync "get_message_ids" fay self :false :false)))
          (should (memql (car ids) left))
          (should-not (memql (nth 1 ids) left))
          (should-not (memql (nth 2 ids) left)))
        (should (deltachat-e2e--has buf "keep this"))
        (should-not (deltachat-e2e--has buf "drop"))))))

(ert-deftest deltachat-e2e-search-messages-in-a-chat ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (self (deltachat-call-sync "create_chat_by_contact_id" fay 1))
           (ids (mapcar (lambda (text) (deltachat-call-sync "misc_send_text_message" fay self text))
                        '("buy milk" "call the bank" "more milk please")))
           (buf (deltachat-open-chat fay self)))
      (deltachat-e2e--wait "the messages" (lambda () (deltachat-e2e--has buf "more milk")))
      (let ((found (with-current-buffer buf (deltachat-search-messages "milk"))))
        (with-current-buffer found
          (should (string-match-p "buy milk.*\n.*more milk please" (buffer-string)))
          (should-not (string-match-p "bank" (buffer-string)))
          (goto-char (point-min))
          (search-forward "more milk")
          (deltachat-pinned-goto))
        (should (eq (window-buffer) buf))
        (with-current-buffer buf
          (should (eql (get-text-property (point) 'deltachat-msg) (nth 2 ids))))))))

(ert-deftest deltachat-e2e-search-messages-everywhere ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (gus (deltachat-create-profile deltachat-e2e-relay "Gus"))
           (fay-self (deltachat-call-sync "create_chat_by_contact_id" fay 1))
           (group (deltachat-call-sync "create_group_chat" gus "Kitchen" :false))
           (_ (deltachat-call-sync "misc_send_text_message" fay fay-self "buy oat milk"))
           (wanted (deltachat-call-sync "misc_send_text_message" gus group "milk is in the fridge")))
      (deltachat-call-sync "misc_send_text_message" gus group "nothing here")
      (let ((found (deltachat-list-search-messages "milk")))
        (with-current-buffer found
          (should (string-match-p "Fay\n.*\n.*buy oat milk" (buffer-string)))
          (should (string-match-p "Gus\nKitchen\n.*milk is in the fridge" (buffer-string)))
          (should-not (string-match-p "nothing here" (buffer-string)))
          (goto-char (point-min))
          (search-forward "in the fridge")
          (deltachat-found-goto))
        (should (eq (window-buffer) (deltachat--chat-buffer gus group)))
        (with-current-buffer (window-buffer)
          (should (eql (get-text-property (point) 'deltachat-msg) wanted))))
      ;; only Gus's
      (with-current-buffer (deltachat-list-search-messages "milk" gus)
        (should (string-match-p "\\`Kitchen\n.*milk is in the fridge" (buffer-string)))
        (should-not (string-match-p "oat milk" (buffer-string)))
        (kill-buffer)))))

(ert-deftest deltachat-e2e-share-a-message-across-profiles ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (gus (deltachat-create-profile deltachat-e2e-relay "Gus"))
           (fay-self (deltachat-call-sync "create_chat_by_contact_id" fay 1))
           (gus-self (deltachat-call-sync "create_chat_by_contact_id" gus 1))
           (file (expand-file-name "notes.txt" dir))
           (msgs-of (lambda (account chat)
                      (mapcar #'cdr (deltachat-call-sync
                                     "get_messages" account
                                     (vconcat (deltachat-call-sync "get_message_ids" account chat :false :false))))))
           buf)
      (with-temp-file file (insert "shopping list"))
      (deltachat-call-sync "send_msg" fay fay-self `((text . "the notes") (file . ,file) (filename . "notes.txt")))
      (setq buf (deltachat-open-chat fay fay-self))
      (deltachat-e2e--wait "the message" (lambda () (deltachat-e2e--has buf "the notes")))
      (let ((before (length (funcall msgs-of gus gus-self)))
            (list (with-current-buffer buf (deltachat-e2e--goto buf "the notes") (deltachat-share))))
        (deltachat-e2e--wait "the chats" (lambda () (deltachat-e2e--in-list list "Gus" "Saved messages")))
        (with-current-buffer list (deltachat-forward-here))
        ;; in Gus's draft, not sent
        (with-current-buffer (window-buffer)
          (should (eq (current-buffer) (deltachat--chat-buffer gus gus-self)))
          (should (equal (buffer-substring-no-properties deltachat--input-marker (point-max)) "the notes"))
          (should (equal (cdr deltachat--attachment) "notes.txt"))
          (should (= (length (funcall msgs-of gus gus-self)) before))
          ;; RET sends text and file from Gus
          (deltachat-return))
        (deltachat-e2e--wait "the shared message at Gus"
                             (lambda () (seq-find (lambda (m) (and (equal (alist-get 'text m) "the notes")
                                                                   (equal (alist-get 'fileName m) "notes.txt")))
                                                  (funcall msgs-of gus gus-self))))))))

(ert-deftest deltachat-e2e-share-a-contact ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (pcase-let ((`(,alice ,bob ,alice-chat ,bob-chat) (deltachat-e2e--pair)))
      (let ((buf (deltachat-open-chat alice alice-chat)))
        ;; Alice shares her own contact with Bob
        (with-current-buffer (with-current-buffer buf (deltachat-attach-contact))
          (goto-char (point-min))
          (while (not (eql (tabulated-list-get-id) 1)) (forward-line 1))
          (deltachat-contact-pick))
        (with-current-buffer buf
          (should (string-match-p "contact to send: .*Alice"
                                  (buffer-substring-no-properties (point-min) deltachat--input-marker)))
          (deltachat-send-input))
        (let ((bob-buf (deltachat--chat-buffer bob bob-chat t)))
          (deltachat-e2e--wait "the contact at Bob" (lambda () (deltachat-e2e--has bob-buf "Alice \\[Start Chat\\]")))
          (let ((msg (deltachat--fetch bob (with-current-buffer bob-buf
                                             (get-text-property (deltachat-e2e--goto bob-buf "\\[Start Chat\\]")
                                                                'deltachat-msg)))))
            (should (equal (alist-get 'viewType msg) "Vcard"))
            (should (string-match-p "Alice" (alist-get 'displayName (alist-get 'vcardContact msg))))))))))

(ert-deftest deltachat-e2e-read-count-in-a-group ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (pcase-let* ((`(,alice ,bob ,alice-chat ,_) (deltachat-e2e--pair))
                 (group (deltachat-call-sync "create_group_chat" alice "Readers" :false)))
      (deltachat-call-sync "add_contact_to_chat" alice group
                           (car (deltachat-call-sync "get_chat_contacts" alice alice-chat)))
      (let ((alice-buf (deltachat-open-chat alice group)))
        (with-current-buffer alice-buf
          (goto-char (point-max))
          (insert "count me")
          (deltachat-send-input))
        ;; Bob opens the group and so reads it
        (let ((bob-group (deltachat-e2e--wait "the group at Bob" (lambda () (deltachat-e2e--chat-named bob "Readers")))))
          (deltachat-e2e--wait "the message at Bob"
                               (lambda () (deltachat-e2e--has (deltachat-open-chat bob bob-group) "count me"))))
        (deltachat-e2e--wait "one reader at Alice" (lambda () (deltachat-e2e--has alice-buf "count me ✓✓ 1$")) 60)
        ;; what core knows of it
        (with-current-buffer alice-buf
          (deltachat-e2e--goto alice-buf "count me")
          (with-current-buffer (deltachat-message-info)
            (should (string-match-p "^Sent: " (buffer-string)))
            (should (string-match-p "^Message-ID: " (buffer-string)))
            (kill-buffer)))
        ;; and who it is, with when
        (with-current-buffer alice-buf
          (deltachat-e2e--goto alice-buf "count me")
          (with-current-buffer (deltachat-read-receipts)
            (should (string-match-p "Bob +[0-9]\\{4\\}-[0-9-]+ [0-9:]+" (buffer-string)))
            (kill-buffer)))))))

(ert-deftest deltachat-e2e-drop-a-file-into-a-chat ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (self (deltachat-call-sync "create_chat_by_contact_id" fay 1))
           (file (make-temp-file "dropped" nil ".txt" "dropped notes"))
           (other (make-temp-file "other" nil ".txt" "other notes"))
           (buf (deltachat-open-chat fay self)))
      (cl-flet ((sent (f) (seq-some (lambda (id) (equal (alist-get 'fileName (deltachat-call-sync "get_message" fay id))
                                                        (file-name-nondirectory f)))
                                    (deltachat-call-sync "get_message_ids" fay self :false :false))))
        (set-window-buffer (selected-window) buf)
        (with-current-buffer buf
          ;; one file waits in core's draft until RET sends it
          (dnd-handle-one-url (selected-window) 'copy (concat "file://" file))
          (deltachat-e2e--wait "the file in the draft"
                               (lambda () (equal (alist-get 'fileName (deltachat-call-sync "get_draft" fay self))
                                                 (file-name-nondirectory file))))
          (goto-char (point-max))
          (deltachat-return)
          (deltachat-e2e--wait "the file sent" (lambda () (sent file)))
          ;; two go at once, after asking
          (delete-file file)
          (setq file (make-temp-file "again" nil ".txt" "again"))
          (cl-letf (((symbol-function 'y-or-n-p) #'always))
            (dnd-handle-one-url (selected-window) 'copy (concat "file://" file))
            (dnd-handle-one-url (selected-window) 'copy (concat "file://" other))
            (deltachat-e2e--wait "both files sent" (lambda () (and (sent file) (sent other)))))
          (should-not (deltachat-call-sync "get_draft" fay self))))
      (delete-file file)
      (delete-file other))))

(ert-deftest deltachat-e2e-an-app-in-a-chat ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (self (deltachat-call-sync "create_chat_by_contact_id" fay 1))
           (xdc (expand-file-name "test-app.xdc" (file-name-directory (locate-library "deltachat-e2e"))))
           (app (deltachat-call-sync "send_msg" fay self `((file . ,xdc) (filename . "test-app.xdc")
                                                          (viewtype . "Webxdc"))))
           (buf (deltachat-open-chat fay self)))
      ;; its name from the manifest, and App until it says more
      (deltachat-e2e--wait "the app" (lambda () (deltachat-e2e--has buf "\n  Test App\n  App\\b")))
      ;; its icon comes as base64 without padding
      (should (string-prefix-p "\x89PNG" (deltachat--base64-bytes
                                          (deltachat-call-sync "get_webxdc_blob" fay app "icon.png"))))
      (deltachat-call-sync "send_webxdc_status_update" fay app "{\"payload\":1,\"summary\":\"2 votes\"}" :null)
      (deltachat-e2e--wait "its summary" (lambda () (deltachat-e2e--has buf "\n  Test App\n  2 votes")))
      ;; a document name goes first, in the chat and in the media list
      (deltachat-call-sync "send_webxdc_status_update" fay app "{\"payload\":2,\"document\":\"Shopping\"}" :null)
      (deltachat-e2e--wait "its document" (lambda () (deltachat-e2e--has buf "\n  Shopping - Test App\n")))
      (should (equal (car (deltachat--app-info fay app)) "Shopping - Test App")))))

(ert-deftest deltachat-e2e-run-an-app ()
  "The test app runs in Qt WebEngine without a display, uses the API, and finds
the internet closed.  It needs DELTACHAT_TEST_WEBXDC_PYTHON, a Python with PySide6."
  (skip-unless (not (member (getenv "DELTACHAT_TEST_WEBXDC_PYTHON") '(nil ""))))
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((deltachat-webxdc-python (list (getenv "DELTACHAT_TEST_WEBXDC_PYTHON")))
           (process-environment (append '("QT_QPA_PLATFORM=offscreen" "DBUS_SESSION_BUS_ADDRESS=")
                                        process-environment))
           (fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (self (deltachat-call-sync "create_chat_by_contact_id" fay 1))
           (xdc (expand-file-name "test-app.xdc" (file-name-directory (locate-library "deltachat-e2e"))))
           (app (deltachat-call-sync "send_msg" fay self `((file . ,xdc) (filename . "test-app.xdc")
                                                          (viewtype . "Webxdc"))))
           (buf (deltachat-open-chat fay self))
           (logged (lambda (text) (with-current-buffer (get-buffer-create "*deltachat-log*")
                                    (save-excursion (goto-char (point-min)) (search-forward text nil t))))))
      (deltachat-e2e--wait "the app" (lambda () (deltachat-e2e--has buf "Test App")))
      (with-current-buffer buf
        (deltachat-e2e--goto buf "Test App")
        (deltachat-return))
      (unwind-protect
          (progn
            ;; it sees the API, sends an update, which reaches core and comes back
            (deltachat-e2e--wait "the API in the app" (lambda () (funcall logged "api object Fay")) 120)
            ;; a window of its own in the task bar, with the app's icon
            (should (funcall logged "window deltachat-test-app with its icon"))
            (deltachat-e2e--wait "the update in core"
                                 (lambda () (string-match-p "clicks" (deltachat-call-sync "get_webxdc_status_updates"
                                                                                          fay app 0))))
            (deltachat-e2e--wait "the update back in the app" (lambda () (funcall logged "update {\"clicks\":1}")))
            (deltachat-e2e--wait "its summary in the chat" (lambda () (deltachat-e2e--has buf "Test App 1 click\\|1 click")))
            ;; and nothing gets out
            (deltachat-e2e--wait "the network tries" (lambda () (funcall logged "rtc candidates")) 30)
            (should (funcall logged "net blocked"))
            (should (funcall logged "img blocked"))
            (should (funcall logged "rtc candidates 0"))
            (dolist (where '("page" "iframe" "window[n]" "innerHTML" "insertAdjacentHTML" "open"))
              (should (funcall logged (concat "rtc none in " where)))))
        (let ((proc (gethash (cons fay app) deltachat--apps)))
          (when (process-live-p proc) (delete-process proc)))))))

(defconst deltachat-e2e--modern-app
  '(("manifest.toml" . "name = \"Modern\"\n")
    ("index.html" . "<!doctype html><script src=\"webxdc.js\"></script>
<script type=\"module\" crossorigin src=\"main.js\"></script>")
    ("main.js" . "const log = (t) => console.log('modern ' + t);
try {
  const { instance } = await WebAssembly.instantiateStreaming(fetch('add.wasm'));
  log('wasm ' + instance.exports.add(2, 3));
} catch (e) { log('wasm failed ' + e); }
let n = 0;
window.webxdc.setUpdateListener((u) => {
  n++;
  if (u.serial === u.max_serial) log('updates ' + n + ' of ' + u.max_serial);
}, 0);"))
  "An app as bundlers make them: a module script, which loads WebAssembly.")

(defconst deltachat-e2e--realtime-app
  '(("manifest.toml" . "name = \"Realtime\"\n")
    ("index.html" . "<!doctype html><script src=\"webxdc.js\"></script><script>
const rt = window.webxdc.joinRealtimeChannel();
setTimeout(() => {
  for (const n of [10, 60000, 127000]) { rt.send(new Uint8Array(n).fill(65)); console.log('realtime sent ' + n); }
}, 500);
</script>"))
  "An app that sends realtime data, as File Sync does, up to the 128 KB core takes.")

(defun deltachat-e2e--modern-xdc (dir &optional files)
  "Write the modern app, or one of FILES, into DIR, with a WebAssembly module
that adds; its path."
  (let ((file (expand-file-name "modern.xdc" dir))
        (script (concat "import sys, zipfile\n"
                        "z = zipfile.ZipFile(sys.argv[1], 'w')\n"
                        "for name, text in zip(sys.argv[2::2], sys.argv[3::2]): z.writestr(name, text)\n"
                        ;; (module (func (export \"add\") (param i32 i32) (result i32) ...))
                        "z.writestr('add.wasm', bytes.fromhex('0061736d0100000001070160027f7f017f'"
                        " '030201000707010361646400000a09010700200020016a0b'))\n")))
    (apply #'call-process (getenv "DELTACHAT_TEST_WEBXDC_PYTHON") nil nil nil "-c" script file
           (apply #'append (mapcar (lambda (f) (list (car f) (cdr f))) (or files deltachat-e2e--modern-app))))
    file))

(defmacro deltachat-e2e--headless-windows (&rest body)
  "Run BODY with app and call windows offscreen, a fake camera and microphone,
and no way to the desktop's sound or D-Bus."
  (declare (indent 0))
  `(let* ((xdg (make-temp-file "deltachat-xdg" t))
          (deltachat-webxdc-python (list (getenv "DELTACHAT_TEST_WEBXDC_PYTHON")))
          (process-environment
           (append (list "QT_QPA_PLATFORM=offscreen" "DBUS_SESSION_BUS_ADDRESS=" "PULSE_SERVER=unix:/nonexistent"
                         (concat "XDG_RUNTIME_DIR=" xdg)
                         (concat "QTWEBENGINE_CHROMIUM_FLAGS=--use-fake-device-for-media-stream"
                                 " --use-fake-ui-for-media-stream --mute-audio --disable-gpu"))
                   process-environment)))
     (set-file-modes xdg #o700)
     (unwind-protect (progn ,@body)
       (dolist (proc (append deltachat--calls (hash-table-values deltachat--apps)))
         (when (process-live-p proc) (delete-process proc)))
       (delete-directory xdg t))))

(ert-deftest deltachat-e2e-a-call ()
  "Alice calls Bob through the calls app in windows without a display;
it needs DELTACHAT_TEST_WEBXDC_PYTHON, a Python with PySide6."
  (skip-unless (not (member (getenv "DELTACHAT_TEST_WEBXDC_PYTHON") '(nil ""))))
  (deltachat-e2e--with-dir
    (deltachat-start)
    (deltachat-e2e--headless-windows
      (pcase-let ((`(,alice ,bob ,alice-chat ,bob-chat) (deltachat-e2e--pair)))
        (let ((logged (lambda (text) (with-current-buffer (get-buffer-create "*deltachat-log*")
                                       (save-excursion (goto-char (point-min)) (search-forward text nil t)))))
              (outgoing (progn
                          ;; Bob was muted and is not anymore, as M leaves it
                          (deltachat-call-sync "set_config" bob "is_muted" "1")
                          (deltachat-call-sync "set_config" bob "is_muted" "0")
                          (with-current-buffer (deltachat-open-chat alice alice-chat) (deltachat-start-call t))))
              incoming call)
          ;; the app makes its offer, which core sends to Bob
          (deltachat-e2e--wait "the offer" (lambda () (setq call (process-get outgoing 'msg))) 120)
          ;; Bob's Emacs opens the window to answer
          (deltachat-e2e--wait "the window at Bob"
                               (lambda () (setq incoming (seq-find (lambda (p) (eql (process-get p 'account) bob))
                                                                   deltachat--calls)))
                               60)
          (should (process-get incoming 'msg))
          (deltachat-e2e--wait "the incoming call screen" (lambda () (funcall logged "Incoming call (with user prompt)")) 60)
          ;; it rings, with the tone, and stops once answered
          (deltachat-e2e--wait "the ringing" (lambda () (funcall logged "ringing: tone")) 30)
          ;; Bob answers, as the button does, and the two connect
          (deltachat--call-send incoming `((op . "hash")
                                           (hash . ,(concat "#acceptCall="
                                                            (deltachat--call-payload
                                                             (alist-get 'sdpOffer (deltachat-call-sync "call_info" bob (process-get incoming 'msg))))))))
          (deltachat-e2e--wait "the answer at Alice" (lambda () (funcall logged "Outgoing call was accepted with answer")) 60)
          (should (funcall logged "ringing stopped"))
          (should (equal (alist-get 'kind (alist-get 'state (deltachat-call-sync "call_info" alice call))) "Active"))
          (deltachat-e2e--wait "the two connected" (lambda () (funcall logged "Selected candidate pair")) 60)
          ;; Bob hangs up: both windows close
          (deltachat-call-sync "end_call" bob (process-get incoming 'msg))
          (deltachat-e2e--wait "Alice's window closed" (lambda () (not (process-live-p outgoing))) 60)
          (deltachat-e2e--wait "Bob's window closed" (lambda () (not (process-live-p incoming))) 60)
          ;; a call keeps nothing on disk
          (should-not (file-exists-p (expand-file-name "calls" deltachat-config-dir)))
          (ignore bob-chat))))))

(ert-deftest deltachat-e2e-clone-a-group ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (pcase-let* ((`(,alice ,_bob ,alice-chat ,_) (deltachat-e2e--pair))
                 (bob-contact (car (deltachat-call-sync "get_chat_contacts" alice alice-chat)))
                 (group (deltachat-call-sync "create_group_chat" alice "Hikers" :false))
                 (image (expand-file-name "hikers.png" dir)))
      (with-temp-file image
        (set-buffer-multibyte nil)
        (insert (base64-decode-string "iVBORw0KGgoAAAANSUhEUgAAAAgAAAAICAIAAABLbSncAAAAEUlEQVR4nGM4YWODFTEMLQkAZZlQAVIPr1MAAAAASUVORK5CYII=")))
      (deltachat-call-sync "add_contact_to_chat" alice group bob-contact)
      (deltachat-call-sync "set_chat_description" alice group "up the hills on sundays")
      (deltachat-call-sync "set_chat_profile_image" alice group image)
      (let ((clone (cl-letf (((symbol-function 'y-or-n-p) #'always))
                     (with-current-buffer (deltachat-open-chat alice group) (deltachat-clone-chat)))))
        (should-not (eql clone group))
        (let ((full (deltachat-call-sync "get_full_chat_by_id" alice clone)))
          (should (equal (alist-get 'name full) "Hikers"))
          (should (equal (alist-get 'chatType full) "Group"))
          (should (alist-get 'profileImage full))
          (should (equal (sort (copy-sequence (alist-get 'contactIds full)) #'<) (sort (list 1 bob-contact) #'<))))
        (should (equal (deltachat-call-sync "get_chat_description" alice clone) "up the hills on sundays"))
        (should (eq (window-buffer) (deltachat--chat-buffer alice clone)))))))

(ert-deftest deltachat-e2e-media-of-a-chat ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (self (deltachat-call-sync "create_chat_by_contact_id" fay 1))
           (image (expand-file-name "sea.png" dir))
           (notes (expand-file-name "notes.txt" dir))
           buf)
      (with-temp-file image
        (set-buffer-multibyte nil)
        (insert (base64-decode-string "iVBORw0KGgoAAAANSUhEUgAAAAgAAAAICAIAAABLbSncAAAAEUlEQVR4nGM4YWODFTEMLQkAZZlQAVIPr1MAAAAASUVORK5CYII=")))
      (with-temp-file notes (insert "milk, bread"))
      (deltachat-call-sync "send_msg" fay self `((file . ,image) (filename . "sea.png") (viewtype . "Image")))
      (let ((file-msg (deltachat-call-sync "send_msg" fay self `((file . ,notes) (filename . "notes.txt")))))
        (setq buf (deltachat-open-chat fay self))
        (with-current-buffer buf
          (with-current-buffer (deltachat-media '(?f "files" "File"))
            ;; under when it was sent, its name, size and time, and point on it
            (should (string-match-p "\\`Today\nnotes.txt +11  [0-9][0-9]:[0-9][0-9]\n\\'" (buffer-string)))
            (deltachat-media-goto-message))
          (should (eq (window-buffer) buf))
          (should (eql (get-text-property (point) 'deltachat-msg) file-msg))
          ;; the files of all of Fay's chats, from the chat list, the newest first
          (deltachat-call-sync "send_msg" fay (deltachat-call-sync "create_group_chat" fay "Later" :false)
                               `((file . ,notes) (filename . "later.txt")))
          (with-current-buffer (deltachat--media fay nil "Fay" '(?f "files" "File"))
            (should (equal (buffer-name) "*dc files: Fay*"))
            (should (string-match-p "\\`Today\nlater.txt +11  .*\nnotes.txt +11  .*\n\\'" (buffer-string)))
            ;; both in the region go to a directory at once
            (transient-mark-mode 1)
            (goto-char (point-min))
            (set-mark (point))
            (goto-char (point-max))
            (deltachat-save-attachment (expand-file-name "saved" dir))
            (should (equal (directory-files (expand-file-name "saved" dir) nil "txt") '("later.txt" "notes.txt")))
            ;; the one at point is deleted, in core too
            (goto-char (point-min))
            (deltachat-media-next)
            (let ((later (get-text-property (point) 'deltachat-msg)))
              (cl-letf (((symbol-function 'yes-or-no-p) #'always))
                (deltachat-media-delete nil))
              (should (string-match-p "\\`Today\nnotes.txt" (buffer-string)))
              (should-not (memql later (deltachat-call-sync "get_chat_media" fay :null "File" :null :null)))))
          ;; in a terminal the images are a list too
          (let ((sticker (let ((copy (expand-file-name "cat.png" dir)))
                           (copy-file image copy)
                           (deltachat-call-sync "send_sticker" fay self copy)))
                (ids (lambda () (deltachat--msgs-in (point-min) (point-max)))))
            (with-current-buffer (deltachat-media (assq ?i deltachat--media-kinds))
              ;; core names a sent image by its time
              (should (string-match-p "\\`Today\nimage_.*\\.png" (buffer-string)))
              (should-not (string-match-p "notes.txt" (buffer-string)))
              ;; stickers have a list of their own
              (should-not (memql sticker (funcall ids))))
            (with-current-buffer (deltachat-media (assq ?s deltachat--media-kinds))
              (should (equal (funcall ids) (list sticker))))))))))

(ert-deftest deltachat-e2e-image-thumbnails ()
  "The thumbnail of a sent photo is made by the helper, kept, and shown; it
needs DELTACHAT_TEST_WEBXDC_PYTHON."
  (skip-unless (not (member (getenv "DELTACHAT_TEST_WEBXDC_PYTHON") '(nil ""))))
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((deltachat-webxdc-python (list (getenv "DELTACHAT_TEST_WEBXDC_PYTHON")))
           (fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (self (deltachat-call-sync "create_chat_by_contact_id" fay 1))
           (photo (expand-file-name "photo.jpg" dir)))
      ;; a photo of 1600 by 1200 pixels
      (call-process (getenv "DELTACHAT_TEST_WEBXDC_PYTHON") nil nil nil "-c"
                    (concat "import sys\nfrom PySide6.QtGui import QImage, QColor\n"
                            "i = QImage(1600, 1200, QImage.Format.Format_RGB32); i.fill(QColor('teal'))\n"
                            "i.save(sys.argv[1], 'JPG')")
                    photo)
      (let ((msg (deltachat-call-sync "send_msg" fay self `((file . ,photo) (filename . "photo.jpg")
                                                            (viewtype . "Image")))))
        ;; drawn as in a graphical Emacs
        (cl-letf (((symbol-function 'display-images-p) #'always)
                  ((symbol-function 'image-type-available-p) #'always)
                  ((symbol-function 'create-image) (lambda (data &rest props) `(image :type svg :data ,data ,@props))))
          (with-current-buffer (deltachat--media fay self "Fay" (assq ?i deltachat--media-kinds))
            (let* ((file (alist-get 'file (deltachat--fetch fay msg)))
                   (thumb (deltachat--thumb-file file))
                   (shown (lambda () (plist-get (cdr (get-text-property (point) 'display)) :data))))
              (should (eql (get-text-property (point) 'deltachat-msg) msg))
              (deltachat-e2e--wait "the thumbnail" (lambda () (file-exists-p thumb)) 60)
              ;; next to core's accounts directory, not in it
              (should (string-prefix-p (expand-file-name "thumbnails/" dir) thumb))
              (should-not (file-exists-p (expand-file-name "thumbnails" (deltachat--accounts-path))))
              (deltachat-e2e--wait "the thumbnail shown"
                                   (lambda () (string-match-p (file-name-nondirectory thumb) (funcall shown))))
              ;; square, and small
              (should (< (file-attribute-size (file-attributes thumb)) 20000))
              ;; opened again, it is there at once
              (kill-buffer)
              (with-current-buffer (deltachat--media fay self "Fay" (assq ?i deltachat--media-kinds))
                (should (string-match-p (file-name-nondirectory thumb) (funcall shown)))
                (should-not (process-live-p deltachat--media-thumbs))))))))))

(ert-deftest deltachat-e2e-edit-a-profile ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (image (expand-file-name "fay.png" dir))
           (list (progn (deltachat-create-profile deltachat-e2e-relay "Gus") (deltachat)))
           key answer)
      (with-temp-file image
        (set-buffer-multibyte nil)
        (insert (base64-decode-string "iVBORw0KGgoAAAANSUhEUgAAAAgAAAAICAIAAABLbSncAAAAEUlEQVR4nGM4YWODFTEMLQkAZZlQAVIPr1MAAAAASUVORK5CYII=")))
      (cl-letf (((symbol-function 'read-multiple-choice) (lambda (_p choices &rest _) (assq key choices)))
                ((symbol-function 'read-string) (lambda (&rest _) answer))
                ((symbol-function 'read-file-name) (lambda (&rest _) answer)))
        (with-current-buffer list
          (deltachat-list-refresh)
          (deltachat-e2e--wait "the list" (lambda () (string-match-p "^▾ .*Fay  " (buffer-string))))
          (cl-flet ((on-fay () (goto-char (point-min)) (re-search-forward "^▾ .*\\(Fay\\|Faye\\)  ")))
            (on-fay)
            (setq key ?n answer "Faye")
            (deltachat-list-edit-profile)
            (should (equal (deltachat-call-sync "get_config" fay "displayname") "Faye"))
            (deltachat-e2e--wait "the new name" (lambda () (string-match-p "^▾ .*Faye  " (buffer-string))))
            (on-fay)
            (setq key ?s answer "out hiking")
            (deltachat-list-edit-profile)
            (should (equal (deltachat-call-sync "get_config" fay "selfstatus") "out hiking"))
            (on-fay)
            (setq key ?a answer image)
            (deltachat-list-edit-profile)
            (should (deltachat-call-sync "get_config" fay "selfavatar"))
            (should (alist-get 'profileImage (deltachat-call-sync "get_account_info" fay)))
            ;; calls: core's default lets accepted contacts call; no is nobody
            (should (equal (deltachat-call-sync "get_config" fay "who_can_call_me") "1"))
            (on-fay)
            (setq key ?k)
            (cl-letf (((symbol-function 'y-or-n-p) #'ignore)) (deltachat-list-edit-profile))
            (should (equal (deltachat-call-sync "get_config" fay "who_can_call_me") "2"))
            (on-fay)
            (cl-letf (((symbol-function 'y-or-n-p) #'always)) (deltachat-list-edit-profile))
            (should (equal (deltachat-call-sync "get_config" fay "who_can_call_me") "1"))))))))

(ert-deftest deltachat-e2e-back-up-a-profile ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (backups (file-name-as-directory (expand-file-name "backups" dir)))
           (list (progn (deltachat-create-profile deltachat-e2e-relay "Gus") (deltachat))))
      (make-directory backups)
      (deltachat-call-sync "misc_send_text_message" fay (deltachat-call-sync "create_chat_by_contact_id" fay 1)
                           "remember this")
      (cl-letf (((symbol-function 'read-directory-name) (lambda (&rest _) backups)))
        (with-current-buffer list
          (deltachat-list-refresh)
          (deltachat-e2e--wait "the list" (lambda () (string-match-p "^▾ .*Fay  " (buffer-string))))
          (goto-char (point-min))
          (re-search-forward "^▾ .*Fay  ")
          (deltachat-list-backup)))
      (deltachat-e2e--wait "the backup" (lambda () (not deltachat--backup)) 120)
      (let ((file (car (directory-files backups t "\\.tar\\'"))))
        (should file)
        ;; it comes back as the same profile
        (let ((copy (deltachat-call-sync "add_account")))
          (deltachat-call-sync "import_backup" copy file :null)
          (should (equal (deltachat-call-sync "get_config" copy "displayname") "Fay"))
          (should (seq-find (lambda (m) (equal (alist-get 'text (cdr m)) "remember this"))
                            (deltachat-call-sync "get_messages" copy
                                                 (vconcat (deltachat-call-sync "get_message_ids" copy
                                                                               (deltachat-call-sync "create_chat_by_contact_id" copy 1)
                                                                               :false :false))))))))))

(ert-deftest deltachat-e2e-proxies-of-a-profile ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (buf (deltachat--proxies-buffer fay)))
      (with-current-buffer buf
        ;; two proxies that lead nowhere, added as links are: each is used then
        (deltachat-proxies-add "socks5://127.0.0.1:9")
        (deltachat-proxies-add "socks5://127.0.0.1:10")
        (should (equal (deltachat--proxies fay) '("socks5://127.0.0.1:10" "socks5://127.0.0.1:9")))
        (should (equal (deltachat-call-sync "get_config" fay "proxy_enabled") "1"))
        (should-error (deltachat-proxies-add "no proxy at all") :type 'user-error)
        ;; RET on the other uses it, first in the list
        (goto-char (point-min))
        (search-forward "127.0.0.1:9")
        (deltachat-proxies-use)
        (should (equal (car (deltachat--proxies fay)) "socks5://127.0.0.1:9"))
        (should (equal (deltachat-call-sync "get_config" fay "proxy_enabled") "1"))
        (should (string-match-p "^\\* +socks5 +127.0.0.1:9 +\\(Connected\\|Updating…\\|Connecting…\\|Not connected\\)"
                                (buffer-string)))
        ;; and again turns proxies off
        (goto-char (point-min))
        (deltachat-proxies-use)
        (should (equal (deltachat-call-sync "get_config" fay "proxy_enabled") "0"))
        (should-not (string-match-p "^\\*" (buffer-string)))
        (kill-buffer)))))

(ert-deftest deltachat-e2e-record-a-voice-message ()
  "A voice message recorded, from a tone instead of a microphone, and sent;
it needs DELTACHAT_TEST_WEBXDC_PYTHON, a Python with PySide6."
  (skip-unless (not (member (getenv "DELTACHAT_TEST_WEBXDC_PYTHON") '(nil ""))))
  (deltachat-e2e--with-dir
    (deltachat-start)
    (deltachat-e2e--headless-windows
      (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
             (self (deltachat-call-sync "create_chat_by_contact_id" fay 1))
             (buf (deltachat-open-chat fay self))
             (voice (lambda ()
                      (seq-find (lambda (m) (equal (alist-get 'viewType (cdr m)) "Voice"))
                                (deltachat-call-sync "get_messages" fay
                                                     (vconcat (deltachat-call-sync "get_message_ids" fay self
                                                                                   :false :false)))))))
        (with-current-buffer buf (deltachat-record-voice 2))
        (deltachat-e2e--wait "the voice message" voice 120)
        (let ((msg (cdr (funcall voice))))
          (should (string-suffix-p ".m4a" (alist-get 'fileName msg)))
          (should (> (alist-get 'fileBytes msg) 1000)))
        ;; paused for one of the two seconds, it is one second long
        (let (said)
          (cl-letf (((symbol-function 'message)
                     (lambda (fmt &rest args) (when fmt (push (apply #'format fmt args) said)))))
            (with-current-buffer buf (deltachat-record-voice 2 '(0.5 1.0)))
            (deltachat-e2e--wait "the paused one" (lambda () (member "Sent the voice message, 1 seconds" said)) 120))
          (should (member "Recording paused; Resume goes on" said))
          (should (member "Recording again" said)))))))

(ert-deftest deltachat-e2e-add-a-second-device ()
  "Fay's profile goes over the network to another profile of the same
server, which stands in for the second device."
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (buf (progn (deltachat-call-sync "misc_send_text_message" fay
                                            (deltachat-call-sync "create_chat_by_contact_id" fay 1) "take me along")
                       (deltachat-add-second-device fay)))
           qr second)
      (deltachat-e2e--wait "the QR code" (lambda () (setq qr (buffer-local-value 'deltachat--second-device-qr buf))) 60)
      (should (deltachat-e2e--has buf "Add as Second Device"))
      ;; q stops offering it, and it can be offered again
      (with-current-buffer buf (deltachat-second-device-stop))
      (should-not deltachat--backup)
      (accept-process-output nil 1)
      (setq buf (deltachat-add-second-device fay) qr nil)
      (accept-process-output nil 1)
      ;; the answer for the stopped offer left this one alone
      (should deltachat--backup)
      (should (buffer-live-p buf))
      (deltachat-e2e--wait "the new QR code"
                           (lambda () (setq qr (buffer-local-value 'deltachat--second-device-qr buf))) 60)
      ;; the second device scans it
      (let ((deltachat-timeout 120))
        (setq second (deltachat-add-as-second-device qr)))
      (should-not (eql second fay))
      (should (equal (deltachat-call-sync "get_config" second "displayname") "Fay"))
      (should (equal (deltachat-call-sync "get_config" second "configured_addr")
                     (deltachat-call-sync "get_config" fay "configured_addr")))
      ;; and the first device stops offering it, its code gone
      (deltachat-e2e--wait "the offer over" (lambda () (not deltachat--backup)) 60)
      (should-not (buffer-live-p buf)))))

(defun deltachat-e2e--text-in (account text)
  "The id of the message of ACCOUNT in its chat with Bob that says TEXT."
  (when-let* ((chat (deltachat-e2e--chat-named account "Bob")))
    (seq-find (lambda (id) (equal (alist-get 'text (deltachat--fetch account id)) text))
              (deltachat-call-sync "get_message_ids" account chat :false :false))))

(ert-deftest deltachat-e2e-reaction-in-open-chat-seen-everywhere ()
  "Bob's reaction to Fay's message, while her chat with him is on screen,
counts as seen on her second device too, which then drops its notification."
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (bob (deltachat-create-profile deltachat-e2e-relay "Bob"))
           (bob-chat (deltachat-join bob (deltachat-invite-link fay)))
           (chat (deltachat-e2e--wait "the handshake" (lambda () (deltachat-e2e--chat-named fay "Bob")) 120))
           (buf (deltachat-add-second-device fay))
           qr second noticed copy)
      (deltachat-e2e--wait "the QR code" (lambda () (setq qr (buffer-local-value 'deltachat--second-device-qr buf))) 60)
      (let ((deltachat-timeout 120))
        (setq second (deltachat-add-as-second-device qr)))
      (deltachat-e2e--wait "the offer over" (lambda () (not deltachat--backup)) 60)
      (let* ((mine (deltachat-call-sync "misc_send_text_message" fay chat "who brings the cake?"))
             (theirs (deltachat-e2e--wait "the message at Bob"
                                          (lambda ()
                                            (seq-find (lambda (id) (equal (alist-get 'text (deltachat--fetch bob id))
                                                                          "who brings the cake?"))
                                                      (deltachat-call-sync "get_message_ids" bob bob-chat :false :false)))
                                          60))
             (record (lambda (account event)
                       (when (and (eql account second) (equal (alist-get 'kind event) "MsgsNoticed"))
                         (setq noticed t)))))
        (deltachat-e2e--wait "the message at the second device"
                             (lambda () (setq copy (deltachat-e2e--text-in second "who brings the cake?"))) 60)
        (cl-letf (((symbol-function 'deltachat--focused-p) (lambda (b) (eq b (deltachat--chat-buffer fay chat)))))
          (advice-add 'deltachat--handle-event :before record)
          (unwind-protect
              (progn
                ;; opening the chat has Bob's messages seen everywhere first
                (deltachat-open-chat fay chat)
                (deltachat-e2e--wait "the chat noticed on the second device" (lambda () noticed) 60)
                (setq noticed nil)
                (deltachat-call-sync "send_reaction" bob theirs ["🎂"])
                (deltachat-e2e--wait "the reaction at Fay"
                                     (lambda () (alist-get 'reactions (deltachat--fetch fay mine))) 60)
                (deltachat-e2e--wait "the reaction at the second device"
                                     (lambda () (alist-get 'reactions (deltachat--fetch second copy))) 60)
                (deltachat-e2e--wait "the reaction noticed on the second device" (lambda () noticed) 30))
            (advice-remove 'deltachat--handle-event record)))))))

(ert-deftest deltachat-e2e-return-on-info-messages ()
  "RET on what an app said runs the app; on the note of a pin, goes to the
message pinned."
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (group (deltachat-call-sync "create_group_chat" fay "Picnic" :false))
           (cake (deltachat-call-sync "misc_send_text_message" fay group "who brings the cake?"))
           (xdc (expand-file-name "test-app.xdc" (file-name-directory (locate-library "deltachat-e2e"))))
           (app (deltachat-call-sync "send_msg" fay group `((file . ,xdc) (filename . "test-app.xdc")
                                                           (viewtype . "Webxdc"))))
           (buf (progn (deltachat-call-sync "send_webxdc_status_update" fay app
                                            "{\"payload\":1,\"info\":\"Fay clicked\"}" "")
                       (deltachat-call-sync "set_pinned_message_state" fay cake t)
                       (deltachat-open-chat fay group)))
           opened)
      (deltachat-e2e--wait "the info messages" (lambda () (and (deltachat-e2e--has buf "Fay clicked")
                                                               (deltachat-e2e--has buf "pinned"))))
      (cl-letf (((symbol-function 'deltachat--open-app) (lambda (a m) (setq opened (list a m)))))
        (with-current-buffer buf
          (deltachat-e2e--goto buf "Fay clicked")
          (should (equal (alist-get 'systemMessageType (deltachat--fetch fay (deltachat--msg-at-point)))
                         "WebxdcInfoMessage"))
          (deltachat-return)
          (should (equal opened (list fay app)))
          (setq opened nil)
          (deltachat-e2e--goto buf "pinned")
          (should (eql (alist-get 'parentId (deltachat--fetch fay (deltachat--msg-at-point))) cake))
          (deltachat-return)
          (should-not opened)
          (should (eql (deltachat--msg-at-point) cake)))))))

(ert-deftest deltachat-e2e-invite-qr-codes ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (group (deltachat-call-sync "create_group_chat" fay "Hikers" :false))
           (mine (deltachat--invite-qr fay nil "Fay" "Scan this to chat with Fay:"))
           (theirs (deltachat--invite-qr fay group "Hikers" "Scan this to join Hikers:")))
      ;; core's code and picture; the code is the invite link
      (dolist (buf (list mine theirs))
        (with-current-buffer buf
          (should (string-prefix-p "https://i.delta.chat/" deltachat--qr-text))
          (should (derived-mode-p 'deltachat-qr-mode))))
      (should-not (equal (buffer-local-value 'deltachat--qr-text mine) (buffer-local-value 'deltachat--qr-text theirs)))
      (kill-buffer mine) (kill-buffer theirs))))

(ert-deftest deltachat-e2e-profile-info ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let ((fay (deltachat-create-profile deltachat-e2e-relay "Fay")))
      (with-current-buffer (deltachat-list)
        (cl-letf (((symbol-function 'deltachat--list-profile-at-point) (lambda () fay)))
          (with-current-buffer (deltachat-list-info)
            (should (string-match-p "^deltachat_core_version +v[0-9]" (buffer-string)))
            (should (string-match-p "^number_of_chats +[0-9]+$" (buffer-string)))
            ;; the storage report comes after, under an empty line
            (let ((buf (current-buffer)))
              (deltachat-e2e--wait "the storage report"
                                   (lambda () (not (string-match-p "Measuring the storage" (with-current-buffer buf (buffer-string)))))
                                   60))
            (should (string-match-p "\n\n[^ \n]" (buffer-string)))
            (should-not (string-match-p "No storage report" (buffer-string)))
            ;; whatever secrets core lists, none is on screen
            (dolist (entry (deltachat-call-sync "get_info" fay))
              (when (and (deltachat--config-secret-p (symbol-name (car entry)))
                         (stringp (cdr entry)) (> (length (cdr entry)) 3))
                (should-not (string-search (cdr entry) (buffer-string)))))
            (kill-buffer)))))))

(ert-deftest deltachat-e2e-encryption-info ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (pcase-let ((`(,alice ,bob ,alice-chat ,_) (deltachat-e2e--pair)))
      (let ((bob-addr (deltachat-call-sync "get_config" bob "configured_addr")))
        (with-current-buffer (let ((profile (with-current-buffer (deltachat-open-chat alice alice-chat) (deltachat-chat-profile))))
                               (prog1 (with-current-buffer profile (deltachat-chat-profile-encryption-info))
                                 (kill-buffer profile)))
          (should (string-match-p "end-to-end encrypted" (buffer-string)))
          (should (string-match-p "^Bob (" (buffer-string)))
          ;; Bob's relay, not his address
          (should (string-search (cadr (split-string bob-addr "@")) (buffer-string)))
          (should-not (string-search bob-addr (buffer-string)))
          (should-not (string-search (car (split-string bob-addr "@")) (buffer-string)))
          (kill-buffer))
        ;; in a group: its members', and E in its member list
        (let* ((bob-contact (car (deltachat-call-sync "get_chat_contacts" alice alice-chat)))
               (group (deltachat-call-sync "create_group_chat" alice "Keys" :false)))
          (deltachat-call-sync "add_contact_to_chat" alice group bob-contact)
          (let ((chat (deltachat-open-chat alice group)))
            (with-current-buffer (let ((profile (with-current-buffer chat (deltachat-chat-profile))))
                                   (prog1 (with-current-buffer profile (deltachat-chat-profile-encryption-info))
                                     (kill-buffer profile)))
              (should (string-match-p "Bob" (buffer-string)))
              (should-not (string-search bob-addr (buffer-string)))
              (kill-buffer))
            (with-current-buffer (with-current-buffer chat (deltachat-chat-profile))
              (goto-char (point-min))
              (while (not (eql (tabulated-list-get-id) bob-contact)) (forward-line 1))
              (with-current-buffer (deltachat-chat-profile-encryption-info)
                (should (string-match-p "^Bob (" (buffer-string)))
                (should-not (string-search bob-addr (buffer-string)))
                (kill-buffer)))))))))

(ert-deftest deltachat-e2e-app-store ()
  "The apps of the real store, `deltachat-webxdc-store', on the internet;
skipped without it."
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (self (deltachat-call-sync "create_chat_by_contact_id" fay 1))
           (chat (deltachat-open-chat fay self)))
      (unless (ignore-errors (let ((deltachat-timeout 60))
                               (deltachat-call-sync "get_http_response" fay deltachat-webxdc-store)))
        (ert-skip "the store cannot be reached"))
      (let ((store (with-current-buffer chat (deltachat-app-store))))
        (deltachat-e2e--wait "the apps" (lambda () (> (length (buffer-local-value 'tabulated-list-entries store)) 10)) 60)
        (with-current-buffer store
          (goto-char (point-min))
          (let ((app (deltachat--store-app-at-point)))
            (with-current-buffer (deltachat-app-store-info)
              (should (string-search (alist-get 'tag_name app) (buffer-string)))
              (kill-buffer))
            (set-buffer store)
            (deltachat-app-store-attach)
            (deltachat-e2e--wait "the app in the draft" (lambda () (buffer-local-value 'deltachat--attachment chat)) 120)
            (with-current-buffer chat
              (should (string-suffix-p ".xdc" (cdr deltachat--attachment)))
              (deltachat-send-input))
            (deltachat-e2e--wait "the app sent"
                                 (lambda ()
                                   (seq-find (lambda (m) (equal (alist-get 'viewType (cdr m)) "Webxdc"))
                                             (deltachat-call-sync "get_messages" fay
                                                                  (vconcat (deltachat-call-sync "get_message_ids" fay self
                                                                                                :false :false))))))))))))

(ert-deftest deltachat-e2e-staged-as-core-drafts-them ()
  "A reply and a file wait above the prompt as the chat's draft in core says."
  (deltachat-e2e--with-dir
    (deltachat-start)
    (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
           (self (deltachat-call-sync "create_chat_by_contact_id" fay 1))
           (image (expand-file-name "sea.png" dir))
           (xdc (expand-file-name "test-app.xdc" (file-name-directory (locate-library "deltachat-e2e"))))
           buf)
      (with-temp-file image
        (set-buffer-multibyte nil)
        (insert (base64-decode-string "iVBORw0KGgoAAAANSUhEUgAAAAgAAAAICAIAAABLbSncAAAAEUlEQVR4nGM4YWODFTEMLQkAZZlQAVIPr1MAAAAASUVORK5CYII=")))
      (deltachat-call-sync "send_msg" fay self `((file . ,image) (filename . "sea.png") (viewtype . "Image")))
      (setq buf (deltachat-open-chat fay self))
      (deltachat-e2e--wait "the image" (lambda () (deltachat-e2e--has buf "image_")))
      (with-current-buffer buf
        (deltachat-e2e--goto buf "image_")
        (deltachat-reply)
        ;; the quote as core sums the message up
        (let* ((draft (deltachat-call-sync "get_draft" fay self))
               (summary (alist-get 'text (alist-get 'quote draft))))
          (should draft)
          (should (string-search summary (buffer-substring-no-properties deltachat--prompt-marker (point-max)))))
        ;; an app as an app, from core's copy of it
        (deltachat-attach xdc)
        (let ((draft (deltachat-call-sync "get_draft" fay self)))
          (should (equal (alist-get 'viewType draft) "Webxdc"))
          (should (equal (car deltachat--attachment) (alist-get 'file draft))))
        (should (string-match-p "app to send: Test App App \\[Discard\\]"
                                (buffer-substring-no-properties deltachat--prompt-marker (point-max))))
        ;; sent, it is an app answering the image, and the draft is gone
        (goto-char (point-max))
        (deltachat-send-input)
        (should-not (deltachat-call-sync "get_draft" fay self))
        (let ((last (cdr (car (last (deltachat-call-sync "get_messages" fay
                                                         (vconcat (deltachat-call-sync "get_message_ids" fay self
                                                                                       :false :false))))))))
          (should (equal (alist-get 'viewType last) "Webxdc"))
          (should (alist-get 'quote last)))))))

(ert-deftest deltachat-e2e-a-modern-app-with-many-updates ()
  "An app loads WebAssembly with fetch(), and gets the many updates it has at
once; it needs DELTACHAT_TEST_WEBXDC_PYTHON."
  (skip-unless (not (member (getenv "DELTACHAT_TEST_WEBXDC_PYTHON") '(nil ""))))
  (deltachat-e2e--with-dir
    (deltachat-start)
    (deltachat-e2e--headless-windows
      (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
             (self (deltachat-call-sync "create_chat_by_contact_id" fay 1))
             (app (deltachat-call-sync "send_msg" fay self `((file . ,(deltachat-e2e--modern-xdc dir))
                                                            (filename . "modern.xdc") (viewtype . "Webxdc"))))
             (logged (lambda (text) (with-current-buffer (get-buffer-create "*deltachat-log*")
                                      (save-excursion (goto-char (point-min)) (search-forward text nil t))))))
        (dotimes (i 20)
          (deltachat-call-sync "send_webxdc_status_update" fay app (format "{\"payload\":%d}" i) ""))
        (unwind-protect
            (progn
              (deltachat--open-app fay app)
              (deltachat-e2e--wait "the WebAssembly" (lambda () (funcall logged "modern wasm 5")) 60)
              (deltachat-e2e--wait "the updates" (lambda () (funcall logged "modern updates 20 of 20")) 30))
          (let ((proc (gethash (cons fay app) deltachat--apps)))
            (when (process-live-p proc) (delete-process proc))))))))

(ert-deftest deltachat-e2e-big-realtime-data-goes-out-whole ()
  "Realtime data of an app, sent while Emacs waits for core, reaches core
whole and nothing of it lands in the log; it needs DELTACHAT_TEST_WEBXDC_PYTHON."
  (skip-unless (not (member (getenv "DELTACHAT_TEST_WEBXDC_PYTHON") '(nil ""))))
  (deltachat-e2e--with-dir
    (deltachat-start)
    (deltachat-e2e--headless-windows
      (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
             (self (deltachat-call-sync "create_chat_by_contact_id" fay 1))
             (app (deltachat-call-sync "send_msg" fay self
                                       `((file . ,(deltachat-e2e--modern-xdc dir deltachat-e2e--realtime-app))
                                         (filename . "realtime.xdc") (viewtype . "Webxdc"))))
             (sizes nil)
             (record (lambda (method params &rest _)
                       (when (equal method "send_webxdc_realtime_data") (push (length (nth 2 params)) sizes)))))
        (advice-add 'deltachat-call :before record)
        (unwind-protect
            (progn
              (deltachat--open-app fay app)
              (deltachat-e2e--wait "the data sent" (lambda () (= (length sizes) 3)) 60)
              (should (equal (reverse sizes) '(10 60000 127000)))
              ;; no piece of a message taken for one of its own
              (with-current-buffer "*deltachat-log*"
                (should-not (save-excursion (goto-char (point-min)) (re-search-forward "app [0-9]+: [0-9]" nil t)))))
          (advice-remove 'deltachat-call record)
          (let ((proc (gethash (cons fay app) deltachat--apps)))
            (when (process-live-p proc) (delete-process proc))))))))

(ert-deftest deltachat-e2e-the-map ()
  "The maps app opens as the profile's map, with the internet, and a place
it sends shows in the chat; it needs DELTACHAT_TEST_WEBXDC_PYTHON."
  (skip-unless (not (member (getenv "DELTACHAT_TEST_WEBXDC_PYTHON") '(nil ""))))
  (deltachat-e2e--with-dir
    (deltachat-start)
    (deltachat-e2e--headless-windows
      (let* ((fay (deltachat-create-profile deltachat-e2e-relay "Fay"))
             (group (deltachat-call-sync "create_group_chat" fay "Picnic" :false))
             (buf (deltachat-open-chat fay group))
             (logged (lambda (text) (with-current-buffer (get-buffer-create "*deltachat-log*")
                                      (save-excursion (goto-char (point-min)) (search-forward text nil t)))))
             map)
        (with-current-buffer buf (setq map (deltachat-open-map)))
        (should (processp map))
        ;; core made it the profile's map, which may reach the internet
        (let (msg)
          (maphash (lambda (key proc) (when (eq proc map) (setq msg (cdr key)))) deltachat--apps)
          (let ((info (deltachat-call-sync "get_webxdc_info" fay msg)))
            (should (equal (alist-get 'name info) "Maps"))
            (should (eq (alist-get 'internetAccess info) t)))
          (deltachat-e2e--wait "the map loaded" (lambda () (funcall logged "\"op\": \"loaded\", \"ok\": true")) 60)
          ;; opened without a place to show, its page runs to the end
          (should-not (funcall logged "Uncaught"))
          ;; a long click and Send there sends a place like this
          (deltachat--app-message
           fay msg (concat "{\"op\":\"sendUpdate\",\"update\":{\"payload\":{\"action\":\"pos\",\"independent\":true,"
                           "\"timestamp\":1790000000,\"lat\":52.52,\"lng\":13.405,\"label\":\"Blanket here\","
                           "\"name\":\"Fay\",\"color\":\"#888\"}},\"descr\":\"POI added\"}"))
          (deltachat-e2e--wait "the place in the chat"
                               (lambda ()
                                 (seq-find (lambda (m) (and (equal (alist-get 'text (cdr m)) "Blanket here")
                                                            (alist-get 'hasLocation (cdr m))))
                                           (deltachat-call-sync "get_messages" fay
                                                                (vconcat (deltachat-call-sync "get_message_ids" fay group
                                                                                              :false :false)))))
                               60)
          ;; opened again: the same map comes to the front
          (with-current-buffer buf (should (eq (deltachat-open-map) map))))
        ;; the chat list opens the map of the whole profile: the same app,
        ;; started again, since core now gives it the places of all chats
        (let ((all (cl-letf (((symbol-function 'deltachat--list-profile-at-point) (lambda () fay)))
                     (deltachat-list-map))))
          (should (process-live-p all))
          (should-not (process-live-p map))
          ;; and the chat's map again replaces it
          (with-current-buffer buf (setq map (deltachat-open-map)))
          (should (process-live-p map))
          (should-not (process-live-p all))
          (delete-process map))))))

(ert-deftest deltachat-e2e-two-profiles-chat ()
  (deltachat-e2e--with-dir
    (deltachat-start)
    (should (string-prefix-p "v" deltachat--core-version))
    (let* ((alice (deltachat-create-profile deltachat-e2e-relay "Alice"))
           (bob (deltachat-create-profile deltachat-e2e-relay "Bob"))
           (bob-chat (deltachat-join bob (deltachat-invite-link alice)))
           (alice-chat (deltachat-e2e--wait "the handshake"
                                            (lambda () (deltachat-e2e--chat-named alice "Bob"))
                                            120))
           (alice-buf (deltachat--chat-buffer alice alice-chat t))
           (bob-buf (deltachat-open-chat bob bob-chat)))
      (should (equal (sort (mapcar #'cdr (deltachat--accounts)) #'string<) '("Alice" "Bob")))
      ;; a one-to-one chat says when the other side was seen
      (should (string-match-p "\\`Alice  Seen " (with-current-buffer bob-buf (deltachat--header-line 80))))
      (should (eq (window-buffer) bob-buf))
      ;; Bob can write once he has Alice's key
      (let ((contact (car (deltachat-call-sync "get_chat_contacts" bob bob-chat))))
        (deltachat-e2e--wait "Alice's key at Bob"
                             (lambda () (alist-get 'e2eeAvail (deltachat-call-sync "get_contact" bob contact)))))

      ;; Bob types and sends, Alice's buffer, not on screen, gets it and counts it
      (with-current-buffer bob-buf
        (goto-char (point-max))
        (insert "hallo Alice, grüße 👋")
        (deltachat-return)
        (should (deltachat-e2e--has bob-buf "me: hallo Alice, grüße 👋")))
      (deltachat-e2e--wait "Bob's message at Alice"
                           (lambda () (deltachat-e2e--has alice-buf "Bob: hallo Alice, grüße 👋")))
      (should (string-match-p "Bob:1" (or (deltachat--mode-line) "")))
      (deltachat-e2e--wait "the delivery mark" (lambda () (deltachat-e2e--has bob-buf "👋 ✓")))

      ;; Alice looks, and Bob sees it read
      (should (eq (deltachat-next-unread) alice-buf))
      (should-not (deltachat--mode-line))
      (deltachat-e2e--wait "the read mark" (lambda () (deltachat-e2e--has bob-buf "👋 ✓✓")))

      ;; Alice replies quoting Bob and reacts to his message
      (deltachat-e2e--goto alice-buf "Bob: hallo")
      (with-current-buffer alice-buf
        (deltachat-reply)
        (insert "hi Bob")
        (deltachat-return)
        (deltachat-e2e--goto alice-buf "Bob: hallo")
        (deltachat-react "👍"))
      (deltachat-e2e--wait "the quoted reply at Bob"
                           (lambda () (deltachat-e2e--has bob-buf "> .*hallo Alice.*\n  hi Bob")))
      ;; the quote leads to the quoted message
      (deltachat-e2e--goto bob-buf "> .*hallo Alice")
      (with-current-buffer bob-buf
        (forward-char 4)
        (deltachat-return)
        (should (string-match-p "me: hallo Alice" (thing-at-point 'line t))))
      (deltachat-e2e--wait "the reaction at Bob" (lambda () (deltachat-e2e--has bob-buf "\\[👍\u00a01\\]")))
      ;; Bob clicks it to react the same, Alice then takes hers back with a click
      (deltachat-e2e--goto bob-buf "\\[👍\u00a01\\]")
      (with-current-buffer bob-buf (push-button))
      (deltachat-e2e--wait "both reactions at Alice" (lambda () (deltachat-e2e--has alice-buf "\\[👍\u00a02\\]")))
      ;; who reacted: Bob and Alice herself, both with 👍
      (with-current-buffer alice-buf
        (deltachat-e2e--goto alice-buf "\\[👍\u00a02\\]")
        (with-current-buffer (deltachat-reactions)
          (should (= (length tabulated-list-entries) 2))
          (should (string-match-p "Bob +👍" (buffer-string)))
          (kill-buffer)))
      (deltachat-e2e--goto alice-buf "\\[👍\u00a02\\]")
      (with-current-buffer alice-buf (push-button))
      (deltachat-e2e--wait "only Bob's reaction left" (lambda () (and (deltachat-e2e--has bob-buf "\\[👍\u00a01\\]")
                                                                        (deltachat-e2e--has alice-buf "\\[👍\u00a01\\]"))))
      ;; the cursor stayed on the button, redrawn under it
      (with-current-buffer alice-buf (should (looking-at "\\[👍\u00a01\\]")))
      (should-not (deltachat-e2e--has alice-buf "me: 👍"))

      ;; Bob sends a file with a text, Alice opens it
      (let ((file (make-temp-file "notes" nil ".txt" "the notes\n")))
        (with-current-buffer bob-buf
          (goto-char (point-max))
          (insert "see the notes")
          (deltachat-attach file)
          (deltachat-return))
        (deltachat-e2e--wait "the file at Alice"
                             (lambda () (deltachat-e2e--has alice-buf "see the notes\n  \\[file notes.*\\.txt ")))
        (deltachat-e2e--goto alice-buf "see the notes")
        (with-current-buffer alice-buf
          (let (opened)
            (let ((deltachat-open-file-function (lambda (f) (setq opened f))))
              (deltachat-open-attachment))
            (should (equal (with-temp-buffer (insert-file-contents opened) (buffer-string))
                           "the notes\n")))))

      ;; Bob edits his first message and deletes the file for everyone
      (deltachat-e2e--goto bob-buf "me: hallo")
      (with-current-buffer bob-buf
        (deltachat-edit "hallo Alice, edited")
        (deltachat-e2e--goto bob-buf "me: see the notes")
        (cl-letf (((symbol-function 'yes-or-no-p) #'always))
          (deltachat-delete t))
        (should-not (deltachat-e2e--has bob-buf "see the notes")))
      (deltachat-e2e--wait "the edit at Alice"
                           (lambda () (deltachat-e2e--has alice-buf "hallo Alice, edited (edited)")))
      (deltachat-e2e--wait "the deletion at Alice"
                           (lambda () (not (deltachat-e2e--has alice-buf "see the notes"))))

      ;; the chat list shows both profiles' chats
      (let ((list (deltachat-list)))
        ;; a section per profile, each with its chat with the other
        (deltachat-e2e--wait "the chat list" (lambda () (deltachat-e2e--in-list list "Alice" "Bob ")))
        (should (deltachat-e2e--in-list list "Bob" "Alice ")))))
  (should-not (process-live-p deltachat--process)))

(provide 'deltachat-e2e)
;;; deltachat-e2e.el ends here
