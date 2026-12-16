;;; arcanechat-e2e.el --- arcanechat.el against a real server and relay  -*- lexical-binding: t; -*-

;;; Commentary:

;; Two fresh profiles in one accounts directory chat with each other
;; through a chatmail relay, everything driven through the buffers.
;; ARCANECHAT_RPC_SERVER names the server, ARCANECHAT_TEST_RELAY the relay.

;;; Code:

(require 'ert)
(require 'arcanechat)

(defvar arcanechat-e2e-relay (or (getenv "ARCANECHAT_TEST_RELAY") "_cm2.localchat"))

(defun arcanechat-e2e--server ()
  (or (getenv "ARCANECHAT_RPC_SERVER") "deltachat-rpc-server"))

(defun arcanechat-e2e--wait (what pred &optional seconds)
  "Wait up to SECONDS for PRED to return non-nil, failing with WHAT."
  (let ((deadline (+ (float-time) (or seconds 60))) value)
    (while (and (not (setq value (funcall pred))) (< (float-time) deadline))
      (accept-process-output nil 0.1))
    (unless value (ert-fail (format "timed out waiting for %s" what)))
    value))

(defun arcanechat-e2e--has (buf regexp)
  (with-current-buffer buf
    (save-excursion (goto-char (point-min)) (re-search-forward regexp nil t))))

(defun arcanechat-e2e--chat-named (account name)
  (let* ((ids (arcanechat-call-sync "get_chatlist_entries" account :null :null :null))
         (items (and ids (arcanechat-call-sync "get_chatlist_items_by_entries" account (vconcat ids)))))
    (cl-loop for id in ids
             for item = (arcanechat--lookup items id)
             when (equal (alist-get 'name item) name) return id)))

(defun arcanechat-e2e--in-list (list profile chat)
  "Put point of the chat LIST on CHAT in the section of PROFILE; nil if not there."
  (with-current-buffer list
    (goto-char (point-min))
    (and (re-search-forward (format "^[▾▸] .*%s  " (regexp-quote profile)) nil t)
         (let ((end (save-excursion (if (re-search-forward "^[▾▸] " nil t) (match-beginning 0) (point-max)))))
           (when (re-search-forward (format "^▌.*%s" (regexp-quote chat)) end t)
             (beginning-of-line)
             t)))))

(defun arcanechat-e2e--goto (buf regexp)
  "Put point of BUF on the message matching REGEXP."
  (with-current-buffer buf
    (goto-char (point-min))
    (re-search-forward regexp)
    (goto-char (match-beginning 0))))

(defmacro arcanechat-e2e--with-dir (&rest body)
  (declare (indent 0))
  `(let* ((dir (make-temp-file "arcanechat-e2e" t))
          ;; never the desktop of whoever runs the tests; the notification test
          ;; makes a D-Bus session of its own
          (arcanechat-notify nil)
          (arcanechat-config-dir dir)
          (arcanechat-rpc-server (arcanechat-e2e--server)))
     (unwind-protect
         ;; a rare failure at startup gave no clue, so a failing test shows what the server said
         (condition-case err (progn ,@body)
           ((error ert-test-failed)
            (message "server process %S, stderr: %s\nlog:\n%s" arcanechat--process (arcanechat--stderr-tail)
                     (if (get-buffer "*arcanechat-log*")
                         (with-current-buffer "*arcanechat-log*" (buffer-string)) ""))
            (signal (car err) (cdr err))))
       (arcanechat-quit)
       (dolist (buf (buffer-list))
         (when (string-prefix-p "*ac: " (buffer-name buf)) (kill-buffer buf)))
       (delete-directory dir t))))

(ert-deftest arcanechat-e2e-the-chat-list-holds-the-connection ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let ((proc arcanechat--process) (list (get-buffer "*arcanechat*")) asked answer)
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
      (arcanechat-start)
      (should (process-live-p arcanechat--process)))))

(ert-deftest arcanechat-e2e-a-locked-directory-says-so ()
  (arcanechat-e2e--with-dir
    (let* ((process-environment (cons (concat "DC_ACCOUNTS_PATH=" (arcanechat--accounts-path))
                                      process-environment))
           (other (make-process :name "other" :command (list (arcanechat-e2e--server))
                                :connection-type 'pipe :noquery t)))
      (unwind-protect
          (progn
            (arcanechat-e2e--wait "the lock" (lambda () (file-exists-p (expand-file-name "accounts.lock" (arcanechat--accounts-path)))))
            (accept-process-output nil 0.5)
            (let ((err (should-error (arcanechat-start))))
              (should (string-match-p "already running" (error-message-string err)))))
        (delete-process other)))))

;; set while the test body itself calls the server, so its own waiting is not counted
(defvar arcanechat-e2e--driving nil)

(defun arcanechat-e2e--pair ()
  "Make Alice and Bob, connected, and return (ALICE BOB ALICE-CHAT BOB-CHAT)."
  (let* ((alice (arcanechat-create-profile arcanechat-e2e-relay "Alice"))
         (bob (arcanechat-create-profile arcanechat-e2e-relay "Bob"))
         (bob-chat (arcanechat-join bob (arcanechat-invite-link alice)))
         (alice-chat (arcanechat-e2e--wait "the handshake"
                                          (lambda () (arcanechat-e2e--chat-named alice "Bob"))
                                          120))
         (contact (car (arcanechat-call-sync "get_chat_contacts" bob bob-chat))))
    (arcanechat-e2e--wait "Alice's key at Bob"
                         (lambda () (alist-get 'e2eeAvail (arcanechat-call-sync "get_contact" bob contact))))
    (list alice bob alice-chat bob-chat)))

(ert-deftest arcanechat-e2e-stays-responsive-while-messages-arrive ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (pcase-let* ((`(,alice ,bob ,alice-chat ,bob-chat) (arcanechat-e2e--pair))
                 (alice-buf (arcanechat--chat-buffer alice alice-chat t))
                 (bob-buf (arcanechat--chat-buffer bob bob-chat t))
                 (waited 0) (longest 0)
                 (count (lambda (&rest _) (unless arcanechat-e2e--driving (cl-incf waited))))
                 ;; keys wait while Emacs runs a process filter or a timer
                 (timed (lambda (orig &rest args)
                          (let ((start (float-time)))
                            (prog1 (apply orig args)
                              (setq longest (max longest (- (float-time) start))))))))
      (ignore bob-buf)
      (arcanechat-list)
      (advice-add 'arcanechat-call-sync :before count)
      (advice-add 'arcanechat--filter :around timed)
      (advice-add 'arcanechat--drain-events :around timed)
      (advice-add 'arcanechat--flush :around timed)
      (unwind-protect
          (progn
            (dotimes (i 30)
              (let ((arcanechat-e2e--driving t))
                (arcanechat-call-sync "misc_send_text_message" bob bob-chat (format "burst %d" i))))
            (arcanechat-e2e--wait "the burst at Alice"
                                 (lambda () (arcanechat-e2e--has alice-buf "Bob: burst 29")))
            (arcanechat-e2e--wait "the list" (lambda () (arcanechat-e2e--has (get-buffer "*arcanechat*") "burst 29")))
            (accept-process-output nil 1))
        (advice-remove 'arcanechat-call-sync count)
        (advice-remove 'arcanechat--filter timed)
        (advice-remove 'arcanechat--drain-events timed)
        (advice-remove 'arcanechat--flush timed))
      (message "longest stretch without reading keys %.4fs, %d waits for the server" longest waited)
      (should (= waited 0))
      (should (< longest 0.05))
      (should (string-match-p "Bob:30" (or (arcanechat--mode-line) ""))))))

(ert-deftest arcanechat-e2e-group-description-in-the-header ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (pcase-let* ((`(,alice ,bob ,alice-chat ,_bob-chat) (arcanechat-e2e--pair))
                 (bob-contact (car (arcanechat-call-sync "get_chat_contacts" alice alice-chat)))
                 (group (arcanechat-call-sync "create_group_chat" alice "Summer trip" :false)))
      (arcanechat-call-sync "add_contact_to_chat" alice group bob-contact)
      (arcanechat-call-sync "set_chat_description" alice group "Where we go and who brings what")
      (arcanechat-call-sync "misc_send_text_message" alice group "hello group")
      (let* ((bob-group (arcanechat-e2e--wait "the group at Bob"
                                             (lambda () (arcanechat-e2e--chat-named bob "Summer trip"))))
             (buf (arcanechat-open-chat bob bob-group)))
        (with-current-buffer buf
          (arcanechat-e2e--wait "the description at Bob"
                               (lambda () (string-match-p "Where we go and who brings what"
                                                          (arcanechat--header-line 100))))
          (let ((line (substring-no-properties (arcanechat--header-line 40))))
            (should (string-match-p "\\`Summer trip  2 members | Where we go.*…\\'" line))
            (should (<= (string-width line) 40)))
          ;; core orders group changes by their timestamps, which are in seconds
          ;; and run ahead for messages sent in a row, so a change right after
          ;; them can lose against the earlier one
          (sleep-for 3)
          (arcanechat-call-sync "set_chat_description" alice group "Changed plans")
          (arcanechat-e2e--wait "the new description at Bob"
                               (lambda () (string-match-p "Summer trip  2 members | Changed plans"
                                                          (arcanechat--header-line 100)))))))))

(ert-deftest arcanechat-e2e-draft-with-a-file-survives-closing-the-chat ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (pcase-let* ((`(,alice ,bob ,alice-chat ,bob-chat) (arcanechat-e2e--pair))
                 (file (make-temp-file "plan" nil ".txt" "the plan\n"))
                 (bob-buf (arcanechat--chat-buffer bob bob-chat t)))
      (with-current-buffer (arcanechat--chat-buffer alice alice-chat t)
        (goto-char (point-max))
        (insert "not finished yet")
        (arcanechat-attach file)
        (kill-buffer))
      ;; core holds the draft, with its own copy of the file
      (let ((draft (arcanechat-call-sync "get_draft" alice alice-chat)))
        (should (equal (alist-get 'text draft) "not finished yet"))
        (should (equal (alist-get 'fileName draft) (file-name-nondirectory file))))
      (delete-file file)
      ;; reopening brings text and file back, and RET sends them
      (with-current-buffer (arcanechat--chat-buffer alice alice-chat t)
        (should (equal (buffer-substring arcanechat--input-marker (point-max)) "not finished yet"))
        (should (string-match-p "to send: \\[file plan" (buffer-string)))
        (goto-char (point-max))
        (arcanechat-return))
      (should-not (arcanechat-call-sync "get_draft" alice alice-chat))
      (arcanechat-e2e--wait "the file at Bob"
                           (lambda () (arcanechat-e2e--has bob-buf "not finished yet\n  \\[file plan.*\\.txt "))))))

(ert-deftest arcanechat-e2e-start-a-chat-from-a-shared-contact ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (pcase-let* ((`(,alice ,bob ,alice-chat ,bob-chat) (arcanechat-e2e--pair))
                 (carol (arcanechat-create-profile arcanechat-e2e-relay "Carol"))
                 (vcard (make-temp-file "Carol" nil ".vcf"
                                        (arcanechat-call-sync "make_vcard" carol [1])))
                 (bob-buf (arcanechat--chat-buffer bob bob-chat t)))
      ;; Alice shares Carol's contact with Bob
      (arcanechat-call-sync "send_msg" alice alice-chat
                           `((file . ,vcard) (filename . "Carol.vcf") (viewtype . "Vcard")))
      (arcanechat-e2e--wait "the contact at Bob"
                           (lambda () (arcanechat-e2e--has bob-buf "Carol \\[Start Chat\\]")))
      ;; Start Chat opens Bob's chat with Carol, and she gets what he writes
      (arcanechat-e2e--goto bob-buf "\\[Start Chat\\]")
      (with-current-buffer bob-buf (push-button))
      (let ((carol-buf (window-buffer)))
        (should (equal (buffer-name carol-buf) "*ac: Carol*"))
        (with-current-buffer carol-buf
          (goto-char (point-max))
          (insert "hello Carol, Alice sent me your contact")
          (arcanechat-return)))
      (let ((at-carol (arcanechat-e2e--wait "Bob's chat at Carol"
                                           (lambda () (arcanechat-e2e--chat-named carol "Bob")))))
        (arcanechat-e2e--wait "Bob's message at Carol"
                             (lambda () (arcanechat-e2e--has (arcanechat--chat-buffer carol at-carol t)
                                                            "Bob: hello Carol")))))))

(ert-deftest arcanechat-e2e-leave-a-group-then-delete-it ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (pcase-let* ((`(,alice ,bob ,alice-chat ,_) (arcanechat-e2e--pair))
                 (group (arcanechat-call-sync "create_group_chat" alice "Book club" :false))
                 (answer nil) (offered nil))
      (arcanechat-call-sync "add_contact_to_chat" alice group
                           (car (arcanechat-call-sync "get_chat_contacts" alice alice-chat)))
      (arcanechat-call-sync "misc_send_text_message" alice group "welcome")
      (cl-letf (((symbol-function 'read-multiple-choice)
                 (lambda (_prompt choices &rest _) (setq offered (mapcar #'cadr choices))
                   (assq answer choices))))
        (let ((bob-group (arcanechat-e2e--wait "the group at Bob"
                                              (lambda () (arcanechat-e2e--chat-named bob "Book club")))))
          ;; Bob leaves from the open chat, and Alice's group loses him
          (setq answer ?l)
          (with-current-buffer (arcanechat-open-chat bob bob-group) (arcanechat-leave-chat))
          (should (equal offered '("leave" "leave & delete" "cancel")))
          (arcanechat-e2e--wait "Bob gone from Alice's group"
                               (lambda () (equal (arcanechat-call-sync "get_chat_contacts" alice group) '(1))))
          ;; left already, the chat can only be deleted; from the chat list this time
          (setq answer ?d)
          (let ((list (arcanechat-list)))
            (arcanechat-e2e--wait "the chat list" (lambda () (arcanechat-e2e--has list "Book club")))
            (with-current-buffer list
              (goto-char (point-min))
              (should (arcanechat-e2e--in-list (current-buffer) "Bob" "Book club"))
              (arcanechat-list-leave)))
          (should (equal offered '("delete" "cancel")))
          (should-not (arcanechat-e2e--chat-named bob "Book club"))
          (should-not (arcanechat--chat-buffer bob bob-group)))))))

(ert-deftest arcanechat-e2e-open-a-chat-from-the-contact-list ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (pcase-let ((`(,_alice ,bob ,_ ,bob-chat) (arcanechat-e2e--pair)))
      (let ((contacts (arcanechat-contacts)))
        ;; the contacts come without blocking Emacs, so they show a moment later
        (arcanechat-e2e--wait "Alice among Bob's contacts" (lambda () (arcanechat-e2e--in-list contacts "Bob" "Alice")))
        ;; Bob himself is in his list too
        (with-current-buffer contacts
          (should (seq-find (lambda (e) (equal (car e) (cons bob 1))) tabulated-list-entries)))
        (with-current-buffer contacts (arcanechat-contacts-open)))
      ;; the chat Bob already has with Alice, not a new one
      (should (eq (window-buffer) (arcanechat--chat-buffer bob bob-chat)))
      (kill-buffer "*arcanechat contacts*"))))

(ert-deftest arcanechat-e2e-join-a-group-with-its-copied-link ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (pcase-let* ((`(,alice ,bob ,_ ,_) (arcanechat-e2e--pair))
                 (group (arcanechat-call-sync "create_group_chat" alice "Hiking" :false))
                 (kill-ring nil))
      (arcanechat-call-sync "misc_send_text_message" alice group "trail maps here")
      (let ((list (arcanechat-list)))
        (arcanechat-e2e--wait "the group in the list" (lambda () (arcanechat-e2e--in-list list "Alice" "Hiking")))
        (with-current-buffer list
          (goto-char (point-min))
          (should (arcanechat-e2e--in-list (current-buffer) "Alice" "Hiking"))
          ;; v: its profile
          (let ((profile (arcanechat-list-chat-profile)))
            (should (arcanechat-e2e--has profile "^Hiking\n"))
            (kill-buffer profile))
          (set-buffer list)
          ;; its QR code, where w copies the link
          (with-current-buffer (arcanechat-list-chat-invite-link)
            (arcanechat-qr-copy)
            (arcanechat-close))
          (set-buffer list)
          ;; a one-to-one chat has none
          (goto-char (point-min))
          (should (arcanechat-e2e--in-list (current-buffer) "Alice" "Bob "))
          (should-error (arcanechat-list-chat-invite-link) :type 'user-error)))
      ;; I in the chat's profile shows the same
      (with-current-buffer (with-current-buffer (arcanechat-open-chat alice group) (arcanechat-chat-profile))
        (with-current-buffer (arcanechat-chat-profile-invite-link)
          (should (string-match-p "Scan this to join Hiking" (buffer-string)))
          (arcanechat-close))
        (kill-buffer))
      (arcanechat-join bob (car kill-ring))
      (arcanechat-e2e--wait "Bob in the group"
                           (lambda () (= 2 (length (arcanechat-call-sync "get_chat_contacts" alice group))))
                           60))))

(ert-deftest arcanechat-e2e-accept-and-block-contact-requests ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((bob (arcanechat-create-profile arcanechat-e2e-relay "Bob"))
           (bob-card (arcanechat-call-sync "make_vcard" bob [1]))
           (request-from
            (lambda (name)
              ;; a stranger who got Bob's contact writes to him
              (let* ((stranger (arcanechat-create-profile arcanechat-e2e-relay name))
                     (contact (car (arcanechat-call-sync "import_vcard_contents" stranger bob-card))))
                (arcanechat-call-sync "misc_send_text_message" stranger
                                     (arcanechat-call-sync "create_chat_by_contact_id" stranger contact)
                                     (format "hello from %s" name))
                (arcanechat-e2e--wait (format "%s's request at Bob" name)
                                     (lambda () (arcanechat-e2e--chat-named bob name)))))))
      (cl-letf (((symbol-function 'y-or-n-p) #'always))
        (let ((buf (arcanechat-open-chat bob (funcall request-from "Carol"))))
          (should (arcanechat-e2e--has buf "Contact Request \\[Accept\\] \\[Block\\]\n> "))
          (arcanechat-e2e--goto buf "\\[Accept\\]")
          (with-current-buffer buf (push-button))
          (should-not (arcanechat-e2e--has buf "Contact Request"))
          (should-not (alist-get 'isContactRequest (arcanechat-call-sync "get_basic_chat_info" bob
                                                                       (with-current-buffer buf arcanechat--chat)))))
        (let* ((chat (funcall request-from "Dave"))
               (buf (arcanechat-open-chat bob chat)))
          (arcanechat-e2e--goto buf "\\[Block\\]")
          (with-current-buffer buf (push-button))
          (should-not (buffer-live-p buf))
          (should (member "Dave" (mapcar (lambda (c) (alist-get 'displayName c))
                                         (arcanechat-call-sync "get_blocked_contacts" bob)))))))))

(ert-deftest arcanechat-e2e-remove-a-member-in-the-chat-profile ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (pcase-let* ((`(,alice ,bob ,alice-chat ,_) (arcanechat-e2e--pair))
                 (group (arcanechat-call-sync "create_group_chat" alice "Choir" :false)))
      (arcanechat-call-sync "add_contact_to_chat" alice group
                           (car (arcanechat-call-sync "get_chat_contacts" alice alice-chat)))
      (arcanechat-call-sync "set_chat_description" alice group "We sing on Tuesdays")
      (arcanechat-call-sync "misc_send_text_message" alice group "rehearsal at 7")
      (let ((bob-group (arcanechat-e2e--wait "the group at Bob"
                                            (lambda () (arcanechat-e2e--chat-named bob "Choir")))))
        (cl-letf (((symbol-function 'y-or-n-p) #'always))
          (with-current-buffer (with-current-buffer (arcanechat-open-chat alice group) (arcanechat-chat-profile))
            (should (arcanechat-e2e--has (current-buffer) "^Choir\n2 members\n\nWe sing on Tuesdays\n\nMembers\n"))
            (should (arcanechat-e2e--has (current-buffer) "^ *Me "))
            (should (arcanechat-e2e--has (current-buffer) "^ *Bob +Seen"))
            ;; a region over the whole profile removes every member but me
            (goto-char (point-min))
            (set-mark (point))
            (goto-char (point-max))
            (activate-mark)
            (arcanechat-chat-profile-remove)
            (should-not (arcanechat-e2e--has (current-buffer) "^ *Bob "))
            (kill-buffer)))
        (arcanechat-e2e--wait "Bob out of the group, at Bob"
                             (lambda () (not (alist-get 'selfInGroup
                                                        (arcanechat-call-sync "get_full_chat_by_id" bob bob-group)))))))))

(ert-deftest arcanechat-e2e-chat-profile-of-a-contact ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (pcase-let* ((`(,alice ,bob ,alice-chat ,bob-chat) (arcanechat-e2e--pair))
                 (group (arcanechat-call-sync "create_group_chat" alice "Choir" :false)))
      (arcanechat-call-sync "add_contact_to_chat" alice group
                           (car (arcanechat-call-sync "get_chat_contacts" alice alice-chat)))
      (arcanechat-call-sync "misc_send_text_message" alice group "rehearsal at 7")
      ;; the bio comes with Bob's next message
      (arcanechat-call-sync "set_config" bob "selfstatus" "Bass and tea")
      (arcanechat-call-sync "misc_send_text_message" bob bob-chat "hi")
      (with-current-buffer (arcanechat-open-chat alice alice-chat)
        (arcanechat-e2e--wait "Bob's bio at Alice"
                             (lambda () (equal (alist-get 'status (arcanechat-call-sync
                                                                   "get_contact" alice
                                                                   (car (alist-get 'contactIds arcanechat--info))))
                                               "Bass and tea")))
        (with-current-buffer (arcanechat-chat-profile)
          (should (arcanechat-e2e--has (current-buffer) "\\`Bob\n.*\n\nBass and tea\n\nChats in common\n"))
          (should (arcanechat-e2e--has (current-buffer) "Choir"))
          (goto-char (point-min))
          (re-search-forward "Choir")
          ;; i on it: the group's profile, with its members
          (let ((profile (current-buffer)))
            (with-current-buffer (arcanechat-contact-profile)
              (should (arcanechat-e2e--has (current-buffer) "\\`Choir\n2 members\n"))
              (should (arcanechat-e2e--has (current-buffer) "^ *Bob "))
              (kill-buffer))
            (set-buffer profile))
          (arcanechat-chat-profile-open)
          (should (equal (list arcanechat--account arcanechat--chat) (list alice group)))
          ;; i on Bob among the members: his profile again
          (with-current-buffer (arcanechat-chat-profile)
            (goto-char (point-min))
            (re-search-forward "^ *Bob ")
            (with-current-buffer (arcanechat-contact-profile)
              (should (arcanechat-e2e--has (current-buffer) "\\`Bob\n.*\n\nBass and tea\n\nChats in common\n"))
              (kill-buffer))))))))

(ert-deftest arcanechat-e2e-disappearing-timer-in-the-title ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (group (arcanechat-call-sync "create_group_chat" fay "Notes" :false))
           (buf (arcanechat-open-chat fay group)))
      (with-current-buffer buf
        (should-not (string-search "auto-delete" (arcanechat--header-line 200)))
        ;; set elsewhere, the event brings it to the open chat
        (arcanechat-call-sync "set_chat_ephemeral_timer" fay group 7200)
        (arcanechat-e2e--wait "the timer in the title"
                             (lambda () (string-prefix-p "Notes [auto-delete: 2 hours]" (arcanechat--header-line 200))))
        (let ((profile (arcanechat-chat-profile)))
          (should (arcanechat-e2e--has profile "^Notes \\[auto-delete: 2 hours\\]$"))
          (kill-buffer profile))))))

(ert-deftest arcanechat-e2e-add-members-with-the-picker ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (pcase-let* ((`(,alice ,bob ,_ ,_) (arcanechat-e2e--pair))
                 (carol (arcanechat-create-profile arcanechat-e2e-relay "Carol"))
                 (group (arcanechat-call-sync "create_group_chat" alice "Band" :false)))
      (arcanechat-call-sync "import_vcard_contents" alice (arcanechat-call-sync "make_vcard" carol [1]))
      ;; i in the contact list: Carol's profile, with no chat with her yet
      (with-current-buffer (arcanechat-contacts)
        ;; Alice's Carol, not the profile Carol
        (arcanechat-e2e--wait "Carol among Alice's contacts"
                             (lambda ()
                               (goto-char (point-min))
                               (while (not (or (eobp)
                                               (and (eql (car-safe (tabulated-list-get-id)) alice)
                                                    (string-search "Carol" (thing-at-point 'line)))))
                                 (forward-line 1))
                               (not (eobp))))
        (with-current-buffer (arcanechat-contact-profile)
          (should (arcanechat-e2e--has (current-buffer) "\\`Carol\n\\(.*\n\\)?\nNo chats in common\n"))
          ;; q closes it for good
          (let ((profile (current-buffer)))
            (arcanechat-close)
            (should-not (buffer-live-p profile))))
        ;; in the contact list, q ends a search, then closes the list
        (let ((contacts (current-buffer)))
          (arcanechat-contacts-search "nothing like this")
          (should (string-match-p "nothing like this" mode-name))
          (arcanechat-contacts-quit)
          (should-not (string-match-p "nothing like this" mode-name))
          (should (buffer-live-p contacts))
          (arcanechat-contacts-quit)
          (should-not (buffer-live-p contacts))))
      (let ((members (with-current-buffer (arcanechat-open-chat alice group) (arcanechat-chat-profile))))
        (with-current-buffer (with-current-buffer members (arcanechat-chat-profile-add))
          (goto-char (point-min))
          (while (tabulated-list-get-id) (arcanechat-picker-mark))
          (arcanechat-picker-add))
        (should (arcanechat-e2e--has members "^ *Bob "))
        (should (arcanechat-e2e--has members "^ *Carol ")))
      (arcanechat-call-sync "misc_send_text_message" alice group "first practice on friday")
      (arcanechat-e2e--wait "the group at Bob" (lambda () (arcanechat-e2e--chat-named bob "Band")))
      (arcanechat-e2e--wait "the group at Carol" (lambda () (arcanechat-e2e--chat-named carol "Band"))))))

(ert-deftest arcanechat-e2e-pinned-messages-at-the-other-side ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (pcase-let* ((`(,alice ,bob ,alice-chat ,bob-chat) (arcanechat-e2e--pair))
                 (bob-buf (arcanechat--chat-buffer bob bob-chat t))
                 (alice-buf (arcanechat--chat-buffer alice alice-chat t)))
      (dolist (n '(1 2 3))
        (with-current-buffer alice-buf
          (goto-char (point-max)) (insert (format "note %d" n)) (arcanechat-return)))
      (arcanechat-e2e--wait "the notes at Bob" (lambda () (arcanechat-e2e--has bob-buf "Alice: note 3")))
      ;; Alice pins note 1, then note 3, with C-c C-t
      (dolist (n '(1 3))
        (arcanechat-e2e--goto alice-buf (format "me: note %d" n))
        (with-current-buffer alice-buf (arcanechat-pin)))
      ;; core's summary, without the sender
      (with-current-buffer alice-buf
        (should (string-match-p "\\`1/2 | note 3\\'" (arcanechat--pinned-banner 80))))
      ;; Bob's banner follows by itself, the last pinned on top
      (arcanechat-e2e--wait "the banner at Bob"
                           (lambda () (with-current-buffer bob-buf
                                        (string-match-p "\\`1/2 | note 3\\'"
                                                        (or (arcanechat--pinned-banner 80) "")))))
      (arcanechat-e2e--goto alice-buf "me: note 3")
      (with-current-buffer alice-buf (arcanechat-pin))
      (arcanechat-e2e--wait "one pin left at Bob"
                           (lambda () (with-current-buffer bob-buf
                                        (string-match-p "\\`1/1 | note 1\\'"
                                                        (or (arcanechat--pinned-banner 80) ""))))))))

(ert-deftest arcanechat-e2e-make-a-group-and-a-channel-from-the-list ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (pcase-let* ((`(,alice ,bob ,_ ,_) (arcanechat-e2e--pair))
                 (answer ?g) (name "Study group"))
      (cl-letf (((symbol-function 'read-multiple-choice) (lambda (_p choices &rest _) (assq answer choices)))
                ((symbol-function 'read-string) (lambda (&rest _) name))
                ;; two profiles here, the new chats go to Alice's
                ((symbol-function 'arcanechat--read-account) (lambda (&rest _) alice)))
        (with-current-buffer (arcanechat-list) (arcanechat-new-chat))
        ;; the picker came up: add Bob, then write
        (with-current-buffer (window-buffer)
          (should (derived-mode-p 'arcanechat-picker-mode))
          (goto-char (point-min))
          (re-search-forward "^ *Bob ")
          (arcanechat-picker-add))
        (let ((group (arcanechat-e2e--chat-named alice "Study group")))
          (should (equal (length (arcanechat-call-sync "get_chat_contacts" alice group)) 2))
          (arcanechat-call-sync "misc_send_text_message" alice group "first session tuesday"))
        (arcanechat-e2e--wait "the group at Bob" (lambda () (arcanechat-e2e--chat-named bob "Study group")))
        (setq answer ?c name "Alice's news")
        (with-current-buffer (arcanechat-list) (arcanechat-new-chat))
        (should (equal (alist-get 'chatType (arcanechat-call-sync "get_basic_chat_info" alice
                                                                 (arcanechat-e2e--chat-named alice "Alice's news")))
                       "OutBroadcast"))))))

(ert-deftest arcanechat-e2e-reply-privately-and-follow-the-quote-back ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (pcase-let* ((`(,alice ,bob ,alice-chat ,bob-chat) (arcanechat-e2e--pair))
                 (group (arcanechat-call-sync "create_group_chat" alice "Committee" :false)))
      (arcanechat-call-sync "add_contact_to_chat" alice group
                           (car (arcanechat-call-sync "get_chat_contacts" alice alice-chat)))
      (arcanechat-call-sync "misc_send_text_message" alice group "welcome")
      (let* ((bob-group (arcanechat-e2e--wait "the group at Bob"
                                             (lambda () (arcanechat-e2e--chat-named bob "Committee"))))
             (alice-group-buf (arcanechat--chat-buffer alice group t))
             (bob-private-buf (arcanechat--chat-buffer bob bob-chat t)))
        (arcanechat-call-sync "misc_send_text_message" bob bob-group "who takes the minutes?")
        (arcanechat-e2e--wait "Bob's question in the group at Alice"
                             (lambda () (arcanechat-e2e--has alice-group-buf "Bob: who takes the minutes")))
        ;; Alice answers him privately
        (arcanechat-e2e--goto alice-group-buf "Bob: who takes")
        (with-current-buffer alice-group-buf (arcanechat-reply-privately))
        (with-current-buffer (arcanechat--chat-buffer alice alice-chat)
          (should (eq (window-buffer) (current-buffer)))
          (goto-char (point-max))
          (insert "I can do it")
          (arcanechat-return))
        ;; Bob gets it in their private chat, quoting the group message
        (arcanechat-e2e--wait "the private answer at Bob"
                             (lambda () (arcanechat-e2e--has bob-private-buf "who takes the minutes.*\n  I can do it")))
        ;; and the quote takes him to the group, at his question
        (arcanechat-e2e--goto bob-private-buf "> .*who takes the minutes")
        (with-current-buffer bob-private-buf (forward-char 4) (arcanechat-return))
        (should (eq (window-buffer) (arcanechat--chat-buffer bob bob-group)))
        (with-current-buffer (window-buffer)
          (should (string-match-p "me: who takes the minutes" (thing-at-point 'line t))))))))

(ert-deftest arcanechat-e2e-chat-settings-reach-the-members ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (pcase-let* ((`(,alice ,bob ,alice-chat ,_) (arcanechat-e2e--pair))
                 (group (arcanechat-call-sync "create_group_chat" alice "Club" :false))
                 (answers nil))
      (arcanechat-call-sync "add_contact_to_chat" alice group
                           (car (arcanechat-call-sync "get_chat_contacts" alice alice-chat)))
      (arcanechat-call-sync "misc_send_text_message" alice group "hi")
      (let ((bob-group (arcanechat-e2e--wait "the group at Bob" (lambda () (arcanechat-e2e--chat-named bob "Club")))))
        (cl-letf (((symbol-function 'read-multiple-choice) (lambda (_p choices &rest _) (assq (pop answers) choices)))
                  ((symbol-function 'read-string) (lambda (&rest _) (pop answers))))
          (with-current-buffer (arcanechat--chat-buffer alice group t)
            (dolist (change '((?n "Book club") (?d "We read one book a month") (?t ?h)))
              (setq answers change)
              ;; changes too close together can lose against each other in core
              (sleep-for 1.5)
              (arcanechat-chat-settings))
            (should (string-prefix-p "Book club" (arcanechat--header-line 80))))
          (arcanechat-e2e--wait "all three at Bob"
                               (lambda ()
                                 (let ((full (arcanechat-call-sync "get_full_chat_by_id" bob bob-group)))
                                   (and (equal (alist-get 'name full) "Book club")
                                        (equal (arcanechat-call-sync "get_chat_description" bob bob-group)
                                               "We read one book a month")
                                        (eql (alist-get 'ephemeralTimer full) 3600)))))
          ;; in a one-to-one chat the name is the contact's, only here
          (with-current-buffer (arcanechat--chat-buffer alice alice-chat t)
            (setq answers (list ?n "Bobby"))
            (arcanechat-chat-settings)
            (should (string-prefix-p "Bobby" (arcanechat--header-line 80)))
            ;; an empty name takes the alias away again
            (setq answers (list ?n ""))
            (arcanechat-chat-settings)
            (should (string-prefix-p "Bob " (arcanechat--header-line 80)))))))))

(ert-deftest arcanechat-e2e-profile-relays-and-deletion ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((alice (arcanechat-create-profile arcanechat-e2e-relay "Alice"))
           (bob (arcanechat-create-profile arcanechat-e2e-relay "Bob"))
           (list (arcanechat-list)))
      (arcanechat-e2e--wait "both profiles in the list"
                           (lambda () (and (arcanechat-e2e--has list "^▾ .*Alice  ")
                                           (arcanechat-e2e--has list "^▾ .*Bob  "))))
      ;; Alice's relays: the one she was made on, and never a password
      (with-current-buffer list
        (goto-char (point-min))
        (re-search-forward "^▾ .*Alice  ")
        (with-current-buffer (arcanechat-list-relays)
          (should (string-match-p (concat (regexp-quote arcanechat-e2e-relay) " +[^ ]+@"
                                          (regexp-quote arcanechat-e2e-relay) "$")
                                  (buffer-string)))
          (should (= 1 (count-lines (point-min) (point-max))))
          (kill-buffer)))
      ;; Bob's profile goes, with a yes, from the list on screen as a user has it
      (pop-to-buffer-same-window list)
      (cl-letf (((symbol-function 'yes-or-no-p) #'always))
        (with-current-buffer list
          (goto-char (point-min))
          (re-search-forward "^▾ .*Bob  ")
          (arcanechat-list-delete-profile)))
      (should (equal (arcanechat-call-sync "get_all_account_ids") (list alice)))
      (ignore bob)
      (arcanechat-e2e--wait "Bob gone from the list" (lambda () (not (arcanechat-e2e--has list "Bob")))))))

(defvar arcanechat-e2e-relay2 (let ((relay (getenv "ARCANECHAT_TEST_RELAY2")))
                                (and relay (not (string-empty-p relay)) relay))
  "A second relay, for adding one to a profile; without it, that part is skipped.")

(ert-deftest arcanechat-e2e-add-a-profile-and-its-relays ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((image (make-temp-file "me" nil ".png"))
           (answers (list (concat "dcaccount:" arcanechat-e2e-relay) "Carla" image))
           account)
      ;; a small red square
      (with-temp-file image
        (set-buffer-multibyte nil)
        (insert (base64-decode-string "iVBORw0KGgoAAAANSUhEUgAAAAgAAAAICAIAAABLbSncAAAAEUlEQVR4nGM4YWODFTEMLQkAZZlQAVIPr1MAAAAASUVORK5CYII=")))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) (pop answers)))
                ((symbol-function 'read-file-name) (lambda (&rest _) (pop answers)))
                ((symbol-function 'y-or-n-p) #'always))
        (setq account (call-interactively #'arcanechat-add-profile))
        ;; name and image are set, and the profile is on the relay it was given
        (should (arcanechat-call-sync "is_configured" account))
        (should (equal (arcanechat-call-sync "get_config" account "displayname") "Carla"))
        (should (arcanechat-call-sync "get_config" account "selfavatar"))
        ;; an invite link brings the inviter's relay
        (setq answers (list (arcanechat-invite-link account) "Dora" ""))
        (let ((dora (call-interactively #'arcanechat-add-profile)))
          (should (equal (arcanechat-call-sync "get_config" dora "displayname") "Dora"))
          (should (string-suffix-p (concat "@" arcanechat-e2e-relay)
                                   (alist-get 'addr (car (arcanechat-call-sync "list_transports" dora))))))
        ;; adding and removing relays needs a second relay
        (unless arcanechat-e2e-relay2 (ert-skip "no second relay, see RELAY2"))
        (with-current-buffer (arcanechat--relays-buffer account)
          (should (= 1 (count-lines (point-min) (point-max))))
          (should (string-match-p (concat "^" (regexp-quote arcanechat-e2e-relay) " ") (buffer-string)))
          ;; a second relay, then the first one goes
          (setq answers (list arcanechat-e2e-relay2))
          (call-interactively #'arcanechat-relays-add)
          (should (= 2 (count-lines (point-min) (point-max))))
          (goto-char (point-min))
          (re-search-forward (concat "^" (regexp-quote arcanechat-e2e-relay) " "))
          (arcanechat-relays-remove)
          (should (= 1 (count-lines (point-min) (point-max))))
          (should (string-match-p (concat "^" (regexp-quote arcanechat-e2e-relay2) " ") (buffer-string)))
          ;; the last one stays
          (goto-char (point-min))
          (should-error (arcanechat-relays-remove) :type 'user-error)
          (kill-buffer))))))

(ert-deftest arcanechat-e2e-profile-config ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((account (arcanechat-create-profile arcanechat-e2e-relay "Erin"))
           (keys (split-string (arcanechat-call-sync "get_config" account "sys.config_keys")))
           (answers nil))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) (pop answers))))
        (with-current-buffer (arcanechat--config-buffer account)
          ;; every key core lists but that list itself
          (should (= (length tabulated-list-entries) (1- (length keys))))
          (should-not (assoc "sys.config_keys" tabulated-list-entries))
          (should (string-match-p "^ *displayname +Erin *$" (buffer-string)))
          ;; whatever secrets core holds, none is on screen
          (dolist (key (seq-filter #'arcanechat--config-secret-p keys))
            (let ((value (arcanechat-call-sync "get_config" account key)))
              (when (and value (> (length value) 3))
                (should-not (string-search value (buffer-string))))))
          ;; a change goes to core
          (goto-char (point-min))
          (while (not (equal (tabulated-list-get-id) "displayname")) (forward-line 1))
          (setq answers (list "Erin B."))
          (arcanechat-config-edit)
          (should (equal (arcanechat-call-sync "get_config" account "displayname") "Erin B."))
          (should (string-match-p "^ *displayname +Erin B\\. *$" (buffer-string)))
          (kill-buffer))))))

(ert-deftest arcanechat-e2e-mute-a-profile ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (gus (arcanechat-create-profile arcanechat-e2e-relay "Gus"))
           (list (arcanechat)))
      (with-current-buffer list
        (arcanechat-list-refresh)
        (arcanechat-e2e--wait "the list" (lambda () (string-match-p "^▾ .*Gus  " (buffer-string))))
        ;; connected, the headers say nothing about it
        (arcanechat-e2e--wait "the profiles connected"
                             (lambda ()
                               (arcanechat-list-refresh)
                               (accept-process-output nil 0.2)
                               (and (eql (gethash gus arcanechat--connectivity) 4000)
                                    (string-match-p "^▾ .*Gus  [0-9]+ chats?\\(, [0-9]+ new\\)?$" (buffer-string))))
                             60)
        ;; M on Fay's header mutes her in core, and the header says so
        (goto-char (point-min))
        (re-search-forward "^▾ .*Fay  ")
        (arcanechat-list-mute-profile)
        (should (equal (arcanechat-call-sync "get_config" fay "is_muted") "1"))
        (arcanechat-e2e--wait "the muted header" (lambda () (string-match-p "^▾ .*Fay (muted)  " (buffer-string))))
        (should-not (string-match-p "Gus (muted)" (buffer-string)))
        ;; and again unmutes her
        (goto-char (point-min))
        (re-search-forward "^▾ .*Fay (muted)")
        (arcanechat-list-mute-profile)
        (should (equal (arcanechat-call-sync "get_config" fay "is_muted") "0"))
        (arcanechat-e2e--wait "the header" (lambda () (string-match-p "^▾ .*Fay  " (buffer-string))))))))

(ert-deftest arcanechat-e2e-mark-a-chat-read-or-unread ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((alice (arcanechat-create-profile arcanechat-e2e-relay "Alice"))
           (bob (arcanechat-create-profile arcanechat-e2e-relay "Bob"))
           (bob-chat (arcanechat-join bob (arcanechat-invite-link alice)))
           (alice-chat (arcanechat-e2e--wait "the handshake" (lambda () (arcanechat-e2e--chat-named alice "Bob")) 120))
           (list (arcanechat)))
      (arcanechat-call-sync "accept_chat" alice alice-chat)
      (arcanechat-call-sync "misc_send_text_message" bob bob-chat "read me")
      (arcanechat-e2e--wait "the message at Alice"
                           (lambda () (> (arcanechat-call-sync "get_fresh_msg_cnt" alice alice-chat) 0)) 60)
      (with-current-buffer list
        (arcanechat-list-refresh)
        (arcanechat-e2e--wait "Bob in the list" (lambda () (arcanechat-e2e--in-list list "Alice" "Bob")))
        (arcanechat-list-toggle-read)
        (should (= (arcanechat-call-sync "get_fresh_msg_cnt" alice alice-chat) 0))
        (arcanechat-e2e--in-list list "Alice" "Bob")
        (arcanechat-list-toggle-read)
        (should (= (arcanechat-call-sync "get_fresh_msg_cnt" alice alice-chat) 1))
        ;; r on Alice's header marks all her chats read
        (goto-char (point-min))
        (re-search-forward "^▾ .*Alice")
        (arcanechat-list-toggle-read)
        (should (= (arcanechat-call-sync "get_fresh_msg_cnt" alice alice-chat) 0))
        ;; a search with no match, which q ends, back to all chats
        (arcanechat-list-search "nothing like this")
        (arcanechat-e2e--wait "the empty search" (lambda () (not (string-search "Bob" (buffer-string)))))
        (arcanechat-list-quit)
        (should (equal mode-name "ArcaneChat"))
        (arcanechat-e2e--wait "Bob back in the list" (lambda () (arcanechat-e2e--in-list list "Alice" "Bob")))))))

(ert-deftest arcanechat-e2e-several-chats-at-once ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (gus (arcanechat-create-profile arcanechat-e2e-relay "Gus"))
           (groups (mapcar (lambda (name) (arcanechat-call-sync "create_group_chat" fay name :false)) '("one" "two")))
           (list (arcanechat)))
      (with-current-buffer list
        (arcanechat-list-refresh)
        ;; all of Fay's chats in the list, not just the groups
        (arcanechat-e2e--wait "the groups" (lambda () (arcanechat-e2e--in-list list "Fay" "two")))
        (arcanechat-e2e--wait "all of Fay's chats"
                             (lambda ()
                               (arcanechat-list-refresh)
                               (accept-process-output nil 0.2)
                               (= (seq-count (lambda (id) (eql (car id) fay)) (arcanechat--list-chats-in (point-min) (point-max)))
                                  (length (arcanechat-call-sync "get_chatlist_entries" fay :null :null :null)))))
        ;; * on Fay's header marks all her chats, and e archives them in core
        (goto-char (point-min))
        (re-search-forward "^▾ .*Fay  ")
        (arcanechat-list-mark)
        ;; all of Fay's chats the list shows: a chat core adds meanwhile is not shown yet
        (should (equal (sort (mapcar #'cdr arcanechat--list-marks) #'<)
                       (sort (mapcar #'cdr (seq-filter (lambda (id) (eql (car id) fay))
                                                       (arcanechat--list-chats-in (point-min) (point-max))))
                             #'<)))
        (should (cl-subsetp groups (mapcar #'cdr arcanechat--list-marks)))
        (should-not (seq-find (lambda (m) (eql (car m) gus)) arcanechat--list-marks))
        (arcanechat-list-archive)
        (dolist (group groups)
          (should (alist-get 'archived (arcanechat-call-sync "get_basic_chat_info" fay group))))
        (should (arcanechat-call-sync "get_chatlist_entries" gus :null :null :null))
        ;; archived, they left the list and so the marks
        (arcanechat-e2e--wait "the list without them" (lambda () (not (arcanechat-e2e--in-list list "Fay" "two"))))
        (should-not arcanechat--list-marks)))))

(ert-deftest arcanechat-e2e-delete-several-chats ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (groups (mapcar (lambda (name) (arcanechat-call-sync "create_group_chat" fay name :false)) '("one" "two")))
           (list (progn (arcanechat-create-profile arcanechat-e2e-relay "Gus") (arcanechat))))
      (with-current-buffer list
        (arcanechat-list-refresh)
        (arcanechat-e2e--wait "the groups" (lambda () (and (arcanechat-e2e--in-list list "Fay" "one")
                                                          (arcanechat-e2e--in-list list "Fay" "two"))))
        ;; the name, padded, not "one" in the device message's summary
        (dolist (name '("one  " "two  "))
          (arcanechat-e2e--in-list list "Fay" name)
          (arcanechat-list-mark))
        (cl-letf (((symbol-function 'read-multiple-choice) (lambda (_prompt options &rest _) (assq ?d options))))
          (arcanechat-list-leave))
        (let ((left (arcanechat-call-sync "get_chatlist_entries" fay :null :null :null)))
          (dolist (group groups) (should-not (memql group left))))
        (arcanechat-e2e--wait "the list without them" (lambda () (not (arcanechat-e2e--in-list list "Fay" "one  "))))))))

(ert-deftest arcanechat-e2e-another-accounts-dir-for-a-while ()
  "C-u M-x arcanechat opens another accounts directory, closing the one open,
and back again; nothing is saved."
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (first arcanechat-config-dir)
           (other (expand-file-name "other/" dir))
           (chat (arcanechat-open-chat fay (arcanechat-call-sync "create_chat_by_contact_id" fay 1)))
           (answer other) saved)
      (cl-letf (((symbol-function 'read-file-name) (lambda (_p _d default &rest _) default))
                ((symbol-function 'read-directory-name) (lambda (&rest _) answer))
                ((symbol-function 'yes-or-no-p) #'always)
                ((symbol-function 'customize-save-variable) (lambda (&rest args) (push args saved))))
        (arcanechat '(4))
        ;; the other directory, empty: no Fay, her chat closed
        (should (equal arcanechat-config-dir other))
        (should (process-live-p arcanechat--process))
        (should-not (buffer-live-p chat))
        (should-not (arcanechat--accounts))
        (should (file-directory-p other))
        ;; and back
        (setq answer first)
        (arcanechat '(4))
        (should (equal (mapcar #'cdr (arcanechat--accounts)) '("Fay")))
        (should-not saved)))))

(ert-deftest arcanechat-e2e-app-update-with-emoji ()
  "An app's update with emoji reaches core whole, on any Emacs."
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (xdc (expand-file-name "test-app.xdc" (file-name-directory (locate-library "arcanechat-e2e"))))
           (app (arcanechat-call-sync "send_msg" fay self `((file . ,xdc) (filename . "test-app.xdc")
                                                          (viewtype . "Webxdc")))))
      (arcanechat--app-message fay app (concat "{\"op\":\"sendUpdate\",\"update\":{\"payload\":"
                                              "{\"t\":\"Grüße \\ud83d\\ude00\"}},\"descr\":\"\\ud83c\\udf89\"}"))
      (arcanechat-e2e--wait "the update in core"
                           (lambda () (string-match-p "Grüße 😀"
                                                      (arcanechat-call-sync "get_webxdc_status_updates" fay app 0)))))))

(ert-deftest arcanechat-e2e-paste-text-as-a-file ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (buf (arcanechat-open-chat fay self))
           (kill-ring nil) (interprogram-paste-function nil))
      (kill-new "line one\nline two 😀\n")
      (with-current-buffer buf
        (arcanechat-paste-text-file)
        (insert "the log")
        (arcanechat-return))
      (let ((msg (arcanechat-e2e--wait "the file sent"
                                      (lambda ()
                                        (seq-find (lambda (m) (equal (alist-get 'fileName m) "paste.txt"))
                                                  (mapcar (lambda (id) (arcanechat--fetch fay id))
                                                          (arcanechat-call-sync "get_message_ids" fay self :false :false))))
                                      30)))
        (should (equal (alist-get 'text msg) "the log"))
        (should (equal (with-temp-buffer (insert-file-contents (alist-get 'file msg)) (buffer-string))
                       "line one\nline two 😀\n"))))))

(ert-deftest arcanechat-e2e-the-keys-of-each-buffer ()
  "? shows the keys in the buffers of a profile, the next key closes them."
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (notes (expand-file-name "notes.txt" dir)))
      (with-temp-file notes (insert "milk"))
      (arcanechat-call-sync "send_msg" fay self `((file . ,notes) (filename . "notes.txt")))
      (let ((chat (arcanechat-open-chat fay self)))
        (dolist (buf (list (arcanechat-list) chat (with-current-buffer chat (arcanechat-media '(?f "files" "File")))
                           (with-current-buffer (arcanechat-list) (arcanechat-contacts))))
          (with-current-buffer buf
            (let (exit)
              (cl-letf (((symbol-function 'set-transient-map) (lambda (_m _k e) (setq exit e))))
                (arcanechat-keys))
              (should (> (length (split-string (with-current-buffer "*ac keys*" (buffer-string)) "\n" t)) 2))
              (funcall exit)
              (should-not (get-buffer "*ac keys*")))))))))

(ert-deftest arcanechat-e2e-back-to-a-chat-redrawn-meanwhile ()
  "The chat drawn anew, as core's events have it, while another buffer is in
its window: back there, point is in the input."
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (buf (progn (arcanechat-call-sync "misc_send_text_message" fay self "one")
                       (arcanechat-open-chat fay self)))
           (other (get-buffer-create " other")))
      (arcanechat-e2e--wait "the message" (lambda () (arcanechat-e2e--has buf "one")))
      (switch-to-buffer buf)
      (goto-char (point-max))
      (insert "half typed")
      (switch-to-buffer other)
      ;; a change to the whole chat: drawn anew
      (arcanechat--dirty-message fay self 0)
      (arcanechat--flush)
      (arcanechat-e2e--wait "the drawing anew" (lambda () (with-current-buffer buf (arcanechat-e2e--has buf "one"))))
      (accept-process-output nil 0.5)
      (switch-to-buffer buf)
      (should (>= (point) arcanechat--input-marker))
      (should (equal (buffer-substring-no-properties arcanechat--input-marker (point)) "half typed"))
      ;; sent, the input empty: a new message refreshes the header, which
      ;; draws the prompt anew, while another buffer is in the window
      (arcanechat-return)
      (arcanechat-e2e--wait "sent" (lambda () (arcanechat-e2e--has buf "half typed")))
      (should (= (point) (point-max)))
      (switch-to-buffer other)
      (cl-pushnew (cons fay self) arcanechat--dirty-info :test #'equal)
      (arcanechat--flush)
      (accept-process-output nil 0.5)
      (switch-to-buffer buf)
      (should (= (point) (point-max)))
      (kill-buffer other))))

(ert-deftest arcanechat-e2e-open-the-pinned-file ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (xdc (expand-file-name "test-app.xdc" (file-name-directory (locate-library "arcanechat-e2e"))))
           (app (arcanechat-call-sync "send_msg" fay self `((file . ,xdc) (filename . "test-app.xdc")
                                                          (viewtype . "Webxdc"))))
           (notes (expand-file-name "notes.txt" dir))
           (doc (progn (with-temp-file notes (insert "milk"))
                       (arcanechat-call-sync "send_msg" fay self `((file . ,notes) (filename . "notes.txt")))))
           (buf (progn (arcanechat-call-sync "set_pinned_message_state" fay app t)
                       (arcanechat-open-chat fay self)))
           opened)
      (cl-letf (((symbol-function 'arcanechat--open-app) (lambda (a m) (setq opened (list a m))))
                (arcanechat-open-file-function (lambda (f) (setq opened f))))
        (with-current-buffer buf
          (arcanechat-e2e--wait "the banner" (lambda () arcanechat--pinned))
          (arcanechat-pinned-open)
          (should (equal opened (list fay app)))
          ;; the file pinned last shows first
          (arcanechat-e2e--goto buf "notes.txt")
          (should (eql (arcanechat--msg-at-point) doc))
          (arcanechat-pin)
          (arcanechat-e2e--wait "both pinned" (lambda () (= (length arcanechat--pinned) 2)) 30)
          (setq arcanechat--pinned-index 0)
          (arcanechat-pinned-open)
          (should (equal (with-temp-buffer (insert-file-contents opened) (buffer-string)) "milk")))))))

(ert-deftest arcanechat-e2e-pinned-photo-in-the-banner ()
  "A pinned photo shows as a thumbnail with core's summary, without the
sender and the type."
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (image (expand-file-name "sea.png" dir)))
      (with-temp-file image
        (set-buffer-multibyte nil)
        (insert (base64-decode-string "iVBORw0KGgoAAAANSUhEUgAAAAgAAAAICAIAAABLbSncAAAAEUlEQVR4nGM4YWODFTEMLQkAZZlQAVIPr1MAAAAASUVORK5CYII=")))
      (let ((photo (arcanechat-call-sync "send_msg" fay self `((file . ,image) (filename . "sea.png")
                                                              (viewtype . "Image") (text . "the beach")))))
        (arcanechat-call-sync "set_pinned_message_state" fay photo t)
        (cl-letf (((symbol-function 'display-images-p) #'always)
                  ((symbol-function 'image-type-available-p) #'always)
                  ((symbol-function 'create-image) (lambda (data &rest props) `(image :type svg :data ,data ,@props))))
          (with-current-buffer (arcanechat-open-chat fay self)
            (arcanechat-e2e--wait "the banner" (lambda () arcanechat--pinned))
            (let ((banner (arcanechat--pinned-banner 80)))
              (should (equal (substring-no-properties banner) "1/1 |   the beach"))
              (should (eq (car-safe (get-text-property 6 'display banner)) 'image)))))))))

(ert-deftest arcanechat-e2e-undo-is-for-the-input ()
  "A message that comes while typing stays when undo takes the typing back."
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (buf (arcanechat-open-chat fay self)))
      (with-current-buffer buf
        (buffer-enable-undo)
        (goto-char (point-max))
        (insert "half typed") (undo-boundary)
        (arcanechat-call-sync "misc_send_text_message" fay self "came meanwhile")
        (arcanechat-e2e--wait "the message" (lambda () (arcanechat-e2e--has buf "came meanwhile")))
        (goto-char (point-max))
        (setq last-command nil)
        (undo)
        (should (arcanechat-e2e--has buf "came meanwhile"))
        (should (equal (buffer-substring-no-properties arcanechat--input-marker (point-max)) ""))))))

(ert-deftest arcanechat-e2e-copy-the-text ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (kill-ring nil) (interprogram-cut-function nil))
      (arcanechat-call-sync "misc_send_text_message" fay self "buy milk\nand bread 🍞")
      (let ((buf (arcanechat-open-chat fay self)))
        (arcanechat-e2e--wait "the message" (lambda () (arcanechat-e2e--has buf "buy milk")))
        (with-current-buffer buf
          (arcanechat-e2e--goto buf "and bread")
          (arcanechat-copy-text)
          (should (equal (current-kill 0) "buy milk\nand bread 🍞")))))))

(ert-deftest arcanechat-e2e-save-from-the-forward-list ()
  "s in the list to forward to saves the files of the messages instead."
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (a (expand-file-name "a.txt" dir)) (b (expand-file-name "b.txt" dir))
           (out (expand-file-name "out" dir)))
      (with-temp-file a (insert "first"))
      (with-temp-file b (insert "second"))
      (let ((ids (list (arcanechat-call-sync "send_msg" fay self `((file . ,a) (filename . "a.txt")))
                       (arcanechat-call-sync "send_msg" fay self `((file . ,b) (filename . "b.txt"))))))
        (with-current-buffer (arcanechat--forward-list fay ids)
          (arcanechat-forward-save out))
        (should (equal (directory-files out nil "txt") '("a.txt" "b.txt")))
        (should (equal (with-temp-buffer (insert-file-contents (expand-file-name "b.txt" out)) (buffer-string))
                       "second"))
        ;; nothing was forwarded
        (should (= 2 (length (arcanechat-call-sync "get_message_ids" fay self :false :false))))
        (should-not (get-buffer "*ac forward*"))))))

(ert-deftest arcanechat-e2e-forward-across-profiles ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (gus (arcanechat-create-profile arcanechat-e2e-relay "Gus"))
           (fay-self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (gus-self (arcanechat-call-sync "create_chat_by_contact_id" gus 1))
           (group (arcanechat-call-sync "create_group_chat" fay "plans" :false))
           (text-of (lambda (account chat)
                      (mapcar (lambda (m) (alist-get 'text (cdr m)))
                              (arcanechat-call-sync "get_messages" account
                                                   (vconcat (arcanechat-call-sync "get_message_ids" account chat
                                                                                 :false :false))))))
           (buf (progn (arcanechat-call-sync "misc_send_text_message" fay fay-self "pass it on")
                       (arcanechat-open-chat fay fay-self))))
      (arcanechat-e2e--wait "the message" (lambda () (arcanechat-e2e--has buf "pass it on")))
      (cl-flet ((forward-to (profile chat)
                  (let ((list (with-current-buffer buf (arcanechat-e2e--goto buf "pass it on") (arcanechat-forward))))
                    (arcanechat-e2e--wait "the chats to forward to" (lambda () (arcanechat-e2e--in-list list profile chat)))
                    ;; no device chat to forward to
                    (with-current-buffer list
                      (should-not (string-match-p "Device messages" (buffer-string)))
                      (arcanechat-e2e--in-list list profile chat)
                      (arcanechat-forward-here)))))
        ;; to another profile
        (forward-to "Gus" "Saved messages")
        (arcanechat-e2e--wait "the message at Gus" (lambda () (member "pass it on" (funcall text-of gus gus-self))))
        ;; and to a group of the same profile
        (forward-to "Fay" "plans  ")
        (arcanechat-e2e--wait "the message in the group" (lambda () (member "pass it on" (funcall text-of fay group))))
        (should (eq (window-buffer) (arcanechat--chat-buffer fay group)))
        (arcanechat-e2e--wait "the forwarded mark" (lambda () (arcanechat-e2e--has (window-buffer) "Forwarded\n  pass it on")))))))

(ert-deftest arcanechat-e2e-delete-several-messages ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (ids (mapcar (lambda (text) (arcanechat-call-sync "misc_send_text_message" fay self text))
                        '("keep this" "drop one" "drop two")))
           (buf (arcanechat-open-chat fay self)))
      (arcanechat-e2e--wait "the messages" (lambda () (arcanechat-e2e--has buf "drop two")))
      (with-current-buffer buf
        (arcanechat-e2e--goto buf "drop one")
        (arcanechat-mark-message nil)
        (arcanechat-e2e--goto buf "drop two")
        (arcanechat-mark-message nil)
        (cl-letf (((symbol-function 'yes-or-no-p) #'always))
          (arcanechat-delete nil))
        (let ((left (arcanechat-call-sync "get_message_ids" fay self :false :false)))
          (should (memql (car ids) left))
          (should-not (memql (nth 1 ids) left))
          (should-not (memql (nth 2 ids) left)))
        (should (arcanechat-e2e--has buf "keep this"))
        (should-not (arcanechat-e2e--has buf "drop"))))))

(ert-deftest arcanechat-e2e-search-messages-in-a-chat ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (ids (mapcar (lambda (text) (arcanechat-call-sync "misc_send_text_message" fay self text))
                        '("buy milk" "call the bank" "more milk please")))
           (buf (arcanechat-open-chat fay self)))
      (arcanechat-e2e--wait "the messages" (lambda () (arcanechat-e2e--has buf "more milk")))
      (let ((found (with-current-buffer buf (arcanechat-search-messages "milk"))))
        (with-current-buffer found
          (should (string-match-p "buy milk.*\n.*more milk please" (buffer-string)))
          (should-not (string-match-p "bank" (buffer-string)))
          (goto-char (point-min))
          (search-forward "more milk")
          (arcanechat-pinned-goto))
        (should (eq (window-buffer) buf))
        (with-current-buffer buf
          (should (eql (get-text-property (point) 'arcanechat-msg) (nth 2 ids))))))))

(ert-deftest arcanechat-e2e-search-messages-everywhere ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (gus (arcanechat-create-profile arcanechat-e2e-relay "Gus"))
           (fay-self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (group (arcanechat-call-sync "create_group_chat" gus "Kitchen" :false))
           (_ (arcanechat-call-sync "misc_send_text_message" fay fay-self "buy oat milk"))
           (wanted (arcanechat-call-sync "misc_send_text_message" gus group "milk is in the fridge")))
      (arcanechat-call-sync "misc_send_text_message" gus group "nothing here")
      (let ((found (arcanechat-list-search-messages "milk")))
        (with-current-buffer found
          (should (string-match-p "Fay\n.*\n.*buy oat milk" (buffer-string)))
          (should (string-match-p "Gus\nKitchen\n.*milk is in the fridge" (buffer-string)))
          (should-not (string-match-p "nothing here" (buffer-string)))
          (goto-char (point-min))
          (search-forward "in the fridge")
          (arcanechat-found-goto))
        (should (eq (window-buffer) (arcanechat--chat-buffer gus group)))
        (with-current-buffer (window-buffer)
          (should (eql (get-text-property (point) 'arcanechat-msg) wanted))))
      ;; only Gus's
      (with-current-buffer (arcanechat-list-search-messages "milk" gus)
        (should (string-match-p "\\`Kitchen\n.*milk is in the fridge" (buffer-string)))
        (should-not (string-match-p "oat milk" (buffer-string)))
        (kill-buffer)))))

(ert-deftest arcanechat-e2e-share-a-message-across-profiles ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (gus (arcanechat-create-profile arcanechat-e2e-relay "Gus"))
           (fay-self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (gus-self (arcanechat-call-sync "create_chat_by_contact_id" gus 1))
           (file (expand-file-name "notes.txt" dir))
           (msgs-of (lambda (account chat)
                      (mapcar #'cdr (arcanechat-call-sync
                                     "get_messages" account
                                     (vconcat (arcanechat-call-sync "get_message_ids" account chat :false :false))))))
           buf)
      (with-temp-file file (insert "shopping list"))
      (arcanechat-call-sync "send_msg" fay fay-self `((text . "the notes") (file . ,file) (filename . "notes.txt")))
      (setq buf (arcanechat-open-chat fay fay-self))
      (arcanechat-e2e--wait "the message" (lambda () (arcanechat-e2e--has buf "the notes")))
      (let ((before (length (funcall msgs-of gus gus-self)))
            (list (with-current-buffer buf (arcanechat-e2e--goto buf "the notes") (arcanechat-share))))
        (arcanechat-e2e--wait "the chats" (lambda () (arcanechat-e2e--in-list list "Gus" "Saved messages")))
        (with-current-buffer list (arcanechat-forward-here))
        ;; in Gus's draft, not sent
        (with-current-buffer (window-buffer)
          (should (eq (current-buffer) (arcanechat--chat-buffer gus gus-self)))
          (should (equal (buffer-substring-no-properties arcanechat--input-marker (point-max)) "the notes"))
          (should (equal (cdr arcanechat--attachment) "notes.txt"))
          (should (= (length (funcall msgs-of gus gus-self)) before))
          ;; RET sends text and file from Gus
          (arcanechat-return))
        (arcanechat-e2e--wait "the shared message at Gus"
                             (lambda () (seq-find (lambda (m) (and (equal (alist-get 'text m) "the notes")
                                                                   (equal (alist-get 'fileName m) "notes.txt")))
                                                  (funcall msgs-of gus gus-self))))))))

(ert-deftest arcanechat-e2e-share-a-contact ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (pcase-let ((`(,alice ,bob ,alice-chat ,bob-chat) (arcanechat-e2e--pair)))
      (let ((buf (arcanechat-open-chat alice alice-chat)))
        ;; Alice shares her own contact with Bob
        (with-current-buffer (with-current-buffer buf (arcanechat-attach-contact))
          (goto-char (point-min))
          (while (not (eql (tabulated-list-get-id) 1)) (forward-line 1))
          (arcanechat-contact-pick))
        (with-current-buffer buf
          (should (string-match-p "contact to send: .*Alice"
                                  (buffer-substring-no-properties (point-min) arcanechat--input-marker)))
          (arcanechat-send-input))
        (let ((bob-buf (arcanechat--chat-buffer bob bob-chat t)))
          (arcanechat-e2e--wait "the contact at Bob" (lambda () (arcanechat-e2e--has bob-buf "Alice \\[Start Chat\\]")))
          (let ((msg (arcanechat--fetch bob (with-current-buffer bob-buf
                                             (get-text-property (arcanechat-e2e--goto bob-buf "\\[Start Chat\\]")
                                                                'arcanechat-msg)))))
            (should (equal (alist-get 'viewType msg) "Vcard"))
            (should (string-match-p "Alice" (alist-get 'displayName (alist-get 'vcardContact msg))))))))))

(ert-deftest arcanechat-e2e-read-count-in-a-group ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (pcase-let* ((`(,alice ,bob ,alice-chat ,_) (arcanechat-e2e--pair))
                 (group (arcanechat-call-sync "create_group_chat" alice "Readers" :false)))
      (arcanechat-call-sync "add_contact_to_chat" alice group
                           (car (arcanechat-call-sync "get_chat_contacts" alice alice-chat)))
      (let ((alice-buf (arcanechat-open-chat alice group)))
        (with-current-buffer alice-buf
          (goto-char (point-max))
          (insert "count me")
          (arcanechat-send-input))
        ;; Bob opens the group and so reads it
        (let ((bob-group (arcanechat-e2e--wait "the group at Bob" (lambda () (arcanechat-e2e--chat-named bob "Readers")))))
          (arcanechat-e2e--wait "the message at Bob"
                               (lambda () (arcanechat-e2e--has (arcanechat-open-chat bob bob-group) "count me"))))
        (arcanechat-e2e--wait "one reader at Alice" (lambda () (arcanechat-e2e--has alice-buf "count me ✓✓ 1$")) 60)
        ;; what core knows of it
        (with-current-buffer alice-buf
          (arcanechat-e2e--goto alice-buf "count me")
          (with-current-buffer (arcanechat-message-info)
            (should (string-match-p "^Sent: " (buffer-string)))
            (should (string-match-p "^Message-ID: " (buffer-string)))
            (kill-buffer)))
        ;; and who it is, with when
        (with-current-buffer alice-buf
          (arcanechat-e2e--goto alice-buf "count me")
          (with-current-buffer (arcanechat-read-receipts)
            (should (string-match-p "Bob +[0-9]\\{4\\}-[0-9-]+ [0-9:]+" (buffer-string)))
            (kill-buffer)))))))

(ert-deftest arcanechat-e2e-drop-a-file-into-a-chat ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (file (make-temp-file "dropped" nil ".txt" "dropped notes"))
           (other (make-temp-file "other" nil ".txt" "other notes"))
           (buf (arcanechat-open-chat fay self)))
      (cl-flet ((sent (f) (seq-some (lambda (id) (equal (alist-get 'fileName (arcanechat-call-sync "get_message" fay id))
                                                        (file-name-nondirectory f)))
                                    (arcanechat-call-sync "get_message_ids" fay self :false :false))))
        (set-window-buffer (selected-window) buf)
        (with-current-buffer buf
          ;; one file waits in core's draft until RET sends it
          (dnd-handle-one-url (selected-window) 'copy (concat "file://" file))
          (arcanechat-e2e--wait "the file in the draft"
                               (lambda () (equal (alist-get 'fileName (arcanechat-call-sync "get_draft" fay self))
                                                 (file-name-nondirectory file))))
          (goto-char (point-max))
          (arcanechat-return)
          (arcanechat-e2e--wait "the file sent" (lambda () (sent file)))
          ;; two go at once, after asking
          (delete-file file)
          (setq file (make-temp-file "again" nil ".txt" "again"))
          (cl-letf (((symbol-function 'y-or-n-p) #'always))
            (dnd-handle-one-url (selected-window) 'copy (concat "file://" file))
            (dnd-handle-one-url (selected-window) 'copy (concat "file://" other))
            (arcanechat-e2e--wait "both files sent" (lambda () (and (sent file) (sent other)))))
          (should-not (arcanechat-call-sync "get_draft" fay self))))
      (delete-file file)
      (delete-file other))))

(ert-deftest arcanechat-e2e-attach-as-file-image-or-sticker ()
  "An image attached as an image is made smaller by core, as a file it goes
as it is."
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (dir (make-temp-file "arcanechat-attach-" t))
           (png (expand-file-name "big.png" dir))
           (buf (arcanechat-open-chat fay self)))
      ;; noise, 1200 pixels square, too big for core to send as it is
      (call-process "python3" nil nil nil "-c"
                    (concat
                            "import os, sys, zlib, struct\n"
                            "w = h = 1200\n"
                            "rows = b''.join(bytes([0]) + os.urandom(3 * w) for y in range(h))\n"
                            "def chunk(t, d): return struct.pack('>I', len(d)) + t + d + struct.pack('>I', zlib.crc32(t + d))\n"
                            "png = (bytes([137, 80, 78, 71, 13, 10, 26, 10]) + chunk(b'IHDR', struct.pack('>IIBBBBB', w, h, 8, 2, 0, 0, 0))\n"
                            "       + chunk(b'IDAT', zlib.compress(rows, 9)) + chunk(b'IEND', b''))\n"
                            "open(sys.argv[1], 'wb').write(png)\n")
                    png)
      (unwind-protect
          (with-current-buffer buf
            (dolist (kind '("Image" "Sticker" "File"))
              (arcanechat-attach png kind)
              ;; core's draft keeps it so, and so it is sent
              (should (equal (alist-get 'viewType (arcanechat-call-sync "get_draft" fay self)) kind))
              (goto-char (point-max))
              (arcanechat-return)
              (let ((msg (arcanechat-call-sync "get_message" fay (car (last (arcanechat-call-sync
                                                                             "get_message_ids" fay self :false :false))))))
                ;; core shows an image sent as a file as an image too, but as it was
                (unless (equal kind "File") (should (equal (alist-get 'viewType msg) kind)))
                (pcase kind
                  ("Image" (should (< (alist-get 'fileBytes msg) (file-attribute-size (file-attributes png)))))
                  ("File" (should (equal (alist-get 'fileBytes msg) (file-attribute-size (file-attributes png))))))))
            ;; what is no image, attached as one, core sends as a file
            (let ((notes (expand-file-name "notes.txt" dir)))
              (with-temp-file notes (insert "the notes"))
              (arcanechat-attach notes "Image")
              (goto-char (point-max))
              (arcanechat-return)
              (should (equal (alist-get 'viewType (arcanechat-call-sync
                                                   "get_message" fay (car (last (arcanechat-call-sync
                                                                                 "get_message_ids" fay self :false :false)))))
                             "File"))))
        (delete-directory dir t)))))

(ert-deftest arcanechat-e2e-an-app-in-a-chat ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (xdc (expand-file-name "test-app.xdc" (file-name-directory (locate-library "arcanechat-e2e"))))
           (app (arcanechat-call-sync "send_msg" fay self `((file . ,xdc) (filename . "test-app.xdc")
                                                          (viewtype . "Webxdc"))))
           (buf (arcanechat-open-chat fay self)))
      ;; its name from the manifest, and App until it says more
      (arcanechat-e2e--wait "the app" (lambda () (arcanechat-e2e--has buf "\n  Test App\n  App\\b")))
      ;; its icon comes as base64 without padding
      (should (string-prefix-p "\x89PNG" (arcanechat--base64-bytes
                                          (arcanechat-call-sync "get_webxdc_blob" fay app "icon.png"))))
      (arcanechat-call-sync "send_webxdc_status_update" fay app "{\"payload\":1,\"summary\":\"2 votes\"}" :null)
      (arcanechat-e2e--wait "its summary" (lambda () (arcanechat-e2e--has buf "\n  Test App\n  2 votes")))
      ;; a document name goes first, in the chat and in the media list
      (arcanechat-call-sync "send_webxdc_status_update" fay app "{\"payload\":2,\"document\":\"Shopping\"}" :null)
      (arcanechat-e2e--wait "its document" (lambda () (arcanechat-e2e--has buf "\n  Shopping - Test App\n")))
      (should (equal (car (arcanechat--app-info fay app)) "Shopping - Test App")))))

(ert-deftest arcanechat-e2e-show-the-full-message ()
  "A text too long for a message arrives cut, with the whole of it as HTML,
which shows in a window without scripts; the window needs
ARCANECHAT_TEST_PYTHON, a Python with PySide6."
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (pcase-let* ((`(,alice ,bob ,alice-chat ,bob-chat) (arcanechat-e2e--pair))
                 (long (concat (mapconcat (lambda (i) (format "line %d of the long letter" i))
                                          (number-sequence 1 600) "\n")
                               "\nTHE END"))
                 (buf (arcanechat-open-chat alice alice-chat))
                 (logged (lambda (text) (with-current-buffer (get-buffer-create "*arcanechat-log*")
                                          (save-excursion (goto-char (point-min)) (search-forward text nil t))))))
      (arcanechat-call-sync "misc_send_text_message" bob bob-chat long)
      (arcanechat-e2e--wait "the button" (lambda () (arcanechat-e2e--has buf "\\[Show Full Message\\]")) 60)
      (should-not (arcanechat-e2e--has buf "THE END"))
      (with-current-buffer buf
        (arcanechat-e2e--goto buf "line 1 of the long letter")
        (if (member (getenv "ARCANECHAT_TEST_PYTHON") '(nil ""))
            (should (string-search "THE END" (arcanechat-call-sync "get_message_html" alice
                                                                  (arcanechat--msg-at-point))))
          (let ((arcanechat-python (list (getenv "ARCANECHAT_TEST_PYTHON")))
                (process-environment (append '("QT_QPA_PLATFORM=offscreen" "DBUS_SESSION_BUS_ADDRESS=")
                                             process-environment)))
            (let ((proc (arcanechat-show-full-message)))
              (unwind-protect
                  (arcanechat-e2e--wait "the page" (lambda () (funcall logged "html: {\"op\": \"loaded\", \"ok\": true}")) 120)
                (when (process-live-p proc) (delete-process proc))))))))))

(ert-deftest arcanechat-e2e-load-a-changed-file-while-running ()
  "M-x load-file on a changed arcanechat.el, as in the README, brings it into
the running Emacs with the files next to it: the connection stays, an open
chat keeps sending, and revert-buffer draws it with the new code."
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (buf (arcanechat-open-chat fay self))
           (home arcanechat--dir)
           (copy (file-name-as-directory (make-temp-file "arcanechat-copy-" t))))
      (unwind-protect
          (progn
            (dolist (name '("arcanechat.el" "arcanechat-rpc.el" "arcanechat-chat.el" "arcanechat-chatlist.el" "arcanechat-contacts.el" "arcanechat-qt.el" "arcanechat-apps.el" "arcanechat-media.el" "arcanechat-webview.py" "arcanechat-qt.py" "arcanechat-call.html" "maps.xdc"))
              (copy-file (expand-file-name name home) (expand-file-name name copy)))
            (with-temp-buffer
              (insert-file-contents (expand-file-name "arcanechat.el" copy))
              (goto-char (point-max))
              (search-backward "(provide 'arcanechat)")
              (insert "(defun arcanechat--tried () 'tried)\n")
              (write-region nil nil (expand-file-name "arcanechat.el" copy)))
            (load-file (expand-file-name "arcanechat.el" copy))
            (should (eq (arcanechat--tried) 'tried))
            (should (equal arcanechat--dir copy))
            (with-current-buffer buf
              (goto-char (point-max))
              (insert "after the reload")
              (arcanechat-send-input)
              (revert-buffer nil t)
              (should (string-search "after the reload" (buffer-string))))
            (arcanechat-e2e--wait "the message sent"
                                 (lambda () (equal (alist-get 'text (arcanechat-call-sync
                                                                    "get_message" fay
                                                                    (car (last (arcanechat-call-sync "get_message_ids" fay self :false :false)))))
                                                   "after the reload"))))
        ;; back to the code of the tests, from its source
        (load (expand-file-name "arcanechat.el" home) nil t t)
        (fmakunbound 'arcanechat--tried)
        (delete-directory copy t)))))

(ert-deftest arcanechat-e2e-copy-an-image ()
  "An image message copied, in the chat or in its list of images, goes to the
X11 clipboard as an image; it needs a DISPLAY without Wayland, and xclip."
  (skip-unless (and (getenv "DISPLAY") (not (getenv "WAYLAND_DISPLAY")) (executable-find "xclip")))
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (dir (make-temp-file "arcanechat-copy-" t))
           (png (expand-file-name "icon.png" dir))
           (buf (arcanechat-open-chat fay self))
           (bytes (lambda (&rest command)
                    (with-temp-buffer
                      (set-buffer-multibyte nil)
                      (let ((coding-system-for-read 'no-conversion))
                        (if command (apply #'call-process (car command) nil t nil (cdr command))
                          (insert-file-contents-literally
                           (alist-get 'file (arcanechat-call-sync
                                             "get_message" fay
                                             (car (last (arcanechat-call-sync "get_message_ids" fay self :false :false))))))))
                      (buffer-string))))
           (clipped (lambda () (equal (funcall bytes "xclip" "-selection" "clipboard" "-t" "image/png" "-o")
                                      (funcall bytes)))))
      (call-process "unzip" nil nil nil "-o" "-d" dir
                    (expand-file-name "test-app.xdc" (file-name-directory (locate-library "arcanechat-e2e")))
                    "icon.png")
      (unwind-protect
          (progn
            (arcanechat-call-sync "send_msg" fay self `((file . ,png) (filename . "icon.png") (viewtype . "Image")))
            (arcanechat-e2e--wait "the image" (lambda () (arcanechat-e2e--has buf "me:")))
            (with-current-buffer buf
              (arcanechat-e2e--goto buf "me:")
              (arcanechat-copy-image))
            (arcanechat-e2e--wait "the image on the clipboard" clipped)
            ;; again from the list of the chat's images, with w
            (with-temp-buffer
              (insert "text")
              (call-process-region (point-min) (point-max) "xclip" nil 0 nil "-selection" "clipboard"))
            (arcanechat-e2e--wait "the clipboard emptied" (lambda () (not (funcall clipped))))
            (let ((media (cl-letf (((symbol-function 'read-multiple-choice) (lambda (&rest _) '(?i "images"))))
                           (with-current-buffer buf (arcanechat-media)))))
              (with-current-buffer media
                (goto-char (or (text-property-not-all (point-min) (point-max) 'arcanechat-file nil) (point-min)))
                (arcanechat-media-copy-image)
                (kill-buffer)))
            (arcanechat-e2e--wait "the image on the clipboard again" clipped))
        (delete-directory dir t)))))

(ert-deftest arcanechat-e2e-take-a-photo ()
  "The camera window, with a made up picture for the camera, attaches the
photo, which goes as an image.  It needs ARCANECHAT_TEST_PYTHON."
  (skip-unless (not (member (getenv "ARCANECHAT_TEST_PYTHON") '(nil ""))))
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((arcanechat-python (list (getenv "ARCANECHAT_TEST_PYTHON")))
           (process-environment (append '("QT_QPA_PLATFORM=offscreen" "DBUS_SESSION_BUS_ADDRESS=")
                                        process-environment))
           (fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (buf (arcanechat-open-chat fay self)))
      (with-current-buffer buf
        (arcanechat-take-photo t)
        (arcanechat-e2e--wait "the photo above the prompt" (lambda () (buffer-local-value 'arcanechat--attachment buf)) 60)
        (should (string-match-p "to send: \\[image photo_" (buffer-string)))
        (goto-char (point-max))
        (arcanechat-return)
        (let ((msg (arcanechat-call-sync "get_message" fay (car (last (arcanechat-call-sync
                                                                        "get_message_ids" fay self :false :false))))))
          (should (equal (alist-get 'viewType msg) "Image"))
          (should (eql (alist-get 'dimensionsWidth msg) 640)))))))

(ert-deftest arcanechat-e2e-run-an-app ()
  "The test app runs in Qt WebEngine without a display, uses the API, and finds
the internet closed.  It needs ARCANECHAT_TEST_PYTHON, a Python with PySide6."
  (skip-unless (not (member (getenv "ARCANECHAT_TEST_PYTHON") '(nil ""))))
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((arcanechat-python (list (getenv "ARCANECHAT_TEST_PYTHON")))
           (process-environment (append '("QT_QPA_PLATFORM=offscreen" "DBUS_SESSION_BUS_ADDRESS=")
                                        process-environment))
           (fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (xdc (expand-file-name "test-app.xdc" (file-name-directory (locate-library "arcanechat-e2e"))))
           (app (arcanechat-call-sync "send_msg" fay self `((file . ,xdc) (filename . "test-app.xdc")
                                                          (viewtype . "Webxdc"))))
           (buf (arcanechat-open-chat fay self))
           (logged (lambda (text) (with-current-buffer (get-buffer-create "*arcanechat-log*")
                                    (save-excursion (goto-char (point-min)) (search-forward text nil t))))))
      (arcanechat-e2e--wait "the app" (lambda () (arcanechat-e2e--has buf "Test App")))
      (with-current-buffer buf
        (arcanechat-e2e--goto buf "Test App")
        (arcanechat-return))
      (unwind-protect
          (progn
            ;; it sees the API, sends an update, which reaches core and comes back
            (arcanechat-e2e--wait "the API in the app" (lambda () (funcall logged "api object Fay")) 120)
            ;; a window of its own in the task bar, with the app's icon
            (should (funcall logged "window arcanechat-test-app with its icon"))
            (arcanechat-e2e--wait "the update in core"
                                 (lambda () (string-match-p "clicks" (arcanechat-call-sync "get_webxdc_status_updates"
                                                                                          fay app 0))))
            (arcanechat-e2e--wait "the update back in the app" (lambda () (funcall logged "update {\"clicks\":1}")))
            (arcanechat-e2e--wait "its summary in the chat" (lambda () (arcanechat-e2e--has buf "Test App 1 click\\|1 click")))
            ;; and nothing gets out
            (arcanechat-e2e--wait "the network tries" (lambda () (funcall logged "rtc candidates")) 30)
            (should (funcall logged "net blocked"))
            (should (funcall logged "img blocked"))
            (should (funcall logged "rtc candidates 0"))
            (dolist (where '("page" "iframe" "window[n]" "innerHTML" "insertAdjacentHTML" "open"))
              (should (funcall logged (concat "rtc none in " where)))))
        (let ((proc (gethash (cons fay app) arcanechat--apps)))
          (when (process-live-p proc) (delete-process proc)))))))

(defconst arcanechat-e2e--modern-app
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

(defconst arcanechat-e2e--realtime-app
  '(("manifest.toml" . "name = \"Realtime\"\n")
    ("index.html" . "<!doctype html><script src=\"webxdc.js\"></script><script>
const rt = window.webxdc.joinRealtimeChannel();
setTimeout(() => {
  for (const n of [10, 60000, 127000]) { rt.send(new Uint8Array(n).fill(65)); console.log('realtime sent ' + n); }
}, 500);
</script>"))
  "An app that sends realtime data, as File Sync does, up to the 128 KB core takes.")

(defun arcanechat-e2e--modern-xdc (dir &optional files)
  "Write the modern app, or one of FILES, into DIR, with a WebAssembly module
that adds; its path."
  (let ((file (expand-file-name "modern.xdc" dir))
        (script (concat "import sys, zipfile\n"
                        "z = zipfile.ZipFile(sys.argv[1], 'w')\n"
                        "for name, text in zip(sys.argv[2::2], sys.argv[3::2]): z.writestr(name, text)\n"
                        ;; (module (func (export \"add\") (param i32 i32) (result i32) ...))
                        "z.writestr('add.wasm', bytes.fromhex('0061736d0100000001070160027f7f017f'"
                        " '030201000707010361646400000a09010700200020016a0b'))\n")))
    (apply #'call-process (getenv "ARCANECHAT_TEST_PYTHON") nil nil nil "-c" script file
           (apply #'append (mapcar (lambda (f) (list (car f) (cdr f))) (or files arcanechat-e2e--modern-app))))
    file))

(defmacro arcanechat-e2e--headless-windows (&rest body)
  "Run BODY with app and call windows offscreen, a fake camera and microphone,
and no way to the desktop's sound or D-Bus."
  (declare (indent 0))
  `(let* ((xdg (make-temp-file "arcanechat-xdg" t))
          (arcanechat-python (list (getenv "ARCANECHAT_TEST_PYTHON")))
          (process-environment
           (append (list "QT_QPA_PLATFORM=offscreen" "DBUS_SESSION_BUS_ADDRESS=" "PULSE_SERVER=unix:/nonexistent"
                         (concat "XDG_RUNTIME_DIR=" xdg)
                         (concat "QTWEBENGINE_CHROMIUM_FLAGS=--use-fake-device-for-media-stream"
                                 " --use-fake-ui-for-media-stream --mute-audio --disable-gpu"))
                   process-environment)))
     (set-file-modes xdg #o700)
     (unwind-protect (progn ,@body)
       (dolist (proc (append arcanechat--calls (hash-table-values arcanechat--apps)))
         (when (process-live-p proc) (delete-process proc)))
       (delete-directory xdg t))))

(ert-deftest arcanechat-e2e-a-call ()
  "Alice calls Bob through the calls app in windows without a display;
it needs ARCANECHAT_TEST_PYTHON, a Python with PySide6."
  (skip-unless (not (member (getenv "ARCANECHAT_TEST_PYTHON") '(nil ""))))
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (arcanechat-e2e--headless-windows
      (pcase-let ((`(,alice ,bob ,alice-chat ,bob-chat) (arcanechat-e2e--pair)))
        (let ((logged (lambda (text) (with-current-buffer (get-buffer-create "*arcanechat-log*")
                                       (save-excursion (goto-char (point-min)) (search-forward text nil t)))))
              (outgoing (progn
                          ;; Bob was muted and is not anymore, as M leaves it
                          (arcanechat-call-sync "set_config" bob "is_muted" "1")
                          (arcanechat-call-sync "set_config" bob "is_muted" "0")
                          (with-current-buffer (arcanechat-open-chat alice alice-chat) (arcanechat-start-call t))))
              incoming call)
          ;; the app makes its offer, which core sends to Bob
          (arcanechat-e2e--wait "the offer" (lambda () (setq call (process-get outgoing 'msg))) 120)
          ;; Bob's Emacs opens the window to answer
          (arcanechat-e2e--wait "the window at Bob"
                               (lambda () (setq incoming (seq-find (lambda (p) (eql (process-get p 'account) bob))
                                                                   arcanechat--calls)))
                               60)
          (should (process-get incoming 'msg))
          (arcanechat-e2e--wait "the incoming call screen" (lambda () (funcall logged "Incoming call (with user prompt)")) 60)
          ;; it rings, with the tone, and stops once answered
          (arcanechat-e2e--wait "the ringing" (lambda () (funcall logged "ringing: tone")) 30)
          ;; Bob answers, as the button does, and the two connect
          (arcanechat--call-send incoming `((op . "hash")
                                           (hash . ,(concat "#acceptCall="
                                                            (arcanechat--call-payload
                                                             (alist-get 'sdpOffer (arcanechat-call-sync "call_info" bob (process-get incoming 'msg))))))))
          (arcanechat-e2e--wait "the answer at Alice" (lambda () (funcall logged "Outgoing call was accepted with answer")) 60)
          (should (funcall logged "ringing stopped"))
          (should (equal (alist-get 'kind (alist-get 'state (arcanechat-call-sync "call_info" alice call))) "Active"))
          (arcanechat-e2e--wait "the two connected" (lambda () (funcall logged "Selected candidate pair")) 60)
          ;; Bob hangs up: both windows close
          (arcanechat-call-sync "end_call" bob (process-get incoming 'msg))
          (arcanechat-e2e--wait "Alice's window closed" (lambda () (not (process-live-p outgoing))) 60)
          (arcanechat-e2e--wait "Bob's window closed" (lambda () (not (process-live-p incoming))) 60)
          ;; a call keeps nothing on disk
          (should-not (file-exists-p (expand-file-name "calls" arcanechat-config-dir)))
          (ignore bob-chat))))))

(ert-deftest arcanechat-e2e-clone-a-group ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (pcase-let* ((`(,alice ,_bob ,alice-chat ,_) (arcanechat-e2e--pair))
                 (bob-contact (car (arcanechat-call-sync "get_chat_contacts" alice alice-chat)))
                 (group (arcanechat-call-sync "create_group_chat" alice "Hikers" :false))
                 (image (expand-file-name "hikers.png" dir)))
      (with-temp-file image
        (set-buffer-multibyte nil)
        (insert (base64-decode-string "iVBORw0KGgoAAAANSUhEUgAAAAgAAAAICAIAAABLbSncAAAAEUlEQVR4nGM4YWODFTEMLQkAZZlQAVIPr1MAAAAASUVORK5CYII=")))
      (arcanechat-call-sync "add_contact_to_chat" alice group bob-contact)
      (arcanechat-call-sync "set_chat_description" alice group "up the hills on sundays")
      (arcanechat-call-sync "set_chat_profile_image" alice group image)
      (let ((clone (cl-letf (((symbol-function 'y-or-n-p) #'always))
                     (with-current-buffer (arcanechat-open-chat alice group) (arcanechat-clone-chat)))))
        (should-not (eql clone group))
        (let ((full (arcanechat-call-sync "get_full_chat_by_id" alice clone)))
          (should (equal (alist-get 'name full) "Hikers"))
          (should (equal (alist-get 'chatType full) "Group"))
          (should (alist-get 'profileImage full))
          (should (equal (sort (copy-sequence (alist-get 'contactIds full)) #'<) (sort (list 1 bob-contact) #'<))))
        (should (equal (arcanechat-call-sync "get_chat_description" alice clone) "up the hills on sundays"))
        (should (eq (window-buffer) (arcanechat--chat-buffer alice clone)))))))

(ert-deftest arcanechat-e2e-media-of-a-chat ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (image (expand-file-name "sea.png" dir))
           (notes (expand-file-name "notes.txt" dir))
           buf)
      (with-temp-file image
        (set-buffer-multibyte nil)
        (insert (base64-decode-string "iVBORw0KGgoAAAANSUhEUgAAAAgAAAAICAIAAABLbSncAAAAEUlEQVR4nGM4YWODFTEMLQkAZZlQAVIPr1MAAAAASUVORK5CYII=")))
      (with-temp-file notes (insert "milk, bread"))
      (arcanechat-call-sync "send_msg" fay self `((file . ,image) (filename . "sea.png") (viewtype . "Image")))
      (let ((file-msg (arcanechat-call-sync "send_msg" fay self `((file . ,notes) (filename . "notes.txt")))))
        (setq buf (arcanechat-open-chat fay self))
        (with-current-buffer buf
          (with-current-buffer (arcanechat-media '(?f "files" "File"))
            ;; under when it was sent, its name, size and time, and point on it
            (should (string-match-p "\\`Today\nnotes.txt +11  [0-9][0-9]:[0-9][0-9]\n\\'" (buffer-string)))
            (arcanechat-media-goto-message))
          (should (eq (window-buffer) buf))
          (should (eql (get-text-property (point) 'arcanechat-msg) file-msg))
          ;; the files of all of Fay's chats, from the chat list, the newest first
          (arcanechat-call-sync "send_msg" fay (arcanechat-call-sync "create_group_chat" fay "Later" :false)
                               `((file . ,notes) (filename . "later.txt")))
          (with-current-buffer (arcanechat--media fay nil "Fay" '(?f "files" "File"))
            (should (equal (buffer-name) "*ac files: Fay*"))
            (should (string-match-p "\\`Today\nlater.txt +11  .*\nnotes.txt +11  .*\n\\'" (buffer-string)))
            ;; both in the region go to a directory at once
            (transient-mark-mode 1)
            (goto-char (point-min))
            (set-mark (point))
            (goto-char (point-max))
            (arcanechat-save-attachment (expand-file-name "saved" dir))
            (should (equal (directory-files (expand-file-name "saved" dir) nil "txt") '("later.txt" "notes.txt")))
            ;; the one at point is deleted, in core too
            (goto-char (point-min))
            (arcanechat-media-next)
            (let ((later (get-text-property (point) 'arcanechat-msg)))
              (cl-letf (((symbol-function 'yes-or-no-p) #'always))
                (arcanechat-media-delete nil))
              (should (string-match-p "\\`Today\nnotes.txt" (buffer-string)))
              (should-not (memql later (arcanechat-call-sync "get_chat_media" fay :null "File" :null :null)))))
          ;; in a terminal the images are a list too
          (let ((sticker (let ((copy (expand-file-name "cat.png" dir)))
                           (copy-file image copy)
                           (arcanechat-call-sync "send_sticker" fay self copy)))
                (ids (lambda () (arcanechat--msgs-in (point-min) (point-max)))))
            (with-current-buffer (arcanechat-media (assq ?i arcanechat--media-kinds))
              ;; core names a sent image by its time
              (should (string-match-p "\\`Today\nimage_.*\\.png" (buffer-string)))
              (should-not (string-match-p "notes.txt" (buffer-string)))
              ;; stickers have a list of their own
              (should-not (memql sticker (funcall ids))))
            (with-current-buffer (arcanechat-media (assq ?s arcanechat--media-kinds))
              (should (equal (funcall ids) (list sticker))))))))))

(ert-deftest arcanechat-e2e-image-thumbnails ()
  "The thumbnail of a sent photo is made by the helper, kept, and shown; it
needs ARCANECHAT_TEST_PYTHON."
  (skip-unless (not (member (getenv "ARCANECHAT_TEST_PYTHON") '(nil ""))))
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((arcanechat-python (list (getenv "ARCANECHAT_TEST_PYTHON")))
           (fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (photo (expand-file-name "photo.jpg" dir)))
      ;; a photo of 1600 by 1200 pixels
      (call-process (getenv "ARCANECHAT_TEST_PYTHON") nil nil nil "-c"
                    (concat "import sys\nfrom PySide6.QtGui import QImage, QColor\n"
                            "i = QImage(1600, 1200, QImage.Format.Format_RGB32); i.fill(QColor('teal'))\n"
                            "i.save(sys.argv[1], 'JPG')")
                    photo)
      (let ((msg (arcanechat-call-sync "send_msg" fay self `((file . ,photo) (filename . "photo.jpg")
                                                            (viewtype . "Image")))))
        ;; drawn as in a graphical Emacs
        (cl-letf (((symbol-function 'display-images-p) #'always)
                  ((symbol-function 'image-type-available-p) #'always)
                  ((symbol-function 'create-image) (lambda (data &rest props) `(image :type svg :data ,data ,@props))))
          (with-current-buffer (arcanechat--media fay self "Fay" (assq ?i arcanechat--media-kinds))
            (let* ((file (alist-get 'file (arcanechat--fetch fay msg)))
                   (thumb (arcanechat--thumb-file file))
                   (shown (lambda () (plist-get (cdr (get-text-property (point) 'display)) :data))))
              (should (eql (get-text-property (point) 'arcanechat-msg) msg))
              (arcanechat-e2e--wait "the thumbnail" (lambda () (file-exists-p thumb)) 60)
              ;; next to core's accounts directory, not in it
              (should (string-prefix-p (expand-file-name "thumbnails/" dir) thumb))
              (should-not (file-exists-p (expand-file-name "thumbnails" (arcanechat--accounts-path))))
              (arcanechat-e2e--wait "the thumbnail shown"
                                   (lambda () (string-match-p (file-name-nondirectory thumb) (funcall shown))))
              ;; square, and small
              (should (< (file-attribute-size (file-attributes thumb)) 20000))
              ;; opened again, it is there at once
              (kill-buffer)
              (with-current-buffer (arcanechat--media fay self "Fay" (assq ?i arcanechat--media-kinds))
                (should (string-match-p (file-name-nondirectory thumb) (funcall shown)))
                (should-not (process-live-p arcanechat--media-thumbs))))))))))

(ert-deftest arcanechat-e2e-edit-a-profile ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (image (expand-file-name "fay.png" dir))
           (list (progn (arcanechat-create-profile arcanechat-e2e-relay "Gus") (arcanechat)))
           key answer)
      (with-temp-file image
        (set-buffer-multibyte nil)
        (insert (base64-decode-string "iVBORw0KGgoAAAANSUhEUgAAAAgAAAAICAIAAABLbSncAAAAEUlEQVR4nGM4YWODFTEMLQkAZZlQAVIPr1MAAAAASUVORK5CYII=")))
      (cl-letf (((symbol-function 'read-multiple-choice) (lambda (_p choices &rest _) (assq key choices)))
                ((symbol-function 'read-string) (lambda (&rest _) answer))
                ((symbol-function 'read-file-name) (lambda (&rest _) answer)))
        (with-current-buffer list
          (arcanechat-list-refresh)
          (arcanechat-e2e--wait "the list" (lambda () (string-match-p "^▾ .*Fay  " (buffer-string))))
          (cl-flet ((on-fay () (goto-char (point-min)) (re-search-forward "^▾ .*\\(Fay\\|Faye\\)  ")))
            (on-fay)
            (setq key ?n answer "Faye")
            (arcanechat-list-edit-profile)
            (should (equal (arcanechat-call-sync "get_config" fay "displayname") "Faye"))
            (arcanechat-e2e--wait "the new name" (lambda () (string-match-p "^▾ .*Faye  " (buffer-string))))
            (on-fay)
            (setq key ?s answer "out hiking")
            (arcanechat-list-edit-profile)
            (should (equal (arcanechat-call-sync "get_config" fay "selfstatus") "out hiking"))
            (on-fay)
            (setq key ?a answer image)
            (arcanechat-list-edit-profile)
            (should (arcanechat-call-sync "get_config" fay "selfavatar"))
            (should (alist-get 'profileImage (arcanechat-call-sync "get_account_info" fay)))
            ;; calls: core's default lets accepted contacts call; no is nobody
            (should (equal (arcanechat-call-sync "get_config" fay "who_can_call_me") "1"))
            (on-fay)
            (setq key ?k)
            (cl-letf (((symbol-function 'y-or-n-p) #'ignore)) (arcanechat-list-edit-profile))
            (should (equal (arcanechat-call-sync "get_config" fay "who_can_call_me") "2"))
            (on-fay)
            (cl-letf (((symbol-function 'y-or-n-p) #'always)) (arcanechat-list-edit-profile))
            (should (equal (arcanechat-call-sync "get_config" fay "who_can_call_me") "1"))))))))

(ert-deftest arcanechat-e2e-back-up-a-profile ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (backups (file-name-as-directory (expand-file-name "backups" dir)))
           (list (progn (arcanechat-create-profile arcanechat-e2e-relay "Gus") (arcanechat))))
      (make-directory backups)
      (arcanechat-call-sync "misc_send_text_message" fay (arcanechat-call-sync "create_chat_by_contact_id" fay 1)
                           "remember this")
      (cl-letf (((symbol-function 'read-directory-name) (lambda (&rest _) backups)))
        (with-current-buffer list
          (arcanechat-list-refresh)
          (arcanechat-e2e--wait "the list" (lambda () (string-match-p "^▾ .*Fay  " (buffer-string))))
          (goto-char (point-min))
          (re-search-forward "^▾ .*Fay  ")
          (arcanechat-list-backup)))
      (arcanechat-e2e--wait "the backup" (lambda () (not arcanechat--backup)) 120)
      (let ((file (car (directory-files backups t "\\.tar\\'"))))
        (should file)
        ;; it comes back as the same profile
        (let ((copy (arcanechat-call-sync "add_account")))
          (arcanechat-call-sync "import_backup" copy file :null)
          (should (equal (arcanechat-call-sync "get_config" copy "displayname") "Fay"))
          (should (seq-find (lambda (m) (equal (alist-get 'text (cdr m)) "remember this"))
                            (arcanechat-call-sync "get_messages" copy
                                                 (vconcat (arcanechat-call-sync "get_message_ids" copy
                                                                               (arcanechat-call-sync "create_chat_by_contact_id" copy 1)
                                                                               :false :false))))))))))

(ert-deftest arcanechat-e2e-proxies-of-a-profile ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (buf (arcanechat--proxies-buffer fay)))
      (with-current-buffer buf
        ;; two proxies that lead nowhere, added as links are: each is used then
        (arcanechat-proxies-add "socks5://127.0.0.1:9")
        (arcanechat-proxies-add "socks5://127.0.0.1:10")
        (should (equal (arcanechat--proxies fay) '("socks5://127.0.0.1:10" "socks5://127.0.0.1:9")))
        (should (equal (arcanechat-call-sync "get_config" fay "proxy_enabled") "1"))
        (should-error (arcanechat-proxies-add "no proxy at all") :type 'user-error)
        ;; RET on the other uses it, first in the list
        (goto-char (point-min))
        (search-forward "127.0.0.1:9")
        (arcanechat-proxies-use)
        (should (equal (car (arcanechat--proxies fay)) "socks5://127.0.0.1:9"))
        (should (equal (arcanechat-call-sync "get_config" fay "proxy_enabled") "1"))
        (should (string-match-p "^\\* +socks5 +127.0.0.1:9 +\\(Connected\\|Updating…\\|Connecting…\\|Not connected\\)"
                                (buffer-string)))
        ;; and again turns proxies off
        (goto-char (point-min))
        (arcanechat-proxies-use)
        (should (equal (arcanechat-call-sync "get_config" fay "proxy_enabled") "0"))
        (should-not (string-match-p "^\\*" (buffer-string)))
        (kill-buffer)))))

(ert-deftest arcanechat-e2e-record-a-voice-message ()
  "A voice message recorded, from a tone instead of a microphone, and sent;
it needs ARCANECHAT_TEST_PYTHON, a Python with PySide6."
  (skip-unless (not (member (getenv "ARCANECHAT_TEST_PYTHON") '(nil ""))))
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (arcanechat-e2e--headless-windows
      (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
             (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
             (buf (arcanechat-open-chat fay self))
             (voice (lambda ()
                      (seq-find (lambda (m) (equal (alist-get 'viewType (cdr m)) "Voice"))
                                (arcanechat-call-sync "get_messages" fay
                                                     (vconcat (arcanechat-call-sync "get_message_ids" fay self
                                                                                   :false :false)))))))
        (with-current-buffer buf (arcanechat-record-voice 2))
        (arcanechat-e2e--wait "the voice message" voice 120)
        (let ((msg (cdr (funcall voice))))
          (should (string-suffix-p ".m4a" (alist-get 'fileName msg)))
          (should (> (alist-get 'fileBytes msg) 1000)))
        ;; paused for one of the two seconds, it is one second long
        (let (said)
          (cl-letf (((symbol-function 'message)
                     (lambda (fmt &rest args) (when fmt (push (apply #'format fmt args) said)))))
            (with-current-buffer buf (arcanechat-record-voice 2 '(0.5 1.0)))
            (arcanechat-e2e--wait "the paused one" (lambda () (member "Sent the voice message, 1 seconds" said)) 120))
          (should (member "Recording paused; Resume goes on" said))
          (should (member "Recording again" said)))))))

(ert-deftest arcanechat-e2e-add-a-second-device ()
  "Fay's profile goes over the network to another profile of the same
server, which stands in for the second device."
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (buf (progn (arcanechat-call-sync "misc_send_text_message" fay
                                            (arcanechat-call-sync "create_chat_by_contact_id" fay 1) "take me along")
                       (arcanechat-add-second-device fay)))
           qr second)
      (arcanechat-e2e--wait "the QR code" (lambda () (setq qr (buffer-local-value 'arcanechat--second-device-qr buf))) 60)
      (should (arcanechat-e2e--has buf "Add as Second Device"))
      ;; q stops offering it, and it can be offered again
      (with-current-buffer buf (arcanechat-second-device-stop))
      (should-not arcanechat--backup)
      (accept-process-output nil 1)
      (setq buf (arcanechat-add-second-device fay) qr nil)
      (accept-process-output nil 1)
      ;; the answer for the stopped offer left this one alone
      (should arcanechat--backup)
      (should (buffer-live-p buf))
      (arcanechat-e2e--wait "the new QR code"
                           (lambda () (setq qr (buffer-local-value 'arcanechat--second-device-qr buf))) 60)
      ;; the second device scans it
      (let ((arcanechat-timeout 120))
        (setq second (arcanechat-add-as-second-device qr)))
      (should-not (eql second fay))
      (should (equal (arcanechat-call-sync "get_config" second "displayname") "Fay"))
      (should (equal (arcanechat-call-sync "get_config" second "configured_addr")
                     (arcanechat-call-sync "get_config" fay "configured_addr")))
      ;; and the first device stops offering it, its code gone
      (arcanechat-e2e--wait "the offer over" (lambda () (not arcanechat--backup)) 60)
      (should-not (buffer-live-p buf)))))

(defun arcanechat-e2e--text-in (account text)
  "The id of the message of ACCOUNT in its chat with Bob that says TEXT."
  (when-let* ((chat (arcanechat-e2e--chat-named account "Bob")))
    (seq-find (lambda (id) (equal (alist-get 'text (arcanechat--fetch account id)) text))
              (arcanechat-call-sync "get_message_ids" account chat :false :false))))

(ert-deftest arcanechat-e2e-reaction-in-open-chat-seen-everywhere ()
  "Bob's reaction to Fay's message, while her chat with him is on screen,
counts as seen on her second device too, which then drops its notification."
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (bob (arcanechat-create-profile arcanechat-e2e-relay "Bob"))
           (bob-chat (arcanechat-join bob (arcanechat-invite-link fay)))
           (chat (arcanechat-e2e--wait "the handshake" (lambda () (arcanechat-e2e--chat-named fay "Bob")) 120))
           (buf (arcanechat-add-second-device fay))
           qr second noticed copy)
      (arcanechat-e2e--wait "the QR code" (lambda () (setq qr (buffer-local-value 'arcanechat--second-device-qr buf))) 60)
      (let ((arcanechat-timeout 120))
        (setq second (arcanechat-add-as-second-device qr)))
      (arcanechat-e2e--wait "the offer over" (lambda () (not arcanechat--backup)) 60)
      (let* ((mine (arcanechat-call-sync "misc_send_text_message" fay chat "who brings the cake?"))
             (theirs (arcanechat-e2e--wait "the message at Bob"
                                          (lambda ()
                                            (seq-find (lambda (id) (equal (alist-get 'text (arcanechat--fetch bob id))
                                                                          "who brings the cake?"))
                                                      (arcanechat-call-sync "get_message_ids" bob bob-chat :false :false)))
                                          60))
             (record (lambda (account event)
                       (when (and (eql account second) (equal (alist-get 'kind event) "MsgsNoticed"))
                         (setq noticed t)))))
        (arcanechat-e2e--wait "the message at the second device"
                             (lambda () (setq copy (arcanechat-e2e--text-in second "who brings the cake?"))) 60)
        (cl-letf (((symbol-function 'arcanechat--focused-p) (lambda (b) (eq b (arcanechat--chat-buffer fay chat)))))
          (advice-add 'arcanechat--handle-event :before record)
          (unwind-protect
              (progn
                ;; opening the chat has Bob's messages seen everywhere first
                (arcanechat-open-chat fay chat)
                (arcanechat-e2e--wait "the chat noticed on the second device" (lambda () noticed) 60)
                (setq noticed nil)
                (arcanechat-call-sync "send_reaction" bob theirs ["🎂"])
                (arcanechat-e2e--wait "the reaction at Fay"
                                     (lambda () (alist-get 'reactions (arcanechat--fetch fay mine))) 60)
                (arcanechat-e2e--wait "the reaction at the second device"
                                     (lambda () (alist-get 'reactions (arcanechat--fetch second copy))) 60)
                (arcanechat-e2e--wait "the reaction noticed on the second device" (lambda () noticed) 30))
            (advice-remove 'arcanechat--handle-event record)))))))

(ert-deftest arcanechat-e2e-return-on-info-messages ()
  "RET on what an app said runs the app; on the note of a pin, goes to the
message pinned."
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (group (arcanechat-call-sync "create_group_chat" fay "Picnic" :false))
           (cake (arcanechat-call-sync "misc_send_text_message" fay group "who brings the cake?"))
           (xdc (expand-file-name "test-app.xdc" (file-name-directory (locate-library "arcanechat-e2e"))))
           (app (arcanechat-call-sync "send_msg" fay group `((file . ,xdc) (filename . "test-app.xdc")
                                                           (viewtype . "Webxdc"))))
           (buf (progn (arcanechat-call-sync "send_webxdc_status_update" fay app
                                            "{\"payload\":1,\"info\":\"Fay clicked\"}" "")
                       (arcanechat-call-sync "set_pinned_message_state" fay cake t)
                       (arcanechat-open-chat fay group)))
           opened)
      (arcanechat-e2e--wait "the info messages" (lambda () (and (arcanechat-e2e--has buf "Fay clicked")
                                                               (arcanechat-e2e--has buf "pinned"))))
      (cl-letf (((symbol-function 'arcanechat--open-app) (lambda (a m) (setq opened (list a m)))))
        (with-current-buffer buf
          (arcanechat-e2e--goto buf "Fay clicked")
          (should (equal (alist-get 'systemMessageType (arcanechat--fetch fay (arcanechat--msg-at-point)))
                         "WebxdcInfoMessage"))
          (arcanechat-return)
          (should (equal opened (list fay app)))
          (setq opened nil)
          (arcanechat-e2e--goto buf "pinned")
          (should (eql (alist-get 'parentId (arcanechat--fetch fay (arcanechat--msg-at-point))) cake))
          (arcanechat-return)
          (should-not opened)
          (should (eql (arcanechat--msg-at-point) cake)))))))

(ert-deftest arcanechat-e2e-invite-qr-codes ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (group (arcanechat-call-sync "create_group_chat" fay "Hikers" :false))
           (mine (arcanechat--invite-qr fay nil "Fay" "Scan this to chat with Fay:"))
           (theirs (arcanechat--invite-qr fay group "Hikers" "Scan this to join Hikers:")))
      ;; core's code and picture; the code is the invite link
      (dolist (buf (list mine theirs))
        (with-current-buffer buf
          (should (string-prefix-p "https://i.delta.chat/" arcanechat--qr-text))
          (should (derived-mode-p 'arcanechat-qr-mode))))
      (should-not (equal (buffer-local-value 'arcanechat--qr-text mine) (buffer-local-value 'arcanechat--qr-text theirs)))
      (kill-buffer mine) (kill-buffer theirs))))

(ert-deftest arcanechat-e2e-profile-info ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay")))
      (with-current-buffer (arcanechat-list)
        (cl-letf (((symbol-function 'arcanechat--list-profile-at-point) (lambda () fay)))
          (with-current-buffer (arcanechat-list-info)
            (should (string-match-p "^deltachat_core_version +v[0-9]" (buffer-string)))
            (should (string-match-p "^number_of_chats +[0-9]+$" (buffer-string)))
            ;; the storage report comes after, under an empty line
            (let ((buf (current-buffer)))
              (arcanechat-e2e--wait "the storage report"
                                   (lambda () (not (string-match-p "Measuring the storage" (with-current-buffer buf (buffer-string)))))
                                   60))
            (should (string-match-p "\n\n[^ \n]" (buffer-string)))
            (should-not (string-match-p "No storage report" (buffer-string)))
            ;; whatever secrets core lists, none is on screen
            (dolist (entry (arcanechat-call-sync "get_info" fay))
              (when (and (arcanechat--config-secret-p (symbol-name (car entry)))
                         (stringp (cdr entry)) (> (length (cdr entry)) 3))
                (should-not (string-search (cdr entry) (buffer-string)))))
            (kill-buffer)))))))

(ert-deftest arcanechat-e2e-encryption-info ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (pcase-let ((`(,alice ,bob ,alice-chat ,_) (arcanechat-e2e--pair)))
      (let ((bob-addr (arcanechat-call-sync "get_config" bob "configured_addr")))
        (with-current-buffer (let ((profile (with-current-buffer (arcanechat-open-chat alice alice-chat) (arcanechat-chat-profile))))
                               (prog1 (with-current-buffer profile (arcanechat-chat-profile-encryption-info))
                                 (kill-buffer profile)))
          (should (string-match-p "end-to-end encrypted" (buffer-string)))
          (should (string-match-p "^Bob (" (buffer-string)))
          ;; Bob's relay, not his address
          (should (string-search (cadr (split-string bob-addr "@")) (buffer-string)))
          (should-not (string-search bob-addr (buffer-string)))
          (should-not (string-search (car (split-string bob-addr "@")) (buffer-string)))
          (kill-buffer))
        ;; in a group: its members', and E in its member list
        (let* ((bob-contact (car (arcanechat-call-sync "get_chat_contacts" alice alice-chat)))
               (group (arcanechat-call-sync "create_group_chat" alice "Keys" :false)))
          (arcanechat-call-sync "add_contact_to_chat" alice group bob-contact)
          (let ((chat (arcanechat-open-chat alice group)))
            (with-current-buffer (let ((profile (with-current-buffer chat (arcanechat-chat-profile))))
                                   (prog1 (with-current-buffer profile (arcanechat-chat-profile-encryption-info))
                                     (kill-buffer profile)))
              (should (string-match-p "Bob" (buffer-string)))
              (should-not (string-search bob-addr (buffer-string)))
              (kill-buffer))
            (with-current-buffer (with-current-buffer chat (arcanechat-chat-profile))
              (goto-char (point-min))
              (while (not (eql (tabulated-list-get-id) bob-contact)) (forward-line 1))
              (with-current-buffer (arcanechat-chat-profile-encryption-info)
                (should (string-match-p "^Bob (" (buffer-string)))
                (should-not (string-search bob-addr (buffer-string)))
                (kill-buffer)))))))))

(ert-deftest arcanechat-e2e-app-store ()
  "The apps of the real store, `arcanechat-webxdc-store', on the internet;
skipped without it."
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (chat (arcanechat-open-chat fay self)))
      (unless (ignore-errors (let ((arcanechat-timeout 60))
                               (arcanechat-call-sync "get_http_response" fay arcanechat-webxdc-store)))
        (ert-skip "the store cannot be reached"))
      (let ((store (with-current-buffer chat (arcanechat-app-store))))
        (arcanechat-e2e--wait "the apps" (lambda () (> (length (buffer-local-value 'tabulated-list-entries store)) 10)) 60)
        (with-current-buffer store
          (goto-char (point-min))
          (let ((app (arcanechat--store-app-at-point)))
            (with-current-buffer (arcanechat-app-store-info)
              (should (string-search (alist-get 'tag_name app) (buffer-string)))
              (kill-buffer))
            (set-buffer store)
            (arcanechat-app-store-attach)
            (arcanechat-e2e--wait "the app in the draft" (lambda () (buffer-local-value 'arcanechat--attachment chat)) 120)
            (with-current-buffer chat
              (should (string-suffix-p ".xdc" (cdr arcanechat--attachment)))
              (arcanechat-send-input))
            (arcanechat-e2e--wait "the app sent"
                                 (lambda ()
                                   (seq-find (lambda (m) (equal (alist-get 'viewType (cdr m)) "Webxdc"))
                                             (arcanechat-call-sync "get_messages" fay
                                                                  (vconcat (arcanechat-call-sync "get_message_ids" fay self
                                                                                                :false :false))))))))))))

(ert-deftest arcanechat-e2e-staged-as-core-drafts-them ()
  "A reply and a file wait above the prompt as the chat's draft in core says."
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
           (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
           (image (expand-file-name "sea.png" dir))
           (xdc (expand-file-name "test-app.xdc" (file-name-directory (locate-library "arcanechat-e2e"))))
           buf)
      (with-temp-file image
        (set-buffer-multibyte nil)
        (insert (base64-decode-string "iVBORw0KGgoAAAANSUhEUgAAAAgAAAAICAIAAABLbSncAAAAEUlEQVR4nGM4YWODFTEMLQkAZZlQAVIPr1MAAAAASUVORK5CYII=")))
      (arcanechat-call-sync "send_msg" fay self `((file . ,image) (filename . "sea.png") (viewtype . "Image")))
      (setq buf (arcanechat-open-chat fay self))
      (arcanechat-e2e--wait "the image" (lambda () (arcanechat-e2e--has buf "image_")))
      (with-current-buffer buf
        (arcanechat-e2e--goto buf "image_")
        (arcanechat-reply)
        ;; the quote as core sums the message up
        (let* ((draft (arcanechat-call-sync "get_draft" fay self))
               (summary (alist-get 'text (alist-get 'quote draft))))
          (should draft)
          (should (string-search summary (buffer-substring-no-properties arcanechat--prompt-marker (point-max)))))
        ;; an app as an app, from core's copy of it
        (arcanechat-attach xdc)
        (let ((draft (arcanechat-call-sync "get_draft" fay self)))
          (should (equal (alist-get 'viewType draft) "Webxdc"))
          (should (equal (car arcanechat--attachment) (alist-get 'file draft))))
        (should (string-match-p "app to send: Test App App \\[Discard\\]"
                                (buffer-substring-no-properties arcanechat--prompt-marker (point-max))))
        ;; sent, it is an app answering the image, and the draft is gone
        (goto-char (point-max))
        (arcanechat-send-input)
        (should-not (arcanechat-call-sync "get_draft" fay self))
        (let ((last (cdr (car (last (arcanechat-call-sync "get_messages" fay
                                                         (vconcat (arcanechat-call-sync "get_message_ids" fay self
                                                                                       :false :false))))))))
          (should (equal (alist-get 'viewType last) "Webxdc"))
          (should (alist-get 'quote last)))))))

(ert-deftest arcanechat-e2e-a-modern-app-with-many-updates ()
  "An app loads WebAssembly with fetch(), and gets the many updates it has at
once; it needs ARCANECHAT_TEST_PYTHON."
  (skip-unless (not (member (getenv "ARCANECHAT_TEST_PYTHON") '(nil ""))))
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (arcanechat-e2e--headless-windows
      (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
             (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
             (app (arcanechat-call-sync "send_msg" fay self `((file . ,(arcanechat-e2e--modern-xdc dir))
                                                            (filename . "modern.xdc") (viewtype . "Webxdc"))))
             (logged (lambda (text) (with-current-buffer (get-buffer-create "*arcanechat-log*")
                                      (save-excursion (goto-char (point-min)) (search-forward text nil t))))))
        (dotimes (i 20)
          (arcanechat-call-sync "send_webxdc_status_update" fay app (format "{\"payload\":%d}" i) ""))
        (unwind-protect
            (progn
              (arcanechat--open-app fay app)
              (arcanechat-e2e--wait "the WebAssembly" (lambda () (funcall logged "modern wasm 5")) 60)
              (arcanechat-e2e--wait "the updates" (lambda () (funcall logged "modern updates 20 of 20")) 30))
          (let ((proc (gethash (cons fay app) arcanechat--apps)))
            (when (process-live-p proc) (delete-process proc))))))))

(ert-deftest arcanechat-e2e-big-realtime-data-goes-out-whole ()
  "Realtime data of an app, sent while Emacs waits for core, reaches core
whole and nothing of it lands in the log; it needs ARCANECHAT_TEST_PYTHON."
  (skip-unless (not (member (getenv "ARCANECHAT_TEST_PYTHON") '(nil ""))))
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (arcanechat-e2e--headless-windows
      (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
             (self (arcanechat-call-sync "create_chat_by_contact_id" fay 1))
             (app (arcanechat-call-sync "send_msg" fay self
                                       `((file . ,(arcanechat-e2e--modern-xdc dir arcanechat-e2e--realtime-app))
                                         (filename . "realtime.xdc") (viewtype . "Webxdc"))))
             (sizes nil)
             (record (lambda (method params &rest _)
                       (when (equal method "send_webxdc_realtime_data") (push (length (nth 2 params)) sizes)))))
        (advice-add 'arcanechat-call :before record)
        (unwind-protect
            (progn
              (arcanechat--open-app fay app)
              (arcanechat-e2e--wait "the data sent" (lambda () (= (length sizes) 3)) 60)
              (should (equal (reverse sizes) '(10 60000 127000)))
              ;; no piece of a message taken for one of its own
              (with-current-buffer "*arcanechat-log*"
                (should-not (save-excursion (goto-char (point-min)) (re-search-forward "app [0-9]+: [0-9]" nil t)))))
          (advice-remove 'arcanechat-call record)
          (let ((proc (gethash (cons fay app) arcanechat--apps)))
            (when (process-live-p proc) (delete-process proc))))))))

(ert-deftest arcanechat-e2e-the-map ()
  "The maps app opens as the profile's map, with the internet, and a place
it sends shows in the chat; it needs ARCANECHAT_TEST_PYTHON."
  (skip-unless (not (member (getenv "ARCANECHAT_TEST_PYTHON") '(nil ""))))
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (arcanechat-e2e--headless-windows
      (let* ((fay (arcanechat-create-profile arcanechat-e2e-relay "Fay"))
             (group (arcanechat-call-sync "create_group_chat" fay "Picnic" :false))
             (buf (arcanechat-open-chat fay group))
             (logged (lambda (text) (with-current-buffer (get-buffer-create "*arcanechat-log*")
                                      (save-excursion (goto-char (point-min)) (search-forward text nil t)))))
             map)
        (with-current-buffer buf (setq map (arcanechat-open-map)))
        (should (processp map))
        ;; core made it the profile's map, which may reach the internet
        (let (msg)
          (maphash (lambda (key proc) (when (eq proc map) (setq msg (cdr key)))) arcanechat--apps)
          (let ((info (arcanechat-call-sync "get_webxdc_info" fay msg)))
            (should (equal (alist-get 'name info) "Maps"))
            (should (eq (alist-get 'internetAccess info) t)))
          (arcanechat-e2e--wait "the map loaded" (lambda () (funcall logged "\"op\": \"loaded\", \"ok\": true")) 60)
          ;; opened without a place to show, its page runs to the end
          (should-not (funcall logged "Uncaught"))
          ;; a long click and Send there sends a place like this
          (arcanechat--app-message
           fay msg (concat "{\"op\":\"sendUpdate\",\"update\":{\"payload\":{\"action\":\"pos\",\"independent\":true,"
                           "\"timestamp\":1790000000,\"lat\":52.52,\"lng\":13.405,\"label\":\"Blanket here\","
                           "\"name\":\"Fay\",\"color\":\"#888\"}},\"descr\":\"POI added\"}"))
          (arcanechat-e2e--wait "the place in the chat"
                               (lambda ()
                                 (seq-find (lambda (m) (and (equal (alist-get 'text (cdr m)) "Blanket here")
                                                            (alist-get 'hasLocation (cdr m))))
                                           (arcanechat-call-sync "get_messages" fay
                                                                (vconcat (arcanechat-call-sync "get_message_ids" fay group
                                                                                              :false :false)))))
                               60)
          ;; opened again: the same map comes to the front
          (with-current-buffer buf (should (eq (arcanechat-open-map) map))))
        ;; the chat list opens the map of the whole profile: the same app,
        ;; started again, since core now gives it the places of all chats
        (let ((all (cl-letf (((symbol-function 'arcanechat--list-profile-at-point) (lambda () fay)))
                     (arcanechat-list-map))))
          (should (process-live-p all))
          (should-not (process-live-p map))
          ;; and the chat's map again replaces it
          (with-current-buffer buf (setq map (arcanechat-open-map)))
          (should (process-live-p map))
          (should-not (process-live-p all))
          (delete-process map))))))

(ert-deftest arcanechat-e2e-two-profiles-chat ()
  (arcanechat-e2e--with-dir
    (arcanechat-start)
    (should (string-prefix-p "v" arcanechat--core-version))
    (let* ((alice (arcanechat-create-profile arcanechat-e2e-relay "Alice"))
           (bob (arcanechat-create-profile arcanechat-e2e-relay "Bob"))
           (bob-chat (arcanechat-join bob (arcanechat-invite-link alice)))
           (alice-chat (arcanechat-e2e--wait "the handshake"
                                            (lambda () (arcanechat-e2e--chat-named alice "Bob"))
                                            120))
           (alice-buf (arcanechat--chat-buffer alice alice-chat t))
           (bob-buf (arcanechat-open-chat bob bob-chat)))
      (should (equal (sort (mapcar #'cdr (arcanechat--accounts)) #'string<) '("Alice" "Bob")))
      ;; a one-to-one chat says when the other side was seen
      (should (string-match-p "\\`Alice  Seen " (with-current-buffer bob-buf (arcanechat--header-line 80))))
      (should (eq (window-buffer) bob-buf))
      ;; Bob can write once he has Alice's key
      (let ((contact (car (arcanechat-call-sync "get_chat_contacts" bob bob-chat))))
        (arcanechat-e2e--wait "Alice's key at Bob"
                             (lambda () (alist-get 'e2eeAvail (arcanechat-call-sync "get_contact" bob contact)))))

      ;; Bob types and sends, Alice's buffer, not on screen, gets it and counts it
      (with-current-buffer bob-buf
        (goto-char (point-max))
        (insert "hallo Alice, grüße 👋")
        (arcanechat-return)
        (should (arcanechat-e2e--has bob-buf "me: hallo Alice, grüße 👋")))
      (arcanechat-e2e--wait "Bob's message at Alice"
                           (lambda () (arcanechat-e2e--has alice-buf "Bob: hallo Alice, grüße 👋")))
      (should (string-match-p "Bob:1" (or (arcanechat--mode-line) "")))
      (arcanechat-e2e--wait "the delivery mark" (lambda () (arcanechat-e2e--has bob-buf "👋 ✓")))

      ;; Alice looks, and Bob sees it read
      (should (eq (arcanechat-next-unread) alice-buf))
      (should-not (arcanechat--mode-line))
      (arcanechat-e2e--wait "the read mark" (lambda () (arcanechat-e2e--has bob-buf "👋 ✓✓")))

      ;; Alice replies quoting Bob and reacts to his message
      (arcanechat-e2e--goto alice-buf "Bob: hallo")
      (with-current-buffer alice-buf
        (arcanechat-reply)
        (insert "hi Bob")
        (arcanechat-return)
        (arcanechat-e2e--goto alice-buf "Bob: hallo")
        (arcanechat-react "👍"))
      (arcanechat-e2e--wait "the quoted reply at Bob"
                           (lambda () (arcanechat-e2e--has bob-buf "> .*hallo Alice.*\n  hi Bob")))
      ;; the quote leads to the quoted message
      (arcanechat-e2e--goto bob-buf "> .*hallo Alice")
      (with-current-buffer bob-buf
        (forward-char 4)
        (arcanechat-return)
        (should (string-match-p "me: hallo Alice" (thing-at-point 'line t))))
      (arcanechat-e2e--wait "the reaction at Bob" (lambda () (arcanechat-e2e--has bob-buf "\\[👍\u00a01\\]")))
      ;; Bob clicks it to react the same, Alice then takes hers back with a click
      (arcanechat-e2e--goto bob-buf "\\[👍\u00a01\\]")
      (with-current-buffer bob-buf (push-button))
      (arcanechat-e2e--wait "both reactions at Alice" (lambda () (arcanechat-e2e--has alice-buf "\\[👍\u00a02\\]")))
      ;; who reacted: Bob and Alice herself, both with 👍
      (with-current-buffer alice-buf
        (arcanechat-e2e--goto alice-buf "\\[👍\u00a02\\]")
        (with-current-buffer (arcanechat-reactions)
          (should (= (length tabulated-list-entries) 2))
          (should (string-match-p "Bob +👍" (buffer-string)))
          (kill-buffer)))
      (arcanechat-e2e--goto alice-buf "\\[👍\u00a02\\]")
      (with-current-buffer alice-buf (push-button))
      (arcanechat-e2e--wait "only Bob's reaction left" (lambda () (and (arcanechat-e2e--has bob-buf "\\[👍\u00a01\\]")
                                                                        (arcanechat-e2e--has alice-buf "\\[👍\u00a01\\]"))))
      ;; the cursor stayed on the button, redrawn under it
      (with-current-buffer alice-buf (should (looking-at "\\[👍\u00a01\\]")))
      (should-not (arcanechat-e2e--has alice-buf "me: 👍"))

      ;; Bob sends a file with a text, Alice opens it
      (let ((file (make-temp-file "notes" nil ".txt" "the notes\n")))
        (with-current-buffer bob-buf
          (goto-char (point-max))
          (insert "see the notes")
          (arcanechat-attach file)
          (arcanechat-return))
        (arcanechat-e2e--wait "the file at Alice"
                             (lambda () (arcanechat-e2e--has alice-buf "see the notes\n  \\[file notes.*\\.txt ")))
        (arcanechat-e2e--goto alice-buf "see the notes")
        (with-current-buffer alice-buf
          (let (opened)
            (let ((arcanechat-open-file-function (lambda (f) (setq opened f))))
              (arcanechat-open-attachment))
            (should (equal (with-temp-buffer (insert-file-contents opened) (buffer-string))
                           "the notes\n")))))

      ;; Bob edits his first message and deletes the file for everyone
      (arcanechat-e2e--goto bob-buf "me: hallo")
      (with-current-buffer bob-buf
        (arcanechat-edit "hallo Alice, edited")
        (arcanechat-e2e--goto bob-buf "me: see the notes")
        (cl-letf (((symbol-function 'yes-or-no-p) #'always))
          (arcanechat-delete t))
        (should-not (arcanechat-e2e--has bob-buf "see the notes")))
      (arcanechat-e2e--wait "the edit at Alice"
                           (lambda () (arcanechat-e2e--has alice-buf "hallo Alice, edited (edited)")))
      (arcanechat-e2e--wait "the deletion at Alice"
                           (lambda () (not (arcanechat-e2e--has alice-buf "see the notes"))))

      ;; the chat list shows both profiles' chats
      (let ((list (arcanechat-list)))
        ;; a section per profile, each with its chat with the other
        (arcanechat-e2e--wait "the chat list" (lambda () (arcanechat-e2e--in-list list "Alice" "Bob ")))
        (should (arcanechat-e2e--in-list list "Bob" "Alice ")))))
  (should-not (process-live-p arcanechat--process)))

(provide 'arcanechat-e2e)
;;; arcanechat-e2e.el ends here
