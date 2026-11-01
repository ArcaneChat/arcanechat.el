;;; deltachat-test.el --- Tests of deltachat.el without a server  -*- lexical-binding: t; -*-

;;; Commentary:

;; The transport is fed lines by hand, and the buffers get their answers
;; from a stand-in for `deltachat-call-sync'.

;;; Code:

(require 'ert)
(require 'deltachat)
(require 'svg)

(defun deltachat-test--msg (id &rest fields)
  "Return a message alist like core's, with ID and FIELDS overriding defaults."
  (let ((msg (copy-tree `((kind . "message") (id . ,id) (chatId . 10) (fromId . 11)
               (sender . ((displayName . "Alice") (color . "#aa3300")))
               (text . ,(format "message %d" id)) (timestamp . 1791381820)
               (viewType . "Text") (state . 10) (downloadState . "Done")))))
    (while fields
      (setf (alist-get (pop fields) msg) (pop fields)))
    msg))

(defmacro deltachat-test--with-server (answers &rest body)
  "Run BODY with the server answering from the function ANSWERS.
ANSWERS gets the method and the parameters.  Every call is recorded in
`calls', and those that wait for the answer are counted in `waits'.
Timers are not started; BODY calls `deltachat--flush' itself."
  (declare (indent 1))
  `(let ((calls nil) (waits 0)
         (deltachat--buffers (make-hash-table :test #'equal))
         (deltachat--chat-names (make-hash-table :test #'equal))
         (deltachat--dirty (make-hash-table :test #'equal))
         (deltachat--activity nil) (deltachat--arrived nil) (deltachat--dirty-info nil)
         (deltachat--list-stale nil) (deltachat--flush-timer nil) (deltachat--accounts nil)
         (deltachat--dbus nil) (deltachat--notifications (make-hash-table :test #'equal)))
     (cl-letf (((symbol-function 'deltachat-call-sync)
                (lambda (method &rest params)
                  (push (cons method params) calls)
                  (cl-incf waits)
                  (funcall ,answers method params)))
               ((symbol-function 'deltachat-call)
                (lambda (method params &optional callback _errback)
                  (push (cons method params) calls)
                  ;; events wait for the server, which has none here
                  (when (and callback (not (equal method "get_next_event_batch")))
                    (funcall callback (funcall ,answers method params)))))
               ((symbol-function 'process-live-p) #'always)
               ((symbol-function 'run-at-time) (lambda (&rest _) 'timer)))
       (ignore waits)
       ,@body)))

(defun deltachat-test--event (kind &rest fields)
  "Hand an event of KIND with FIELDS for account 1 to deltachat.el."
  (let ((event (list (cons 'kind kind))))
    (while fields (push (cons (pop fields) (pop fields)) event))
    (deltachat--handle-event 1 event)))

(defun deltachat-test--answers (msgs)
  "Answer like a server holding the messages MSGS of chat 10 of account 1."
  (lambda (method params)
    (pcase method
      ((or "get_basic_chat_info" "get_full_chat_by_id") '((name . "Alice") (id . 10)))
      ("get_message_ids" (mapcar (lambda (m) (alist-get 'id m)) (symbol-value msgs)))
      ("get_messages"
       (cl-loop for id across (nth 1 params)
                for msg = (seq-find (lambda (m) (eql (alist-get 'id m) id)) (symbol-value msgs))
                when msg collect (cons (intern (number-to-string id)) msg)))
      ("send_msg"
       (let ((id (1+ (length (symbol-value msgs)))))
         (set msgs (append (symbol-value msgs)
                           (list (deltachat-test--msg id 'fromId 1 'state 20
                                                      'text (alist-get 'text (nth 2 params))))))
         id)))))

;;;; transport

(ert-deftest deltachat-test-lines-split-across-chunks ()
  (let ((deltachat--pending (make-hash-table)) (deltachat--partial nil) got)
    (puthash 7 (cons (lambda (r) (push r got)) #'ignore) deltachat--pending)
    (puthash 8 (cons (lambda (r) (push r got)) #'ignore) deltachat--pending)
    (deltachat--filter nil "{\"jsonrpc\":\"2.0\",\"id\":7,\"res")
    (should-not got)
    (deltachat--filter nil "ult\":{\"text\":\"grüß 👋\"}}\n{\"jsonrpc\":\"2.0\",\"id\":8,\"result\":[1,2]}\n")
    (should (equal got '((1 2) ((text . "grüß 👋")))))
    (should-not deltachat--partial)
    (should (zerop (hash-table-count deltachat--pending)))))

(ert-deftest deltachat-test-a-callback-waiting-for-the-server-keeps-the-lines-whole ()
  ;; a callback that waits for an answer makes the filter run inside itself;
  ;; the line cut in two at the end of the outer chunk must stay whole
  (let ((deltachat--pending (make-hash-table)) (deltachat--partial nil) (deltachat--lines nil)
        got failures)
    (puthash 1 (cons (lambda (r)
                       (push (cons 1 r) got)
                       ;; as accept-process-output in deltachat-call-sync does
                       (deltachat--filter nil "4,\"result\":\"four\"}\n{\"id\":5,\"result\":\"five\"}\n"))
                     (lambda (e) (push e failures)))
             deltachat--pending)
    (dolist (id '(2 3 4 5))
      (puthash id (cons (lambda (r) (push (cons id r) got)) (lambda (e) (push e failures))) deltachat--pending))
    (deltachat--filter nil "{\"id\":1,\"result\":\"one\"}\n{\"id\":2,\"result\":\"two\"}\n{\"id\":3,\"result\":\"three\"}\n{\"id\":")
    (should-not failures)
    ;; every answer whole, and in the order they came
    (should (equal (reverse got) '((1 . "one") (2 . "two") (3 . "three") (4 . "four") (5 . "five"))))
    (should-not deltachat--partial)
    (should-not deltachat--lines)))

(ert-deftest deltachat-test-error-goes-to-errback ()
  (let ((deltachat--pending (make-hash-table)) (deltachat--partial nil) failure)
    (puthash 3 (cons #'ignore (lambda (e) (setq failure e))) deltachat--pending)
    (deltachat--filter nil "{\"jsonrpc\":\"2.0\",\"id\":3,\"error\":{\"code\":-1,\"message\":\"nope\"}}\n")
    (should (equal (alist-get 'message failure) "nope"))))

(ert-deftest deltachat-test-a-failing-callback-does-not-break-the-filter ()
  (let ((deltachat--pending (make-hash-table)) (deltachat--partial nil) got)
    (puthash 1 (cons (lambda (_) (error "Boom")) #'ignore) deltachat--pending)
    (puthash 2 (cons (lambda (r) (setq got r)) #'ignore) deltachat--pending)
    (deltachat--filter nil "{\"id\":1,\"result\":1}\n{\"id\":2,\"result\":2}\n")
    (should (eql got 2))))

(ert-deftest deltachat-test-a-late-exit-of-the-old-server-leaves-the-new-alone ()
  ;; the end of the server before a restart can be reported after the new one started
  (let* ((old (make-process :name "old-server" :command '("true") :noquery t))
         (new (make-process :name "new-server" :command '("sleep" "30") :noquery t))
         (deltachat--process new)
         (deltachat--pending (make-hash-table))
         failed)
    (unwind-protect
        (progn
          (while (process-live-p old) (accept-process-output old 0.05))
          (puthash 1 (cons #'ignore (lambda (e) (setq failed e))) deltachat--pending)
          (deltachat--sentinel old "finished\n")
          (should-not failed)
          (should (= 1 (hash-table-count deltachat--pending)))
          ;; the current server ending does fail what waits for it
          (delete-process new)
          (deltachat--sentinel new "killed\n")
          (should failed))
      (when (process-live-p new) (delete-process new)))))

(ert-deftest deltachat-test-requests-are-one-json-line ()
  (let (sent (deltachat--pending (make-hash-table)))
    (cl-letf (((symbol-function 'process-live-p) #'always)
              ((symbol-function 'process-send-string) (lambda (_p s) (setq sent s))))
      (deltachat-call "get_chatlist_entries" '(1 :null :null :null))
      (should (string-suffix-p "}\n" sent))
      (should (= 1 (cl-count ?\n sent)))
      (let ((req (deltachat--parse sent)))
        (should (equal (alist-get 'method req) "get_chatlist_entries"))
        (should (equal (alist-get 'params req) '(1 nil nil nil)))))))

;;;; formatting

(ert-deftest deltachat-test-format-incoming ()
  (let ((text (deltachat--format-message
               (deltachat-test--msg 5 'text "two\nlines"
                                    'quote '((kind . "WithMessage") (authorDisplayName . "Bob")
                                             (text . "what was said"))
                                    'reactions '((reactions . (((emoji . "👍") (count . 2)))))))))
    (should (string-match-p "Alice: " text))
    (should (string-match-p "> Bob: what was said" text))
    (should (string-match-p "two\n  lines" text))
    (should (string-match-p "\\[👍\u00a02\\]" text))
    (should (eql (get-text-property 0 'deltachat-msg text) 5))
    (should (get-text-property 0 'read-only text))))

(defun deltachat-test--color-at (string regexp)
  "Return the foreground color of the text matching REGEXP in STRING."
  (let* ((pos (string-match regexp string))
         (face (or (get-text-property pos 'face string) (get-text-property pos 'font-lock-face string))))
    (plist-get (if (keywordp (car-safe face)) face (car-safe face)) :foreground)))

(ert-deftest deltachat-test-names-in-the-contact-color ()
  (let ((text (deltachat--format-message
               (deltachat-test--msg 5 'quote '((kind . "WithMessage") (authorDisplayName . "Bob")
                                               (authorDisplayColor . "#0a6b3c") (text . "earlier"))))))
    (should (equal (deltachat-test--color-at text "Alice") "#aa3300"))
    (should (equal (deltachat-test--color-at text "Bob") "#0a6b3c"))))

(ert-deftest deltachat-test-text-and-quote-in-the-contact-colors ()
  (let ((text (deltachat--format-message
               (deltachat-test--msg 5 'text "first\nsecond" 'file "/tmp/x/a.pdf" 'fileName "a.pdf"
                                    'viewType "File"
                                    'quote '((kind . "WithMessage") (authorDisplayName . "Bob")
                                             (authorDisplayColor . "#0a6b3c") (text . "earlier"))))))
    (should (equal (deltachat-test--color-at text "first") "#aa3300"))
    (should (equal (deltachat-test--color-at text "second") "#aa3300"))
    (should (equal (deltachat-test--color-at text "> ") "#0a6b3c"))
    (should (equal (deltachat-test--color-at text "earlier") "#0a6b3c"))
    ;; the file stays a button
    (should (get-text-property (string-match "\\[file" text) 'button text)))
  (let ((deltachat-color-text nil))
    (should-not (deltachat-test--color-at
                 (deltachat--format-message (deltachat-test--msg 5 'text "plain")) "plain"))))

(ert-deftest deltachat-test-open-a-file-externally ()
  (let* ((blob (make-temp-file "blob" nil ".pdf" "the report"))
         (deltachat-external-open-command "some-opener")
         ran)
    (unwind-protect
        (with-temp-buffer
          (insert (deltachat--format-message
                   (deltachat-test--msg 6 'text "" 'file blob 'fileName "report.pdf"
                                        'fileBytes 10 'viewType "File")))
          (goto-char (point-min))
          (cl-letf (((symbol-function 'call-process)
                     (lambda (program _infile destination _display &rest args)
                       (setq ran (list program destination args)) 0)))
            (deltachat-open-attachment-externally))
          (pcase-let ((`(,program ,destination (,file)) ran))
            (should (equal program "some-opener"))
            ;; not waited for
            (should (eql destination 0))
            ;; the app sees the file under its real name
            (should (equal (file-name-nondirectory file) "report.pdf"))
            (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string)) "the report"))
            (delete-directory (file-name-directory file) t))
          (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c C-x"))
                      #'deltachat-open-attachment-externally)))
      (delete-file blob))))

(defun deltachat-test--vcard-msg (&rest contact)
  (deltachat-test--msg 7 'text "" 'viewType "Vcard" 'file "/blobs/carol.vcf" 'fileName "Carol.vcf"
                       'fileBytes 900
                       'vcardContact (append contact '((displayName . "Carol") (addr . "carol@example.org")
                                                       (color . "#7b1fa2")))))

(ert-deftest deltachat-test-vcard-shows-the-contact-with-start-chat ()
  (let ((text (deltachat--format-message (deltachat-test--vcard-msg))))
    (should (string-match-p "Carol \\[Start Chat\\]" text))
    (should-not (string-match-p "carol@example.org" text))
    (should-not (string-match-p "\\[file" text))
    (should (get-text-property (string-match "\\[Start Chat\\]" text) 'button text)))
  ;; Start Chat imports the vCard and opens the chat with the contact
  (deltachat-test--with-server
      (lambda (method params)
        (pcase method
          ("import_vcard" (should (equal params '(1 "/blobs/carol.vcf"))) '(21))
          ("create_chat_by_contact_id" (should (equal params '(1 21))) 33)))
    (let (opened)
      (cl-letf (((symbol-function 'deltachat-open-chat) (lambda (a c) (setq opened (list a c)))))
        (with-temp-buffer
          (setq deltachat--account 1)
          (insert (deltachat--format-message (deltachat-test--vcard-msg)))
          (goto-char (point-min))
          (search-forward "[Start Chat]")
          (push-button (match-beginning 0))))
      (should (equal opened '(1 33))))))

(ert-deftest deltachat-test-vcard-avatar-drawn ()
  (let ((png (base64-encode-string "\x89PNG\r\n\x1a\nnot really")) drawn)
    (cl-letf (((symbol-function 'display-images-p) #'always)
              ((symbol-function 'image-type-available-p) #'always)
              ((symbol-function 'svg-image) (lambda (svg &rest _) (push svg drawn) 'image))
              ((symbol-function 'frame-char-height) (lambda (&rest _) 16)))
      ;; the contact's own picture
      (deltachat--format-message (deltachat-test--vcard-msg (cons 'profileImage png)))
      (let ((text (with-temp-buffer (svg-print (car drawn)) (buffer-string))))
        (should (string-match-p "<svg width=\"28\" height=\"28\"" text))
        (should (string-match-p "<image [^>]*data:image/png;base64," text)))
      ;; else the first letter on the contact's color
      (deltachat--format-message (deltachat-test--vcard-msg))
      (let ((text (with-temp-buffer (svg-print (car drawn)) (buffer-string))))
        (should-not (string-match-p "<image" text))
        (should (string-match-p "fill=\"#7b1fa2\"" text))
        (should (string-match-p ">[ \n]*C</text>" text))))))

(ert-deftest deltachat-test-return-on-an-info-message ()
  "RET on an app's info message runs the app, on another goes to its message."
  (let (opened went)
    (with-temp-buffer
      (let ((inhibit-read-only t))
        (insert (deltachat--format-message (deltachat-test--msg 1 'text "the poll")))
        (insert (deltachat--format-message
                 (deltachat-test--msg 2 'text "Alice voted" 'isInfo t 'parentId 1
                                      'systemMessageType "WebxdcInfoMessage")))
        (insert (deltachat--format-message
                 (deltachat-test--msg 3 'text "Alice pinned a message" 'isInfo t 'parentId 1
                                      'systemMessageType "MessagePinned")))
        (insert (deltachat--format-message
                 (deltachat-test--msg 4 'text "Alice added Bob" 'isInfo t 'parentId nil
                                      'systemMessageType "MemberAddedToGroup"))))
      (setq deltachat--prompt-marker (point-marker) deltachat--input-marker (point-marker)
            deltachat--account 1)
      (deltachat--draw-prompt)
      (cl-letf (((symbol-function 'deltachat--open-app) (lambda (a m) (setq opened (list a m))))
                ((symbol-function 'deltachat--goto-message) (lambda (id) (setq went id))))
        (goto-char (point-min))
        (search-forward "voted")
        (deltachat-return)
        (should (equal opened '(1 1)))
        (should-not went)
        (setq opened nil)
        (search-forward "pinned")
        (deltachat-return)
        (should (eql went 1))
        (should-not opened)
        ;; one about no other message stays
        (setq went nil)
        (search-forward "added")
        (deltachat-return)
        (should-not (or went opened))))))

(ert-deftest deltachat-test-an-image-without-its-file-button ()
  "An image shows as itself, a click on it opens it; where no image can be
shown, its file button stands in for it."
  (let ((msg (deltachat-test--msg 1 'text "look" 'viewType "Image" 'file "/blobs/a.png"
                                  'fileName "sunset.png" 'fileBytes 51200))
        (images t) opened)
    (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) images))
              ((symbol-function 'create-image) (lambda (file &rest _) `(image :type png :file ,file))))
      (let ((deltachat-open-file-function (lambda (f) (setq opened f)))
            (out (deltachat--format-message msg)))
        (should-not (string-match-p "\\[file" out))
        (let ((at (cl-loop for i below (length out)
                           when (eq (car-safe (get-text-property i 'display out)) 'image) return i)))
          (should at)
          (with-temp-buffer
            (insert out)
            (push-button (1+ at))
            (should (equal opened "/blobs/a.png")))))
      (setq images nil)
      (should (string-match-p "\\[file sunset.png 50k\\]" (deltachat--format-message msg))))))

(ert-deftest deltachat-test-return-on-a-message-opens-its-file ()
  (let ((image (make-temp-file "sunset" nil ".png" "png")) opened)
    (unwind-protect
        (with-temp-buffer
          (let ((inhibit-read-only t))
            (insert (deltachat--format-message (deltachat-test--msg 1 'text "plain")))
            (insert (deltachat--format-message
                     (deltachat-test--msg 2 'text "look" 'file image 'fileName "sunset.png"
                                          'fileBytes 3 'viewType "Image")))
            (insert (deltachat--format-message (deltachat-test--vcard-msg))))
          (setq deltachat--prompt-marker (point-marker) deltachat--input-marker (point-marker))
          (deltachat--draw-prompt)
          (let ((deltachat-open-file-function (lambda (f) (setq opened f))))
            ;; on the time at the start of the message with the image
            (goto-char (point-min))
            (search-forward "look")
            (beginning-of-line)
            (deltachat-return)
            (should (equal opened image))
            ;; on a message without a file RET stays, C-RET goes to the input
            (setq opened nil)
            (goto-char (point-min))
            (deltachat-return)
            (should-not opened)
            (should (= (point) (point-min)))
            (deltachat-control-return)
            (should (= (point) (point-max)))
            ;; so on a shared contact, outside its button
            (goto-char (point-min))
            (search-forward "Carol")
            (let ((here (point)))
              (deltachat-return)
              (should (= (point) here)))
            (should-not opened)
            (deltachat-control-return)
            (should-not opened)
            (should (= (point) (point-max)))
            ;; the preview of the file waiting to be sent opens it too
            (deltachat--set-attachment (cons image "sunset.png"))
            (goto-char deltachat--prompt-marker)
            ;; past the line under the messages
            (forward-line 1)
            (deltachat-return)
            (should (equal opened image))))
      (delete-file image))))

(defun deltachat-test--leave (full key)
  "Leave the chat FULL from its buffer answering KEY; return the calls and the offered choices."
  (let (offered)
    (deltachat-test--with-server
        (lambda (method _params)
          (pcase method
            ("get_full_chat_by_id" full)
            ("get_message_ids" nil)))
      (cl-letf (((symbol-function 'read-multiple-choice)
                 (lambda (prompt choices &rest _)
                   (setq offered (cons prompt choices))
                   (assq key choices))))
        (let ((buf (deltachat--chat-buffer 1 10 t)))
          (with-current-buffer buf
            (goto-char (point-max))
            (insert "a draft")
            (setq calls nil)
            (deltachat-leave-chat))
          (prog1 (list (mapcar #'car (reverse calls)) offered (buffer-live-p buf))
            (when (buffer-live-p buf) (let ((deltachat--process nil)) (kill-buffer buf)))))))))

(ert-deftest deltachat-test-leave-a-group ()
  (let ((group '((name . "Trip") (id . 10) (chatType . "Group") (selfInGroup . t) (contactIds . (1 11)))))
    ;; one key each, no typing
    (pcase-let ((`(,calls (,prompt . ,choices) ,live) (deltachat-test--leave group ?l)))
      (should (string-match-p "Leave group Trip" prompt))
      (should (equal (mapcar #'cadr choices) '("leave" "leave & delete" "cancel")))
      (should (equal (mapcar #'car choices) '(?l ?d ?c)))
      (should (member "leave_group" calls))
      (should-not (member "delete_chat" calls))
      (should live))
    ;; leave & delete: the group is left first, then the chat goes, without saving a draft
    (pcase-let ((`(,calls ,_ ,live) (deltachat-test--leave group ?d)))
      (should (equal (seq-filter (lambda (m) (member m '("leave_group" "delete_chat" "misc_set_draft" "remove_draft")))
                                 calls)
                     '("leave_group" "delete_chat")))
      (should-not live))
    (pcase-let ((`(,calls ,_ ,live) (deltachat-test--leave group ?c)))
      (should-not (seq-intersection calls '("leave_group" "delete_chat")))
      (should live))))

(ert-deftest deltachat-test-a-one-to-one-chat-can-only-be-deleted ()
  (let ((single '((name . "Alice") (id . 10) (chatType . "Single") (contactIds . (11)) (canSend . t))))
    (pcase-let ((`(,calls (,prompt . ,choices) ,live) (deltachat-test--leave single ?d)))
      (should (string-match-p "Delete chat Alice" prompt))
      (should (equal (mapcar #'cadr choices) '("delete" "cancel")))
      (should (member "delete_chat" calls))
      (should-not (member "leave_group" calls))
      (should-not live))))

(ert-deftest deltachat-test-me-in-my-contact-color ()
  (let ((text (deltachat--format-message
               (deltachat-test--msg 6 'fromId 1 'state 26
                                    'sender '((displayName . "Me") (color . "#005ae0"))))))
    (should (string-match-p "me: " text))
    (should (equal (deltachat-test--color-at text "me") "#005ae0")))
  ;; without a color from core, my face still marks me
  (let ((text (deltachat--format-message (deltachat-test--msg 7 'fromId 1 'sender nil))))
    (should (eq (get-text-property (string-match "me" text) 'face text) 'deltachat-self))))

(ert-deftest deltachat-test-colors-survive-font-lock ()
  (with-current-buffer (get-buffer-create "deltachat-test-font-lock")
    (insert (deltachat--format-message (deltachat-test--msg 5)))
    ;; a text-mode-hook adding keywords turns font-lock on, which strips plain faces;
    ;; in batch Emacs font-lock-mode stays off unless told otherwise
    (setq-local font-lock-defaults '((("message" . 'bold))))
    (let ((noninteractive nil)) (font-lock-mode 1))
    (should font-lock-mode)
    (font-lock-ensure)
    (goto-char (point-min))
    (search-forward "Alice")
    (let ((face (get-char-property (match-beginning 0) 'face)))
      (should (equal (plist-get (if (keywordp (car-safe face)) face (car-safe face)) :foreground)
                     "#aa3300")))
    (kill-buffer)))

(ert-deftest deltachat-test-reactions-are-buttons ()
  (let ((text (deltachat--format-message
               (deltachat-test--msg 5 'reactions
                                    '((reactions . (((emoji . "👍") (count . 1) (isFromSelf . nil))
                                                    ((emoji . "😂") (count . 2) (isFromSelf . t)))))))))
    ;; no-break spaces inside and between, so that a wrapped line takes the whole
    ;; list of reactions to the next line, never half of one
    (should (string-match-p "  \\[👍\u00a01\\]\u00a0\\[😂\u00a02\\]" text))
    ;; always on a line of their own, under the message
    (should (string-match-p "message 5\n  \\[👍" text))
    (should-not (string-match-p "," (substring text (string-match "\\[👍" text))))
    ;; mine stands out
    (should (memq 'bold (ensure-list (get-text-property (string-match "\\[😂" text) 'face text))))
    (deltachat-test--with-server #'ignore
      (with-temp-buffer
        (setq deltachat--account 1)
        (let ((inhibit-read-only t)) (insert text))
        ;; someone else's reaction: react the same
        (goto-char (point-min))
        (search-forward "[👍")
        (push-button (1- (point)))
        (should (equal (cdr (assoc "send_reaction" calls)) '(1 5 ["👍"])))
        ;; mine: take it back
        (setq calls nil)
        (search-forward "[😂")
        (push-button (1- (point)))
        (should (equal (cdr (assoc "send_reaction" calls)) '(1 5 [])))))))

(ert-deftest deltachat-test-format-outgoing-states ()
  (cl-flet ((mark (state) (deltachat--state-mark (deltachat-test--msg 1 'fromId 1 'state state))))
    (should (equal (mark 20) " …"))
    (should (equal (mark 26) " ✓"))
    (should (equal (mark 28) " ✓✓"))
    (should (string= (mark 24) " ✗")))
  (should-not (deltachat--state-mark (deltachat-test--msg 1 'state 26))))

(ert-deftest deltachat-test-format-file-and-info ()
  (let ((text (deltachat--format-message
               (deltachat-test--msg 6 'text "" 'file "/tmp/x/report.pdf" 'fileName "report.pdf"
                                    'fileBytes 48213 'viewType "File"))))
    (should (string-match-p "\\[file report.pdf 47[.0-9]*k\\]" text))
    (should (equal (get-text-property 0 'deltachat-file text) "/tmp/x/report.pdf")))
  (should (string-match-p "-- Bob joined"
                          (deltachat--format-message (deltachat-test--msg 7 'isInfo t 'text "Bob joined"))))
  (should (string-match-p "not downloaded"
                          (deltachat--format-message
                           (deltachat-test--msg 8 'downloadState "Available" 'fileName "big.mp4")))))

;;;; chat buffers

(ert-deftest deltachat-test-chat-buffer-shows-history-and-sends ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1) (deltachat-test--msg 2))))
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (let ((buf (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (with-current-buffer buf
              (should (string-match-p "message 1\n.*message 2\n \n> \\'" (buffer-string)))
              ;; the history is read-only, the input is not
              (goto-char (point-min))
              (should-error (insert "x") :type 'text-read-only)
              (goto-char (point-max))
              (insert "hello there")
              (deltachat-return)
              (should (equal (assoc "send_msg" calls) '("send_msg" 1 10 ((text . "hello there")))))
              (should (string-match-p "me: hello there …\n \n> \\'" (buffer-string)))
              ;; a reply quotes the message at point
              (goto-char (point-min))
              (search-forward "message 2")
              (deltachat-reply)
              (should (eql deltachat--quote 2))
              (insert "answer")
              (deltachat-return)
              (should (equal (alist-get 'quotedMessageId (nth 3 (assoc "send_msg" calls))) 2))
              (should-not deltachat--quote))
          (kill-buffer buf))))))

(ert-deftest deltachat-test-header-shows-the-group-description ()
  (let ((description "Plans for the summer trip\nwith a second line that is long enough to need cutting"))
    (deltachat-test--with-server
        (lambda (method _params)
          (pcase method
            ("get_full_chat_by_id" '((name . "Trip") (id . 10) (chatType . "Group") (contactIds . (1 11 12))))
            ("get_chat_description" description)
            ("get_message_ids" nil)))
      (let ((buf (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (with-current-buffer buf
              (let ((line (deltachat--header-line 50)))
                (should (string-prefix-p "Trip  3 members | Plans for the summer trip" line))
                ;; in the color of the name, not a light gray hard to read
                (should (eq (get-text-property 7 'face line) 'deltachat-header-detail))
                (should (eq (face-attribute 'deltachat-header-detail :foreground) 'unspecified))
                (should (string-suffix-p "…" line))
                (should-not (string-match-p "\n" line))
                (should (<= (string-width line) 50)))
              ;; a wide window shows it all
              (should (string-suffix-p "need cutting" (deltachat--header-line 200)))
              ;; a change of the chat loads it again
              (setq description "New plans")
              (deltachat-test--event "ChatModified" 'chatId 10)
              (deltachat--flush)
              (should (equal (deltachat--header-line 50) "Trip  3 members | New plans")))
          (kill-buffer buf))))))

(ert-deftest deltachat-test-open-the-pinned-file ()
  "C-c M-o opens the file of the pinned message the banner shows, as RET in
the chat would: an app runs, a video goes to its application."
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs
         (list (deltachat-test--msg 1 'viewType "Webxdc" 'file "/blobs/poll.xdc" 'fileName "poll.xdc")
               (deltachat-test--msg 2 'viewType "Video" 'file "/blobs/trip.mp4" 'fileName "trip.mp4")
               (deltachat-test--msg 3 'viewType "Image" 'file "/blobs/a.jpg" 'fileName "a.jpg")
               (deltachat-test--msg 4 'text "just text")))
        did)
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (cl-letf (((symbol-function 'deltachat--open-app) (lambda (a m) (setq did (list 'app a m))))
                ((symbol-function 'deltachat--open-externally) (lambda (f n) (setq did (list 'external f n)))))
        (with-temp-buffer
          (setq deltachat--account 1 deltachat--chat 10
                deltachat--pinned (mapcar #'copy-tree deltachat-test--msgs) deltachat--pinned-index 0)
          (let ((deltachat-open-file-function (lambda (f) (setq did (list 'emacs f)))))
            (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c M-o")) #'deltachat-pinned-open))
            (deltachat-pinned-open)
            (should (equal did '(app 1 1)))
            (setq deltachat--pinned-index 1)
            (deltachat-pinned-open)
            (should (equal did '(external "/blobs/trip.mp4" "trip.mp4")))
            (setq deltachat--pinned-index 2)
            (deltachat-pinned-open)
            (should (equal did '(emacs "/blobs/a.jpg")))
            (setq deltachat--pinned-index 3)
            (should-error (deltachat-pinned-open) :type 'user-error)
            (setq deltachat--pinned nil)
            (should-error (deltachat-pinned-open) :type 'user-error)))))))

(ert-deftest deltachat-test-pinned-banner-with-thumbnails ()
  "With core's summaries, the banner shows a thumbnail for an image or an
app, then the summary without the type and \"forwarded\"; for the others
the summary with them, as core writes it."
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs
         (list (deltachat-test--msg 1 'viewType "Image" 'file "/blobs/a.jpg" 'fileName "a.jpg" 'text "the beach")
               (deltachat-test--msg 2 'viewType "Webxdc" 'file "/blobs/p.xdc" 'fileName "p.xdc" 'text "")
               (deltachat-test--msg 3 'text "the date" 'isForwarded t)))
        asked)
    (deltachat-test--with-server
        (let ((answers (deltachat-test--answers 'deltachat-test--msgs)))
          (lambda (method params)
            (pcase method
              ("get_pinned_messages" '(3 2 1))
              ("get_message_summary_text"
               (push (cdr params) asked)
               (pcase (nth 1 params) (1 "the beach") (2 "Poll") (3 "Forwarded: 📝 the date")))
              ("get_webxdc_info" '((name . "Poll") (icon . "icon.png")))
              ("get_webxdc_blob" (base64-encode-string "PNGICON"))
              (_ (funcall answers method params)))))
      (cl-letf (((symbol-function 'display-images-p) #'always)
                ((symbol-function 'image-type-available-p) #'always)
                ((symbol-function 'create-image) (lambda (data &rest props) `(image :type svg :data ,data ,@props))))
        (let ((buf (deltachat--chat-buffer 1 10 t)))
          (unwind-protect
              (with-current-buffer buf
                ;; a thumbnail shows where the type would: no type, no "forwarded"
                (should (member '(1 :false :false 100) asked))
                (should (member '(2 :false :false 100) asked))
                (should (member '(3 t t 100) asked))
                (let ((banner (deltachat--pinned-banner 80)))
                  (should (equal (substring-no-properties banner) "1/3 |   the beach"))
                  (should (string-match-p "a.jpg" (plist-get (cdr (get-text-property 6 'display banner)) :data))))
                (setq deltachat--pinned-index 1)
                (let ((banner (deltachat--pinned-banner 80)))
                  (should (equal (substring-no-properties banner) "2/3 |   Poll"))
                  (should (string-match-p (regexp-quote (base64-encode-string "PNGICON"))
                                          (plist-get (cdr (get-text-property 6 'display banner)) :data))))
                (setq deltachat--pinned-index 2)
                (should (equal (deltachat--pinned-banner 80) "3/3 | Forwarded: 📝 the date")))
            (let ((deltachat--process nil)) (kill-buffer buf))))))))

(ert-deftest deltachat-test-pinned-messages-banner ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1 'text "the plan\nin two lines")
                                    (deltachat-test--msg 2 'text "the date")
                                    (deltachat-test--msg 3 'text "the place")
                                    (deltachat-test--msg 4 'text "chatter")))
        ;; core lists them oldest first
        (pinned '(1 2 3)))
    (deltachat-test--with-server
        (let ((answers (deltachat-test--answers 'deltachat-test--msgs)))
          (lambda (method params)
            (pcase method
              ("get_pinned_messages" pinned)
              ("get_message_summary_text"
               (deltachat--first-line (alist-get 'text (seq-find (lambda (m) (eql (alist-get 'id m) (nth 1 params)))
                                                                 deltachat-test--msgs))
                                      100))
              ("set_pinned_message_state"
               ;; false goes out as :false, which is not nil
               (setq pinned (if (eq (nth 2 params) t) (append pinned (list (nth 1 params)))
                              (delete (nth 1 params) pinned)))
               nil)
              (_ (funcall answers method params)))))
      (let ((buf (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (with-current-buffer buf
              ;; the name moves up, the banner shows the most recent pin as 1/3
              (should (equal tab-line-format '(:eval (deltachat--header-display))))
              (should (equal (deltachat--pinned-banner 80) "1/3 | the place"))
              (should (eq (get-text-property 0 'face (deltachat--pinned-display)) 'deltachat-header-detail))
              (should (<= (string-width (deltachat--pinned-banner 12)) 12))
              (should (string-suffix-p "…" (deltachat--pinned-banner 12)))
              ;; the banner is a link: it goes to the message it shows, then shows the
              ;; next older one; C-c C-j does the same from the keyboard
              (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c C-j")) #'deltachat-pinned-next))
              (deltachat-pinned-next)
              (should (eql (get-text-property (point) 'deltachat-msg) 3))
              (should (equal (deltachat--pinned-banner 80) "2/3 | the date"))
              (deltachat-pinned-next)
              (should (eql (get-text-property (point) 'deltachat-msg) 2))
              (deltachat-pinned-next)
              (should (eql (get-text-property (point) 'deltachat-msg) 1))
              (should (equal (deltachat--pinned-banner 80) "1/3 | the place"))
              ;; a click on the banner acts on the chat of the window clicked in
              (set-window-buffer (selected-window) buf)
              (let ((click (list 'mouse-1 (list (selected-window) 'header-line '(0 . 0) 0))))
                (with-temp-buffer (deltachat-pinned-next click)))
              (should (eql (get-text-property (point) 'deltachat-msg) 3))
              (should (equal (deltachat--pinned-banner 80) "2/3 | the date"))
              (setq deltachat--pinned-index 0)
              ;; C-c C-b shows them as the chat does, oldest first; RET goes to one
              (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c C-b")) #'deltachat-pinned-list))
              (let ((list (deltachat-pinned-list)))
                (with-current-buffer list
                  (should (equal (buffer-string)
                                 (mapconcat (lambda (m) (substring-no-properties (deltachat--format-message m)))
                                            (seq-take deltachat-test--msgs 3) "")))
                  (goto-char (point-min))
                  (search-forward "the date")
                  (deltachat-pinned-goto))
                ;; the chat shows, at that message
                (should (eq (window-buffer (selected-window)) buf))
                (set-buffer buf)
                (should (eql (get-text-property (point) 'deltachat-msg) 2))
                (kill-buffer list))
              ;; C-c C-t unpins the message at point; the last one gone, the banner goes
              (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c C-t")) #'deltachat-pin))
              (setf (alist-get 'isPinned (nth 1 deltachat-test--msgs)) t)
              (deltachat-pin)
              (should (equal (nthcdr 1 (assoc "set_pinned_message_state" calls)) '(1 2 :false)))
              (should (equal (deltachat--pinned-banner 80) "1/2 | the place"))
              (setq pinned nil)
              (deltachat--load-info)
              (should-not header-line-format)
              (should-not (deltachat--pinned-banner 80)))
          (kill-buffer buf))))))

(ert-deftest deltachat-test-one-to-one-header-says-when-seen ()
  (deltachat-test--with-server
      (lambda (method _params)
        (pcase method
          ("get_full_chat_by_id" '((name . "Alice") (id . 10) (chatType . "Single") (contactIds . (11))
                                   (canSend . t)))
          ("get_contact" `((id . 11) (isKeyContact . t) (freshness . "Normal")
                           (lastSeen . ,(truncate (float-time)))))
          ("get_message_ids" nil)))
    (let ((buf (deltachat--chat-buffer 1 10 t)))
      (unwind-protect
          (with-current-buffer buf
            (should (equal (deltachat--header-line 50) "Alice  Seen today"))
            (should-not (assoc "get_chat_description" calls)))
        (kill-buffer buf)))))

(ert-deftest deltachat-test-subtitles-as-arcanechat-has-them ()
  (let* ((now (float-time (encode-time (list 0 0 12 15 6 2026 nil -1 nil))))
         (contact (lambda (&rest fields)
                    (let ((c (list (cons 'id 11) (cons 'isKeyContact t) (cons 'freshness "Normal")
                                   (cons 'lastSeen 0) (cons 'address "a@example.org"))))
                      (while fields (setf (alist-get (pop fields) c) (pop fields)))
                      c)))
         (single '((chatType . "Single") (canSend . t) (contactIds . (11))))
         (sub (lambda (full &optional c) (deltachat--subtitle full c now))))
    (should (equal (funcall sub '((chatType . "Group") (contactIds . (1 11 12)))) "3 members"))
    (should (equal (funcall sub '((chatType . "Group") (contactIds . (1)))) "1 member"))
    (should (equal (funcall sub '((chatType . "Group") (contactIds . (11)))) "…"))
    (should (equal (funcall sub '((chatType . "OutBroadcast") (contactIds . (11 12)))) "2 subscribers"))
    (should (equal (funcall sub '((chatType . "OutBroadcast") (contactIds . (11)))) "1 subscriber"))
    (should (equal (funcall sub '((chatType . "InBroadcast") (contactIds . (11)))) "Channel"))
    (should (equal (funcall sub '((chatType . "Mailinglist"))) "Mailing list"))
    (should (equal (funcall sub '((chatType . "Single") (isSelfTalk . t))) "Messages to Self"))
    (should (equal (funcall sub '((chatType . "Single") (isDeviceChat . t))) "Locally generated messages"))
    (should-not (funcall sub '((chatType . "Single") (contactIds . (11))) (funcall contact)))
    (should (equal (funcall sub single (funcall contact 'isBlocked t)) "You blocked the contact"))
    ;; never the address, which is on its way out of Delta Chat
    (should-not (string-match-p "@" (or (funcall sub single (funcall contact 'isKeyContact nil)) "")))
    (should (equal (funcall sub single (funcall contact 'isBot t)) "bot"))
    (should (equal (funcall sub single (funcall contact 'freshness "RecentlySeen")) "Seen recently"))
    (should (equal (funcall sub single (funcall contact)) "Never seen"))
    (cl-flet ((ago (days) (funcall sub single (funcall contact 'lastSeen (truncate (- now (* days 86400)))))))
      (should (equal (ago 0.1) "Seen today"))
      (should (equal (ago 1) "Seen yesterday"))
      (should (equal (ago 4) "Seen within a week"))
      (should (equal (ago 20) "Seen within a month"))
      (should (equal (ago 40) "Seen 1 month ago"))
      (should (equal (ago 100) "Seen 3 months ago"))
      (should (equal (ago 400) "Seen a long time ago")))))

(ert-deftest deltachat-test-drawn-header-description-under-the-name ()
  (let (drawn)
    (with-temp-buffer
      (setq deltachat--info '((name . "Trip") (chatType . "Group") (color . "#2e7d32"))
            deltachat--subtitle "3 members" deltachat--description "Where we go\nand when")
      (cl-letf (((symbol-function 'svg-image) (lambda (svg &rest _) (setq drawn svg) 'image))
                ((symbol-function 'frame-char-height) (lambda (&rest _) 16))
                ((symbol-function 'frame-char-width) (lambda (&rest _) 8))
                ((symbol-function 'window-pixel-width) (lambda (&rest _) 600)))
        (deltachat--header-image)
        (let* ((texts (dom-by-tag drawn 'text))
               ;; the name alone on the first line, the rest on the second
               (lines (mapcar (lambda (node) (cons (dom-attr node 'y) (string-trim (dom-text node)))) texts)))
          (should (equal (cdr (assoc 12 lines)) "Trip"))
          (should (equal (cdr (assoc 28 lines)) "3 members | Where we go and when")))))))

(ert-deftest deltachat-test-letter-avatar-without-an-image ()
  (let (drawn)
    (with-temp-buffer
      (setq deltachat--info '((name . "émile & co") (chatType . "Single") (color . "#2e7d32"))
            deltachat--subtitle "Seen today")
      ;; batch Emacs has characters of one pixel; draw as with a 16 pixel font
      (cl-letf (((symbol-function 'svg-image) (lambda (svg &rest _) (setq drawn svg) 'image))
                ((symbol-function 'frame-char-height) (lambda (&rest _) 16))
                ((symbol-function 'frame-char-width) (lambda (&rest _) 8))
                ((symbol-function 'window-pixel-width) (lambda (&rest _) 600)))
        (deltachat--header-image)
        (let ((text (with-temp-buffer (svg-print drawn) (buffer-string))))
          (should-not (string-match-p "<image" text))
          ;; a square in the chat's color, as high as the two lines, with the letter in white
          (should (string-match-p "<rect [^>]*width=\"\\([0-9]+\\)\" height=\"\\1\"[^>]*fill=\"#2e7d32\"" text))
          (should (string-match-p "<text [^>]*text-anchor=\"middle\"[^>]*fill=\"#ffffff\"[^>]*>[ \n]*&#201;</text>" text))
          ;; the name moves right of it, as with an image
          (should (string-match-p "x=\"[1-9][0-9]+\"[^>]*font-weight=\"bold\"" text))))
      ;; no color, no square
      (setq deltachat--info '((name . "x")) deltachat--header-cache nil)
      (cl-letf (((symbol-function 'svg-image) (lambda (svg &rest _) (setq drawn svg) 'image)))
        (deltachat--header-image)
        (should-not (string-match-p "text-anchor" (with-temp-buffer (svg-print drawn) (buffer-string))))))))

(ert-deftest deltachat-test-drawn-header ()
  (let ((avatar (make-temp-file "avatar" nil ".png" "not really a png"))
        drawn)
    (unwind-protect
        (with-temp-buffer
          (setq deltachat--info '((name . "Trip & Co") (chatType . "Group"))
                deltachat--subtitle "3 members" deltachat--description "Where we go"
                deltachat--avatar avatar)
          (cl-letf (((symbol-function 'svg-image) (lambda (svg &rest _) (setq drawn svg) 'image)))
            (deltachat--header-image)
            (let ((text (with-temp-buffer (svg-print drawn) (buffer-string))))
              (should (string-match-p "<image [^>]*data:image/png;base64," text))
              (should (string-match-p "preserveAspectRatio=\"xMidYMid slice\"" text))
              (should (string-match-p "Trip &amp; Co" text))
              (should (string-match-p "Where we go" text))
              (should (string-match-p "3 members" text)))
            ;; drawn once, then taken from the cache
            (setq drawn nil)
            (deltachat--header-image)
            (should-not drawn)
            (setq deltachat--avatar nil)
            (deltachat--header-image)
            (should-not (string-match-p "<image" (with-temp-buffer (svg-print drawn) (buffer-string))))))
      (delete-file avatar))))

(ert-deftest deltachat-test-the-files-that-come-with-it ()
  ;; the helper, the calls app and the map lie next to deltachat.el
  (dolist (name '("deltachat-webxdc.py" "deltachat-call.html" "maps.xdc"))
    (should (equal (deltachat--file name) (expand-file-name name deltachat--dir))))
  (let ((err (should-error (deltachat--file "nothing-like-this.py") :type 'user-error)))
    (should (string-match-p "not next to deltachat.el" (error-message-string err)))))

(ert-deftest deltachat-test-drop-a-file-into-a-chat ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1)))
        (file (make-temp-file "dropped" nil ".txt" "dropped"))
        (other (make-temp-file "other" nil ".txt" "other"))
        (answer t) asked)
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (let ((buf (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (cl-letf (((symbol-function 'y-or-n-p) (lambda (prompt) (setq asked prompt) answer)))
              (set-window-buffer (selected-window) buf)
              (with-current-buffer buf
                ;; as a file manager drops it: a file URL, to the window of the chat;
                ;; the files of one drop are taken together once it is over
                (should (eq (dnd-handle-one-url (selected-window) 'copy (concat "file://" file)) 'copy))
                (deltachat--take-drop buf)
                (should (equal deltachat--attachment (cons file (file-name-nondirectory file))))
                (should (string-match-p "to send: \\[file dropped.*\\.txt 7\\]" (buffer-string)))
                (should-not (assoc "send_msg" calls))
                (should-not asked)
                (deltachat-discard-attachment)
                ;; several files cannot wait as one attachment: after asking, each goes at once
                (dnd-handle-one-url (selected-window) 'copy (concat "file://" file))
                (dnd-handle-one-url (selected-window) 'copy (concat "file://" other))
                (deltachat--take-drop buf)
                (should (equal asked "Send 2 files to Alice? "))
                (should (equal (mapcar (lambda (c) (alist-get 'file (nth 3 c)))
                                       (seq-filter (lambda (c) (equal (car c) "send_msg")) (reverse calls)))
                               (list file other)))
                (should-not deltachat--attachment)
                ;; newer Emacs hands them over in one go; no sends nothing
                (when (fboundp 'dnd-handle-multiple-urls)
                  (setq calls nil answer nil)
                  (dnd-handle-multiple-urls (selected-window) (list (concat "file://" file) (concat "file://" other)) 'copy)
                  (deltachat--take-drop buf)
                  (should-not (assoc "send_msg" calls))
                  (should-not deltachat--attachment))
                ;; a file that is gone is refused
                (should-error (dnd-handle-one-url (selected-window) 'copy "file:///nonexistent/x.txt")
                              :type 'user-error)))
          (delete-file file)
          (delete-file other)
          (let ((deltachat--process nil)) (kill-buffer buf)))))))

(ert-deftest deltachat-test-a-file-waits-above-the-prompt ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1)))
        (file (make-temp-file "notes" nil ".txt" "the notes")))
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (let ((buf (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (with-current-buffer buf
              (goto-char (point-max))
              (insert "see this")
              (deltachat-attach file)
              ;; nothing is sent yet, the file waits between messages and prompt
              (should-not (assoc "send_msg" calls))
              (should (string-match-p "message 1\n \nto send: \\[file notes.*\\.txt 9\\] \\[Discard\\]\n> see this\\'"
                                      (buffer-string)))
              (should (equal (buffer-substring (point) (point-max)) ""))
              ;; the waiting file cannot be edited, a new message comes above it
              (goto-char (point-min))
              (search-forward "to send")
              (should-error (insert "x") :type 'text-read-only)
              (setq deltachat-test--msgs (append deltachat-test--msgs (list (deltachat-test--msg 2))))
              (deltachat--put-message 2 (deltachat-test--msg 2))
              (should (string-match-p "message 2\n \nto send: " (buffer-string)))
              ;; RET sends text and file together
              (goto-char (point-max))
              (deltachat-return)
              (let ((data (nth 3 (assoc "send_msg" calls))))
                (should (equal (alist-get 'file data) file))
                (should (equal (alist-get 'filename data) (file-name-nondirectory file)))
                (should (equal (alist-get 'text data) "see this")))
              (should-not deltachat--attachment)
              (should-not (string-match-p "to send" (buffer-string)))
              (should (assoc "remove_draft" calls))
              ;; [Discard] takes a file back, and then there is nothing to send
              (deltachat-attach file)
              (goto-char (point-min))
              (search-forward "[Discard]")
              (push-button (match-beginning 0))
              (should-not deltachat--attachment)
              (should-not (string-match-p "to send" (buffer-string)))
              (goto-char (point-max))
              (should-error (deltachat-return) :type 'user-error))
          (kill-buffer buf)
          (delete-file file))))))

(ert-deftest deltachat-test-the-reply-waits-above-the-prompt ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1) (deltachat-test--msg 2 'text "the plan\nin detail")))
        (file (make-temp-file "notes" nil ".txt" "x")))
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (let ((buf (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (with-current-buffer buf
              (goto-char (point-max))
              (insert "agreed")
              (goto-char (point-min))
              (search-forward "the plan")
              (deltachat-reply)
              ;; above the prompt, not in the title bar, in the author's color
              (should-not (string-match-p "repl" (deltachat--header-line 200)))
              (should (string-match-p "message 1\n\\(.*\n\\)+> Alice: the plan \\[Discard\\]\n> agreed\\'"
                                      (buffer-string)))
              (goto-char (point-min))
              (search-forward "> Alice")
              ;; on the background of the area under the messages
              (let ((face (ensure-list (get-text-property (1- (point)) 'face))))
                (should (memq 'deltachat-draft face))
                (should (equal (plist-get (seq-find #'consp face) :foreground) "#aa3300")))
              ;; a file waits below the reply
              (deltachat-attach file)
              (should (string-match-p "> Alice: the plan \\[Discard\\]\nto send: \\[file notes.*\\[Discard\\]\n> agreed\\'"
                                      (buffer-string)))
              ;; the reply's [Discard] cancels only the reply
              (goto-char (point-min))
              (search-forward "the plan [Discard]")
              (push-button (1- (point)))
              (should-not deltachat--quote)
              (should deltachat--attachment)
              (should-not (string-match-p "> Alice: the plan \\[" (buffer-string)))
              ;; sending takes reply and file along and clears both
              (goto-char (point-min))
              (search-forward "the plan")
              (deltachat-reply)
              (goto-char (point-max))
              (deltachat-return)
              (should (eql (alist-get 'quotedMessageId (nth 3 (assoc "send_msg" calls))) 2))
              (should (string-match-p "\n> \\'" (buffer-string)))
              (should-not (string-match-p "\\[Discard\\]" (buffer-string))))
          (kill-buffer buf)
          (delete-file file))))))

(defun deltachat-test--request (type button &optional answer)
  "Open a contact request chat of TYPE, push BUTTON in it; return the calls, the text and whether it lives."
  (let ((request t))
    (deltachat-test--with-server
        (lambda (method _params)
          (pcase method
            ("get_full_chat_by_id" `((name . "Stranger") (id . 10) (chatType . ,type) (canSend . t)
                                     (isContactRequest . ,request) (contactIds . (11))))
            ("get_message_ids" nil)
            ("accept_chat" (setq request nil) nil)))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) answer)))
        (let ((buf (deltachat--chat-buffer 1 10 t)) before)
          (with-current-buffer buf
            (setq before (buffer-string))
            (should-not (string-match-p "request" (deltachat--header-line 200)))
            (goto-char (point-min))
            (search-forward button)
            (push-button (1- (point))))
          (prog1 (list (mapcar #'car calls) before
                       (and (buffer-live-p buf) (with-current-buffer buf (buffer-string))))
            (when (buffer-live-p buf) (let ((deltachat--process nil)) (kill-buffer buf)))))))))

(ert-deftest deltachat-test-contact-request-above-the-prompt ()
  ;; a one-to-one request: accept or block
  (pcase-let ((`(,calls ,before ,after) (deltachat-test--request "Single" "[Accept]")))
    (should (string-match-p "Contact Request \\[Accept\\] \\[Block\\]\n> \\'" before))
    (should (member "accept_chat" calls))
    (should (string-match-p "\\` \n> \\'" after)))
  (pcase-let ((`(,calls ,_ ,after) (deltachat-test--request "Single" "[Block]" t)))
    (should (member "block_chat" calls))
    (should-not after))
  ;; a group request: accept or delete, and no answer keeps it
  (pcase-let ((`(,_ ,before ,_) (deltachat-test--request "Group" "[Accept]")))
    (should (string-match-p "Contact Request \\[Accept\\] \\[Delete\\]\n> \\'" before)))
  (pcase-let ((`(,calls ,_ ,after) (deltachat-test--request "Group" "[Delete]" t)))
    (should (member "delete_chat" calls))
    (should-not after))
  (pcase-let ((`(,calls ,_ ,after) (deltachat-test--request "Group" "[Delete]" nil)))
    (should-not (member "delete_chat" calls))
    (should after)))

(ert-deftest deltachat-test-chat-profile ()
  (let ((members '(1 11 12)) (type "Group") (answer t) (image "/blobs/trip.png") opened files asked)
    (deltachat-test--with-server
        (lambda (method params)
          (pcase method
            ("get_full_chat_by_id"
             (if (equal type "Group")
                 `((name . "Trip") (id . 10) (chatType . "Group") (selfInGroup . t) (color . "#aa3300")
                   (profileImage . ,image) (contactIds . ,members))
               '((name . "Alice") (id . 10) (chatType . "Single") (color . "#aa3300") (canSend . t)
                 (contactIds . (11)))))
            ("get_message_ids" nil)
            ("get_chat_description" "Two days in the hills,\nback on Sunday")
            ("get_contact" '((id . 11) (displayName . "Alice") (status . "Hiking and tea")
                             (freshness . "RecentlySeen")))
            ("get_chatlist_entries" (and (eql (nth 3 params) 11) '(10 30)))
            ("get_chatlist_items_by_entries"
             '((\10 . ((kind . "ChatListItem") (id . 10) (name . "Alice") (summaryText2 . "hi")))
               (\30 . ((kind . "ChatListItem") (id . 30) (name . "Choir") (summaryText2 . "la la")))))
            ("get_contacts_by_ids"
             (cl-loop for id across (nth 1 params)
                      collect (cons (intern (number-to-string id))
                                    (pcase id
                                      (1 '((id . 1) (displayName . "Me") (color . "#123456")))
                                      (11 `((id . 11) (displayName . "Alice") (color . "#aa3300") (isKeyContact . t)
                                            (freshness . "Normal") (lastSeen . ,(truncate (float-time)))))
                                      (12 '((id . 12) (displayName . "Robo") (color . "#0033aa") (isKeyContact . t)
                                            (isBot . t)))))))
            ("remove_contact_from_chat" (setq members (delete (nth 2 params) members)) nil)
            ("create_chat_by_contact_id" 44)
            ("get_chat_securejoin_qr_code"
             (if (equal type "Group") "https://i.delta.chat/#trip" (error "Can't generate SecureJoin QR code")))
            ("get_chat_securejoin_qr_code_svg"
             '("https://i.delta.chat/#trip" "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"10\" height=\"10\"/>"))))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (prompt) (setq asked prompt) answer))
                ((symbol-function 'deltachat-open-chat) (lambda (a c) (setq opened (list a c))))
                (deltachat-open-file-function (lambda (file) (push file files))))
        (let ((chat (deltachat--chat-buffer 1 10 t)))
          (unwind-protect
              (progn
                (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c C-n")) #'deltachat-chat-profile))
                (should-not (fboundp 'deltachat-members))
                (let ((buf (with-current-buffer chat (deltachat-chat-profile))))
                  (with-current-buffer buf
                    (should (equal (buffer-name) "*dc profile: Trip*"))
                    ;; the image, name, subtitle and description, then the members
                    (should (string-match-p
                             "\\`\\[image\\]\nTrip\n3 members\n\nTwo days in the hills,\nback on Sunday\n\nMembers\n"
                             (buffer-string)))
                    (should (string-match-p "Alice +Seen today" (buffer-string)))
                    (should (string-match-p "Robo +bot" (buffer-string)))
                    ;; the cursor goes onto the lines over the members, RET on the image opens it
                    (goto-char (point-min))
                    (should (equal (tabulated-list-get-id) '(:top avatar)))
                    (deltachat-chat-profile-open)
                    (should (equal files '("/blobs/trip.png")))
                    (forward-line 1)
                    (should (tabulated-list-get-id))
                    (should-error (deltachat-chat-profile-remove) :type 'user-error)
                    ;; i shows a member's profile, RET opens the chat with the member
                    (search-forward "Alice")
                    (should (eq (lookup-key deltachat-chat-profile-mode-map "i") #'deltachat-contact-profile))
                    (with-current-buffer (deltachat-contact-profile)
                      (should (equal (buffer-name) "*dc profile: Alice*"))
                      (should (string-match-p "\\`Alice\nSeen recently\n\nHiking and tea\n" (buffer-string)))
                      (kill-buffer))
                    (set-buffer buf)
                    (deltachat-chat-profile-open)
                    (should (equal opened '(1 44)))
                    ;; d removes, after asking, and the list follows
                    (goto-char (point-min))
                    (search-forward "Robo")
                    (deltachat-chat-profile-remove)
                    (should (equal (nthcdr 1 (assoc "remove_contact_from_chat" calls)) '(1 10 12)))
                    (should (string-match-p "2 members" (buffer-string)))
                    (should-not (string-match-p "Robo" (buffer-string)))
                    ;; not myself: that is leaving
                    (goto-char (point-min))
                    (search-forward "Me  ")
                    (should (eql (tabulated-list-get-id) 1))
                    (should-error (deltachat-chat-profile-remove) :type 'user-error)
                    ;; d on a region removes its members, all after one question, but me
                    (setq members (list 1 11 12) calls nil)
                    (deltachat-chat-profile-refresh)
                    (goto-char (point-min))
                    (search-forward "Me  ")
                    (set-mark (point))
                    (search-forward "Robo")
                    (activate-mark)
                    (deltachat-chat-profile-remove)
                    (should (equal asked "Remove Alice, Robo from this chat? "))
                    (should (equal (seq-filter (lambda (c) (equal (car c) "remove_contact_from_chat")) (reverse calls))
                                   '(("remove_contact_from_chat" 1 10 11) ("remove_contact_from_chat" 1 10 12))))
                    (should-not (use-region-p))
                    (should (equal (seq-filter #'integerp (mapcar #'car tabulated-list-entries)) '(1)))
                    ;; a region of only me removes nobody
                    (goto-char (point-min))
                    (search-forward "Me  ")
                    (set-mark (line-beginning-position))
                    (activate-mark)
                    (should-error (deltachat-chat-profile-remove) :type 'user-error)
                    (deactivate-mark)
                    ;; without an image and a display for one, the name is on top
                    (setq image nil)
                    (deltachat-chat-profile-refresh)
                    (should (string-match-p "\\`Trip\n" (buffer-string)))
                    (goto-char (point-min))
                    (deltachat-chat-profile-open)
                    (should (equal files '("/blobs/trip.png")))
                    ;; I shows the invite QR code
                    (should (eq (lookup-key deltachat-chat-profile-mode-map "I") #'deltachat-chat-profile-invite-link))
                    (with-current-buffer (deltachat-chat-profile-invite-link)
                      (should (equal (buffer-name) "*dc invite: Trip*"))
                      (should (string-match-p "Scan this to join Trip" (buffer-string)))
                      (kill-buffer))
                    (kill-buffer)))
                ;; a one-to-one chat: the contact's bio, then the chats in common
                (setq type "Single")
                (with-current-buffer chat
                  (deltachat--load-info)
                  (with-current-buffer (deltachat-chat-profile)
                    (should (string-match-p
                             "\\`Alice\nSeen recently\n\nHiking and tea\n\nChats in common\n.*Alice +hi\n.*Choir +la la\n\\'"
                             (buffer-string)))
                    (should-error (deltachat-chat-profile-remove) :type 'user-error)
                    (should-error (deltachat-chat-profile-add) :type 'user-error)
                    (should-error (deltachat-chat-profile-invite-link) :type 'user-error)
                    (goto-char (point-min))
                    (search-forward "Choir")
                    (should-error (deltachat-contact-profile) :type 'user-error)
                    (deltachat-chat-profile-open)
                    (should (equal opened '(1 30)))
                    ;; q closes the profile, not only its window
                    (should (eq (lookup-key deltachat-chat-profile-mode-map "q") #'deltachat-close))
                    (let ((profile (current-buffer)))
                      (deltachat-close)
                      (should-not (buffer-live-p profile))))))
            (let ((deltachat--process nil)) (kill-buffer chat))))))))

(ert-deftest deltachat-test-q-closes-the-buffer ()
  ;; every buffer but the chat list, which holds the connection, and the chats
  (dolist (map (list deltachat-pinned-mode-map deltachat-found-mode-map
                     deltachat-relays-mode-map deltachat-proxies-mode-map deltachat-config-mode-map
                     deltachat-qr-mode-map deltachat-app-store-mode-map deltachat-contact-pick-mode-map
                     deltachat-chat-profile-mode-map deltachat-media-mode-map
                     deltachat-reactions-mode-map deltachat-picker-mode-map))
    (should (eq (lookup-key map "q") #'deltachat-close)))
  ;; the search inherits it from the pinned messages
  (with-temp-buffer (deltachat-search-mode) (should (eq (key-binding "q") #'deltachat-close)))
  (should-not (eq (lookup-key deltachat-list-mode-map "q") #'deltachat-close))
  (let ((buf (deltachat--with-text-buffer "*dc test text*" (insert "hi"))))
    (with-current-buffer buf
      (should (eq (key-binding "q") #'deltachat-close))
      (deltachat-close))
    (should-not (buffer-live-p buf)))
  (let ((buf (deltachat--show-error "no network")))
    (should (eq (with-current-buffer buf (key-binding "q")) #'deltachat-close))
    (kill-buffer buf)))

(ert-deftest deltachat-test-disappearing-timer-in-the-title ()
  (let ((timer 3600))
    (deltachat-test--with-server
        (lambda (method _params)
          (pcase method
            ("get_full_chat_by_id" `((name . "Trip") (id . 10) (chatType . "Group") (selfInGroup . t)
                                     (contactIds . (1 11)) (ephemeralTimer . ,timer)))
            ("get_message_ids" nil)))
      (let ((chat (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (with-current-buffer chat
              (should (string-prefix-p "Trip [auto-delete: 1 hour]  2 members" (deltachat--header-line 200)))
              (with-current-buffer (deltachat-chat-profile)
                (should (string-match-p "^Trip \\[auto-delete: 1 hour\\]\n2 members\n" (buffer-string)))
                (kill-buffer))
              ;; any other time in its largest whole unit, and off shows nothing
              (setq timer 7200)
              (deltachat--load-info)
              (should (string-prefix-p "Trip [auto-delete: 2 hours]" (deltachat--header-line 200)))
              (setq timer 90)
              (deltachat--load-info)
              (should (string-prefix-p "Trip [auto-delete: 90 seconds]" (deltachat--header-line 200)))
              (setq timer 0)
              (deltachat--load-info)
              (should (string-prefix-p "Trip  2 members" (deltachat--header-line 200)))
              (should (equal (deltachat--timer-label 3024000) "after 5 weeks")))
          (let ((deltachat--process nil)) (kill-buffer chat)))))))

(ert-deftest deltachat-test-add-members-with-a-picker ()
  (let ((members '(1 11)))
    (deltachat-test--with-server
        (lambda (method params)
          (let ((all '(((id . 11) (displayName . "Alice") (color . "#aa3300") (isKeyContact . t))
                       ((id . 12) (displayName . "Bob") (color . "#0033aa") (isKeyContact . t))
                       ((id . 13) (displayName . "Carol") (color . "#7b1fa2") (isKeyContact . t)))))
            (pcase method
              ("get_full_chat_by_id" `((name . "Choir") (id . 10) (chatType . "Group") (selfInGroup . t)
                                       (contactIds . ,members)))
              ("get_message_ids" nil)
              ("get_contacts" all)
              ("get_contacts_by_ids"
               (cl-loop for id across (nth 1 params)
                        collect (cons (intern (number-to-string id))
                                      (or (seq-find (lambda (c) (eql (alist-get 'id c) id)) all)
                                          '((id . 1) (displayName . "Me"))))))
              ("add_contact_to_chat" (setq members (append members (list (nth 2 params)))) nil))))
      (let ((chat (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (let ((profile (with-current-buffer chat (deltachat-chat-profile))))
              (with-current-buffer profile
                (should (eq (lookup-key deltachat-chat-profile-mode-map "a") #'deltachat-chat-profile-add))
                (let ((picker (deltachat-chat-profile-add)))
                  (with-current-buffer picker
                    (should (equal (buffer-name) "*dc add to: Choir*"))
                    ;; only contacts not in the chat yet
                    (should (equal (mapcar #'car tabulated-list-entries) '(12 13)))
                    ;; mark both, unmark and mark again, then add them in one go
                    (goto-char (point-min))
                    (deltachat-picker-mark)
                    (deltachat-picker-mark)
                    (should (string-match-p "^\\* *Bob" (buffer-string)))
                    (should (string-match-p "^\\* *Carol" (buffer-string)))
                    (forward-line -1)
                    (deltachat-picker-unmark)
                    (should-not (string-match-p "^\\* *Carol" (buffer-string)))
                    (forward-line -1)
                    (deltachat-picker-mark)
                    (deltachat-picker-add))
                  (should-not (buffer-live-p picker)))
                (should (equal (cl-remove-if-not (lambda (c) (equal (car c) "add_contact_to_chat")) (reverse calls))
                               '(("add_contact_to_chat" 1 10 12) ("add_contact_to_chat" 1 10 13))))
                (should (equal (seq-filter #'integerp (mapcar #'car tabulated-list-entries)) '(1 11 12 13)))
                ;; nobody left means no picker
                (should-error (deltachat-chat-profile-add) :type 'user-error)
                (kill-buffer)))
          (let ((deltachat--process nil)) (kill-buffer chat)))))))

(ert-deftest deltachat-test-discarding-puts-the-cursor-back-in-the-input ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1)))
        (file (make-temp-file "notes" nil ".txt" "x")))
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (let ((buf (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (with-current-buffer buf
              (goto-char (point-max))
              (insert "half typed")
              (goto-char (point-min))
              (search-forward "message 1")
              (deltachat-reply)
              (deltachat-attach file)
              (dolist (discard (list "to send: " "> Alice"))
                (goto-char (point-min))
                (search-forward discard)
                (search-forward "[Discard]")
                (backward-char 2)
                (push-button)
                (should (= (point) (point-max)))
                (should (equal (buffer-substring deltachat--input-marker (point)) "half typed"))))
          (kill-buffer buf)
          (delete-file file))))))

(ert-deftest deltachat-test-attaching-leaves-the-cursor-in-the-input ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1)))
        (file (make-temp-file "notes" nil ".txt" "x")))
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (let ((buf (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (with-current-buffer buf
              ;; nothing typed yet: typing right after attaching goes into the input
              (goto-char (point-max))
              (deltachat-attach file)
              (should (= (point) (point-max)))
              (insert "about the file")
              (should (equal (buffer-substring deltachat--input-marker (point-max)) "about the file"))
              ;; the cursor somewhere else in the input goes to its end too
              (deltachat-discard-attachment)
              (goto-char (+ deltachat--input-marker 3))
              (deltachat-attach file)
              (should (= (point) (point-max)))
              ;; and from up in the messages
              (deltachat-discard-attachment)
              (goto-char (point-min))
              (deltachat-attach file)
              (should (= (point) (point-max))))
          (kill-buffer buf)
          (delete-file file))))))

(ert-deftest deltachat-test-quotes-lead-to-the-quoted-message ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs
         (list (deltachat-test--msg 1 'text "the original")
               (deltachat-test--msg 2 'text "in between")
               (deltachat-test--msg 3 'text "my answer"
                                    'quote '((kind . "WithMessage") (messageId . 1) (chatId . 10)
                                             (authorDisplayName . "Alice") (text . "the original")))
               (deltachat-test--msg 4 'text "a plain one"
                                    'quote '((kind . "JustText") (text . "said somewhere"))))))
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (cl-letf (((symbol-function 'deltachat-open-chat)
                 (lambda (a c) (should (equal (list a c) '(1 10))) (deltachat--chat-buffer a c t))))
        (let ((buf (deltachat--chat-buffer 1 10 t)))
          (unwind-protect
              (with-current-buffer buf
                (set-window-buffer (selected-window) buf)
                ;; RET on the quote in message 3 goes to message 1
                (goto-char (point-min))
                (search-forward "> Alice: the orig")
                (deltachat-return)
                (should (eql (get-text-property (point) 'deltachat-msg) 1))
                ;; a click does too
                (goto-char (point-min))
                (search-forward "> Alice: the orig")
                (let ((pos (point)))
                  (goto-char (point-min))
                  (deltachat-goto-quote (list 'mouse-1 (list (selected-window) pos '(0 . 0) 0))))
                (should (eql (get-text-property (point) 'deltachat-msg) 1))
                ;; a quote without its message stays text: RET stays there
                (goto-char (point-min))
                (search-forward "said some")
                (let ((here (point)))
                  (deltachat-return)
                  (should (= (point) here)))
                ;; the reply waiting above the prompt leads to its message as well
                (goto-char (point-min))
                (search-forward "in between")
                (deltachat-reply)
                (goto-char deltachat--prompt-marker)
                (forward-char 3)
                (deltachat-return)
                (should (eql (get-text-property (point) 'deltachat-msg) 2)))
            (kill-buffer buf)))))))

(ert-deftest deltachat-test-reply-privately ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1 'text "group plans")
                                    (deltachat-test--msg 2 'fromId 1 'text "mine")))
        (type "Group") opened)
    (deltachat-test--with-server
        (let ((answers (deltachat-test--answers 'deltachat-test--msgs)))
          (lambda (method params)
            (pcase method
              ("get_full_chat_by_id" `((name . ,(if (eql (nth 1 params) 10) "Trip" "Alice"))
                                       (id . ,(nth 1 params))
                                       (chatType . ,(if (eql (nth 1 params) 10) type "Single"))))
              ("create_chat_by_contact_id" (should (equal params '(1 11))) 33)
              (_ (funcall answers method params)))))
      (cl-letf (((symbol-function 'deltachat-open-chat)
                 (lambda (a c) (setq opened (list a c)) (set-buffer (deltachat--chat-buffer a c t)))))
        (let ((group (deltachat--chat-buffer 1 10 t)) private)
          (unwind-protect
              (with-current-buffer group
                (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c M-r")) #'deltachat-reply-privately))
                ;; on Alice's message in the group: her private chat opens, quoting it
                (goto-char (point-min))
                (search-forward "group plans")
                (deltachat-reply-privately)
                (should (equal opened '(1 33)))
                (setq private (deltachat--chat-buffer 1 33))
                (should-not deltachat--quote)
                (with-current-buffer private
                  (should (eql deltachat--quote 1))
                  (should (string-match-p "> Alice: group plans \\[Discard\\]\n> \\'" (buffer-string)))
                  ;; the reply's link leads back to the group
                  (setq opened nil)
                  (goto-char deltachat--prompt-marker)
                  (forward-char 3)
                  (deltachat-return)
                  (should (equal opened '(1 10))))
                ;; my own message has nobody to reply to privately
                (with-current-buffer group
                  (goto-char (point-min))
                  (search-forward "me: mine")
                  (should-error (deltachat-reply-privately) :type 'user-error)))
            (kill-buffer group)
            (when (buffer-live-p private) (kill-buffer private))))))))

(ert-deftest deltachat-test-chat-settings ()
  (let ((type "Group") (name "Trip") (description "old plans") (timer 0) answers offered prompts)
    (deltachat-test--with-server
        (lambda (method params)
          (pcase method
            ("get_full_chat_by_id" `((name . ,name) (id . 10) (chatType . ,type) (contactIds . (1 11))
                                     (ephemeralTimer . ,timer) (canSend . t)))
            ("get_chat_description" description)
            ("get_message_ids" nil)
            ("set_chat_name" (setq name (nth 2 params)) nil)
            ("set_chat_description" (setq description (nth 2 params)) nil)
            ("set_chat_ephemeral_timer" (setq timer (nth 2 params)) nil)
            ("change_contact_name" nil)))
      (cl-letf (((symbol-function 'read-multiple-choice)
                 (lambda (prompt choices &rest _) (push (cons prompt (mapcar #'cadr choices)) offered)
                   (assq (pop answers) choices)))
                ((symbol-function 'read-string)
                 (lambda (prompt initial &rest _) (push (cons prompt initial) prompts) (pop answers))))
        (let ((buf (deltachat--chat-buffer 1 10 t)))
          (unwind-protect
              (with-current-buffer buf
                (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c C-v")) #'deltachat-chat-settings))
                ;; the name, offered with the old one to edit
                (setq answers (list ?n "Summer trip"))
                (deltachat-chat-settings)
                (should (equal (car offered) '("Change Trip (disappearing messages off):"
                                               "name" "description" "disappearing messages" "cancel")))
                (should (equal (cdar prompts) "Trip"))
                (should (equal name "Summer trip"))
                (should (string-prefix-p "Summer trip" (deltachat--header-line 80)))
                ;; the description
                (setq answers (list ?d "new plans"))
                (deltachat-chat-settings)
                (should (equal (cdar prompts) "old plans"))
                (should (equal description "new plans"))
                ;; disappearing messages after one day, then off again
                (setq answers (list ?t ?d))
                (deltachat-chat-settings)
                (should (equal timer 86400))
                ;; the question shows what is set now; cancel changes nothing
                (setq answers (list ?c) calls nil)
                (deltachat-chat-settings)
                (should (string-match-p "disappearing messages after 1 day" (car (car offered))))
                (should-not (seq-filter (lambda (c) (string-prefix-p "set_" (car c))) calls))
                (setq answers (list ?t ?o))
                (deltachat-chat-settings)
                (should (equal timer 0))
                ;; a one-to-one chat renames the contact, and has no description
                (setq type "Single" answers (list ?n "Ally"))
                (deltachat--load-info)
                (deltachat-chat-settings)
                (should-not (member "description" (cdr (car offered))))
                (should (equal (cdr (assoc "change_contact_name" calls)) '(1 11 "Ally")))
                ;; an empty name takes the alias away, so it is allowed here
                (setq answers (list ?n "  ") calls nil)
                (deltachat-chat-settings)
                (should (equal (cdr (assoc "change_contact_name" calls)) '(1 11 "")))
                (should (string-match-p "empty" (car (car prompts))))
                ;; but not for a group
                (setq type "Group" answers (list ?n ""))
                (deltachat--load-info)
                (should-error (deltachat-chat-settings) :type 'user-error))
            (kill-buffer buf)))))))

(ert-deftest deltachat-test-drafts-are-kept-in-core ()
  (defvar deltachat-test--msgs)
  (let* ((deltachat-test--msgs (list (deltachat-test--msg 1)))
         (answers (deltachat-test--answers 'deltachat-test--msgs))
         (file (make-temp-file "plan" nil ".txt" "x"))
         draft)
    (deltachat-test--with-server
        ;; as core keeps a draft: the file in its blobs, the quote with core's summary
        (lambda (method params)
          (pcase method
            ("get_draft" draft)
            ("misc_set_draft"
             (setq draft `((id . 99) (text . ,(and (stringp (nth 2 params)) (nth 2 params)))
                           (file . ,(and (stringp (nth 3 params)) "/blobs/plan-copy.txt"))
                           (fileName . ,(and (stringp (nth 4 params)) (nth 4 params)))
                           (viewType . "File")
                           (quote . ,(if (integerp (nth 5 params))
                                         `((kind . "WithMessage") (messageId . ,(nth 5 params))
                                           (authorDisplayName . "Alice") (authorDisplayColor . "#aa3300")
                                           (text . "core's summary") (chatId . 10))
                                       '((kind . "NoQuote"))))))
             nil)
            ("remove_draft" (setq draft nil) nil)
            (_ (funcall answers method params))))
      (unwind-protect
          (progn
            ;; closing a chat keeps what was typed, the reply and the file
            (with-current-buffer (deltachat--chat-buffer 1 10 t)
              (goto-char (point-max))
              (insert "half written")
              (search-backward "message 1")
              ;; the reply goes into the draft at once, and shows as core has it
              (setq calls nil)
              (deltachat-reply)
              (should (equal (cdr (assoc "misc_set_draft" calls)) '(1 10 "half written" :null :null 1 :null)))
              (should (string-match-p "> Alice: core's summary \\[Discard\\]" (buffer-string)))
              ;; so does the file: from core's copy of it
              (deltachat-attach file)
              (should (equal (cdr (assoc "misc_set_draft" calls))
                             (list 1 10 "half written" file (file-name-nondirectory file) 1 :null)))
              (should (equal deltachat--attachment (cons "/blobs/plan-copy.txt" (file-name-nondirectory file))))
              (kill-buffer))
            ;; opening it brings them back
            (setf (alist-get 'fileName draft) "plan.txt")
            (with-current-buffer (deltachat--chat-buffer 1 10 t)
              (should (equal (buffer-substring deltachat--input-marker (point-max)) "half written"))
              (should (eql (point) (point-max)))
              (should (equal deltachat--attachment (cons "/blobs/plan-copy.txt" "plan.txt")))
              (should (eql deltachat--quote 1))
              (should (string-match-p "to send: \\[file plan.txt" (buffer-string)))
              ;; an empty chat leaves no draft
              (deltachat--set-attachment nil)
              (setq deltachat--quote nil)
              (let ((inhibit-read-only t)) (delete-region deltachat--input-marker (point-max)))
              (setq calls nil)
              (kill-buffer))
            (should (assoc "remove_draft" calls))
            (should-not (assoc "misc_set_draft" calls)))
        (delete-file file)))))

(ert-deftest deltachat-test-revert-draws-the-chat-anew ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1))))
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (let ((buf (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (with-current-buffer buf
              (goto-char (point-max))
              (insert "typing")
              (setf (alist-get 'text (car deltachat-test--msgs)) "changed")
              (revert-buffer nil t)
              (should (string-match-p "Alice: changed\n \n> typing\\'" (buffer-string))))
          (kill-buffer buf))))))

(ert-deftest deltachat-test-message-updates-in-place ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1 'fromId 1 'state 20) (deltachat-test--msg 2))))
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (let ((buf (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (with-current-buffer buf
              (goto-char (point-max))
              (insert "draft")
              (setf (alist-get 'state (car deltachat-test--msgs)) 28)
              (deltachat-test--event "MsgRead" 'chatId 10 'msgId 1)
              (deltachat--flush)
              (should (string-match-p "\\`.*me: message 1 ✓✓\n.*message 2\n \n> draft\\'" (buffer-string)))
              ;; a deleted message goes away
              (deltachat--put-message 2 nil)
              (should-not (string-match-p "message 2" (buffer-string)))
              ;; a hidden one, like a reaction, does not show; a new one appears
              ;; above the prompt, and the input stays
              (deltachat--put-message 3 (deltachat-test--msg 3))
              (should (string-match-p "message 1 ✓✓\n \n> draft\\'" (buffer-string)))
              (setq deltachat-test--msgs (append deltachat-test--msgs (list (deltachat-test--msg 3))))
              (deltachat--put-message 3 (deltachat-test--msg 3))
              (should (string-match-p "message 3\n \n> draft\\'" (buffer-string))))
          (kill-buffer buf))))))

(ert-deftest deltachat-test-another-accounts-dir-for-a-while ()
  "C-u M-x deltachat asks for the server and the accounts directory, the
ones set offered, and saves nothing; Delta Chat on another one is closed."
  (let* ((deltachat-rpc-server "/opt/dc/deltachat-rpc-server")
         (deltachat-config-dir "/home/me/dc/")
         (deltachat--process nil)
         defaults saved closed listed (running nil) (answer-dir "/tmp/other-dc/"))
    (cl-letf (((symbol-function 'deltachat--server-program) (lambda () deltachat-rpc-server))
              ((symbol-function 'read-file-name)
               (lambda (_p _dir default &rest _) (push (cons 'program default) defaults) default))
              ((symbol-function 'read-directory-name)
               (lambda (_p _dir default &rest _) (push (cons 'dir default) defaults) answer-dir))
              ((symbol-function 'file-executable-p) #'always)
              ((symbol-function 'deltachat--runs-p) #'always)
              ((symbol-function 'process-live-p) (lambda (_) running))
              ((symbol-function 'yes-or-no-p) #'always)
              ((symbol-function 'deltachat--close-everything) (lambda () (setq closed t)))
              ((symbol-function 'customize-save-variable) (lambda (&rest args) (push args saved)))
              ((symbol-function 'deltachat--maybe-network) #'ignore)
              ((symbol-function 'deltachat-list) (lambda () (setq listed t))))
      ;; plain M-x asks nothing
      (deltachat)
      (should listed)
      (should-not defaults)
      ;; with C-u, the ones set are offered, and the answers used, not saved
      (deltachat '(4))
      (should (equal (alist-get 'program defaults) "/opt/dc/deltachat-rpc-server"))
      (should (equal (alist-get 'dir defaults) "/home/me/dc/"))
      (should (equal deltachat-config-dir "/tmp/other-dc/"))
      (should-not saved)
      (should-not closed)
      ;; running on one directory, another closes it first; the same does not
      (setq running t answer-dir "/tmp/third-dc/")
      (deltachat '(4))
      (should closed)
      (should (equal deltachat-config-dir "/tmp/third-dc/"))
      (setq closed nil)
      (deltachat '(4))
      (should-not closed)
      (should-not saved))))

(ert-deftest deltachat-test-app-lines-survive-a-filter-run-within ()
  "Handling a line can wait for core, and Emacs then reads more of the app's
output, running the filter again inside: no line is cut or reordered."
  (let (filter lines (deltachat-webxdc-python '("/usr/bin/python3")))
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args) (setq filter (plist-get args :filter))
                 (make-pipe-process :name "fake-app" :noquery t))))
      (let ((proc (deltachat--start-window
                   "dc-app test" "/x.xdc" '((title . "T"))
                   (lambda (_proc line)
                     (push line lines)
                     ;; the rest arrives while the first line is handled
                     (when (equal line "first")
                       (funcall filter nil "big part two\nthird\n")))
                   #'ignore)))
        (unwind-protect
            (progn
              (funcall filter nil "first\nbig part one ")
              (should (equal (reverse lines) '("first" "big part one big part two" "third"))))
          (delete-process proc))))))

(ert-deftest deltachat-test-app-update-with-emoji ()
  "An update with emoji and umlauts reaches core as text, which goes into the
request as any other: on Emacs 30 and later JSON comes out as bytes."
  (let (calls)
    (cl-letf (((symbol-function 'deltachat-call) (lambda (method params &rest _) (push (cons method params) calls))))
      (deltachat--app-message 1 5 "{\"op\":\"sendUpdate\",\"update\":{\"payload\":{\"t\":\"Grüße 😀 \\ud83c\\udf89\"}},\"descr\":\"😀 voted\"}")
      (let ((params (cdr (assoc "send_webxdc_status_update" calls))))
        (should (equal (nth 2 params) "{\"payload\":{\"t\":\"Grüße 😀 🎉\"}}"))
        (should (equal (nth 3 params) "😀 voted"))
        ;; and the request with it can be written
        (should (stringp (json-serialize (vconcat params))))))))

(ert-deftest deltachat-test-paste-text-as-a-file ()
  (let ((kill-ring nil) (interprogram-paste-function nil) attached)
    (cl-letf (((symbol-function 'deltachat-attach) (lambda (file) (setq attached file))))
      (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c M-t")) #'deltachat-paste-text-file))
      (should-error (deltachat-paste-text-file) :type 'user-error)
      (kill-new (propertize "a long log\nwith 😀 and ü\n" 'face 'bold))
      (deltachat-paste-text-file)
      (unwind-protect
          (progn
            (should (equal (file-name-nondirectory attached) "paste.txt"))
            ;; the text as it was, in UTF-8, without its faces
            (should (equal (with-temp-buffer (set-buffer-multibyte nil)
                                             (insert-file-contents-literally attached) (buffer-string))
                           (encode-coding-string "a long log\nwith 😀 and ü\n" 'utf-8))))
        (delete-directory (file-name-directory attached) t)))))

(ert-deftest deltachat-test-the-keys-of-a-buffer ()
  "? shows the keys of the buffer, each with what it does, and the next key
closes them; in a chat ? is typed, C-c ? shows them."
  (should (eq (lookup-key deltachat-list-mode-map "?") #'deltachat-keys))
  (should (eq (lookup-key deltachat-media-mode-map "?") #'deltachat-keys))
  (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c ?")) #'deltachat-keys))
  (should-not (eq (lookup-key deltachat-chat-mode-map "?") #'deltachat-keys))
  (let (on-exit)
    (cl-letf (((symbol-function 'set-transient-map) (lambda (_map _keep exit) (setq on-exit exit))))
      (with-temp-buffer
        (deltachat-list-mode)
        (deltachat-keys)
        (let ((keys (get-buffer "*dc keys*")))
          (should (get-buffer-window keys))
          (with-current-buffer keys
            (should (string-match-p "\\_<l leave the group" (buffer-string)))
            (should (string-match-p "RET open the chat" (buffer-string)))
            ;; only the keys of deltachat.el, not of the modes it builds on
            (should-not (string-match-p "S sort" (buffer-string)))
            (should-not (string-match-p "deltachat-keys\\|keys of this buffer" (buffer-string))))
          (funcall on-exit)
          (should-not (buffer-live-p keys))))
      ;; a chat: its C-c keys, one line for a command with two keys; the
      ;; frame split, as it mostly is
      (split-window)
      (with-temp-buffer
        (deltachat-chat-mode)
        (deltachat-keys)
        (with-current-buffer "*dc keys*"
          (should (string-match-p "C-c M-w copy the text of the message" (buffer-string)))
          (should (string-match-p "S-<return>, M-RET insert a newline" (buffer-string))))
        (funcall on-exit))
      (delete-other-windows))))

(ert-deftest deltachat-test-back-to-a-chat-redrawn-meanwhile ()
  "Back in a chat drawn anew while another buffer was in its window, point
is in the input again, where it was."
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1) (deltachat-test--msg 2))))
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (let ((buf (deltachat--chat-buffer 1 10 t)) (other (get-buffer-create " other")))
        (unwind-protect
            (progn
              (switch-to-buffer buf)
              (goto-char (point-max))
              (insert "half typed")
              (backward-char 5)
              (switch-to-buffer other)
              (with-current-buffer buf (deltachat--render))
              (switch-to-buffer buf)
              (should (= (point) (- (point-max) 5)))
              (should (equal (buffer-substring-no-properties deltachat--input-marker (point)) "half ")))
          (kill-buffer other)
          (let ((deltachat--process nil)) (kill-buffer buf)))))))

(ert-deftest deltachat-test-buttons-drawn-as-buttons ()
  "In a graphical Emacs buttons are drawn as Customize draws them, without
brackets; in a terminal they are [Label]."
  (let ((graphic nil))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) graphic))
              ((symbol-function 'facep) (lambda (f) (or (eq f 'custom-button) (get f 'face-defface-spec)))))
      (let ((b (deltachat--button "Discard" 'action #'ignore)))
        (should (equal (substring-no-properties b) "[Discard]"))
        (should (eq (get-text-property 0 'face b) 'button)))
      (setq graphic t)
      (let ((b (deltachat--button "Discard" 'action #'ignore))
            (mine (deltachat--reaction-button 1 '((emoji . "👍") (count . 2) (isFromSelf . t))))
            (theirs (deltachat--reaction-button 1 '((emoji . "🎉") (count . 1) (isFromSelf)))))
        (should (equal (substring-no-properties b) "Discard"))
        (should (eq (get-text-property 0 'face b) 'custom-button))
        (should (equal (substring-no-properties theirs) "🎉\u00a01"))
        (should (eq (get-text-property 0 'face theirs) 'custom-button))
        ;; my reaction stands out
        (should (equal (get-text-property 0 'face mine) '(bold custom-button)))))))

(ert-deftest deltachat-test-save-one-file-into-a-directory ()
  "A file saved into a directory gets its own name, not the one core keeps it under."
  (defvar deltachat-test--msgs)
  (let* ((dir (make-temp-file "deltachat-save" t))
         (blob (expand-file-name "4f1c9a2b.pdf" dir))
         (target (expand-file-name "out/" dir))
         (deltachat-test--msgs (list (deltachat-test--msg 1 'text "" 'viewType "File" 'file blob
                                                          'fileName "report.pdf" 'fileBytes 4))))
    (write-region "data" nil blob nil 'silent)
    (make-directory target)
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (let ((buf (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (with-current-buffer buf
              (goto-char (point-min))
              (search-forward "report.pdf")
              (deltachat-save-attachment target)
              (should (equal (directory-files target nil "pdf") '("report.pdf"))))
          (let ((deltachat--process nil)) (kill-buffer buf))
          (delete-directory dir t))))))

(ert-deftest deltachat-test-back-to-a-chat-whose-prompt-was-redrawn ()
  "The input empty, as after sending: back in the chat, after its prompt was
drawn anew meanwhile, as every new message has it, point is in the input."
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1))))
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (let ((buf (deltachat--chat-buffer 1 10 t)) (other (get-buffer-create " other")))
        (unwind-protect
            (progn
              (switch-to-buffer buf)
              (goto-char (point-max))
              (let ((side (split-window)))
                ;; a second window on the chat, also at the input
                (set-window-point side (point-max))
                (switch-to-buffer other)
                (with-current-buffer buf (deltachat--draw-prompt))
                (should (= (window-point side) (with-current-buffer buf (point-max))))
                (delete-window side))
              (switch-to-buffer buf)
              (should (= (point) (point-max))))
          (kill-buffer other)
          (let ((deltachat--process nil)) (kill-buffer buf)))))))

(ert-deftest deltachat-test-renamed-profile-not-overtaken-by-an-old-load ()
  "A list load started before a rename and answered after the newer one
does not bring the old name back."
  (let* ((name "Fay") queue
         (answer (lambda (method _params)
                   (pcase method
                     ("get_all_account_ids" '(1))
                     ("get_account_info" `((kind . "Configured") (displayName . ,name)))
                     (_ nil))))
         (pump (lambda (&optional keep)
                 ;; answer all that is waiting but KEEP, in order, also what the answers ask
                 (let (call)
                   (while (setq call (seq-find (lambda (c) (not (eq c keep))) (reverse queue)))
                     (setq queue (delq call queue))
                     (funcall (nth 2 call) (nth 3 call)))))))
    (cl-letf (((symbol-function 'deltachat-call)
               ;; the server answers as things are when asked, later
               (lambda (method params &optional callback _errback)
                 (when callback (push (list method params callback (funcall answer method params)) queue))))
              ((symbol-function 'deltachat-call-sync) (lambda (method params &rest _) (funcall answer method params)))
              ((symbol-function 'process-live-p) #'always)
              ((symbol-function 'deltachat--visible-p) #'always))
      (let ((deltachat--accounts nil) (deltachat--account-infos (make-hash-table))
            (list (get-buffer-create "*deltachat*")))
        (unwind-protect
            (with-current-buffer list
              (deltachat-list-mode)
              ;; a load starts; core's answer about the profile is still on its way
              (deltachat--refresh-list-async)
              (let ((ids (pop queue))) (funcall (nth 2 ids) (nth 3 ids)))
              (let ((old (seq-find (lambda (c) (equal (car c) "get_account_info")) queue)))
                (should old)
                ;; renamed meanwhile, the list loads anew, and is drawn
                (setq name "Faye" deltachat--accounts nil)
                (deltachat--refresh-list-async)
                (funcall pump old)
                (should (equal (cdar deltachat--accounts) "Faye"))
                ;; the old answer comes last, and changes nothing
                (funcall pump)
                (should (equal (cdar deltachat--accounts) "Faye"))
                (should (equal (alist-get 'displayName (gethash 1 deltachat--account-infos)) "Faye"))))
          (let ((deltachat--process nil)) (kill-buffer list)))))))

(ert-deftest deltachat-test-undo-is-for-the-input ()
  "Undo takes back what was typed, never a message that came meanwhile, and
the typing before and after it alike."
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1))))
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (let ((buf (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (with-current-buffer buf
              (buffer-enable-undo)
              (goto-char (point-max))
              (insert "hello") (undo-boundary)
              ;; a message comes, another is edited and one goes
              (setq deltachat-test--msgs (append deltachat-test--msgs (list (deltachat-test--msg 2 'text "incoming"))))
              (deltachat--put-message 2 (deltachat-test--msg 2 'text "incoming"))
              (deltachat--put-message 1 (deltachat-test--msg 1 'text "edited text"))
              (deltachat--draw-prompt)
              (goto-char (point-max))
              (insert " world") (undo-boundary)
              (let ((input (lambda () (buffer-substring-no-properties deltachat--input-marker (point-max)))))
                (setq last-command nil)
                (undo)
                (should (equal (funcall input) "hello"))
                (setq last-command 'undo)
                (undo-more 1)
                (should (equal (funcall input) ""))
                (should (string-match-p "incoming" (buffer-string)))
                (should (string-match-p "edited text" (buffer-string)))))
          (let ((deltachat--process nil)) (kill-buffer buf)))))))

(ert-deftest deltachat-test-copy-the-text ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1 'text "first line\nsecond line")
                                    (deltachat-test--msg 2 'text "hello")
                                    (deltachat-test--msg 3 'text "" 'viewType "Image" 'file "/blobs/a.jpg")))
        (kill-ring nil) (interprogram-cut-function nil))
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (let ((buf (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (with-current-buffer buf
              (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c M-w")) #'deltachat-copy-text))
              ;; the text of the message at point, all of it, without time or name
              (goto-char (point-min))
              (search-forward "second")
              (deltachat-copy-text)
              (should (equal (current-kill 0) "first line\nsecond line"))
              ;; those in the region, a line apart; one without text is left out
              (transient-mark-mode 1)
              (goto-char (point-min))
              (set-mark (point))
              (goto-char (car (deltachat--message-region 3)))
              (goto-char (cdr (deltachat--message-region 3)))
              (deltachat-copy-text)
              (should (equal (current-kill 0) "first line\nsecond line\n\nhello"))
              ;; an image without text has nothing to copy
              (goto-char (car (deltachat--message-region 3)))
              (should-error (deltachat-copy-text) :type 'user-error))
          (let ((deltachat--process nil)) (kill-buffer buf)))))))

(ert-deftest deltachat-test-incoming-elsewhere-is-tracked ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1))) seen)
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (let ((deltachat-incoming-message-functions (list (lambda (_a _c m) (setq seen m)))))
        (deltachat-test--event "IncomingMsg" 'chatId 10 'msgId 1)
        (deltachat--flush)
        (deltachat-test--event "IncomingMsg" 'chatId 10 'msgId 1)
        (deltachat--flush)
        (should (equal (deltachat--mode-line) " dc[Alice:2]"))
        (should (eql (alist-get 'id seen) 1))
        (let ((buf (deltachat--chat-buffer 1 10 t)))
          (unwind-protect
              (progn
                (deltachat--seen buf)
                (should-not (deltachat--mode-line))
                (should (equal (assoc "markseen_msgs" calls) '("markseen_msgs" 1 [1]))))
            (kill-buffer buf)))))))

(ert-deftest deltachat-test-reaction-in-open-chat-is-seen ()
  "Core marks a reaction seen, on all devices, when its chat gets noticed."
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1 'fromId 1 'state 26))) (focused nil))
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (let ((buf (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (cl-letf (((symbol-function 'deltachat--focused-p) (lambda (_) focused)))
              ;; on screen, the reaction to my message counts as seen at once
              (setq focused t calls nil)
              (deltachat-test--event "IncomingReaction" 'chatId 10 'msgId 1 'contactId 11)
              (deltachat--flush)
              (should (equal (assoc "marknoticed_chat" calls) '("marknoticed_chat" 1 10)))
              ;; elsewhere, once Emacs has the focus again
              (setq focused nil calls nil)
              (deltachat-test--event "IncomingReaction" 'chatId 10 'msgId 1 'contactId 11)
              (deltachat--flush)
              (should-not (assoc "marknoticed_chat" calls))
              (setq focused t)
              (deltachat--focus-changed)
              (should (equal (assoc "marknoticed_chat" calls) '("marknoticed_chat" 1 10)))
              (setq calls nil)
              (deltachat--focus-changed)
              (should-not (assoc "marknoticed_chat" calls)))
          (kill-buffer buf))))))

(ert-deftest deltachat-test-notifications ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1 'text "see you <at 5> & bring the map")
                                    (deltachat-test--msg 2 'text "second")))
        (muted nil) (type "Group") shown closed opened (next-id 40))
    (deltachat-test--with-server
        (let ((answers (deltachat-test--answers 'deltachat-test--msgs)))
          (lambda (method params)
            (pcase method
              ("get_basic_chat_info" `((name . "Trip") (id . 10) (chatType . ,type) (isMuted . ,muted)
                                       (profileImage . "/blobs/trip.png")))
              (_ (funcall answers method params)))))
      (cl-letf (((symbol-function 'notifications-notify)
                 (lambda (&rest props) (push props shown) (or (plist-get props :replaces-id) (cl-incf next-id))))
                ((symbol-function 'notifications-close-notification) (lambda (id) (push id closed)))
                ((symbol-function 'deltachat-open-chat) (lambda (a c) (setq opened (list a c)) (current-buffer))))
        (let ((deltachat--dbus t))
          ;; a message in a group not on screen
          (deltachat-test--event "IncomingMsg" 'chatId 10 'msgId 1)
          (deltachat--flush)
          (let ((n (car shown)))
            (should (equal (plist-get n :title) "Alice in Trip"))
            ;; the body is markup for the notification service
            (should (equal (plist-get n :body) "see you &lt;at 5&gt; &amp; bring the map"))
            (should (equal (plist-get n :app-icon) "/blobs/trip.png"))
            (should (equal (plist-get n :category) "im.received"))
            (should-not (plist-get n :replaces-id))
            ;; a click opens the chat
            (funcall (plist-get n :on-action) 41 "default")
            (should (equal opened '(1 10))))
          ;; the next message in that chat replaces it, counting
          (deltachat-test--event "IncomingMsg" 'chatId 10 'msgId 2)
          (deltachat--flush)
          (should (equal (plist-get (car shown) :replaces-id) 41))
          (should (equal (plist-get (car shown) :body) "second (2 new)"))
          ;; seeing the chat closes it
          (let ((buf (deltachat--chat-buffer 1 10 t)))
            (deltachat--seen buf)
            (should (equal closed '(41)))
            (kill-buffer buf))
          ;; a one-to-one chat is titled by the sender alone
          (setq type "Single" shown nil)
          (deltachat-test--event "IncomingMsg" 'chatId 10 'msgId 1)
          (deltachat--flush)
          (should (equal (plist-get (car shown) :title) "Alice"))
          ;; a muted chat stays silent, and so does everything with notifications off
          (setq muted t shown nil)
          (deltachat-test--event "IncomingMsg" 'chatId 10 'msgId 2)
          (deltachat--flush)
          (should-not shown)
          (setq muted nil)
          (let ((deltachat-notify nil))
            (deltachat-test--event "IncomingMsg" 'chatId 10 'msgId 2)
            (deltachat--flush))
          (should-not shown))))))

(ert-deftest deltachat-test-a-failing-notification-does-not-stop-a-message ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1))) seen)
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (cl-letf (((symbol-function 'notifications-notify) (lambda (&rest _) (error "No service"))))
        ;; ERT on Emacs 28 and 29 debugs errors, which with-demoted-errors then lets
        ;; through; users run with debug-on-error off
        (let ((deltachat--dbus t) (debug-on-error nil)
              (deltachat-incoming-message-functions (list (lambda (_a _c m) (setq seen m)))))
          (deltachat-test--event "IncomingMsg" 'chatId 10 'msgId 1)
          (deltachat--flush)
          (should (eql (alist-get 'id seen) 1))
          (should (equal (deltachat--mode-line) " dc[Alice:1]")))))))

(ert-deftest deltachat-test-showing-another-buffer-marks-nothing ()
  (deltachat-test--with-server #'ignore
    (with-current-buffer (window-buffer)
      (deltachat--shown (selected-window))
      (should-not calls))))

(ert-deftest deltachat-test-chat-list ()
  (deltachat-test--with-server
      (lambda (method _params)
        (pcase method
          ("get_all_account_ids" '(1))
          ("get_account_info" '((kind . "Configured") (displayName . "me")))
          ("get_chatlist_entries" '(10 11))
          ("get_chatlist_items_by_entries"
           '((\10 . ((kind . "ChatListItem") (id . 10) (name . "Alice") (freshMessageCounter . 2)
                     (summaryText1 . "Alice") (summaryText2 . "hi\nthere")))
             (\11 . ((kind . "ChatListItem") (id . 11) (name . "Bob") (isContactRequest . t)
                     (freshMessageCounter . 0) (summaryText2 . "hello")))))))
    (let ((buf (get-buffer-create "*deltachat*")))
      (unwind-protect
          (with-current-buffer buf
            (deltachat-list-mode)
            (set-window-buffer (selected-window) buf)
            (deltachat-list-refresh)
            (should (equal (mapcar #'car tabulated-list-entries) '((1 . 10) (1 . 11))))
            (should (string-match-p "2 Alice +Alice: hi there" (buffer-string)))
            (should (string-match-p "Bob (request)" (buffer-string)))
            (should (equal (gethash '(1 . 11) deltachat--chat-names) "Bob"))
            ;; not on screen, it loads only when shown again
            (set-window-buffer (selected-window) (get-buffer-create "*scratch*"))
            (setq calls nil)
            (deltachat-test--event "ChatlistChanged")
            (deltachat--flush)
            (should-not calls)
            (should deltachat--list-stale)
            (set-window-buffer (selected-window) buf)
            (deltachat--list-shown (selected-window))
            (should (assoc "get_chatlist_entries" calls))
            (should-not deltachat--list-stale))
        (kill-buffer buf)))))

(ert-deftest deltachat-test-chat-list-filters ()
  (deltachat-test--with-server
      (lambda (method params)
        (pcase method
          ("get_all_account_ids" '(1))
          ("get_account_info" '((kind . "Configured") (displayName . "me")))
          ("get_chatlist_entries" (pcase (nth 2 params)
                                    ("is:unread" '(10))
                                    ("Bo" '(11))
                                    (_ '(10 11))))
          ("get_chatlist_items_by_entries"
           (cl-loop for id across (nth 1 params)
                    collect (cons (intern (number-to-string id))
                                  `((kind . "ChatListItem") (id . ,id)
                                    (name . ,(if (= id 10) "Alice" "Bob"))
                                    (freshMessageCounter . ,(if (= id 10) 3 0))))))))
    (let ((buf (get-buffer-create "*deltachat*")))
      (unwind-protect
          (with-current-buffer buf
            (deltachat-list-mode)
            (set-window-buffer (selected-window) buf)
            (deltachat-list-refresh)
            (should (equal (mapcar #'car tabulated-list-entries) '((1 . 10) (1 . 11))))
            (deltachat-list-toggle-unread)
            (should (equal (nth 3 (assoc "get_chatlist_entries" calls)) "is:unread"))
            (should (equal (mapcar #'car tabulated-list-entries) '((1 . 10))))
            (should (string-match-p "unread" mode-name))
            ;; the filter stays when the list loads again after events
            (deltachat-test--event "ChatlistChanged")
            (deltachat--flush)
            (should (equal (mapcar #'car tabulated-list-entries) '((1 . 10))))
            (deltachat-list-toggle-unread)
            (should (equal (mapcar #'car tabulated-list-entries) '((1 . 10) (1 . 11))))
            (should-not (string-match-p "unread" mode-name))
            ;; a search goes through the same parameter, empty ends it
            (deltachat-list-search "Bo")
            (should (equal (mapcar #'car tabulated-list-entries) '((1 . 11))))
            (should (string-match-p "Bo" mode-name))
            (deltachat-list-search "")
            (should (equal (mapcar #'car tabulated-list-entries) '((1 . 10) (1 . 11))))
            (should (eq (nth 3 (assoc "get_chatlist_entries" calls)) :null))
            ;; q ends a search and stays in the list; only then it hides the list
            (should (eq (lookup-key deltachat-list-mode-map "q") #'deltachat-list-quit))
            (deltachat-list-search "Bo")
            (set-window-buffer (selected-window) buf)
            (deltachat-list-quit)
            (should (equal (mapcar #'car tabulated-list-entries) '((1 . 10) (1 . 11))))
            (should-not (string-match-p "Bo" mode-name))
            (should (eq (window-buffer) buf))
            (deltachat-list-quit)
            (should-not (eq (window-buffer) buf))
            (should (buffer-live-p buf)))
        (kill-buffer buf)))))

(ert-deftest deltachat-test-archived-chats ()
  (let ((archived '(12)))
    (deltachat-test--with-server
        (lambda (method params)
          (pcase method
            ("get_all_account_ids" '(1))
            ("get_account_info" '((kind . "Configured") (displayName . "me")))
            ("get_chatlist_entries" (if (eql (nth 1 params) 1)
                                        archived
                                      (seq-difference '(10 11 12) archived)))
            ("get_chatlist_items_by_entries"
             (cl-loop for id across (nth 1 params)
                      collect (cons (intern (number-to-string id))
                                    `((kind . "ChatListItem") (id . ,id) (name . ,(format "chat %d" id))
                                      (freshMessageCounter . 0)))))
            ("get_basic_chat_info" `((id . ,(nth 1 params)) (archived . ,(and (memql (nth 1 params) archived) t))
                                     (name . ,(format "chat %d" (nth 1 params)))))
            ("set_chat_visibility"
             (setq archived (if (equal (nth 2 params) "Archived")
                                (cons (nth 1 params) archived)
                              (delete (nth 1 params) archived)))
             nil)))
      (let ((buf (get-buffer-create "*deltachat*")))
        (unwind-protect
            (with-current-buffer buf
              (deltachat-list-mode)
              (set-window-buffer (selected-window) buf)
              (deltachat-list-refresh)
              (should (equal (mapcar #'car tabulated-list-entries) '((1 . 10) (1 . 11))))
              ;; A shows the archived chats only, and back
              (should (eq (lookup-key deltachat-list-mode-map "A") #'deltachat-list-toggle-archived))
              (deltachat-list-toggle-archived)
              (should (equal (mapcar #'car tabulated-list-entries) '((1 . 12))))
              (should (string-match-p "archived" mode-name))
              ;; e on a line unarchives there
              (goto-char (point-min))
              (deltachat-list-archive)
              (should (equal (nthcdr 1 (assoc "set_chat_visibility" calls)) '(1 12 "Normal")))
              (should-not tabulated-list-entries)
              (deltachat-list-toggle-archived)
              (should (equal (mapcar #'car tabulated-list-entries) '((1 . 10) (1 . 11) (1 . 12))))
              (should-not (string-match-p "archived" mode-name))
              ;; and archives in the normal list
              (goto-char (point-min))
              (deltachat-list-archive)
              (should (equal (nthcdr 1 (assoc "set_chat_visibility" calls)) '(1 10 "Archived")))
              (should (equal (mapcar #'car tabulated-list-entries) '((1 . 11) (1 . 12))))
              ;; core does not combine the archived view with a query, so one replaces the other
              (deltachat-list-toggle-archived)
              (deltachat-list-toggle-unread)
              (should-not deltachat--list-archived)
              (should (equal (nth 3 (assoc "get_chatlist_entries" calls)) "is:unread"))
              (should (eq (nth 2 (assoc "get_chatlist_entries" calls)) :null))
              (deltachat-list-toggle-archived)
              (should-not deltachat--list-query))
          (kill-buffer buf))))))

(ert-deftest deltachat-test-contact-list ()
  (deltachat-test--with-server
      (lambda (method params)
        (pcase method
          ("get_all_account_ids" '(1))
          ("get_account_info" '((kind . "Configured") (displayName . "me")))
          ("get_contacts"
           (let ((all `(((id . 11) (displayName . "Alice") (color . "#aa3300") (isKeyContact . t)
                         (freshness . "Normal") (lastSeen . ,(truncate (float-time))) (address . "a@x"))
                        ((id . 12) (displayName . "Robo") (color . "#0033aa") (isKeyContact . t)
                         (isBot . t) (address . "r@x")))))
             (append (if (equal (nth 2 params) "rob") (cdr all) all)
                     ;; core puts me last with DC_GCL_ADD_SELF
                     (when (and (eql (nth 1 params) 2) (eq (nth 2 params) :null))
                       '(((id . 1) (displayName . "Me") (color . "#123456") (address . "me@x")))))))
          ("create_chat_by_contact_id" (should (equal params '(1 11))) 33)
          ("get_contact" '((id . 11) (displayName . "Alice") (status . "Hiking and tea")
                           (freshness . "RecentlySeen")))
          ("get_chatlist_entries" nil)))
    (let (opened)
      (cl-letf (((symbol-function 'deltachat-start) #'ignore)
                ((symbol-function 'deltachat-open-chat) (lambda (a c) (setq opened (list a c)))))
        (should (eq (lookup-key deltachat-list-mode-map "c") #'deltachat-contacts))
        (let ((buf (deltachat-contacts)))
          (unwind-protect
              (with-current-buffer buf
                (should (equal (buffer-name) "*deltachat contacts*"))
                (should (eq (window-buffer) buf))
                ;; DC_GCL_ADD_SELF, so that I am in the list too
                (should (equal (nthcdr 1 (assoc "get_contacts" calls)) '(1 2 :null)))
                (should (equal (mapcar #'car tabulated-list-entries) '((1 . 11) (1 . 12) (1 . 1))))
                (should (string-match-p "Alice +Seen today" (buffer-string)))
                ;; I cannot block myself
                (goto-char (point-max))
                (forward-line -1)
                (should (equal (tabulated-list-get-id) '(1 . 1)))
                (should-error (deltachat-contacts-block) :type 'user-error)
                (should (string-match-p "Robo +bot" (buffer-string)))
                (goto-char (point-min))
                (search-forward "Alice")
                (should (equal (plist-get (get-text-property (1- (point)) 'face) :foreground) "#aa3300"))
                ;; i shows the contact's profile, without a chat with it
                (should (eq (lookup-key deltachat-contacts-mode-map "i") #'deltachat-contact-profile))
                (with-current-buffer (deltachat-contact-profile)
                  (should (equal (buffer-name) "*dc profile: Alice*"))
                  (should (string-match-p "\\`Alice\nSeen recently\n\nHiking and tea\n\nNo chats in common\n\\'"
                                          (buffer-string)))
                  (should (equal (cdr (assoc "get_chatlist_entries" calls)) '(1 :null :null 11)))
                  (should-not (assoc "create_chat_by_contact_id" calls))
                  (kill-buffer))
                ;; RET opens the chat with the contact
                (deltachat-contacts-open)
                (should (equal opened '(1 33)))
                ;; / searches
                (deltachat-contacts-search "rob")
                (should (equal (mapcar #'car tabulated-list-entries) '((1 . 12))))
                (should (string-match-p "rob" mode-name))
                ;; q ends the search, and with all shown closes the list
                (should (eq (lookup-key deltachat-contacts-mode-map "q") #'deltachat-contacts-quit))
                (deltachat-contacts-quit)
                (should (equal (mapcar #'car tabulated-list-entries) '((1 . 11) (1 . 12) (1 . 1))))
                (should-not (string-match-p "rob" mode-name))
                (should (buffer-live-p buf))
                (deltachat-contacts-quit)
                (should-not (buffer-live-p buf)))
            (kill-buffer buf)))))))

(ert-deftest deltachat-test-blocked-contacts ()
  (let ((blocked '(12)) asked)
    (deltachat-test--with-server
        (lambda (method params)
          (let ((all '(((id . 11) (displayName . "Alice") (color . "#aa3300") (isKeyContact . t))
                       ((id . 12) (displayName . "Spammer") (color . "#333333") (isKeyContact . t))
                       ((id . 13) (displayName . "Sam") (color . "#333333") (isKeyContact . t)))))
            (pcase method
              ("get_all_account_ids" '(1))
              ("get_account_info" '((kind . "Configured") (displayName . "me")))
              ("get_contacts" (seq-remove (lambda (c) (memql (alist-get 'id c) blocked)) all))
              ("get_blocked_contacts"
               (mapcar (lambda (c) (cons '(isBlocked . t) c))
                       (seq-filter (lambda (c) (memql (alist-get 'id c) blocked)) all)))
              ("block_contact" (push (nth 1 params) blocked) nil)
              ("unblock_contact" (setq blocked (delete (nth 1 params) blocked)) nil))))
      (cl-letf (((symbol-function 'deltachat-start) #'ignore)
                ((symbol-function 'y-or-n-p) (lambda (prompt) (setq asked prompt) t)))
        (let ((buf (deltachat-contacts)))
          (unwind-protect
              (with-current-buffer buf
                (should (eq (lookup-key deltachat-contacts-mode-map "B") #'deltachat-contacts-toggle-blocked))
                (should (eq (lookup-key deltachat-contacts-mode-map "b") #'deltachat-contacts-block))
                (should (equal (mapcar #'car tabulated-list-entries) '((1 . 11) (1 . 13))))
                ;; B shows the blocked ones only
                (deltachat-contacts-toggle-blocked)
                (should (equal (mapcar #'car tabulated-list-entries) '((1 . 12))))
                (should (string-match-p "You blocked the contact" (buffer-string)))
                (should (string-match-p "blocked" mode-name))
                ;; b there unblocks, without asking
                (goto-char (point-min))
                (deltachat-contacts-block)
                (should-not asked)
                (should (equal (nthcdr 1 (assoc "unblock_contact" calls)) '(1 12)))
                (should-not tabulated-list-entries)
                (deltachat-contacts-toggle-blocked)
                (should (equal (mapcar #'car tabulated-list-entries) '((1 . 11) (1 . 12) (1 . 13))))
                ;; and in the normal list blocks, after asking
                (goto-char (point-min))
                (search-forward "Spammer")
                (deltachat-contacts-block)
                (should (string-match-p "from Spammer will reach you: block them" asked))
                (should (equal (nthcdr 1 (assoc "block_contact" calls)) '(1 12)))
                (should (equal (mapcar #'car tabulated-list-entries) '((1 . 11) (1 . 13))))
                ;; a search narrows the blocked view too
                (push 13 blocked)
                (deltachat-contacts-toggle-blocked)
                (deltachat-contacts-search "spam")
                (should (equal (mapcar #'car tabulated-list-entries) '((1 . 12)))))
            (kill-buffer buf)))))))

(ert-deftest deltachat-test-cursor-stays-when-a-chat-goes ()
  (let ((chats '(10 11 12 13)))
    (deltachat-test--with-server
        (lambda (method params)
          (pcase method
            ("get_all_account_ids" '(1))
            ("get_account_info" '((kind . "Configured") (displayName . "me")))
            ("get_chatlist_entries" chats)
            ("get_chatlist_items_by_entries"
             (cl-loop for id across (nth 1 params)
                      collect (cons (intern (number-to-string id))
                                    `((kind . "ChatListItem") (id . ,id) (name . ,(format "chat %d" id))
                                      (freshMessageCounter . 0)))))))
      (let ((buf (get-buffer-create "*deltachat*")))
        (unwind-protect
            (with-current-buffer buf
              (deltachat-list-mode)
              (set-window-buffer (selected-window) buf)
              (deltachat-list-refresh)
              (goto-char (point-min))
              (search-forward "chat 11")
              ;; chat 11 goes: the cursor stays on its line, now chat 12
              (setq chats '(10 12 13))
              (deltachat-list-refresh)
              (should (equal (tabulated-list-get-id) '(1 . 12)))
              (should (= (window-point) (point)))
              ;; the last one goes: the cursor moves up to the new last
              (goto-char (point-min))
              (search-forward "chat 13")
              (setq chats '(10 12))
              (deltachat-list-refresh)
              (should (equal (tabulated-list-get-id) '(1 . 12)))
              ;; a chat that stays keeps the cursor, wherever it moves
              (goto-char (point-min))
              (search-forward "chat 12")
              (setq chats '(9 10 12))
              (deltachat-list-refresh)
              (should (equal (tabulated-list-get-id) '(1 . 12))))
          (kill-buffer buf))))))

(ert-deftest deltachat-test-mute-and-unmute-chats ()
  (let ((muted nil) offered)
    (deltachat-test--with-server
        (lambda (method params)
          (pcase method
            ("get_all_account_ids" '(1))
            ("get_account_info" '((kind . "Configured") (displayName . "me")))
            ("get_chatlist_entries" '(10))
            ("get_chatlist_items_by_entries"
             `((\10 . ((kind . "ChatListItem") (id . 10) (name . "Trip") (isMuted . ,muted)
                       (freshMessageCounter . 0)))))
            ("get_basic_chat_info" `((id . 10) (name . "Trip") (isMuted . ,muted)))
            ("set_chat_mute_duration"
             (setq muted (not (equal (alist-get 'kind (nth 2 params)) "NotMuted"))) nil)))
      (let ((buf (get-buffer-create "*deltachat*")) (answer ?d))
        (cl-letf (((symbol-function 'read-multiple-choice)
                   (lambda (prompt choices &rest _) (setq offered (cons prompt choices)) (assq answer choices))))
          (unwind-protect
              (with-current-buffer buf
                (deltachat-list-mode)
                (set-window-buffer (selected-window) buf)
                (deltachat-list-refresh)
                (should (eq (lookup-key deltachat-list-mode-map "m") #'deltachat-list-mute))
                (goto-char (point-min))
                ;; muting asks for how long, with one key
                (deltachat-list-mute)
                (should (string-match-p "Mute Trip" (car offered)))
                (should (equal (mapcar #'car (cdr offered)) '(?h ?8 ?d ?w ?f ?c)))
                (should (equal (nth 3 (assoc "set_chat_mute_duration" calls))
                               '((kind . "Until") (duration . 86400))))
                (should (string-match-p "Trip (muted)" (buffer-string)))
                ;; a muted chat is unmuted without asking
                (setq offered nil)
                (deltachat-list-mute)
                (should-not offered)
                (should (equal (nth 3 (assoc "set_chat_mute_duration" calls)) '((kind . "NotMuted"))))
                (should-not (string-match-p "(muted)" (buffer-string)))
                ;; forever, and cancel does nothing
                (setq answer ?f)
                (deltachat-list-mute)
                (should (equal (nth 3 (assoc "set_chat_mute_duration" calls)) '((kind . "Forever"))))
                (setq muted nil answer ?c calls nil)
                (deltachat-list-mute)
                (should-not (assoc "set_chat_mute_duration" calls)))
            (kill-buffer buf)))))))

(ert-deftest deltachat-test-chat-invite-link ()
  (let ((chats '((10 . ((name . "Trip") (chatType . "Group") (selfInGroup . t)))
                 (11 . ((name . "Old club") (chatType . "Group") (selfInGroup . nil)))
                 (12 . ((name . "Alice") (chatType . "Single"))))))
    (deltachat-test--with-server
        (lambda (method params)
          (pcase method
            ("get_all_account_ids" '(1))
            ("get_account_info" '((kind . "Configured") (displayName . "me")))
            ("get_chatlist_entries" (mapcar #'car chats))
            ("get_chatlist_items_by_entries"
             (cl-loop for id across (nth 1 params)
                      collect (cons (intern (number-to-string id))
                                    `((kind . "ChatListItem") (id . ,id) (freshMessageCounter . 0)
                                      ,@(alist-get id chats)))))
            ("get_full_chat_by_id" (alist-get (nth 1 params) chats))
            ("get_basic_chat_info" (alist-get (nth 1 params) chats))
            ("get_chat_securejoin_qr_code"
             ;; core refuses chats that have no invite, like one-to-one chats
             (if (equal (alist-get 'chatType (alist-get (nth 1 params) chats)) "Group")
                 (format "https://i.delta.chat/#chat%d" (nth 1 params))
               (error "Delta Chat get_chat_securejoin_qr_code: Can't generate SecureJoin QR code")))
            ("get_chat_securejoin_qr_code_svg"
             (list (if (eq (nth 1 params) :null) "https://i.delta.chat/#me"
                     (format "https://i.delta.chat/#chat%d" (nth 1 params)))
                   "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"10\" height=\"10\"/>"))))
      (let ((buf (get-buffer-create "*deltachat*")) (kill-ring nil))
        (unwind-protect
            (with-current-buffer buf
              (deltachat-list-mode)
              (set-window-buffer (selected-window) buf)
              (deltachat-list-refresh)
              (should (eq (lookup-key deltachat-list-mode-map "I") #'deltachat-list-chat-invite-link))
              (goto-char (point-min))
              ;; its QR code in a buffer, w copies the link, q closes it
              (let ((qr (deltachat-list-chat-invite-link)))
                (with-current-buffer qr
                  (should (equal (buffer-name) "*dc invite: Trip*"))
                  (should (string-match-p "Scan this to join Trip" (buffer-string)))
                  (should (eq (lookup-key (current-local-map) "w") #'deltachat-qr-copy))
                  (deltachat-qr-copy)
                  (should (equal (car kill-ring) "https://i.delta.chat/#chat10"))
                  (deltachat-close))
                (should-not (buffer-live-p qr)))
              (set-buffer buf)
              ;; v: the chat's profile
              (should (eq (lookup-key deltachat-list-mode-map "v") #'deltachat-list-chat-profile))
              (goto-char (point-min))
              (with-current-buffer (deltachat-list-chat-profile)
                (should (equal (buffer-name) "*dc profile: Trip*"))
                (should (string-match-p "^Trip$" (buffer-string)))
                (should (equal (list deltachat--account deltachat--chat) '(1 10)))
                (kill-buffer))
              (set-buffer buf)
              ;; i: the profile's own
              (should (eq (lookup-key deltachat-list-mode-map "i") #'deltachat-list-invite))
              (with-current-buffer (deltachat-list-invite)
                (should (string-match-p "Scan this to chat with me" (buffer-string)))
                (deltachat-qr-copy)
                (should (equal (car kill-ring) "https://i.delta.chat/#me"))
                (kill-buffer))
              (set-buffer buf)
              (setq kill-ring (list (car (last kill-ring))))
              ;; a group I left: core would still give a link, which can let nobody in
              (goto-char (point-min))
              (forward-line 1)
              (should-error (deltachat-list-chat-invite-link) :type 'user-error)
              (should-not (equal (nth 2 (assoc "get_chat_securejoin_qr_code" calls)) 11))
              ;; core's refusal becomes a plain answer
              (forward-line 1)
              (let ((err (should-error (deltachat-list-chat-invite-link) :type 'user-error)))
                (should (string-match-p "Alice has no invite link" (error-message-string err))))
              (should (equal (length kill-ring) 1)))
          (kill-buffer buf))))))

(ert-deftest deltachat-test-maybe-network-before-a-manual-refresh ()
  (deltachat-test--with-server
      (lambda (method _params)
        (pcase method
          ("get_all_account_ids" '(1))
          ("get_account_info" '((kind . "Configured") (displayName . "me")))
          ("get_chatlist_entries" '(10))
          ("get_chatlist_items_by_entries" '((\10 . ((kind . "ChatListItem") (id . 10) (name . "Trip")
                                                    (freshMessageCounter . 0)))))))
    (let ((buf (get-buffer-create "*deltachat*")))
      (unwind-protect
          (with-current-buffer buf
            (deltachat-list-mode)
            (set-window-buffer (selected-window) buf)
            ;; g tells core first that the network may have changed
            (call-interactively (lookup-key deltachat-list-mode-map "g"))
            (let ((order (mapcar #'car (reverse calls))))
              (should (member "maybe_network" order))
              (should (< (cl-position "maybe_network" order :test #'equal)
                         (cl-position "get_chatlist_entries" order :test #'equal))))
            ;; a refresh because of events does not
            (setq calls nil)
            (deltachat-test--event "ChatlistChanged")
            (deltachat--flush)
            (should (assoc "get_chatlist_entries" calls))
            (should-not (assoc "maybe_network" calls)))
        (kill-buffer buf)))))

(ert-deftest deltachat-test-maybe-network-after-waking-up ()
  (deltachat-test--with-server #'ignore
    (let ((deltachat--last-tick 1000.0))
      ;; the 30 second timer comes on time: nothing to do
      (deltachat--tick 1030.0)
      (should-not (assoc "maybe_network" calls))
      ;; it comes ten minutes late: the machine slept
      (deltachat--tick 1630.0)
      (should (assoc "maybe_network" calls))
      (should (= deltachat--last-tick 1630.0)))))

(ert-deftest deltachat-test-new-group-or-channel ()
  (let (answer name opened picked)
    (deltachat-test--with-server
        (lambda (method _params)
          (pcase method
            ("get_all_account_ids" '(1))
            ("get_account_info" '((kind . "Configured") (displayName . "me")))
            ("create_group_chat" 20)
            ("create_broadcast" 21)))
      (cl-letf (((symbol-function 'read-multiple-choice) (lambda (_p choices &rest _) (assq answer choices)))
                ((symbol-function 'read-string) (lambda (&rest _) name))
                ((symbol-function 'deltachat-open-chat) (lambda (a c) (setq opened (list a c)) (current-buffer)))
                ((symbol-function 'deltachat-chat-profile) (lambda () (current-buffer)))
                ((symbol-function 'deltachat-chat-profile-add) (lambda () (setq picked t))))
        (should (eq (lookup-key deltachat-list-mode-map "n") #'deltachat-new-chat))
        ;; a group, then the picker to add members
        (setq answer ?g name "  Book club ")
        (deltachat-new-chat)
        (should (equal (cdr (assoc "create_group_chat" calls)) '(1 "Book club" :false)))
        (should (equal opened '(1 20)))
        (should picked)
        ;; a channel
        (setq answer ?c name "News" opened nil picked nil)
        (deltachat-new-chat)
        (should (equal (cdr (assoc "create_broadcast" calls)) '(1 "News")))
        (should (equal opened '(1 21)))
        (should-not picked)
        ;; no name, no chat; cancel, nothing
        (setq name "  " calls nil)
        (should-error (deltachat-new-chat) :type 'user-error)
        (setq answer ?x)
        (deltachat-new-chat)
        (should-not (seq-intersection (mapcar #'car calls) '("create_group_chat" "create_broadcast")))))))

(ert-deftest deltachat-test-pin-chats-in-the-list ()
  (let ((pinned nil))
    (deltachat-test--with-server
        (lambda (method params)
          (pcase method
            ("get_all_account_ids" '(1))
            ("get_account_info" '((kind . "Configured") (displayName . "me")))
            ;; core lists pinned chats first
            ("get_chatlist_entries" (if pinned (cons pinned (remq pinned '(10 11))) '(10 11)))
            ("get_chatlist_items_by_entries"
             (cl-loop for id across (nth 1 params)
                      collect (cons (intern (number-to-string id))
                                    `((kind . "ChatListItem") (id . ,id) (name . ,(format "chat %d" id))
                                      (isPinned . ,(eql id pinned)) (freshMessageCounter . 0)))))
            ("get_basic_chat_info" `((id . ,(nth 1 params)) (name . ,(format "chat %d" (nth 1 params)))
                                     (pinned . ,(eql (nth 1 params) pinned))))
            ("set_chat_visibility" (setq pinned (and (equal (nth 2 params) "Pinned") (nth 1 params))) nil)))
      (let ((buf (get-buffer-create "*deltachat*")))
        (unwind-protect
            (with-current-buffer buf
              (deltachat-list-mode)
              (set-window-buffer (selected-window) buf)
              (deltachat-list-refresh)
              (should (eq (lookup-key deltachat-list-mode-map "p") #'deltachat-list-pin))
              ;; p on chat 11 pins it; it moves up and the cursor goes with it
              (goto-char (point-min))
              (search-forward "chat 11")
              (deltachat-list-pin)
              (should (equal (nthcdr 1 (assoc "set_chat_visibility" calls)) '(1 11 "Pinned")))
              (should (equal (mapcar #'car tabulated-list-entries) '((1 . 11) (1 . 10))))
              (should (string-match-p "\\* chat 11 " (buffer-string)))
              (should-not (string-match-p "(pinned)" (buffer-string)))
              (should (equal (tabulated-list-get-id) '(1 . 11)))
              ;; p again unpins
              (deltachat-list-pin)
              (should (equal (nthcdr 1 (assoc "set_chat_visibility" calls)) '(1 11 "Normal")))
              (should-not (string-match-p "\\* chat 11" (buffer-string))))
          (kill-buffer buf))))))

(ert-deftest deltachat-test-chat-list-colors-and-avatars ()
  (let ((items '((10 . ((name . "Trip") (color . "#2e7d32") (freshMessageCounter . 0)))
                 (11 . ((name . "News") (color . "#1565c0") (freshMessageCounter . 3)
                        (summaryText2 . "hello there")))
                 (12 . ((name . "Quiet") (color . "#6a1b9a") (isMuted . t) (freshMessageCounter . 0))))))
    (deltachat-test--with-server
        (lambda (method params)
          (pcase method
            ("get_all_account_ids" '(1))
            ("get_account_info" '((kind . "Configured") (displayName . "me")))
            ("get_chatlist_entries" (mapcar #'car items))
            ("get_chatlist_items_by_entries"
             (cl-loop for id across (nth 1 params)
                      collect (cons (intern (number-to-string id))
                                    `((kind . "ChatListItem") (id . ,id) ,@(alist-get id items)))))))
      (let ((buf (get-buffer-create "*deltachat*")))
        (unwind-protect
            (with-current-buffer buf
              (deltachat-list-mode)
              (set-window-buffer (selected-window) buf)
              (deltachat-list-refresh)
              (cl-flet ((face-of (name) (goto-char (point-min)) (search-forward name)
                                 (get-text-property (match-beginning 0) 'face)))
                ;; the name in the chat's color, bold with new messages, gray when muted
                (should (equal (plist-get (face-of "Trip") :foreground) "#2e7d32"))
                (should-not (plist-get (face-of "Trip") :weight))
                (should (equal (face-of "News") '(:foreground "#1565c0" :weight bold)))
                (should (eq (face-of "Quiet") 'shadow))
                ;; the last message stays in the background, gray
                (should (eq (face-of "hello there") 'shadow)))
              ;; in a terminal there is no room for images
              (should-not (seq-find (lambda (column) (equal (car column) "")) tabulated-list-format)))
          (kill-buffer buf)))))
  ;; with images: the chat's picture or its letter, one line high, made once
  (cl-letf (((symbol-function 'display-images-p) #'always)
            ((symbol-function 'image-type-available-p) #'always)
            ((symbol-function 'frame-char-height) (lambda (&rest _) 16))
            ;; batch Emacs decodes no images; the graphical run checks the real ones
            ((symbol-function 'create-image)
             (lambda (file-or-data &optional type data-p &rest props)
               (if data-p `(image :type ,type :data ,file-or-data ,@props)
                 `(image :file ,file-or-data ,@props)))))
    (let* ((deltachat--list-images (make-hash-table :test #'equal))
           (file (make-temp-file "avatar" nil ".png" "\x89PNG\r\n\x1a\n"))
           (picture (deltachat--list-avatar `((avatarPath . ,file) (name . "Trip") (color . "#2e7d32"))))
           (letter (deltachat--list-avatar '((name . "news") (color . "#1565c0")))))
      (unwind-protect
          (progn
            (should (equal (plist-get (cdr (get-text-property 0 'display picture)) :file) file))
            (should (equal (plist-get (cdr (get-text-property 0 'display picture)) :max-height) 16))
            (should (eq (plist-get (cdr (get-text-property 0 'display letter)) :type) 'svg))
            (should (string-match-p "#1565c0" (plist-get (cdr (get-text-property 0 'display letter)) :data)))
            (should (string-match-p ">[ \n]*N</text>" (plist-get (cdr (get-text-property 0 'display letter)) :data)))
            ;; the same image object again, not a new one
            (should (eq (get-text-property 0 'display picture)
                        (get-text-property 0 'display (deltachat--list-avatar `((avatarPath . ,file) (name . "x"))))))
            (should (eq (get-text-property 0 'display letter)
                        (get-text-property 0 'display (deltachat--list-avatar '((name . "Nina") (color . "#1565c0"))))))
            (let ((deltachat-list-avatars nil))
              (should-not (deltachat--list-avatar '((name . "x") (color . "#000000"))))))
        (delete-file file)))))

(ert-deftest deltachat-test-chat-list-grouped-by-profile ()
  (let ((fresh 2) closed)
  (deltachat-test--with-server
      (lambda (method params)
        (pcase method
          ("get_all_account_ids" '(1 2))
          ("get_account_info" (if (eql (car params) 1)
                                  '((kind . "Configured") (displayName . "Work") (color . "#aa3300"))
                                '((kind . "Configured") (displayName . "Home") (color . "#0033aa"))))
          ("get_chatlist_entries" (if (eql (car params) 1) '(10 11) '(20)))
          ("get_chatlist_items_by_entries"
           (cl-loop for id across (nth 1 params)
                    collect (cons (intern (number-to-string id))
                                  `((kind . "ChatListItem") (id . ,id) (name . ,(format "chat %d" id))
                                    (freshMessageCounter . ,(if (eql id 11) fresh 0))))))
          ("marknoticed_all_chats" (setq fresh 0) nil)))
    (cl-letf (((symbol-function 'notifications-close-notification) (lambda (id) (push id closed))))
    (let ((buf (get-buffer-create "*deltachat*")))
      (unwind-protect
          (with-current-buffer buf
            (deltachat-list-mode)
            (set-window-buffer (selected-window) buf)
            (deltachat-list-refresh)
            ;; no profile column; a header over each profile's chats
            (should-not (seq-find (lambda (column) (equal (car column) "Profile")) tabulated-list-format))
            (should (string-match-p "\\`▾ Work +2 chats, 2 new\n.*chat 10 *\n.*chat 11 *\n▾ Home +1 chat\n.*chat 20 *\n\\'"
                                    (buffer-string)))
            ;; each chat row starts with a bar in its profile's color
            (goto-char (point-min))
            (search-forward "chat 20")
            (beginning-of-line)
            (should (equal (char-after) ?▌))
            (should (equal (plist-get (get-text-property (point) 'face) :foreground) "#0033aa"))
            (should (equal (tabulated-list-get-id) '(2 . 20)))
            ;; chat commands on a header refuse
            (goto-char (point-min))
            (should-error (deltachat-list-open) :type 'user-error)
            (should-error (deltachat-list-mute) :type 'user-error)
            ;; RET on a header collapses its profile, and expands it again
            (deltachat-list-open-or-toggle)
            (should (string-match-p "\\`▸ Work +2 chats, 2 new\n▾ Home" (buffer-string)))
            (should (equal (tabulated-list-get-id) '(:profile 1)))
            ;; collapsed stays collapsed when the list loads again
            (deltachat-list-refresh)
            (should (string-match-p "\\`▸ Work" (buffer-string)))
            (deltachat-list-open-or-toggle)
            (should (string-match-p "\\`▾ Work.*\n.*chat 10" (buffer-string)))
            ;; TAB on a chat collapses its profile and lands on the header
            (goto-char (point-min))
            (search-forward "chat 11")
            (deltachat-list-toggle-profile)
            (should (string-match-p "\\`▸ Work" (buffer-string)))
            (should (equal (tabulated-list-get-id) '(:profile 1)))
            ;; S-TAB: one shown, so all hidden; then all shown again
            (should (eq (lookup-key deltachat-list-mode-map (kbd "<backtab>")) #'deltachat-list-toggle-all-profiles))
            (goto-char (point-min))
            (search-forward "chat 20")
            (deltachat-list-toggle-all-profiles)
            (should (string-match-p "\\`▸ Work +2 chats, 2 new\n▸ Home +1 chat\n\\'" (buffer-string)))
            (should (equal (tabulated-list-get-id) '(:profile 2)))
            (deltachat-list-toggle-all-profiles)
            (should (string-match-p "\\`▾ Work.*\n.*chat 10.*\n.*chat 11.*\n▾ Home.*\n.*chat 20" (buffer-string)))
            ;; the same in the contact list
            (should (eq (lookup-key deltachat-contacts-mode-map (kbd "<backtab>")) #'deltachat-list-toggle-all-profiles))
            ;; r on a header marks all chats of its profile read, with their notifications
            (let ((deltachat--dbus t))
              (puthash '(1 . 11) 7 deltachat--notifications)
              (puthash '(2 . 20) 8 deltachat--notifications)
              (setq deltachat--activity (list (cons '(1 . 11) (cons "chat 11" 2)) (cons '(2 . 20) (cons "chat 20" 1))))
              (goto-char (point-min))
              (deltachat-list-toggle-read)
              (should (equal (cdr (assoc "marknoticed_all_chats" calls)) '(1)))
              (should (equal closed '(7)))
              (should (equal (mapcar #'car deltachat--activity) '((2 . 20))))
              (should (string-match-p "\\`▾ Work +2 chats\n" (buffer-string)))
              (should (equal (tabulated-list-get-id) '(:profile 1)))
              (clrhash deltachat--notifications)
              (setq deltachat--activity nil)))
        (kill-buffer buf)))))))

(ert-deftest deltachat-test-profile-relays-and-deletion ()
  (let ((accounts '(1 2)) answer asked)
    (deltachat-test--with-server
        (lambda (method params)
          (pcase method
            ("get_all_account_ids" accounts)
            ("get_account_info" (if (eql (car params) 1)
                                    '((kind . "Configured") (displayName . "Work") (color . "#aa3300"))
                                  '((kind . "Configured") (displayName . "Home") (color . "#0033aa"))))
            ("get_chatlist_entries" (if (eql (car params) 1) '(10) '(20)))
            ("get_chatlist_items_by_entries"
             (cl-loop for id across (nth 1 params)
                      collect (cons (intern (number-to-string id))
                                    `((kind . "ChatListItem") (id . ,id) (name . ,(format "chat %d" id))
                                      (freshMessageCounter . 0)))))
            ("list_transports" '(((addr . "home@nine.testrun.org") (password . "not-to-show"))
                                 ((addr . "home2@chat.example.org") (password . "not-to-show-either"))))
            ("get_config" (and (equal (nth 1 params) "configured_addr") "home@nine.testrun.org"))
            ("remove_account" (setq accounts (remq (car params) accounts)) nil)))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (prompt) (setq asked prompt) answer)))
        (let ((buf (get-buffer-create "*deltachat*")))
          (unwind-protect
              (with-current-buffer buf
                (deltachat-list-mode)
                (set-window-buffer (selected-window) buf)
                (deltachat-list-refresh)
                (should (eq (lookup-key deltachat-list-mode-map "R") #'deltachat-list-relays))
                (should (eq (lookup-key deltachat-list-mode-map "D") #'deltachat-list-delete-profile))
                ;; R on a chat of Home lists Home's relays, without passwords
                (goto-char (point-min))
                (search-forward "chat 20")
                (let ((relays (deltachat-list-relays)))
                  (with-current-buffer relays
                    (should (equal (buffer-name) "*dc relays: Home*"))
                    (should (string-match-p "^nine.testrun.org +home@nine.testrun.org$" (buffer-string)))
                    (should-not (string-match-p "sending" (buffer-string)))
                    (should-not (member '("get_config" 2 "configured_addr") calls))
                    (should (string-match-p "^chat.example.org +home2@chat.example.org$" (buffer-string)))
                    (should-not (string-match-p "not-to-show" (buffer-string))))
                  (kill-buffer relays))
                ;; D on Home's header asks, and no keeps it
                (set-buffer buf)
                (goto-char (point-min))
                (search-forward "Home")
                (setq answer nil)
                (deltachat-list-delete-profile)
                (should (string-match-p "cannot be undone: delete the profile Home" asked))
                (should-not (assoc "remove_account" calls))
                ;; yes removes it, and the list follows
                (setq answer t)
                (deltachat-list-delete-profile)
                (should (equal (cdr (assoc "remove_account" calls)) '(2)))
                (should-not (string-match-p "Home\\|chat 20" (buffer-string)))
                (should (string-match-p "chat 10" (buffer-string))))
            (kill-buffer buf)))))))

(ert-deftest deltachat-test-add-a-profile ()
  (let (answers fail)
    (deltachat-test--with-server
        (lambda (method _params)
          (pcase method
            ("add_account" 5)
            ("init_transports" (when fail (error "No relay answers")) nil)))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) (pop answers)))
                ((symbol-function 'read-file-name) (lambda (&rest _) (pop answers)))
                ((symbol-function 'deltachat-start) #'ignore))
        (should (eq (lookup-key deltachat-list-mode-map "+") #'deltachat-add-profile))
        ;; nothing but a name: the fastest relay
        (setq answers (list "" "Work" ""))
        (should (eql (call-interactively #'deltachat-add-profile) 5))
        (should (equal (mapcar (lambda (c) (cons (car c) (cdr c)))
                               (seq-filter (lambda (c) (member (car c) '("add_account" "set_config" "init_transports" "start_io")))
                                           (reverse calls)))
                       '(("add_account") ("set_config" 5 "displayname" "Work")
                         ("init_transports" 5 :null) ("start_io" 5))))
        ;; an invite and an avatar: name and avatar first, then the relays
        (setq answers (list " https://i.delta.chat/#ABC " "Home" "/pics/me.png") calls nil)
        (call-interactively #'deltachat-add-profile)
        (should (equal (mapcar #'cdr (seq-filter (lambda (c) (member (car c) '("set_config" "init_transports")))
                                                 (reverse calls)))
                       '((5 "displayname" "Home") (5 "selfavatar" "/pics/me.png")
                         (5 "https://i.delta.chat/#ABC"))))
        ;; a name is needed
        (setq answers (list "" "  ") calls nil)
        (should-error (call-interactively #'deltachat-add-profile) :type 'user-error)
        (should-not (assoc "add_account" calls))
        ;; a profile whose relays fail is taken back
        (setq answers (list "" "Lost" "") fail t calls nil)
        (should-error (call-interactively #'deltachat-add-profile))
        (should (equal (cdr (assoc "remove_account" calls)) '(5)))))))

(ert-deftest deltachat-test-add-and-remove-relays ()
  (let ((relays '("me@nine.testrun.org")) asked)
    (deltachat-test--with-server
        (lambda (method params)
          (pcase method
            ("get_all_account_ids" '(2))
            ("get_account_info" '((kind . "Configured") (displayName . "Home")))
            ("list_transports" (mapcar (lambda (a) `((addr . ,a) (password . "secret"))) relays))
            ("add_transport_from_qr"
             (setq relays (append relays (list (concat "me@" (cadr (split-string (nth 1 params) ":")))))) nil)
            ("delete_transport"
             (when (= (length relays) 1) (error "Cannot remove the last transport"))
             (setq relays (delete (nth 1 params) relays)) nil)))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "chat.example.org"))
                ((symbol-function 'y-or-n-p) (lambda (prompt) (setq asked prompt) t)))
        (with-temp-buffer
          (let ((buf (deltachat--relays-buffer 2)))
            (unwind-protect
                (with-current-buffer buf
                  (should (eq (lookup-key deltachat-relays-mode-map "a") #'deltachat-relays-add))
                  (should (eq (lookup-key deltachat-relays-mode-map "d") #'deltachat-relays-remove))
                  ;; a domain alone becomes a dcaccount code
                  (call-interactively #'deltachat-relays-add)
                  (should (equal (cdr (assoc "add_transport_from_qr" calls)) '(2 "dcaccount:chat.example.org")))
                  (should (string-match-p "^chat.example.org +me@chat.example.org$" (buffer-string)))
                  ;; d removes the relay at point, after asking
                  (goto-char (point-min))
                  (deltachat-relays-remove)
                  (should (string-match-p "Remove the relay nine.testrun.org" asked))
                  (should (equal (cdr (assoc "delete_transport" calls)) '(2 "me@nine.testrun.org")))
                  (should-not (string-match-p "nine.testrun.org" (buffer-string)))
                  ;; the last one stays, and core says why
                  (goto-char (point-min))
                  (let ((err (should-error (deltachat-relays-remove) :type 'user-error)))
                    (should (string-match-p "last transport" (error-message-string err))))
                  (should-not (string-match-p "secret" (buffer-string))))
              (kill-buffer buf))))))))

(ert-deftest deltachat-test-profile-config ()
  (let ((config '(("addr" . "alice@example.org") ("mail_pw" . "hunter2") ("displayname" . "Alice")
                  ("sys.version" . "2.62.0") ("bcc_self" . nil)))
        answers asked)
    (deltachat-test--with-server
        (lambda (method params)
          (pcase method
            ("get_all_account_ids" '(1))
            ("get_account_info" '((kind . "Configured") (displayName . "Alice")))
            ("get_config" (and (equal (nth 1 params) "sys.config_keys")
                               "addr mail_pw displayname sys.version sys.config_keys bcc_self"))
            ("batch_get_config"
             (should-not (seq-contains-p (nth 1 params) "sys.config_keys"))
             (mapcar (lambda (k) (cons (intern k) (cdr (assoc k config)))) (append (nth 1 params) nil)))
            ("set_config"
             (when (string-prefix-p "sys." (nth 1 params)) (error "Cannot set sys.version"))
             (setf (alist-get (nth 1 params) config nil nil #'equal) (and (stringp (nth 2 params)) (nth 2 params)))
             nil)))
      (cl-letf (((symbol-function 'read-string) (lambda (_prompt initial &rest _) (push initial asked) (pop answers)))
                ((symbol-function 'read-passwd) (lambda (&rest _) (pop answers)))
                ((symbol-function 'y-or-n-p) #'always))
        (let ((buf (deltachat--config-buffer 1)))
          (unwind-protect
              (with-current-buffer buf
                (should (equal (buffer-name) "*dc config: Alice*"))
                (should (eq (lookup-key deltachat-list-mode-map "C") #'deltachat-list-config))
                ;; every key but the list of keys, the password hidden
                (should (equal (mapcar #'car tabulated-list-entries)
                               '("addr" "mail_pw" "displayname" "sys.version" "bcc_self")))
                (should (string-match-p "^ *displayname +Alice *$" (buffer-string)))
                (should-not (string-match-p "hunter2" (buffer-string)))
                (should (string-match-p "^ *mail_pw +\\*\\*\\*\\*" (buffer-string)))
                ;; v shows it at point, and hides it again
                (cl-flet ((goto (key) (goto-char (point-min))
                                (while (not (equal (tabulated-list-get-id) key)) (forward-line 1))))
                  (goto "mail_pw")
                  (deltachat-config-reveal)
                  (should (string-match-p "hunter2" (buffer-string)))
                  (deltachat-config-reveal)
                  (should-not (string-match-p "hunter2" (buffer-string)))
                  ;; e changes a value, starting from the current one
                  (goto "displayname")
                  (setq answers (list "Ally"))
                  (deltachat-config-edit)
                  (should (equal (car asked) "Alice"))
                  (should (equal (cdr (assoc "set_config" calls)) '(1 "displayname" "Ally")))
                  (should (string-match-p "^ *displayname +Ally *$" (buffer-string)))
                  (should (equal (tabulated-list-get-id) "displayname"))
                  ;; a secret is asked without echo
                  (goto "mail_pw")
                  (setq answers (list "correct horse"))
                  (deltachat-config-edit)
                  (should (equal (cdr (assoc "set_config" calls)) '(1 "mail_pw" "correct horse")))
                  ;; empty unsets
                  (goto "displayname")
                  (setq answers (list ""))
                  (deltachat-config-edit)
                  (should (equal (cdr (assoc "set_config" calls)) '(1 "displayname" :null)))
                  ;; core's refusal shows
                  (goto "sys.version")
                  (setq answers (list "3"))
                  (should-error (deltachat-config-edit) :type 'user-error)))
            (kill-buffer buf)))))))

(ert-deftest deltachat-test-events-never-wait-for-the-server ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1))))
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (let ((buf (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (with-current-buffer buf
              (goto-char (point-max))
              (insert "typing")
              (backward-char 3)
              (setq waits 0 calls nil)
              ;; a burst of events is fetched in one go, after the burst
              (dotimes (i 20)
                (let ((id (+ i 2)))
                  (setq deltachat-test--msgs (append deltachat-test--msgs (list (deltachat-test--msg id))))
                  (deltachat-test--event "IncomingMsg" 'chatId 10 'msgId id)
                  (deltachat-test--event "MsgsChanged" 'chatId 10 'msgId id)
                  (deltachat-test--event "ChatlistItemChanged" 'chatId 10)))
              (deltachat-test--event "ChatModified" 'chatId 10)
              (should-not calls)
              (deltachat--flush)
              (should (= waits 0))
              ;; one fetch for the buffer, one for the arrivals
              (should (= 2 (cl-count "get_messages" calls :key #'car :test #'equal)))
              (should (string-match-p "message 21\n \n> typing\\'" (buffer-string)))
              ;; point stays where it was in the input
              (should (equal (buffer-substring (point) (point-max)) "ing"))
              ;; a change of all messages loads the buffer anew, keeping the input
              (setq calls nil)
              (deltachat-test--event "MsgsChanged" 'chatId 0 'msgId 0)
              (deltachat--flush)
              (should (= waits 0))
              (should (string-match-p "message 21\n \n> typing\\'" (buffer-string)))
              (should (equal (buffer-substring (point) (point-max)) "ing")))
          (kill-buffer buf))))))

(ert-deftest deltachat-test-mute-a-profile ()
  (let ((muted (list (cons 2 "1"))) shown)
    (deltachat-test--with-server
        (lambda (method params)
          (pcase method
            ("get_all_account_ids" '(1 2))
            ("get_account_info" (if (eql (car params) 1) '((kind . "Configured") (displayName . "Work"))
                                  '((kind . "Configured") (displayName . "Home"))))
            ("get_config" (and (equal (nth 1 params) "is_muted") (alist-get (car params) muted)))
            ("set_config" (setf (alist-get (car params) muted) (nth 2 params)) nil)
            ("get_chatlist_entries" (if (eql (car params) 1) '(10) '(20)))
            ("get_chatlist_items_by_entries"
             (cl-loop for id across (nth 1 params)
                      collect (cons (intern (number-to-string id))
                                    `((kind . "ChatListItem") (id . ,id) (name . ,(format "chat %d" id))))))
            ("get_basic_chat_info" '((name . "Bob") (id . 20) (chatType . "Single")))
            ("get_messages" `((,(intern (number-to-string (aref (nth 1 params) 0)))
                               . ,(deltachat-test--msg 5 'text "hi"))))))
      (cl-letf (((symbol-function 'notifications-notify) (lambda (&rest props) (push props shown) 1)))
        (let ((buf (get-buffer-create "*deltachat*")) (deltachat--dbus t))
          (unwind-protect
              (with-current-buffer buf
                (deltachat-list-mode)
                (set-window-buffer (selected-window) buf)
                (deltachat-list-refresh)
                (should (eq (lookup-key deltachat-list-mode-map "M") #'deltachat-list-mute-profile))
                ;; a muted profile says so, its name in gray
                (should (string-match-p "\\`▾ Work +1 chat\n.*\n▾ Home (muted) +1 chat\n" (buffer-string)))
                (goto-char (point-min))
                (search-forward "Home")
                (should (eq (get-text-property (1- (point)) 'face) 'shadow))
                ;; and gets no notifications
                (deltachat--handle-event 2 '((kind . "IncomingMsg") (chatId . 20) (msgId . 5)))
                (deltachat--flush)
                (should-not shown)
                ;; M on a chat of it unmutes it
                (search-forward "chat 20")
                (deltachat-list-mute-profile)
                (should (equal (cdr (assoc "set_config" calls)) '(2 "is_muted" "0")))
                (should (string-match-p "\n▾ Home +1 chat\n" (buffer-string)))
                (deltachat--handle-event 2 '((kind . "IncomingMsg") (chatId . 20) (msgId . 5)))
                (deltachat--flush)
                (should shown)
                ;; M on a header mutes that profile
                (goto-char (point-min))
                (deltachat-list-mute-profile)
                (should (equal (cdr (assoc "set_config" calls)) '(1 "is_muted" "1")))
                (should (string-match-p "\\`▾ Work (muted) +1 chat\n" (buffer-string))))
            (kill-buffer buf)))))))

(ert-deftest deltachat-test-mark-a-chat-read-or-unread ()
  (let ((fresh 2) closed)
    (deltachat-test--with-server
        (lambda (method params)
          (pcase method
            ("get_all_account_ids" '(1))
            ("get_account_info" '((kind . "Configured") (displayName . "Alice")))
            ("get_chatlist_entries" '(10))
            ("get_chatlist_items_by_entries"
             `((,(intern "10") (kind . "ChatListItem") (id . 10) (name . "Bob") (freshMessageCounter . ,fresh))))
            ("get_fresh_msg_cnt" fresh)
            ("get_basic_chat_info" '((name . "Bob") (id . 10)))
            ("marknoticed_chat" (setq fresh 0) nil)
            ("markfresh_chat" (setq fresh 1) nil)))
      (cl-letf (((symbol-function 'notifications-close-notification) (lambda (id) (push id closed))))
        (let ((buf (get-buffer-create "*deltachat*")) (deltachat--dbus t))
          (puthash '(1 . 10) 7 deltachat--notifications)
          (setq deltachat--activity (list (cons '(1 . 10) (cons "Bob" 2))))
          (unwind-protect
              (with-current-buffer buf
                (deltachat-list-mode)
                (set-window-buffer (selected-window) buf)
                (deltachat-list-refresh)
                (should (eq (lookup-key deltachat-list-mode-map "r") #'deltachat-list-toggle-read))
                (goto-char (point-min))
                (should (string-match-p "^ +2 +Bob" (buffer-string)))
                ;; with new messages, r marks the chat read, and its count and notification go
                (deltachat-list-toggle-read)
                (should (equal (cdr (assoc "marknoticed_chat" calls)) '(1 10)))
                (should-not deltachat--activity)
                (should (equal closed '(7)))
                (should-not (string-match-p "^ +2 +Bob" (buffer-string)))
                (should (equal (tabulated-list-get-id) '(1 . 10)))
                ;; without, unread
                (deltachat-list-toggle-read)
                (should (equal (cdr (assoc "markfresh_chat" calls)) '(1 10)))
                (should (string-match-p "^ +1 +Bob" (buffer-string))))
            (kill-buffer buf)))))))

(ert-deftest deltachat-test-several-chats-at-once ()
  (let ((chats (list (list 10 nil nil 2) (list 11 nil nil 0) (list 12 nil nil 0))))
    (cl-flet ((chat (id) (assq id chats)))
      (deltachat-test--with-server
          (lambda (method params)
            (pcase method
              ("get_all_account_ids" '(1))
              ("get_account_info" '((kind . "Configured") (displayName . "Alice")))
              ("get_chatlist_entries" (mapcar #'car chats))
              ("get_chatlist_items_by_entries"
               (mapcar (lambda (c) (cons (intern (number-to-string (car c)))
                                         `((kind . "ChatListItem") (id . ,(car c)) (name . ,(format "chat %d" (car c)))
                                           (freshMessageCounter . ,(nth 3 c)))))
                       chats))
              ("get_basic_chat_info" (let ((c (chat (nth 1 params))))
                                       `((name . ,(format "chat %d" (car c))) (pinned . ,(nth 1 c))
                                         (isMuted . ,(nth 2 c)))))
              ("set_chat_visibility" (setf (nth 1 (chat (nth 1 params))) (equal (nth 2 params) "Pinned")) nil)
              ("set_chat_mute_duration"
               (setf (nth 2 (chat (nth 1 params))) (not (equal (alist-get 'kind (nth 2 params)) "NotMuted"))) nil)
              ("get_fresh_msg_cnt" (nth 3 (chat (nth 1 params))))
              ("marknoticed_chat" (setf (nth 3 (chat (nth 1 params))) 0) nil)
              ("markfresh_chat" (setf (nth 3 (chat (nth 1 params))) 1) nil)))
        (cl-letf (((symbol-function 'read-multiple-choice) (lambda (&rest _) '(?f "forever"))))
          (let ((buf (get-buffer-create "*deltachat*")))
            (unwind-protect
                (with-current-buffer buf
                  (deltachat-list-mode)
                  (set-window-buffer (selected-window) buf)
                  (deltachat-list-refresh)
                  (should (eq (lookup-key deltachat-list-mode-map "*") #'deltachat-list-mark))
                  (should (eq (lookup-key deltachat-list-mode-map "U") #'deltachat-list-unmark-all))
                  (cl-flet ((calls-of (method) (seq-filter (lambda (c) (equal (car c) method)) calls))
                            (marked-lines ()
                              (save-excursion
                                (goto-char (point-min))
                                (let (lines)
                                  (while (not (eobp))
                                    (when (seq-find (lambda (o) (overlay-get o 'display)) (overlays-at (point)))
                                      (push (tabulated-list-get-id) lines))
                                    (forward-line 1))
                                  (nreverse lines)))))
                    ;; * marks a chat and moves on, so two in a row mark two
                    (goto-char (point-min))
                    (deltachat-list-mark)
                    (deltachat-list-mark)
                    (should (equal (marked-lines) '((1 . 10) (1 . 11))))
                    ;; p pins both, and again unpins both
                    (setq calls nil)
                    (deltachat-list-pin)
                    (should (equal (reverse (calls-of "set_chat_visibility"))
                                   '(("set_chat_visibility" 1 10 "Pinned") ("set_chat_visibility" 1 11 "Pinned"))))
                    ;; the marks stay over the list loading again
                    (should (equal (marked-lines) '((1 . 10) (1 . 11))))
                    (setq calls nil)
                    (deltachat-list-pin)
                    (should (equal (mapcar #'last (calls-of "set_chat_visibility")) '(("Normal") ("Normal"))))
                    ;; one of them with new messages: r marks both read, and again unread
                    (setq calls nil)
                    (deltachat-list-toggle-read)
                    (should (equal (length (calls-of "marknoticed_chat")) 2))
                    (deltachat-list-toggle-read)
                    (should (equal (length (calls-of "markfresh_chat")) 2))
                    ;; m mutes both for the time asked once, and again unmutes them
                    (setq calls nil)
                    (deltachat-list-mute)
                    (should (equal (mapcar (lambda (c) (alist-get 'kind (nth 3 c))) (calls-of "set_chat_mute_duration"))
                                   '("Forever" "Forever")))
                    (setq calls nil)
                    (deltachat-list-mute)
                    (should (equal (mapcar (lambda (c) (alist-get 'kind (nth 3 c))) (calls-of "set_chat_mute_duration"))
                                   '("NotMuted" "NotMuted")))
                    ;; e archives both
                    (setq calls nil)
                    (deltachat-list-archive)
                    (should (equal (sort (mapcar #'cl-third (calls-of "set_chat_visibility")) #'<) '(10 11)))
                    ;; * on a marked chat unmarks it, U all
                    (goto-char (point-min))
                    (deltachat-list-mark)
                    (should (equal (marked-lines) '((1 . 11))))
                    (deltachat-list-unmark-all)
                    (should-not (marked-lines))
                    ;; without marks, an active region says which chats
                    (goto-char (point-min))
                    (forward-line 1)
                    (push-mark (point) t t)
                    (forward-line 1)
                    (end-of-line)
                    (let ((transient-mark-mode t))
                      (setq calls nil)
                      (deltachat-list-pin)
                      (should (equal (sort (mapcar #'cl-third (calls-of "set_chat_visibility")) #'<) '(11 12))))
                    ;; and without either, the chat on the line
                    (deactivate-mark)
                    (goto-char (point-min))
                    (setq calls nil)
                    (deltachat-list-pin)
                    (should (equal (mapcar #'cl-third (calls-of "set_chat_visibility")) '(10)))))
              (kill-buffer buf))))))))

(ert-deftest deltachat-test-delete-several-chats ()
  (let (choices answer)
    (deltachat-test--with-server
        (lambda (method params)
          (pcase method
            ("get_all_account_ids" '(1))
            ("get_account_info" '((kind . "Configured") (displayName . "Alice")))
            ("get_chatlist_entries" '(10 11 12))
            ("get_chatlist_items_by_entries"
             (mapcar (lambda (id) (cons (intern (number-to-string id))
                                        `((kind . "ChatListItem") (id . ,id) (name . ,(format "chat %d" id)))))
                     '(10 11 12)))
            ("get_full_chat_by_id" (if (eql (nth 1 params) 11) '((chatType . "Group") (selfInGroup . t))
                                     '((chatType . "Single"))))))
      (cl-letf (((symbol-function 'read-multiple-choice)
                 (lambda (prompt options &rest _) (push (cons prompt (mapcar #'car options)) choices)
                   (assq answer options))))
        (let ((buf (get-buffer-create "*deltachat*")))
          (unwind-protect
              (with-current-buffer buf
                (deltachat-list-mode)
                (set-window-buffer (selected-window) buf)
                (deltachat-list-refresh)
                (cl-flet ((calls-of (method) (mapcar #'cdr (seq-filter (lambda (c) (equal (car c) method)) calls))))
                  (goto-char (point-min))
                  (deltachat-list-mark)
                  (deltachat-list-mark)
                  ;; asked once for both; cancel does nothing
                  (setq answer ?c calls nil)
                  (deltachat-list-leave)
                  (should (equal (car choices) '("Delete 2 chats?" ?l ?d ?c)))
                  (should-not (calls-of "delete_chat"))
                  (should-not (calls-of "leave_group"))
                  ;; leave & delete leaves the group, and deletes both
                  (setq answer ?d calls nil)
                  (deltachat-list-leave)
                  (should (equal (calls-of "leave_group") '((1 11))))
                  (should (equal (reverse (calls-of "delete_chat")) '((1 10) (1 11))))
                  ;; without a group among them, only delete is offered
                  (deltachat-list-unmark-all)
                  (goto-char (point-min))
                  (deltachat-list-mark)
                  (forward-line 1)
                  (deltachat-list-mark)
                  (setq calls nil)
                  (deltachat-list-leave)
                  (should (equal (car choices) '("Delete 2 chats?" ?d ?c)))
                  (should (equal (reverse (calls-of "delete_chat")) '((1 10) (1 12))))))
            (kill-buffer buf)))))))

(ert-deftest deltachat-test-forward-messages ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1 'text "first") (deltachat-test--msg 2 'text "second")))
        opened)
    (deltachat-test--with-server
        (let ((answers (deltachat-test--answers 'deltachat-test--msgs)))
          (lambda (method params)
            (pcase method
              ("get_all_account_ids" '(1 2))
              ("get_account_info" (if (eql (car params) 1) '((kind . "Configured") (displayName . "Work"))
                                    '((kind . "Configured") (displayName . "Home"))))
              ("get_chatlist_entries" (if (eql (car params) 1) '(11 13 14 15) '(20)))
              ("get_chatlist_items_by_entries"
               (cl-loop for id across (nth 1 params)
                        collect (cons (intern (number-to-string id))
                                      `((kind . "ChatListItem") (id . ,id) (name . ,(format "chat %d" id))
                                        (isContactRequest . ,(eql id 13)) (isDeviceTalk . ,(eql id 14))
                                        (chatType . ,(if (eql id 15) "Group" "Single"))
                                        (isSelfInGroup . ,(not (eql id 15)))))))
              ("get_full_chat_by_id" `((name . ,(format "chat %d" (nth 1 params))) (canSend . t)))
              (_ (funcall answers method params)))))
      (cl-letf (((symbol-function 'deltachat-open-chat) (lambda (a c) (setq opened (list a c)) (current-buffer))))
        (let ((buf (deltachat--chat-buffer 1 10 t)) forward)
          (unwind-protect
              (progn
                (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c C-f")) #'deltachat-forward))
                (with-current-buffer buf
                  (goto-char (point-min))
                  (search-forward "second")
                  (setq calls nil)
                  (setq forward (deltachat-forward)))
                (with-current-buffer forward
                  (should (derived-mode-p 'deltachat-forward-mode))
                  (should (string-match-p "\\`\\*dc forward" (buffer-name)))
                  ;; the chat list of all profiles, as for forwarding: DC_GCL_FOR_FORWARDING | DC_GCL_NO_SPECIALS
                  (should (equal (sort (mapcar #'cadr (seq-filter (lambda (c) (equal (car c) "get_chatlist_entries")) calls)) #'<)
                                 '(1 2)))
                  (should (seq-every-p (lambda (c) (or (not (equal (car c) "get_chatlist_entries")) (eql (nth 2 c) 10))) calls))
                  ;; contact requests, the device chat and groups left cannot be written to
                  (should (string-match-p "chat 11" (buffer-string)))
                  (should (string-match-p "chat 20" (buffer-string)))
                  (should-not (string-match-p "chat 1[345]" (buffer-string)))
                  ;; RET on a chat of another profile forwards there, and opens it
                  (goto-char (point-min))
                  (search-forward "chat 20")
                  (deltachat-forward-here)
                  (should (equal (cdr (assoc "forward_messages_to_account" calls)) '(1 [2] 2 20)))
                  (should (equal opened '(2 20)))
                  (should-not (buffer-live-p forward)))
                ;; with a region, all the messages in it, to a chat of the same profile
                (with-current-buffer buf
                  (goto-char (point-min))
                  (search-forward "first")
                  (push-mark (point) t t)
                  (search-forward "second")
                  (let ((transient-mark-mode t))
                    (setq forward (deltachat-forward))))
                (with-current-buffer forward
                  (goto-char (point-min))
                  (search-forward "chat 11")
                  (deltachat-forward-here)
                  (should (equal (cdr (assoc "forward_messages" calls)) '(1 [1 2] 11))))
                ;; a forwarded message says so, as in other clients
                (should (string-match-p "\\`[-0-9: ]+ Alice: Forwarded\n  hi\n\\'"
                                        (deltachat--format-message
                                         (deltachat-test--msg 3 'text "hi" 'isForwarded t)))))
            (when (buffer-live-p forward) (kill-buffer forward))
            (kill-buffer buf)))))))

(ert-deftest deltachat-test-several-messages-at-once ()
  (defvar deltachat-test--msgs)
  (let* ((dir (make-temp-file "deltachat-test-" t))
         (blob-a (expand-file-name "a1b2" dir)) (blob-b (expand-file-name "c3d4" dir))
         (out (expand-file-name "out" dir))
         (deltachat-test--msgs (list (deltachat-test--msg 1 'text "one")
                                     (deltachat-test--msg 2 'text "two" 'file blob-a 'fileName "photo.jpg")
                                     (deltachat-test--msg 3 'text "three" 'file blob-b 'fileName "photo.jpg")))
         answer)
    (with-temp-file blob-a (insert "A"))
    (with-temp-file blob-b (insert "B"))
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) answer)))
        (let ((buf (deltachat--chat-buffer 1 10 t)))
          (unwind-protect
              (with-current-buffer buf
                (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c C-m")) #'deltachat-mark-message))
                (cl-flet ((goto (text) (goto-char (point-min)) (search-forward text) (backward-char 1))
                          (marked () (sort (delete-dups (mapcar (lambda (o) (get-text-property (overlay-start o) 'deltachat-msg))
                                                                (seq-filter (lambda (o) (overlay-get o 'deltachat-mark))
                                                                            (overlays-in (point-min) (point-max)))))
                                           #'<)))
                  ;; C-c C-m marks the message at point and goes on to the next
                  (goto "one")
                  (deltachat-mark-message nil)
                  (should (equal (get-text-property (point) 'deltachat-msg) 2))
                  (goto "three")
                  (deltachat-mark-message nil)
                  (should (equal (marked) '(1 3)))
                  ;; forwarding takes the marked ones, oldest first
                  (let ((list (deltachat-forward)))
                    (should (equal (buffer-local-value 'deltachat--forward list) '(1 1 3)))
                    (kill-buffer list))
                  (set-buffer buf)
                  ;; no deletes nothing
                  (setq answer nil calls nil)
                  (deltachat-delete nil)
                  (should-not (assoc "delete_messages" calls))
                  ;; C-u deletes them for everyone, and they go from the buffer with their marks
                  (setq answer t)
                  (deltachat-delete t)
                  (should (equal (cdr (assoc "delete_messages_for_all" calls)) '(1 [1 3])))
                  (should-not (string-match-p "one\\|three" (buffer-string)))
                  (should-not deltachat--marked)
                  (should-not (marked))
                  ;; the files of several go into a directory, a name taken twice numbered
                  (deltachat--fill '(1 2 3) '(1 2 3)
                                   (mapcar (lambda (m) (cons (intern (number-to-string (alist-get 'id m))) m))
                                           deltachat-test--msgs))
                  (goto "one")
                  (push-mark (point) t t)
                  (goto "three")
                  (let ((transient-mark-mode t))
                    (deltachat-save-attachment out))
                  (should (equal (directory-files out nil "photo") '("photo (2).jpg" "photo.jpg")))
                  (should (equal (with-temp-buffer (insert-file-contents (expand-file-name "photo.jpg" out)) (buffer-string))
                                 "A"))
                  ;; C-u C-c C-m unmarks all
                  (goto "one")
                  (deltachat-mark-message nil)
                  (deltachat-mark-message '(4))
                  (should-not (marked))
                  ;; without marks or a region, the message at point
                  (deactivate-mark)
                  (goto "two")
                  (setq calls nil)
                  (deltachat-delete nil)
                  (should (equal (cdr (assoc "delete_messages" calls)) '(1 [2])))))
            (kill-buffer buf)
            (delete-directory dir t)))))))

(ert-deftest deltachat-test-enter-sends-or-not ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1 'text "hi"))))
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (let ((buf (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (with-current-buffer buf
              (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-<return>")) #'deltachat-control-return))
              (should (eq (lookup-key deltachat-chat-mode-map (kbd "S-<return>")) #'newline))
              (should (eq deltachat-enter-sends t))
              (cl-flet ((sent () (mapcar (lambda (c) (alist-get 'text (nth 3 c)))
                                         (seq-filter (lambda (c) (equal (car c) "send_msg")) calls))))
                ;; RET sends by default
                (goto-char (point-max))
                (insert "one")
                (deltachat-return)
                (should (equal (sent) '("one")))
                ;; without, RET is a new line, and C-RET sends
                (let ((deltachat-enter-sends nil))
                  (insert "two")
                  (deltachat-return)
                  (insert "lines")
                  (should (equal (sent) '("one")))
                  (deltachat-control-return)
                  (should (equal (car (sent)) "two\nlines")))
                ;; C-RET sends with it too
                (insert "three")
                (deltachat-control-return)
                (should (equal (car (sent)) "three"))))
          (kill-buffer buf))))))

(ert-deftest deltachat-test-what-goes-where-in-the-config-dir ()
  "Core's profiles are in accounts in the config directory, which only the
server touches; deltachat.el keeps its own things next to it."
  (let ((deltachat-config-dir "/home/me/dc/") started)
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest _) (setq started process-environment) (make-pipe-process :name "fake" :noquery t)))
              ((symbol-function 'deltachat--server-program) (lambda () "/usr/bin/deltachat-rpc-server"))
              ((symbol-function 'deltachat-call-sync) (lambda (&rest _) nil))
              ((symbol-function 'deltachat--poll-events) #'ignore)
              ((symbol-function 'run-at-time) (lambda (&rest _) nil))
              ((symbol-function 'deltachat-call) #'ignore))
      (let ((deltachat--process nil))
        (unwind-protect
            (progn
              (deltachat-start)
              (should (member "DC_ACCOUNTS_PATH=/home/me/dc/accounts" started)))
          (when (processp deltachat--process) (delete-process deltachat--process)))))
    (should (string-prefix-p "/home/me/dc/thumbnails/" (deltachat--thumb-file "/blobs/a.jpg")))))

(ert-deftest deltachat-test-server-and-accounts-dir-defaults ()
  (let* ((dir (make-temp-file "deltachat-test-" t))
         (default-directory (file-name-as-directory dir))
         (decoy (expand-file-name "deltachat-rpc-server" dir))
         found asked saved)
    (with-temp-file decoy (insert "#!/bin/sh\n"))
    (set-file-modes decoy #o755)
    (unwind-protect
        (cl-letf (((symbol-function 'executable-find) (lambda (name) (setq found name) "/usr/bin/deltachat-rpc-server"))
                  ((symbol-function 'read-directory-name) (lambda (&rest args) (setq asked args) "~/dc-accounts/"))
                  ((symbol-function 'read-char-choice) (lambda (&rest _) ?y))
                  ((symbol-function 'deltachat--runs-p) #'always)
                  ((symbol-function 'customize-save-variable) (lambda (var value &rest _) (setq saved (list var value)))))
          ;; unset, the server is the one on PATH, not a file of that name here
          (let ((deltachat-rpc-server nil))
            (should (equal (deltachat--server-program) "/usr/bin/deltachat-rpc-server"))
            (should (equal found "deltachat-rpc-server")))
          (let ((deltachat-rpc-server "deltachat-rpc-server"))
            (should (equal (deltachat--server-program) "/usr/bin/deltachat-rpc-server")))
          ;; a file name is taken as it is
          (let ((deltachat-rpc-server decoy))
            (should (equal (deltachat--server-program) decoy)))
          ;; unset, the accounts directory is asked for, and kept
          (let ((deltachat-config-dir nil))
            (should (equal (deltachat--config-dir) (expand-file-name "~/dc-accounts/")))
            (should asked)
            (should (equal deltachat-config-dir (expand-file-name "~/dc-accounts/")))
            (should (equal saved (list 'deltachat-config-dir (expand-file-name "~/dc-accounts/"))))
            ;; and not asked again
            (setq asked nil)
            (deltachat--config-dir)
            (should-not asked)))
      (delete-directory dir t))))

(ert-deftest deltachat-test-server-asked-for-when-not-found ()
  (let* ((dir (make-temp-file "deltachat-test-" t))
         (server (expand-file-name "my-dc-server" dir))
         (answer ?\r) asked saved checked)
    (with-temp-file server (insert "#!/bin/sh\n"))
    (set-file-modes server #o755)
    (unwind-protect
        (cl-letf (((symbol-function 'executable-find) (lambda (_) nil))
                  ((symbol-function 'read-file-name) (lambda (prompt &rest _) (setq asked prompt) server))
                  ((symbol-function 'deltachat--runs-p) (lambda (p) (push p checked) t))
                  ((symbol-function 'read-char-choice) (lambda (&rest _) answer))
                  ((symbol-function 'customize-save-variable) (lambda (var value &rest _) (setq saved (list var value)))))
          ;; not on the PATH: asked for, and RET does not keep it
          (let ((deltachat-rpc-server nil))
            (should (equal (deltachat--server-program) server))
            (should (string-match-p "not on the PATH" asked))
            (should (equal deltachat-rpc-server server))
            (should-not saved)
            ;; set now, not asked again
            (setq asked nil)
            (should (equal (deltachat--server-program) server))
            (should-not asked))
          ;; y keeps it
          (let ((deltachat-rpc-server nil))
            (setq answer ?y)
            (deltachat--server-program)
            (should (equal saved (list 'deltachat-rpc-server server))))
          ;; on the PATH but not running is as good as not there
          (let ((deltachat-rpc-server nil) (asked nil))
            (cl-letf (((symbol-function 'executable-find) (lambda (_) "/usr/bin/deltachat-rpc-server"))
                      ((symbol-function 'deltachat--runs-p) (lambda (p) (not (equal p "/usr/bin/deltachat-rpc-server")))))
              (should (equal (deltachat--server-program) server))))
          ;; RET says no to keeping the accounts directory too
          (let ((deltachat-config-dir nil))
            (setq answer ?\r saved nil)
            (cl-letf (((symbol-function 'read-directory-name) (lambda (&rest _) "~/dc/")))
              (deltachat--config-dir))
            (should-not saved)))
      (delete-directory dir t))))

(ert-deftest deltachat-test-new-chat-in-the-profile-at-point ()
  (let (prompted)
    (deltachat-test--with-server
        (lambda (method params)
          (pcase method
            ("get_all_account_ids" '(1 2))
            ("get_account_info" (if (eql (car params) 1) '((kind . "Configured") (displayName . "Work"))
                                  '((kind . "Configured") (displayName . "Home"))))
            ("get_chatlist_entries" (if (eql (car params) 1) '(10) '(20)))
            ("get_chatlist_items_by_entries"
             (cl-loop for id across (nth 1 params)
                      collect (cons (intern (number-to-string id))
                                    `((kind . "ChatListItem") (id . ,id) (name . ,(format "chat %d" id))))))
            ("create_broadcast" 30)))
      ;; RET on the empty question takes the default
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (prompt _coll &optional _pred _req _init _hist def) (setq prompted prompt) def))
                ((symbol-function 'read-multiple-choice) (lambda (&rest _) '(?c "channel")))
                ((symbol-function 'read-string) (lambda (&rest _) "News"))
                ((symbol-function 'deltachat-open-chat) (lambda (&rest _) (current-buffer))))
        (let ((buf (get-buffer-create "*deltachat*")))
          (unwind-protect
              (with-current-buffer buf
                (deltachat-list-mode)
                (set-window-buffer (selected-window) buf)
                (deltachat-list-refresh)
                ;; on a chat of Home, and on Work's header
                (goto-char (point-min))
                (search-forward "chat 20")
                (deltachat-new-chat)
                (should (equal (cdr (assoc "create_broadcast" calls)) '(2 "News")))
                (should (string-match-p "Home" prompted))
                (goto-char (point-min))
                (deltachat-new-chat)
                (should (equal (cdr (assoc "create_broadcast" calls)) '(1 "News"))))
            (kill-buffer buf)))))))

(ert-deftest deltachat-test-redrawn-message-keeps-point ()
  (defvar deltachat-test--msgs)
  (let* ((reacted (lambda (n) `((reactions . (((emoji . "👍") (count . ,n)) ((emoji . "😂") (count . 1)))))))
         (deltachat-test--msgs (list (deltachat-test--msg 1 'text "hi" 'reactions (funcall reacted 1))
                                     (deltachat-test--msg 2 'text "there"))))
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (let ((buf (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (with-current-buffer buf
              (set-window-buffer (selected-window) buf)
              (goto-char (point-min))
              (search-forward "[😂")
              (let ((before (- (point) (line-beginning-position))))
                ;; my reaction comes back, and the message is drawn anew
                (deltachat--put-message 1 (deltachat-test--msg 1 'text "hi" 'reactions (funcall reacted 2)))
                (should (string-match-p "\\[👍\u00a02\\]" (buffer-string)))
                (should (= (- (point) (line-beginning-position)) before))
                (should (looking-back "\\[😂" (line-beginning-position)))
                (should (= (window-point) (point)))))
          (kill-buffer buf))))))

(ert-deftest deltachat-test-contact-list-grouped-by-profile ()
  (deltachat-test--with-server
      (lambda (method params)
        (pcase method
          ("get_all_account_ids" '(1 2))
          ("get_account_info" (if (eql (car params) 1)
                                  '((kind . "Configured") (displayName . "Work") (color . "#aa3300"))
                                '((kind . "Configured") (displayName . "Home") (color . "#0033aa"))))
          ("get_contacts" (if (eql (car params) 1)
                              '(((id . 11) (displayName . "Alice") (color . "#aa3300"))
                                ((id . 12) (displayName . "Bob") (color . "#00aa33")))
                            '(((id . 21) (displayName . "Carol") (color . "#3300aa")))))
          ("block_contact" nil)))
    (cl-letf (((symbol-function 'deltachat-start) #'ignore)
              ((symbol-function 'y-or-n-p) #'always))
      (let ((buf (deltachat-contacts)))
        (unwind-protect
            (with-current-buffer buf
              ;; no profile column; a header over each profile's contacts
              (should-not (seq-find (lambda (column) (equal (car column) "Profile")) tabulated-list-format))
              (should (string-match-p "\\`▾ Work +2 contacts\n.*Alice.*\n.*Bob.*\n▾ Home +1 contact\n.*Carol.*\n\\'"
                                      (buffer-string)))
              (should (eq (lookup-key deltachat-contacts-mode-map (kbd "TAB")) #'deltachat-list-toggle-profile))
              ;; the count in gray, each row with a bar in its profile's color
              (goto-char (point-min))
              (search-forward "2 contacts")
              (should (eq (get-text-property (1- (point)) 'face) 'shadow))
              (search-forward "Carol")
              (beginning-of-line)
              (should (equal (char-after) ?▌))
              (should (equal (plist-get (get-text-property (point) 'face) :foreground) "#0033aa"))
              ;; b on a contact still works, on a header it refuses
              (deltachat-contacts-block)
              (should (equal (cdr (assoc "block_contact" calls)) '(2 21)))
              (goto-char (point-min))
              (should-error (deltachat-contacts-block) :type 'user-error)
              ;; RET on a header collapses its profile, and again expands it,
              ;; without asking the server and drawing only that profile anew
              (setq calls nil)
              (deltachat-contacts-open)
              (should (string-match-p "\\`▸ Work +2 contacts\n▾ Home" (buffer-string)))
              (should-not calls)
              (let ((drawn (buffer-string)) (entries tabulated-list-entries))
                (deltachat-contacts-refresh)
                (should (equal (buffer-string) drawn))
                (should (equal tabulated-list-entries entries)))
              (deltachat-contacts-refresh)
              (should (string-match-p "\\`▸ Work" (buffer-string)))
              (goto-char (point-min))
              (deltachat-list-toggle-profile)
              (should (string-match-p "\\`▾ Work.*\n.*Alice" (buffer-string)))
              ;; with images, each contact has its avatar in front, or its letter
              (cl-letf (((symbol-function 'display-images-p) #'always)
                        ((symbol-function 'image-type-available-p) #'always)
                        ;; a terminal Emacs draws no images
                        ((symbol-function 'deltachat--list-avatar)
                         (lambda (item) (propertize "  " 'display `(image :type svg :name ,(alist-get 'name item))))))
                (deltachat-contacts-refresh))
              (should (equal (car (aref tabulated-list-format 0)) ""))
              (goto-char (point-min))
              (search-forward "Carol")
              (beginning-of-line)
              (let ((image (text-property-search-forward 'display nil (lambda (_ v) (eq (car-safe v) 'image)))))
                (should (equal (plist-get (cdr (prop-match-value image)) :name) "Carol"))
                (should (< (prop-match-end image) (save-excursion (search-forward "Carol"))))))
          (kill-buffer buf))))))

(ert-deftest deltachat-test-member-list-and-picker-show-avatars ()
  (let (asked)
    (deltachat-test--with-server
        (lambda (method params)
          (pcase method
            ("get_full_chat_by_id" '((name . "Trip") (id . 10) (chatType . "Group") (selfInGroup . t)
                                     (contactIds . (1 11))))
            ("get_message_ids" nil)
            ("get_contacts_by_ids"
             (cl-loop for id across (nth 1 params)
                      collect (cons (intern (number-to-string id))
                                    (if (eql id 1) '((id . 1) (displayName . "Me") (color . "#123456"))
                                      '((id . 11) (displayName . "Alice") (color . "#aa3300")
                                        (profileImage . "/blobs/alice.png"))))))
            ("get_contacts" '(((id . 12) (displayName . "Bob") (color . "#0033aa"))))))
      (cl-letf (((symbol-function 'display-images-p) #'always)
                ((symbol-function 'image-type-available-p) #'always)
                ;; a terminal Emacs draws no images
                ((symbol-function 'deltachat--avatar-image)
                 (lambda (lines &rest args) (propertize "  " 'display `(image :type svg :lines ,lines ,@args))))
                ((symbol-function 'deltachat--list-avatar)
                 (lambda (item) (propertize "  " 'display `(image :type svg :file ,(alist-get 'avatarPath item)
                                                                 :name ,(alist-get 'name item)))))
                ((symbol-function 'y-or-n-p) (lambda (prompt) (setq asked prompt) nil)))
        (let ((chat (deltachat--chat-buffer 1 10 t)))
          (cl-flet ((avatar-before (name)
                      (goto-char (point-min))
                      (search-forward name)
                      (let ((end (match-beginning 0)))
                        (beginning-of-line)
                        (let ((image (text-property-search-forward 'display nil (lambda (_ v) (eq (car-safe v) 'image)))))
                          (and image (< (prop-match-end image) end) (cdr (prop-match-value image)))))))
            (unwind-protect
                (let ((members (with-current-buffer chat (deltachat-chat-profile))))
                  (with-current-buffer members
                    ;; the chat's letter on its color, five lines high, over the members
                    (goto-char (point-min))
                    (should (equal (tabulated-list-get-id) '(:top avatar)))
                    (should (equal (plist-get (cdr (get-text-property (point) 'display)) :letter) "T"))
                    (should (equal (plist-get (cdr (get-text-property (point) 'display)) :lines) 5))
                    ;; a drawn letter is no file to open
                    (should-error (deltachat-chat-profile-open) :type 'user-error)
                    (should (equal (car (aref tabulated-list-format 0)) ""))
                    (should (equal (plist-get (avatar-before "Alice") :file) "/blobs/alice.png"))
                    (should (equal (plist-get (avatar-before "Me  ") :name) "Me"))
                    ;; d still names the member, past the image column
                    (goto-char (point-min))
                    (search-forward "Alice")
                    (deltachat-chat-profile-remove)
                    (should (string-match-p "Remove Alice from" asked))
                    (with-current-buffer (deltachat-chat-profile-add)
                      (should (equal (plist-get (avatar-before "Bob") :name) "Bob"))
                      ;; added, Bob is named, not his image
                      (goto-char (point-min))
                      (search-forward "Bob")
                      (let (said)
                        (cl-letf (((symbol-function 'message) (lambda (f &rest args) (setq said (apply #'format f args)))))
                          (deltachat-picker-add))
                        (should (equal said "Added Bob"))))
                    (kill-buffer)))
              (let ((deltachat--process nil)) (kill-buffer chat)))))))))

(ert-deftest deltachat-test-search-messages-in-a-chat ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1 'text "the plan for Friday")
                                    (deltachat-test--msg 2 'text "something else")
                                    (deltachat-test--msg 3 'text "new PLAN: Saturday"))))
    (deltachat-test--with-server
        (let ((answers (deltachat-test--answers 'deltachat-test--msgs)))
          (lambda (method params)
            (pcase method
              ("search_messages" (and (equal (nth 1 params) "plan") (eql (nth 2 params) 10) '(3 1)))
              (_ (funcall answers method params)))))
      (let ((chat (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (progn
              (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c C-/")) #'deltachat-search-messages))
              (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c C-_")) #'deltachat-search-messages))
              (let ((found (with-current-buffer chat (deltachat-search-messages "plan"))))
                (with-current-buffer found
                  (should (derived-mode-p 'deltachat-search-mode))
                  (should (equal (buffer-name) "*dc search: Alice*"))
                  (should (string-match-p "plan: 2" mode-name))
                  ;; the matching messages as the chat shows them, oldest first
                  (should (string-match-p "the plan for Friday.*\n.*new PLAN: Saturday" (buffer-string)))
                  (should-not (string-match-p "something else" (buffer-string)))
                  ;; the matches stand out
                  (goto-char (point-min))
                  (let ((case-fold-search nil)) (search-forward "PLAN"))
                  (should (seq-find (lambda (o) (eq (overlay-get o 'face) 'match)) (overlays-at (1- (point)))))
                  ;; RET goes to the message in its chat
                  (deltachat-pinned-goto)
                  (should (eq (current-buffer) chat))
                  (should (eql (get-text-property (point) 'deltachat-msg) 3)))
                (kill-buffer found))
              ;; nothing found says so
              (with-current-buffer chat
                (should-error (deltachat-search-messages "nothing") :type 'user-error)))
          (kill-buffer chat))))))

(ert-deftest deltachat-test-search-messages-everywhere ()
  (let ((msgs `((1 . ((1 . ,(deltachat-test--msg 1 'chatId 10 'text "milk at noon" 'timestamp 100))
                      (2 . ,(deltachat-test--msg 2 'chatId 11 'text "no MILK left" 'timestamp 300))
                      (3 . ,(deltachat-test--msg 3 'chatId 10 'text "more milk"
                                             'timestamp 200 'reactions '((reactions . (((emoji . "👍") (count . 1)))))))))
                (2 . ((7 . ,(deltachat-test--msg 7 'chatId 20 'text "milk for Home" 'timestamp 50))))))
        opened)
    (deltachat-test--with-server
        (lambda (method params)
          (pcase method
            ("get_all_account_ids" '(1 2))
            ("get_account_info" (if (eql (car params) 1) '((kind . "Configured") (displayName . "Work"))
                                  '((kind . "Configured") (displayName . "Home"))))
            ("search_messages" (should (eq (nth 2 params) :null))
             (mapcar #'car (alist-get (car params) msgs)))
            ("get_messages" (cl-loop for id across (nth 1 params)
                                     collect (cons (intern (number-to-string id))
                                                   (alist-get id (alist-get (car params) msgs)))))
            ("get_basic_chat_info" `((name . ,(format "chat %d" (nth 1 params))) (id . ,(nth 1 params))))))
      (cl-letf (((symbol-function 'deltachat-open-chat)
                 (lambda (a c) (setq opened (list a c)) (pop-to-buffer-same-window (deltachat--chat-buffer a c t))))
                ((symbol-function 'deltachat--goto-message) (lambda (id) (setq opened (append opened (list id))))))
        (should (eq (lookup-key deltachat-list-mode-map (kbd "C-c /")) #'deltachat-list-search-messages))
        (should-not (lookup-key deltachat-list-mode-map "s"))
        (should (eq (lookup-key deltachat-found-mode-map (kbd "C-c /")) #'deltachat-list-search-messages))
        (let ((found (deltachat-list-search-messages "milk")))
          (unwind-protect
              (with-current-buffer found
                (should (derived-mode-p 'deltachat-found-mode))
                (should (string-match-p "milk: 4" mode-name))
                ;; by profile, then by chat with the newest match first, the messages in it oldest first
                (should (string-match-p (concat "\\`Work\n"
                                                "chat 11\n.*no MILK left\n"
                                                "chat 10\n.*milk at noon\n.*more milk.*\n  \\[👍.*\n"
                                                "Home\n"
                                                "chat 20\n.*milk for Home\n\\'")
                                        (buffer-substring-no-properties (point-min) (point-max))))
                ;; RET opens the message in its chat, of its profile
                (goto-char (point-min))
                (search-forward "milk for Home")
                (deltachat-found-goto)
                (should (equal opened '(2 20 7)))
                (set-buffer found)
                ;; a reaction there is no button, RET on it goes to the message too
                (goto-char (point-min))
                (search-forward "[👍")
                (should-not (button-at (1- (point))))
                (deltachat-found-goto)
                (should (equal opened '(1 10 3)))
                (set-buffer found)
                ;; C-u C-c /: only the profile at point, here that of the line
                (goto-char (point-min))
                (search-forward "milk for Home")
                (let ((current-prefix-arg '(4)) asked)
                  (cl-letf (((symbol-function 'read-string) (lambda (prompt &rest _) (setq asked prompt) "milk")))
                    (call-interactively #'deltachat-list-search-messages))
                  (should (equal asked "Search the messages of Home: ")))
                (should (string-match-p "\\`chat 20\n.*milk for Home\n\\'" (buffer-substring-no-properties (point-min) (point-max))))
                (should (equal (cdr (assoc "search_messages" calls)) '(2 "milk" :null))))
            (kill-buffer found)
            (dolist (b (buffer-list)) (when (string-prefix-p "*dc: chat" (buffer-name b))
                                        (let ((deltachat--process nil)) (kill-buffer b))))))))))

(ert-deftest deltachat-test-share-a-message-as-draft ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1 'text "see the map" 'file "/blobs/ab12.png"
                                                         'fileName "map.png" 'viewType "Image")
                                    (deltachat-test--msg 2 'text "other")))
        target)
    (deltachat-test--with-server
        (let ((answers (deltachat-test--answers 'deltachat-test--msgs)))
          (lambda (method params)
            (pcase method
              ("get_all_account_ids" '(1 2))
              ("get_account_info" (if (eql (car params) 1) '((kind . "Configured") (displayName . "Work"))
                                    '((kind . "Configured") (displayName . "Home"))))
              ("get_chatlist_entries" (if (eql (car params) 1) '(10) '(20)))
              ("get_chatlist_items_by_entries"
               (cl-loop for id across (nth 1 params)
                        collect (cons (intern (number-to-string id))
                                      `((kind . "ChatListItem") (id . ,id) (name . ,(format "chat %d" id))))))
              ("get_full_chat_by_id" `((name . ,(format "chat %d" (nth 1 params))) (id . ,(nth 1 params))
                                       (canSend . t)))
              (_ (funcall answers method params)))))
      (let ((buf (deltachat--chat-buffer 1 10 t)) list)
        (unwind-protect
            (progn
              (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c M-f")) #'deltachat-share))
              (with-current-buffer buf
                (goto-char (point-min))
                (search-forward "see the map")
                (setq list (deltachat-share)))
              (with-current-buffer list
                (should (string-match-p "Share" mode-name))
                (goto-char (point-min))
                (search-forward "chat 20")
                (setq calls nil)
                (deltachat-forward-here))
              ;; nothing is sent: the text and the file wait in the other profile's chat
              (should-not (assoc "forward_messages_to_account" calls))
              (should-not (assoc "send_msg" calls))
              (setq target (deltachat--chat-buffer 2 20))
              (should (eq (window-buffer) target))
              (with-current-buffer target
                (should (equal (buffer-substring-no-properties deltachat--input-marker (point-max)) "see the map"))
                (should (equal deltachat--attachment '("/blobs/ab12.png" . "map.png")))
                (should (= (point) (point-max)))))
          (dolist (b (list buf target)) (when (buffer-live-p b) (let ((deltachat--process nil)) (kill-buffer b)))))))))

(ert-deftest deltachat-test-paste-an-image-from-the-clipboard ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs nil)
        (png (unibyte-string #x89 ?P ?N ?G 13 10 26 10 0 0 0 13 ?I ?H ?D ?R 255 0)))
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (let ((buf (deltachat--chat-buffer 1 10 t)) (clipboard nil))
        (unwind-protect
            (with-current-buffer buf
              (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c M-y")) #'deltachat-paste-image))
              (cl-letf (((symbol-function 'gui-get-selection)
                         (lambda (selection type) (and (eq selection 'CLIPBOARD) (cdr (assq type clipboard)))))
                        ((symbol-function 'display-graphic-p) #'always))
                ;; text only: nothing to attach
                (setq clipboard '((STRING . "hello")))
                (should-error (deltachat-paste-image) :type 'user-error)
                (should-not deltachat--attachment)
                ;; a screenshot waits above the prompt as a png file with the same bytes
                (setq clipboard `((image/png . ,png)))
                (deltachat-paste-image)
                (cl-flet ((pasted () (let ((file (car deltachat--attachment)))
                                       (prog1 (with-temp-buffer (set-buffer-multibyte nil)
                                                                (insert-file-contents-literally file) (buffer-string))
                                         (delete-file file)))))
                  (should (string-suffix-p ".png" (cdr deltachat--attachment)))
                  (should (equal (pasted) png))
                  ;; X hands the bytes over as characters, which must not be written as UTF-8
                  (setq clipboard `((image/png . ,(decode-coding-string png 'latin-1))))
                  (should (multibyte-string-p (cdr (assq 'image/png clipboard))))
                  (deltachat-paste-image)
                  (should (equal (pasted) png))
                  ;; C-y pastes the image when the clipboard holds only an image, like a screenshot
                  (setq clipboard `((TARGETS . [TARGETS TIMESTAMP image/png]) (image/png . ,png)))
                  (setq deltachat--attachment nil)
                  (goto-char (point-max))
                  (deltachat-yank)
                  (should (equal (pasted) png))
                  ;; and text as ever when there is text, as after copying in a browser or in Emacs
                  (setq deltachat--attachment nil)
                  (setq clipboard `((TARGETS . [TARGETS UTF8_STRING STRING image/png]) (image/png . ,png)))
                  (kill-new "some text")
                  (deltachat-yank)
                  (should-not deltachat--attachment)
                  (should (string-suffix-p "some text" (buffer-string)))
                  (should (eq (lookup-key deltachat-chat-mode-map [remap yank]) #'deltachat-yank))))
              ;; on Emacs 29 and later, yank-media pastes it too
              (when (fboundp 'yank-media-handler)
                (setq deltachat--attachment nil)
                (deltachat--yank-image 'image/jpeg "JPEGDATA")
                (should (string-suffix-p ".jpg" (cdr deltachat--attachment)))
                (should (assoc "image/.*" (buffer-local-value 'yank-media--registered-handlers buf)))
                (delete-file (car deltachat--attachment))))
          (kill-buffer buf))))))

(ert-deftest deltachat-test-attach-a-contact ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs nil)
        (vcard "BEGIN:VCARD\r\nVERSION:4.0\r\nEMAIL:bob@x\r\nFN:Bob\r\nEND:VCARD\r\n")
        draft)
    (deltachat-test--with-server
        (let ((answers (deltachat-test--answers 'deltachat-test--msgs)))
          (lambda (method params)
            (pcase method
              ("get_contacts" (should (equal params '(1 2 :null)))
               '(((id . 12) (displayName . "Bob") (color . "#0033aa") (address . "bob@x"))
                 ((id . 1) (displayName . "Me") (color . "#123456") (address . "me@x"))))
              ("make_vcard" (should (equal params '(1 [12]))) vcard)
              ("parse_vcard" '(((displayName . "Bob") (addr . "bob@x") (color . "#0033aa"))))
              ("misc_set_draft" (setq draft params) nil)
              ("get_draft" (and draft `((text . nil) (file . ,(nth 3 draft)) (fileName . ,(nth 4 draft))
                                        (viewType . ,(nth 6 draft))
                                        (vcardContact . ((displayName . "Bob") (addr . "bob@x"))))))
              (_ (funcall answers method params)))))
      (let ((buf (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (progn
              (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c M-a")) #'deltachat-attach-contact))
              (let ((picker (with-current-buffer buf (deltachat-attach-contact))))
                (with-current-buffer picker
                  (should (string-match-p "Bob" (buffer-string)))
                  (goto-char (point-min))
                  (search-forward "Bob")
                  (deltachat-contact-pick))
                (should-not (buffer-live-p picker)))
              (with-current-buffer buf
                ;; the vCard waits above the prompt as a contact, not as a file
                (should (equal (cdr deltachat--attachment) "Bob.vcf"))
                (let ((file (car deltachat--attachment)))
                  (should (equal (with-temp-buffer (let ((coding-system-for-read 'utf-8-unix)) (insert-file-contents file))
                                                   (buffer-string))
                                 vcard)))
                (let ((prompt (buffer-substring-no-properties (point-min) deltachat--input-marker)))
                  (should (string-match-p "contact to send: Bob \\[Discard\\]" prompt))
                  (should-not (string-match-p "bob@x" prompt))
                  (should-not (string-match-p "\\[file" prompt)))
                ;; closing keeps it as a vCard draft, and opening brings the contact back
                (deltachat--save-draft)
                (should (equal (nth 6 draft) "Vcard"))
                (setq deltachat--attachment nil deltachat--attachment-vcard nil)
                (deltachat--load-draft)
                (should (equal (alist-get 'displayName deltachat--attachment-vcard) "Bob"))
                ;; sent as a vCard
                (setq calls nil)
                (deltachat-send-input)
                (should (equal (alist-get 'viewtype (nth 3 (assoc "send_msg" calls))) "Vcard"))
                (should-not deltachat--attachment-vcard)))
          (let ((deltachat--process nil)) (kill-buffer buf)))))))

(ert-deftest deltachat-test-read-count-in-groups-and-channels ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1 'fromId 1 'state 28 'text "read by some")
                                    (deltachat-test--msg 2 'fromId 1 'state 26 'text "only delivered")))
        (type "Group") (count 4))
    (deltachat-test--with-server
        (let ((answers (deltachat-test--answers 'deltachat-test--msgs)))
          (lambda (method params)
            (pcase method
              ((or "get_basic_chat_info" "get_full_chat_by_id")
               `((name . "Trip") (id . 10) (chatType . ,type) (canSend . t) (contactIds . (1 11 12))))
              ("get_message_read_receipt_count" count)
              (_ (funcall answers method params)))))
      (let ((buf (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (with-current-buffer buf
              ;; a read message in a group says by how many
              (should (string-match-p "read by some ✓✓ 4\n" (buffer-string)))
              (should (equal (cdr (assoc "get_message_read_receipt_count" calls)) '(1 1)))
              (should (string-match-p "only delivered ✓\n" (buffer-string)))
              ;; more readers: drawn anew with the new count
              (setq count 5)
              (deltachat--put-message 1 (car deltachat-test--msgs))
              (should (string-match-p "read by some ✓✓ 5\n" (buffer-string)))
              ;; not in a one-to-one chat
              (setq type "Single" calls nil)
              (deltachat--load-info)
              (deltachat--put-message 1 (car deltachat-test--msgs))
              (should (string-match-p "read by some ✓✓\n" (buffer-string)))
              (should-not (assoc "get_message_read_receipt_count" calls)))
          (let ((deltachat--process nil)) (kill-buffer buf)))))))

(ert-deftest deltachat-test-inline-image-size-limits ()
  (let (made)
    (should (eql deltachat-image-max-width 320))
    (should (eql deltachat-image-max-height 250))
    (cl-letf (((symbol-function 'display-images-p) #'always)
              ((symbol-function 'create-image) (lambda (&rest args) (setq made args) '(image :type png))))
      (deltachat--format-message (deltachat-test--msg 4 'file "/blobs/x.png" 'fileName "x.png" 'viewType "Image"))
      (should (eql (plist-get (nthcdr 3 made) :max-width) 320))
      (should (eql (plist-get (nthcdr 3 made) :max-height) 250))
      (let ((deltachat-image-max-height 100))
        (deltachat--format-message (deltachat-test--msg 4 'file "/blobs/x.png" 'fileName "x.png" 'viewType "Image"))
        (should (eql (plist-get (nthcdr 3 made) :max-height) 100))))))

(ert-deftest deltachat-test-clear-the-draft-and-its-area ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1 'text "quote me"))) asked)
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) (setq asked t) nil)))
        (let ((buf (deltachat--chat-buffer 1 10 t)))
          (unwind-protect
              (with-current-buffer buf
                (goto-char (point-min))
                (search-forward "quote me")
                (deltachat-reply)
                (deltachat--set-attachment '("/tmp/x.pdf" . "x.pdf"))
                (goto-char (point-max))
                (insert "half a thought")
                ;; a line between the messages and what is being written,
                ;; which stands on a background of its own
                (let ((sep (text-property-any (point-min) (point-max) 'deltachat-separator t)))
                  (should sep)
                  (should (>= sep (cdr (deltachat--message-region 1))))
                  (should (< sep (save-excursion (goto-char (point-min)) (search-forward "> ") (point)))))
                (save-excursion
                  (goto-char (point-min))
                  (search-forward "x.pdf")
                  (should (memq 'deltachat-draft (ensure-list (get-text-property (1- (point)) 'face)))))
                ;; C-c C-k in the input clears it all, the text to the kill ring
                (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c C-k")) #'deltachat-delete))
                (deltachat-delete nil)
                (should-not asked)
                (should-not deltachat--quote)
                (should-not deltachat--attachment)
                (should (equal (buffer-substring deltachat--input-marker (point-max)) ""))
                (should (equal (car kill-ring) "half a thought"))
                (should (string-match-p "quote me" (buffer-string)))
                (should-not (assoc "delete_messages" calls)))
            (let ((deltachat--process nil)) (kill-buffer buf))))))))

(ert-deftest deltachat-test-webxdc-message-as-an-app-card ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1 'text "" 'viewType "Webxdc" 'file "/blobs/poll.xdc"
                                                         'fileName "poll.xdc" 'fileBytes 2048)))
        (summary "3 votes") (images t) (doc "") svgs)
    (deltachat-test--with-server
        (let ((answers (deltachat-test--answers 'deltachat-test--msgs)))
          (lambda (method params)
            (pcase method
              ("get_webxdc_info" (should (equal params '(1 1)))
               `((name . "Poll") (icon . "icon.png") (summary . ,summary) (document . ,doc)))
              ("get_webxdc_blob" (should (equal params '(1 1 "icon.png"))) (base64-encode-string "PNGDATA"))
              (_ (funcall answers method params)))))
      (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) images))
                ((symbol-function 'image-type-available-p) (lambda (&rest _) images))
                ((symbol-function 'create-image)
                 (lambda (data &rest _) (push data svgs) `(image :type svg :data ,data))))
        (let ((buf (deltachat--chat-buffer 1 10 t)))
          (unwind-protect
              (with-current-buffer buf
                (cl-flet ((card () (buffer-substring-no-properties
                                    (point-min) (cdr (deltachat--message-region 1))))
                          (drawn () (save-excursion (goto-char (point-min)) (search-forward "Poll")
                                                    (get-text-property (1- (point)) 'display))))
                  ;; one image two lines high: the icon, the name, the summary under it, so that
                  ;; nothing comes between the halves; the text under it stays searchable
                  (should (string-match-p "Alice: \n  Poll 3 votes\n\\'" (card)))
                  (let ((svg (plist-get (cdr (drawn)) :data)))
                    (should (string-match-p (regexp-quote (base64-encode-string "PNGDATA")) svg))
                    (should (string-match-p "font-weight=\"bold\"[^>]*>\\s-*Poll<" svg))
                    (should (string-match-p ">\\s-*3 votes<" svg)))
                  ;; the app changes its summary: drawn anew
                  (setq summary "4 votes")
                  (deltachat--handle-event 1 '((kind . "WebxdcStatusUpdate") (msgId . 1) (statusUpdateSerial . 2)))
                  (deltachat--flush)
                  (should (string-match-p "  Poll 4 votes\n\\'" (card)))
                  (should (string-match-p ">\\s-*4 votes<" (plist-get (cdr (drawn)) :data)))
                  ;; without a summary it says App
                  (setq summary nil)
                  (deltachat--handle-event 1 '((kind . "WebxdcStatusUpdate") (msgId . 1) (statusUpdateSerial . 3)))
                  (deltachat--flush)
                  (should (string-match-p ">\\s-*App<" (plist-get (cdr (drawn)) :data)))
                  ;; and without images, name and summary on two lines
                  (setq images nil)
                  (deltachat--put-message 1 (car deltachat-test--msgs))
                  (should (string-match-p "Alice: \n  Poll\n  App\n\\'" (card)))
                  (should-not (drawn))
                  (save-excursion (goto-char (point-min)) (search-forward "App")
                                  (should (memq 'deltachat-app-summary
                                                (ensure-list (get-text-property (1- (point)) 'face)))))
                  ;; with a document name, that goes first, as in the media list
                  (setq doc "Shopping")
                  (deltachat--handle-event 1 '((kind . "WebxdcStatusUpdate") (msgId . 1) (statusUpdateSerial . 4)))
                  (deltachat--flush)
                  (should (string-match-p "Alice: \n  Shopping - Poll\n  App\n\\'" (card)))
                  (should (equal (car (deltachat--app-info 1 1)) "Shopping - Poll"))))
            (let ((deltachat--process nil)) (kill-buffer buf))))))))

(ert-deftest deltachat-test-run-an-app ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 5 'text "" 'viewType "Webxdc" 'file "/blobs/poll.xdc"
                                                         'fileName "poll.xdc")))
        (deltachat--apps (make-hash-table :test #'equal))
        (deltachat-webxdc-python '("/usr/bin/python3"))
        (deltachat-config-dir "/tmp/dc-accounts-for-the-test")
        (doc "Shopping") sent started)
    (deltachat-test--with-server
        (let ((answers (deltachat-test--answers 'deltachat-test--msgs)))
          (lambda (method params)
            (pcase method
              ("get_webxdc_info" `((name . "Poll") (selfAddr . "abc@x") (document . ,doc)))
              ("get_config" (and (equal (nth 1 params) "displayname") "Fay"))
              ;; core puts a line break between the updates
              ("get_webxdc_status_updates"
               "[{\"payload\":{\"n\":1},\"serial\":1,\"max_serial\":2},\n{\"payload\":\"a\\nb\",\"serial\":2,\"max_serial\":2}]")
              ("get_all_account_ids" '(1))
              ("get_account_info" '((kind . "Configured") (displayName . "Fay")))
              ("get_chatlist_entries" '(10))
              ("get_chatlist_items_by_entries" `((,(intern "10") (kind . "ChatListItem") (id . 10) (name . "Alice"))))
              (_ (funcall answers method params)))))
      (cl-letf (((symbol-function 'make-process)
                 (lambda (&rest args) (setq started args) (make-pipe-process :name "fake-app" :noquery t)))
                ((symbol-function 'process-send-string) (lambda (_proc string) (push string sent))))
        (let ((buf (deltachat--chat-buffer 1 10 t)) app)
          (unwind-protect
              (with-current-buffer buf
                ;; RET on the app starts it, with the helper and what the API needs to know
                (goto-char (point-min))
                (search-forward "Poll")
                (deltachat-return)
                (setq app (gethash '(1 . 5) deltachat--apps))
                (should (processp app))
                (let ((command (plist-get started :command)))
                  (should (equal (car command) "/usr/bin/python3"))
                  ;; the helper that comes with deltachat.el, next to it
                  (should (equal (nth 1 command) (expand-file-name "deltachat-webxdc.py" deltachat--dir)))
                  (should (file-equal-p (file-name-directory (nth 1 command))
                                        (file-name-directory (locate-library "deltachat"))))
                  (should (equal (nth 2 command) "/blobs/poll.xdc"))
                  (let ((config (json-parse-string (nth 3 command) :object-type 'alist)))
                    (should (equal (alist-get 'selfAddr config) "abc@x"))
                    (should (equal (alist-get 'selfName config) "Fay"))
                    (should (equal (alist-get 'title config) "Shopping - Poll"))
                    ;; its name tells the windows of the apps apart
                    (should (equal (alist-get 'name config) "Poll"))))
                ;; again: its window comes to the front
                (deltachat-open-app)
                (should (equal (car sent) "{\"op\":\"raise\"}\n"))
                (progn
                  ;; the API calls go to core
                  (deltachat--app-message 1 5 "{\"op\":\"sendUpdate\",\"update\":{\"payload\":{\"n\":1,\"ok\":false},\"summary\":\"1 vote\"},\"descr\":\"voted\"}")
                  (should (equal (cdr (assoc "send_webxdc_status_update" calls))
                                 '(1 5 "{\"payload\":{\"n\":1,\"ok\":false},\"summary\":\"1 vote\"}" "voted")))
                  (deltachat--app-message 1 5 "{\"op\":\"getUpdates\",\"id\":3,\"serial\":0}")
                  (should (equal (cdr (assoc "get_webxdc_status_updates" calls)) '(1 5 0)))
                  ;; on one line, which is how the app reads its messages
                  (should (equal (car sent) "{\"op\":\"result\",\"id\":3,\"result\":[{\"payload\":{\"n\":1},\"serial\":1,\"max_serial\":2},{\"payload\":\"a\\nb\",\"serial\":2,\"max_serial\":2}]}\n"))
                  (deltachat--app-message 1 5 "{\"op\":\"joinRealtime\"}")
                  (should (equal (cdr (assoc "send_webxdc_realtime_advertisement" calls)) '(1 5)))
                  (deltachat--app-message 1 5 "{\"op\":\"sendRealtime\",\"data\":[1,2,3]}")
                  (should (equal (cdr (assoc "send_webxdc_realtime_data" calls)) '(1 5 [1 2 3])))
                  ;; what core says goes to the app
                  (deltachat--handle-event 1 '((kind . "WebxdcStatusUpdate") (msgId . 5) (statusUpdateSerial . 2)))
                  (should (member "{\"op\":\"updates\"}\n" sent))
                  (deltachat--handle-event 1 '((kind . "WebxdcRealtimeData") (msgId . 5) (data . (7 8))))
                  (should (member "{\"op\":\"realtime\",\"data\":[7,8]}\n" sent))
                  ;; sendToChat offers the chats, and the chosen one gets it as its draft
                  (deltachat--app-message 1 5 (format "{\"op\":\"sendToChat\",\"id\":4,\"text\":\"my score\",\"file\":{\"name\":\"score.txt\",\"base64\":\"%s\"}}"
                                                      (base64-encode-string "42")))
                  (should (member "{\"op\":\"result\",\"id\":4,\"result\":true}\n" sent))
                  (let ((list (get-buffer "*dc forward*")))
                    (with-current-buffer list
                      (let ((shared deltachat--share))
                        (should (equal (alist-get 'text shared) "my score"))
                        (should (equal (alist-get 'fileName shared) "score.txt"))
                        (should (equal (with-temp-buffer (insert-file-contents (alist-get 'file shared)) (buffer-string))
                                       "42")))
                      ;; s saves the file instead of sending it, under its name
                      (should (eq (lookup-key deltachat-forward-mode-map "s") #'deltachat-forward-save))
                      (let ((dir (make-temp-file "deltachat-save" t)))
                        (unwind-protect
                            (progn
                              (deltachat-forward-save dir)
                              (should (equal (with-temp-buffer
                                               (insert-file-contents (expand-file-name "score.txt" dir))
                                               (buffer-string))
                                             "42"))
                              (should-not (assoc "send_msg" calls)))
                          (delete-directory dir t))))
                    (when (buffer-live-p list) (kill-buffer list)))))
            (when (processp app) (delete-process app))
            (let ((deltachat--process nil)) (kill-buffer buf))))))))

(ert-deftest deltachat-test-calls ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs nil) (deltachat--calls nil) (chat-muted nil) (profile-muted nil)
        (deltachat-config-dir "/tmp/dc-accounts-for-the-test")
        windows sent)
    (deltachat-test--with-server
        (let ((answers (deltachat-test--answers 'deltachat-test--msgs)))
          (lambda (method params)
            (pcase method
              ("get_basic_chat_info" `((name . "Alice") (id . 10) (isMuted . ,chat-muted)))
              ("get_config" (and (equal (nth 1 params) "is_muted") (if profile-muted "1" "0")))
              ("place_outgoing_call" 77)
              ("ice_servers" "[{\"urls\":\"turn:turn.example.org\"}]")
              (_ (funcall answers method params)))))
      (cl-letf (((symbol-function 'deltachat--start-window)
                 (lambda (name file config on-line on-exit)
                   (let ((proc (make-pipe-process :name "fake-call" :noquery t)))
                     (push (list name file config on-line on-exit proc) windows)
                     proc)))
                ((symbol-function 'process-send-string) (lambda (proc string) (push (cons proc string) sent))))
        (let ((buf (deltachat--chat-buffer 1 10 t)))
          (unwind-protect
              (with-current-buffer buf
                (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c M-c")) #'deltachat-start-call))
                ;; an outgoing call: the calls app, told to start, audio only
                (deltachat-start-call nil)
                (pcase-let ((`(,name ,file ,config ,on-line ,_ ,proc) (car windows)))
                  (should (equal name "dc-call Alice"))
                  (should (equal file (expand-file-name "deltachat-call.html" deltachat--dir)))
                  (should (string-match-p "version: v0.12.1" (with-temp-buffer (insert-file-contents file) (buffer-string))))
                  (should (equal (alist-get 'mode config) "call"))
                  ;; a call keeps nothing: no storage, no folder for it
                  (should-not (assq 'storage config))
                  (should-not (assq 'profile config))
                  (should (equal (alist-get 'title config) "Call with Alice"))
                  (should (equal (alist-get 'query config) "?noOutgoingVideoInitially#startCall"))
                  ;; an outgoing call does not ring here
                  (should (eq (alist-get 'ringing config) :false))
                  ;; the app asks for the ICE servers and gives its offer
                  (funcall on-line proc "{\"op\":\"getIceServers\",\"id\":1}")
                  (should (equal (json-parse-string (cdar sent) :object-type 'alist)
                                 '((op . "result") (id . 1) (result . "[{\"urls\":\"turn:turn.example.org\"}]"))))
                  (funcall on-line proc "{\"op\":\"startCall\",\"payload\":\"v=0 offer\"}")
                  (should (equal (cdr (assoc "place_outgoing_call" calls)) '(1 10 "v=0 offer" :false)))
                  (should (eql (process-get proc 'msg) 77))
                  ;; the answer comes: to the app, base64 and url-encoded, = too
                  (deltachat--handle-event 1 '((kind . "OutgoingCallAccepted") (msg_id . 77) (chat_id . 10)
                                               (accept_call_info . "v=0 answer")))
                  (let ((hash (alist-get 'hash (json-parse-string (cdar sent) :object-type 'alist))))
                    (should (equal hash (concat "#onAnswer=" (url-hexify-string (base64-encode-string "v=0 answer")))))
                    (should-not (string-match-p "=.*=" hash)))
                  ;; ended on the other side: the window closes
                  (deltachat--handle-event 1 '((kind . "CallEnded") (msg_id . 77) (chat_id . 10)))
                  (should (equal (cdar sent) "{\"op\":\"close\"}\n"))
                  (delete-process proc))
                ;; an incoming call opens the window to answer
                (setq windows nil)
                (deltachat--handle-event 1 '((kind . "IncomingCall") (msg_id . 80) (chat_id . 10)
                                             (place_call_info . "v=0 offer") (has_video . t)))
                (pcase-let ((`(,_ ,_ ,config ,on-line ,on-exit ,proc) (car windows)))
                  (should (equal (alist-get 'query config)
                                 (concat "#offerIncomingCall=" (url-hexify-string (base64-encode-string "v=0 offer")))))
                  ;; an incoming one rings, with a tone as no ringtone is set
                  (should (eq (alist-get 'ringing config) t))
                  (should (eq (alist-get 'ringtone config) :null))
                  (funcall on-line proc "{\"op\":\"acceptCall\",\"payload\":\"v=0 mine\"}")
                  (should (equal (cdr (assoc "accept_incoming_call" calls)) '(1 80 "v=0 mine")))
                  ;; closing the window ends the call
                  (delete-process proc)
                  (funcall on-exit proc)
                  (should (equal (cdr (assoc "end_call" calls)) '(1 80))))
                ;; with a ringtone that is there, that one; with one that is not, the tone
                (let ((deltachat-ringtone (make-temp-file "ring" nil ".ogg")))
                  (setq windows nil)
                  (deltachat--handle-event 1 '((kind . "IncomingCall") (msg_id . 90) (chat_id . 10)
                                               (place_call_info . "v=0") (has_video . t)))
                  (should (equal (alist-get 'ringtone (nth 2 (car windows))) deltachat-ringtone))
                  (delete-process (nth 5 (car windows)))
                  (delete-file deltachat-ringtone)
                  (setq windows nil)
                  (deltachat--handle-event 1 '((kind . "IncomingCall") (msg_id . 91) (chat_id . 10)
                                               (place_call_info . "v=0") (has_video . t)))
                  (should (eq (alist-get 'ringtone (nth 2 (car windows))) :null))
                  (delete-process (nth 5 (car windows))))
                ;; not in a muted chat, nor a muted profile
                (setq windows nil chat-muted t)
                (deltachat--handle-event 1 '((kind . "IncomingCall") (msg_id . 81) (chat_id . 10)
                                             (place_call_info . "v=0") (has_video . t)))
                (setq chat-muted nil profile-muted t)
                (deltachat--handle-event 1 '((kind . "IncomingCall") (msg_id . 82) (chat_id . 10)
                                             (place_call_info . "v=0") (has_video . t)))
                (should-not windows)
                ;; and the log says why
                (with-current-buffer "*deltachat-log*"
                  (should (string-match-p "call 81: no window, the chat Alice is muted" (buffer-string)))
                  (should (string-match-p "call 82: no window, profile 1 is muted" (buffer-string))))
                ;; unmuted again, as M leaves it: it rings
                (setq profile-muted nil)
                (deltachat--handle-event 1 '((kind . "IncomingCall") (msg_id . 83) (chat_id . 10)
                                             (place_call_info . "v=0") (has_video . t)))
                (should windows))
            (dolist (w windows) (when (process-live-p (nth 5 w)) (delete-process (nth 5 w))))
            (let ((deltachat--process nil)) (kill-buffer buf))))))))

(ert-deftest deltachat-test-who-reacted ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 5 'text "the plan"))) opened)
    (deltachat-test--with-server
        (let ((answers (deltachat-test--answers 'deltachat-test--msgs)))
          (lambda (method params)
            (pcase method
              ("get_message_reactions"
               `((reactionsByContact . ((,(intern "1") "👍") (,(intern "11") "😂") (,(intern "12") "👍")))
                 (reactions . (((emoji . "👍") (count . 2) (isFromSelf . t))
                               ((emoji . "😂") (count . 1) (isFromSelf . nil))))))
              ("get_contacts_by_ids"
               (cl-loop for id across (nth 1 params)
                        collect (cons (intern (number-to-string id))
                                      (pcase id
                                        (1 '((id . 1) (displayName . "Me") (color . "#123456")))
                                        (11 '((id . 11) (displayName . "Bob") (color . "#0033aa")))
                                        (12 '((id . 12) (displayName . "Alice") (color . "#aa3300")))))))
              ("create_chat_by_contact_id" 33)
              (_ (funcall answers method params)))))
      (cl-letf (((symbol-function 'deltachat-open-chat) (lambda (a c) (setq opened (list a c)))))
        (let ((buf (deltachat--chat-buffer 1 10 t)))
          (unwind-protect
              (progn
                (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c M-e")) #'deltachat-reactions))
                (let ((list (with-current-buffer buf
                              (goto-char (point-min)) (search-forward "the plan")
                              (deltachat-reactions))))
                  (with-current-buffer list
                    (should (equal (buffer-name) "*dc reactions*"))
                    ;; by reaction, the most frequent first, then by name
                    (should (equal (mapcar #'car tabulated-list-entries) '(12 1 11)))
                    (should (string-match-p "Alice +👍\n.*Me +👍\n.*Bob +😂" (buffer-string)))
                    (goto-char (point-min))
                    (search-forward "Alice")
                    (should (equal (plist-get (get-text-property (1- (point)) 'face) :foreground) "#aa3300"))
                    ;; RET opens the chat with the one who reacted
                    (deltachat-reactions-open)
                    (should (equal opened '(1 33)))
                    (kill-buffer))))
            (let ((deltachat--process nil)) (kill-buffer buf))))))))

(ert-deftest deltachat-test-who-read-it ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 5 'fromId 1 'state 28 'text "the plan")))
        (early (encode-time (list 0 30 9 1 3 2026 nil nil nil)))
        (late (encode-time (list 0 15 10 1 3 2026 nil nil nil))))
    (deltachat-test--with-server
        (let ((answers (deltachat-test--answers 'deltachat-test--msgs)))
          (lambda (method params)
            (pcase method
              ("get_message_read_receipts"
               (and (equal params '(1 5))
                    `(((contactId . 12) (timestamp . ,(time-convert late 'integer)))
                      ((contactId . 11) (timestamp . ,(time-convert early 'integer))))))
              ("get_contacts_by_ids"
               (cl-loop for id across (nth 1 params)
                        collect (cons (intern (number-to-string id))
                                      (if (eql id 11) '((id . 11) (displayName . "Bob") (color . "#0033aa"))
                                        '((id . 12) (displayName . "Alice") (color . "#aa3300"))))))
              (_ (funcall answers method params)))))
      (let ((buf (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (progn
              (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c M-s")) #'deltachat-read-receipts))
              (let ((list (with-current-buffer buf
                            (goto-char (point-min)) (search-forward "the plan")
                            (deltachat-read-receipts))))
                (with-current-buffer list
                  (should (equal (buffer-name) "*dc read by*"))
                  ;; who read it, the first first, with when
                  (should (equal (mapcar #'car tabulated-list-entries) '(11 12)))
                  (should (string-match-p "Bob +2026-03-01 09:30\n.*Alice +2026-03-01 10:15" (buffer-string)))
                  (should (eq (lookup-key (current-local-map) (kbd "RET")) #'deltachat-reactions-open))
                  (kill-buffer))))
          (let ((deltachat--process nil)) (kill-buffer buf)))))))

(ert-deftest deltachat-test-a-failed-message-shows-its-error-on-request ()
  (let* ((msg (deltachat-test--msg 7 'fromId 1 'state 24 'text "hello" 'error "Recipient unknown"))
         (text (deltachat--format-message msg)))
    ;; only the mark, no line with the error
    (should (string-match-p "hello ✗\n\\'" text))
    (should-not (string-match-p "Recipient" text))
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (search-forward "✗")
      ;; RET on it shows the error in a buffer of its own
      (let ((button (button-at (1- (point)))))
        (should button)
        (button-activate button))
      (let ((buf (get-buffer "*dc error*")))
        (should buf)
        (should (string-match-p "Recipient unknown" (with-current-buffer buf (buffer-string))))
        (kill-buffer buf)))
    ;; without an error text, the mark alone
    (let ((plain (deltachat--state-mark (deltachat-test--msg 8 'fromId 1 'state 24))))
      (should (equal (substring-no-properties plain) " ✗")))))

(ert-deftest deltachat-test-clone-a-chat ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs nil) (type "Group") opened)
    (deltachat-test--with-server
        (let ((answers (deltachat-test--answers 'deltachat-test--msgs)))
          (lambda (method params)
            (pcase method
              ("get_full_chat_by_id"
               (if (eql (nth 1 params) 10)
                   `((name . "Trip") (id . 10) (chatType . ,type) (contactIds . (1 11 12))
                     (profileImage . "/blobs/trip.png") (canSend . t) (selfInGroup . t))
                 '((name . "Trip") (id . 20) (chatType . "Group") (contactIds . (1)) (canSend . t))))
              ("get_chat_description" "plans for the summer")
              ("create_group_chat" 20)
              ("create_broadcast" 21)
              (_ (funcall answers method params)))))
      (cl-letf (((symbol-function 'y-or-n-p) #'always)
                ((symbol-function 'deltachat-open-chat) (lambda (a c) (setq opened (list a c)))))
        (let ((buf (deltachat--chat-buffer 1 10 t)))
          (unwind-protect
              (with-current-buffer buf
                (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c M-n")) #'deltachat-clone-chat))
                (should (eq (lookup-key deltachat-list-mode-map "N") #'deltachat-clone-chat))
                (setq calls nil)
                (deltachat-clone-chat)
                (let ((made (reverse calls)))
                  (cl-flet ((of (m) (mapcar #'cdr (seq-filter (lambda (c) (equal (car c) m)) made))))
                    (should (equal (of "create_group_chat") '((1 "Trip" :false))))
                    (should (equal (of "set_chat_description") '((1 20 "plans for the summer"))))
                    (should (equal (of "set_chat_profile_image") '((1 20 "/blobs/trip.png"))))
                    ;; the others, not me, who is in it anyway
                    (should (equal (of "add_contact_to_chat") '((1 20 11) (1 20 12))))))
                (should (equal opened '(1 20)))
                ;; a channel: its subscribers come only by its invite link
                (setq type "OutBroadcast" calls nil)
                (deltachat-clone-chat)
                (should (equal (cdr (assoc "create_broadcast" calls)) '(1 "Trip")))
                (should-not (assoc "add_contact_to_chat" calls))
                ;; a one-to-one chat has nothing to clone
                (setq type "Single")
                (should-error (deltachat-clone-chat) :type 'user-error))
            (let ((deltachat--process nil)) (kill-buffer buf))))))))

(ert-deftest deltachat-test-media-gallery ()
  (defvar deltachat-test--msgs)
  (let* ((deltachat-test--msgs
          (list (deltachat-test--msg 1 'text "look" 'viewType "Image" 'file "/blobs/a.jpg" 'fileName "beach.jpg"
                                     'fileBytes 2048)
                (deltachat-test--msg 2 'text "" 'viewType "File" 'file "/blobs/b.pdf" 'fileName "notes.pdf"
                                     'fileBytes 4096 'timestamp 1791381820)
                (deltachat-test--msg 3 'text "" 'viewType "Webxdc" 'file "/blobs/c.xdc" 'fileName "poll.xdc")
                (deltachat-test--msg 4 'text "x" 'viewType "Gif" 'file "/blobs/d.gif" 'fileName "fun.gif")
                (deltachat-test--msg 5 'text "" 'viewType "Sticker" 'file "/blobs/e.webp" 'fileName "cat.webp")))
         (kind nil) (images nil) opened app gone)
    (deltachat-test--with-server
        (let ((answers (deltachat-test--answers 'deltachat-test--msgs)))
          (lambda (method params)
            (pcase method
              ("get_chat_media" (pcase (nth 2 params) ("Image" '(1 4)) ("Sticker" '(5)) ("File" '(2)) ("Webxdc" '(3)) (_ nil)))
              ("get_webxdc_info" '((name . "Poll") (summary . "3 votes") (icon . "icon.png")))
              ("get_webxdc_blob" (base64-encode-string "PNG"))
              (_ (funcall answers method params)))))
      (cl-letf (((symbol-function 'read-multiple-choice) (lambda (&rest _) (list kind)))
                ((symbol-function 'display-images-p) (lambda (&rest _) images))
                ((symbol-function 'image-type-available-p) (lambda (&rest _) images))
                ((symbol-function 'create-image) (lambda (data &rest _) `(image :type svg :data ,data)))
                ((symbol-function 'deltachat-open-app) (lambda () (setq app (get-text-property (point) 'deltachat-msg))))
                ((symbol-function 'deltachat--goto-message) (lambda (id) (setq gone (list (current-buffer) id)))))
        (let ((buf (deltachat--chat-buffer 1 10 t))
              (deltachat-open-file-function (lambda (f) (setq opened f))))
          (unwind-protect
              (with-current-buffer buf
                (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c M-m")) #'deltachat-media))
                ;; files: under when they were sent, the name, size and time
                (setq kind ?f)
                (with-current-buffer (deltachat-media)
                  (should (equal (cdr (assoc "get_chat_media" calls)) '(1 10 "File" :null :null)))
                  (should (equal (buffer-string)
                                 (concat (deltachat--media-period 1791381820) "\n"
                                         (string-pad "notes.pdf" 40) "     4k  "
                                         (deltachat--time 1791381820) "\n")))
                  ;; it starts on the file, not the heading
                  (should (eql (get-text-property (point) 'deltachat-msg) 2))
                  (should (eq (lookup-key (current-local-map) (kbd "C-c C-x")) #'deltachat-open-attachment-externally))
                  (deltachat-media-open)
                  (should (equal opened "/blobs/b.pdf"))
                  ;; j goes to its message in the chat
                  (deltachat-media-goto-message)
                  (should (equal gone (list buf 2)))
                  (kill-buffer))
                ;; images, with gifs, as square thumbnails side by side
                (setq kind ?i images t)
                (with-current-buffer (deltachat-media)
                  (should (equal (cdr (assoc "get_chat_media" calls)) '(1 10 "Image" "Gif" :null)))
                  (let ((thumbs (seq-filter (lambda (pos) (eq (car-safe (get-text-property pos 'display)) 'image))
                                            (number-sequence (point-min) (1- (point-max))))))
                    (should (= (length thumbs) 2))
                    (should (string-match-p "a.jpg" (plist-get (cdr (get-text-property (cadr thumbs) 'display)) :data)))
                    (should (string-match-p "preserveAspectRatio=\"xMidYMid slice\"" (plist-get (cdr (get-text-property (cadr thumbs) 'display)) :data)))
                    ;; the newest first: the gif, then the photo
                    (goto-char (car thumbs))
                    (deltachat-media-open)
                    (should (equal opened "/blobs/d.gif")))
                  (kill-buffer))
                ;; stickers on their own, the same way
                (setq kind ?s)
                (with-current-buffer (deltachat-media)
                  (should (equal (buffer-name) "*dc stickers: Alice*"))
                  (should (equal (cdr (assoc "get_chat_media" calls)) '(1 10 "Sticker" :null :null)))
                  (deltachat-media-open)
                  (should (equal opened "/blobs/e.webp"))
                  (should (eq (car-safe (get-text-property (point) 'display)) 'image))
                  (kill-buffer))
                ;; apps: the card and the date, and RET runs the app; in a
                ;; terminal the card is its text
                (setq kind ?x images nil)
                (with-current-buffer (deltachat-media)
                  (should (string-match-p "Poll 3 votes" (buffer-string)))
                  ;; the time at the right edge of the window
                  (goto-char (point-min))
                  (search-forward "3 votes")
                  (let ((time (deltachat--time 1791381820)))
                    (should (equal (get-text-property (point) 'display)
                                   `(space :align-to (- right ,(1+ (string-width time))))))
                    ;; in a narrow window the name and summary are cut to fit
                    (let ((window (get-buffer-window (current-buffer))))
                      ;; drawn anew only once redisplay is over, by a timer
                      (let ((before (buffer-string)) redraw)
                        (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) 30))
                                  ((symbol-function 'run-at-time) (lambda (_ _ f) (setq redraw f) 'timer)))
                          (deltachat--media-resized window)
                          (should (equal (buffer-string) before))
                          (funcall redraw)))
                      (should (equal (buffer-substring-no-properties (line-beginning-position) (line-end-position))
                                     (concat "Poll 3 vot… " time)))
                      ;; still on the app, and drawn again only when the width changes
                      (should (eql (get-text-property (point) 'deltachat-msg) 3))
                      (setq calls nil)
                      (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) 30)))
                        (deltachat--media-resized window))
                      (should-not (assoc "get_webxdc_info" calls))
                      (should (eql deltachat--media-width 30))))
                  (should-not (string-match-p "Alice" (buffer-string)))
                  (goto-char (point-min))
                  (search-forward "Poll")
                  (deltachat-media-open)
                  (should (eql app 3))
                  (kill-buffer))
                ;; nothing of a kind says so
                (setq kind ?v)
                (should-error (deltachat-media) :type 'user-error))
            (let ((deltachat--process nil)) (kill-buffer buf))))))))

(ert-deftest deltachat-test-video-and-audio-open-in-their-application ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1 'text "" 'viewType "Video" 'file "/blobs/a.mp4" 'fileName "trip.mp4")
                                    (deltachat-test--msg 2 'text "" 'viewType "Voice" 'file "/blobs/b.opus" 'fileName "voice.opus")
                                    (deltachat-test--msg 3 'text "" 'viewType "File" 'file "/blobs/c.txt" 'fileName "notes.txt")))
        external viewed)
    (deltachat-test--with-server
        (let ((answers (deltachat-test--answers 'deltachat-test--msgs)))
          (lambda (method params)
            (pcase method
              ("get_chat_media" (pcase (nth 2 params) ("Video" '(1)) ("Audio" '(2)) (_ nil)))
              (_ (funcall answers method params)))))
      (cl-letf (((symbol-function 'deltachat-open-attachment-externally)
                 (lambda () (push (get-text-property (point) 'deltachat-file) external)))
                ((symbol-function 'read-multiple-choice) (lambda (&rest _) '(?v))))
        (let ((buf (deltachat--chat-buffer 1 10 t))
              (deltachat-open-file-function (lambda (f) (push f viewed))))
          (unwind-protect
              (with-current-buffer buf
                ;; in the chat: video and audio go to their application, a file to Emacs
                (dolist (name '("trip.mp4" "voice.opus" "notes.txt"))
                  (goto-char (point-min)) (search-forward name) (deltachat-return))
                (should (equal external '("/blobs/b.opus" "/blobs/a.mp4")))
                (should (equal viewed '("/blobs/c.txt")))
                ;; the same with RET on the [file ...] button itself
                (setq external nil viewed nil)
                (dolist (name '("trip.mp4" "voice.opus" "notes.txt"))
                  (goto-char (point-min)) (search-forward name)
                  (push-button (1- (point))))
                (should (equal external '("/blobs/b.opus" "/blobs/a.mp4")))
                (should (equal viewed '("/blobs/c.txt")))
                ;; in the media list the same
                (setq external nil)
                (with-current-buffer (deltachat-media)
                  (deltachat-media-open)
                  (should (equal external '("/blobs/a.mp4")))
                  (kill-buffer)))
            (let ((deltachat--process nil)) (kill-buffer buf))))))))

(ert-deftest deltachat-test-events-never-stop ()
  (let ((deltachat--pending (make-hash-table)) (deltachat--partial nil) (deltachat--poll-id nil)
        (deltachat--flush-timer nil) (next 0) polls timers)
    (cl-letf (((symbol-function 'process-live-p) #'always)
              ((symbol-function 'deltachat-call)
               (lambda (method _params &optional callback errback)
                 (when (equal method "get_next_event_batch") (push (cl-incf next) polls))
                 (puthash next (cons callback errback) deltachat--pending)
                 next))
              ((symbol-function 'run-at-time)
               (lambda (time _repeat fn &rest _) (push (cons time fn) timers) 'timer)))
      ;; nothing waits for events: the 30 second tick asks again
      (deltachat--watch-events)
      (should (equal polls '(1)))
      ;; one waits: nothing to do
      (deltachat--watch-events)
      (should (equal polls '(1)))
      ;; half an emoji, which Emacs cannot read, is mended and the rest kept
      (let (got)
        (puthash 99 (cons (lambda (r) (setq got r)) #'ignore) deltachat--pending)
        (deltachat--handle-line "{\"jsonrpc\":\"2.0\",\"id\":99,\"result\":[\"cut \\ud83d\", \"whole \\ud83d\\ude00\"]}")
        (should (equal got '("cut \ufffd" "whole 😀"))))
      ;; an answer that cannot be read at all still reaches the events, which ask again soon
      (deltachat--handle-line "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":[\"broken\"")
      (should-not (gethash 1 deltachat--pending))
      (should (assoc 1 timers))
      (should (eq (cdr (assoc 1 timers)) #'deltachat--poll-events))
      ;; a flush whose timer went away is scheduled anew
      (setq deltachat--flush-timer (timer-create))
      (deltachat--watch-events)
      (should (eq deltachat--flush-timer 'timer))
      (should (eq (cdr (assoc 0.05 timers)) #'deltachat--flush)))))

(ert-deftest deltachat-test-edit-a-profile ()
  (let ((config '(("displayname" . "Work") ("selfstatus" . "at the desk")))
        key answer file)
    (deltachat-test--with-server
        (lambda (method params)
          (pcase method
            ("get_all_account_ids" '(1 2))
            ("get_account_info" `((kind . "Configured") (displayName . ,(if (eql (car params) 1) "Work" "Home"))))
            ("get_config" (cdr (assoc (nth 1 params) config)))
            ("set_config" (setf (alist-get (nth 1 params) config nil nil #'equal) (nth 2 params)) nil)
            ("get_chatlist_entries" '())))
      (cl-letf (((symbol-function 'read-multiple-choice) (lambda (_p choices &rest _) (assq key choices)))
                ((symbol-function 'read-string) (lambda (_p &optional initial &rest _) (ignore initial) answer))
                ((symbol-function 'read-file-name) (lambda (&rest _) file))
                ((symbol-function 'y-or-n-p) #'always))
        (let ((buf (get-buffer-create "*deltachat*")))
          (unwind-protect
              (with-current-buffer buf
                (deltachat-list-mode)
                (set-window-buffer (selected-window) buf)
                (deltachat-list-refresh)
                (should (eq (lookup-key deltachat-list-mode-map "E") #'deltachat-list-edit-profile))
                (goto-char (point-min))
                ;; the name
                (setq key ?n answer "Office")
                (deltachat-list-edit-profile)
                (should (equal (cdr (assoc "set_config" calls)) '(1 "displayname" "Office")))
                ;; an empty name is refused
                (setq answer "  ")
                (should-error (deltachat-list-edit-profile) :type 'user-error)
                ;; the bio, empty clears it
                (setq key ?s answer "on holiday")
                (deltachat-list-edit-profile)
                (should (equal (cdr (assoc "set_config" calls)) '(1 "selfstatus" "on holiday")))
                (setq answer "")
                (deltachat-list-edit-profile)
                (should (equal (cdr (assoc "set_config" calls)) '(1 "selfstatus" :null)))
                ;; the image, an empty answer takes it away
                (setq key ?a file (expand-file-name "me.png" temporary-file-directory))
                (with-temp-file file (insert "PNG"))
                (deltachat-list-edit-profile)
                (should (equal (cdr (assoc "set_config" calls)) (list 1 "selfavatar" file)))
                (delete-file file)
                (setq file "")
                (deltachat-list-edit-profile)
                (should (equal (cdr (assoc "set_config" calls)) '(1 "selfavatar" :null)))
                ;; calls: accepted contacts (1) or nobody (2)
                (setq key ?k)
                (cl-letf (((symbol-function 'y-or-n-p) #'ignore))
                  (deltachat-list-edit-profile))
                (should (equal (cdr (assoc "set_config" calls)) '(1 "who_can_call_me" "2")))
                (let (asked)
                  (cl-letf (((symbol-function 'y-or-n-p) (lambda (p) (setq asked p) t)))
                    (deltachat-list-edit-profile))
                  (should (string-match-p "show calls screen for accepted contacts.*now no" asked)))
                (should (equal (cdr (assoc "set_config" calls)) '(1 "who_can_call_me" "1"))))
            (kill-buffer buf)))))))

(ert-deftest deltachat-test-back-up-a-profile ()
  (let ((dir (file-name-as-directory (make-temp-file "deltachat-backup-" t))) answered msgs)
    (deltachat-test--with-server
        (lambda (method _params)
          (pcase method
            ("get_all_account_ids" '(1 2))
            ("get_account_info" '((kind . "Configured") (displayName . "Work")))
            ("get_chatlist_entries" nil)))
      ;; the export takes long: its answer comes later, with progress before it
      (cl-letf (((symbol-function 'deltachat-call)
                 (lambda (method params &optional callback _errback)
                   (push (cons method params) calls)
                   (when (equal method "export_backup") (setq answered callback))
                   (when (and callback (not (member method '("export_backup" "get_next_event_batch"))))
                     (funcall callback (pcase method
                                         ("get_chatlist_entries" nil)
                                         (_ nil))))))
                ((symbol-function 'read-directory-name) (lambda (&rest _) dir))
                ((symbol-function 'message) (lambda (fmt &rest args) (when fmt (push (apply #'format fmt args) msgs)))))
        (let ((buf (get-buffer-create "*deltachat*")))
          (unwind-protect
              (with-current-buffer buf
                (deltachat-list-mode)
                (should (eq (lookup-key deltachat-list-mode-map "S") #'deltachat-list-backup))
                (cl-letf (((symbol-function 'deltachat--list-profile-at-point) (lambda () 2)))
                  (deltachat-list-backup))
                (should (equal (cdr (assoc "export_backup" calls)) (list 2 dir :null)))
                ;; one at a time
                (cl-letf (((symbol-function 'deltachat--list-profile-at-point) (lambda () 2)))
                  (should-error (deltachat-list-backup) :type 'user-error))
                (deltachat--handle-event 2 '((kind . "ImexProgress") (progress . 420)))
                (should (string-match-p "Backing up Work: 42%" (car msgs)))
                (deltachat--handle-event 2 '((kind . "ImexFileWritten") (path . "/tmp/x/delta-chat-backup.tar")))
                (funcall answered nil)
                (should (string-match-p "Saved the backup of Work: /tmp/x/delta-chat-backup.tar" (car msgs)))
                (should-not deltachat--backup))
            (kill-buffer buf)
            (delete-directory dir t)))))))

(ert-deftest deltachat-test-proxies-of-a-profile ()
  (let ((config (list (cons "proxy_url" "socks5://user:secret@one.example:1080\nss://Y2hhY2hhMjA6c2VjcmV0@two.example:8388#Office")
                      (cons "proxy_enabled" "1")))
        (connectivity 4000) answer)
    (deltachat-test--with-server
        (lambda (method params)
          (pcase method
            ("get_all_account_ids" '(1))
            ("get_account_info" '((kind . "Configured") (displayName . "Work")))
            ("get_config" (cdr (assoc (nth 1 params) config)))
            ("set_config" (setf (alist-get (nth 1 params) config nil nil #'equal)
                                (and (stringp (nth 2 params)) (nth 2 params)))
             nil)
            ("get_connectivity" connectivity)
            ;; as core does: the proxy first, and proxies on
            ("set_config_from_qr"
             (let ((urls (split-string (or (cdr (assoc "proxy_url" config)) "") "\n" t)))
               (setf (alist-get "proxy_url" config nil nil #'equal)
                     (string-join (cons (nth 1 params) (delete (nth 1 params) urls)) "\n"))
               (setf (alist-get "proxy_enabled" config nil nil #'equal) "1"))
             nil)
            ("check_qr" (if (string-prefix-p "socks5://" (nth 1 params))
                            `((kind . "proxy") (url . ,(nth 1 params)) (host . "three.example") (port . 1080))
                          '((kind . "text") (text . "hello"))))))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) answer))
                ((symbol-function 'y-or-n-p) #'always))
        (let ((buf (deltachat--proxies-buffer 1)))
          (unwind-protect
              (with-current-buffer buf
                (should (eq (lookup-key deltachat-list-mode-map "P") #'deltachat-list-proxies))
                (should (equal (buffer-name) "*dc proxies: Work*"))
                ;; the first in use, with how the profile is connected; no passwords
                (should (string-match-p "^\\* +socks5 +one.example:1080 +Connected" (buffer-string)))
                (should (string-match-p "^  +ss +two.example:8388 Office *$" (buffer-string)))
                (should-not (string-match-p "secret\\|user\\|Y2hh" (buffer-string)))
                (setq connectivity 2000)
                (deltachat-proxies-refresh)
                (should (string-match-p "one.example:1080 +Connecting" (buffer-string)))
                (cl-flet ((goto (host) (goto-char (point-min)) (search-forward host) (beginning-of-line))
                          (urls () (split-string (or (cdr (assoc "proxy_url" config)) "") "\n" t))
                          (restarted () (prog1 (and (assoc "start_io" calls) (assoc "stop_io" calls)
                                                    (< (cl-position "start_io" calls :key #'car :test #'equal)
                                                       (cl-position "stop_io" calls :key #'car :test #'equal)))
                                          (setq calls nil))))
                  ;; RET on another uses it through core, which puts it first; the connection restarts
                  (goto "two.example")
                  (setq calls nil)
                  (deltachat-proxies-use)
                  (should (string-prefix-p "ss://" (nth 2 (assoc "set_config_from_qr" calls))))
                  (should (restarted))
                  (should (string-prefix-p "ss://" (car (urls))))
                  (should (equal (cdr (assoc "proxy_enabled" config)) "1"))
                  (should (string-match-p "^\\* +ss +two.example" (buffer-string)))
                  ;; RET on the one in use turns proxies off, again on
                  (goto "two.example")
                  (deltachat-proxies-use)
                  (should (equal (cdr (assoc "proxy_enabled" config)) "0"))
                  (should (restarted))
                  (should-not (string-match-p "^\\*" (buffer-string)))
                  (should-not (string-match-p "Connecting" (buffer-string)))
                  (deltachat-proxies-use)
                  (should (equal (cdr (assoc "proxy_enabled" config)) "1"))
                  (should (assoc "set_config_from_qr" calls))
                  (should (restarted))
                  ;; a adds one and uses it, what is no proxy is refused
                  (setq answer "socks5://three.example:1080")
                  (call-interactively #'deltachat-proxies-add)
                  (should (equal (car (urls)) "socks5://three.example:1080"))
                  (should (restarted))
                  (setq answer "hello")
                  (should-error (call-interactively #'deltachat-proxies-add) :type 'user-error)
                  ;; d removes one; the last gone, proxies are off
                  (goto "one.example")
                  (deltachat-proxies-remove)
                  (should (= (length (urls)) 2))
                  (should (restarted))
                  (goto "two.example") (deltachat-proxies-remove)
                  (goto "three.example") (deltachat-proxies-remove)
                  (should-not (urls))
                  (should (equal (cdr (assoc "proxy_enabled" config)) "0"))))
            (kill-buffer buf)))))))

(ert-deftest deltachat-test-connectivity-in-the-profile-headers ()
  (let ((connectivity (list (cons 1 4000) (cons 2 2000)))
        (deltachat--connectivity (make-hash-table)))
    (deltachat-test--with-server
        (lambda (method params)
          (pcase method
            ("get_all_account_ids" '(1 2))
            ("get_account_info" (if (eql (car params) 1) '((kind . "Configured") (displayName . "Work"))
                                  '((kind . "Configured") (displayName . "Home"))))
            ("get_connectivity" (alist-get (car params) connectivity))
            ("get_chatlist_entries" (if (eql (car params) 1) '(10) '(20)))
            ("get_chatlist_items_by_entries"
             (cl-loop for id across (nth 1 params)
                      collect (cons (intern (number-to-string id))
                                    `((kind . "ChatListItem") (id . ,id) (name . ,(format "chat %d" id))))))))
      (let ((buf (get-buffer-create "*deltachat*")))
        (unwind-protect
            (with-current-buffer buf
              (deltachat-list-mode)
              (set-window-buffer (selected-window) buf)
              (deltachat-list-refresh)
              ;; connected says nothing, the rest says how it is
              (should (string-match-p "^▾ Work +1 chat\n.*chat 10.*\n▾ Home +1 chat  Connecting…\n.*chat 20"
                                      (buffer-string)))
              ;; core says it changed: only that header is drawn anew
              (setcdr (assq 2 connectivity) 4000)
              (setq calls nil)
              ;; the cursor on that header stays on it
              (goto-char (point-min))
              (re-search-forward "^▾ Home")
              (deltachat--handle-event 2 '((kind . "ConnectivityChanged")))
              (should (equal (tabulated-list-get-id) '(:profile 2)))
              (should (= (current-column) 6))
              (should (string-match-p "^▾ Home +1 chat\n.*chat 20" (buffer-string)))
              (should-not (assoc "get_chatlist_entries" calls))
              (should-not (string-match-p "Connect" (aref (cadr (assoc '(:profile 2) tabulated-list-entries)) 0)))
              (setcdr (assq 1 connectivity) 1000)
              (deltachat--handle-event 1 '((kind . "ConnectivityChanged")))
              (should (string-match-p "^▾ Work +1 chat  Not connected\n" (buffer-string))))
          (kill-buffer buf))))))

(ert-deftest deltachat-test-media-drawn-anew-stays-in-place ()
  "Drawn anew for another width, a window on the media stays on the files it
showed, under their heading, and so does one just split off it."
  (let ((old (- (float-time) (* 400 86400))))
    (deltachat-test--with-server
        (lambda (method params)
          (pcase method
            ("get_chat_media" '(7 8 9))
            ("get_messages"
             (cl-loop for id across (nth 1 params)
                      collect (cons (intern (number-to-string id))
                                    (deltachat-test--msg id 'viewType "File" 'file (format "/blobs/%d.pdf" id)
                                                         'fileName (format "doc%d.pdf" id) 'fileBytes 1024
                                                         'timestamp (if (eql id 9) (float-time) old)))))))
      (cl-letf (((symbol-function 'read-multiple-choice) (lambda (&rest _) '(?f))))
        (let ((buf (deltachat--media 1 10 "Alice" nil)))
          (unwind-protect
              (let ((window (get-buffer-window buf)))
                (delete-other-windows window)
                (with-current-buffer buf
                  ;; scrolled to the older files, point on the last
                  (goto-char (point-min))
                  (search-forward (format-time-string "%B, %Y" old))
                  (set-window-start window (line-beginning-position))
                  (search-forward "doc7")
                  (set-window-point window (line-beginning-position))
                  (let ((other (split-window-right)))
                    ;; the new window has no start yet, as after C-x 3
                    (set-window-start other (point-min))
                    (set-window-point other (window-point window))
                    (deltachat--media-draw buf window)
                    (dolist (w (list window other))
                      (should (string-prefix-p (format-time-string "%B, %Y" old)
                                               (buffer-substring (window-start w) (point-max))))
                      (should (eql (get-text-property (window-point w) 'deltachat-msg) 7))))))
            (delete-other-windows)
            (kill-buffer buf)))))))

(ert-deftest deltachat-test-media-region-delete-and-save ()
  "The file at point and those in the region show; the region's files are
saved or deleted together."
  (let ((dir (make-temp-file "deltachat-save" t)) (blob (make-temp-file "blob" nil nil "data")) asked)
    (deltachat-test--with-server
        (lambda (method params)
          (pcase method
            ("get_chat_media" '(7 8 9))
            ("get_messages"
             (cl-loop for id across (nth 1 params)
                      collect (cons (intern (number-to-string id))
                                    (deltachat-test--msg id 'viewType "File" 'file blob
                                                         'fileName (format "doc%d.pdf" id) 'fileBytes 4))))))
      (cl-letf (((symbol-function 'read-multiple-choice) (lambda (&rest _) '(?f)))
                ((symbol-function 'yes-or-no-p) (lambda (prompt) (setq asked prompt) t)))
        (let ((buf (deltachat--media 1 10 "Alice" nil)))
          (unwind-protect
              (with-current-buffer buf
                (let ((marked (lambda (face) (sort (mapcar (lambda (o) (get-text-property (overlay-start o) 'deltachat-msg))
                                                           (seq-filter (lambda (o) (eq (overlay-get o 'face) face))
                                                                       (overlays-in (point-min) (point-max))))
                                                   #'<))))
                  ;; the newest first: 9, 8, 7; point on 9, its line highlighted
                  (deltachat--media-highlight)
                  (should (equal (funcall marked 'deltachat-media-current) '(9)))
                  ;; the region from 9 to the start of 7 holds 9 and 8
                  (transient-mark-mode 1)
                  (set-mark (point))
                  (deltachat-media-next) (deltachat-media-next)
                  (deltachat--media-highlight)
                  (should (equal (funcall marked 'deltachat-media-selected) '(8 9)))
                  (should (equal (funcall marked 'deltachat-media-current) '(7)))
                  (should (eq (lookup-key deltachat-media-mode-map "s") #'deltachat-save-attachment))
                  (deltachat-save-attachment dir)
                  (should (equal (sort (directory-files dir nil "pdf") #'string<) '("doc8.pdf" "doc9.pdf")))
                  ;; and deleted, gone from the list
                  (set-mark (point-min))
                  (activate-mark)
                  ;; from the heading over them, to the start of 7
                  (goto-char (point-min)) (dotimes (_ 3) (deltachat-media-next))
                  (setq calls nil)
                  (deltachat-media-delete nil)
                  (should (string-match-p "these 2 messages" asked))
                  (should (equal (cdr (assoc "delete_messages" calls)) '(1 [9 8])))
                  (should-not (string-match-p "doc9\\|doc8" (buffer-string)))
                  (should (string-match-p "doc7" (buffer-string)))))
            (kill-buffer buf)
            (delete-directory dir t)
            (delete-file blob)))))))

(ert-deftest deltachat-test-media-thumbnail-marks ()
  (let* ((image '(image :type svg :data "<svg width=\"120\" height=\"120\"><image/></svg>" :scale 1))
         (focus (plist-get (cdr (deltachat--media-mark-image image t nil)) :data))
         (both (plist-get (cdr (deltachat--media-mark-image image t t)) :data)))
    ;; a thick frame, a white line inside it; selected, a tint too
    (should (string-match-p "stroke-width=\"4\".*stroke=\"white\".*</svg>\\'" focus))
    (should-not (string-match-p "opacity" focus))
    (should (string-match-p "opacity=\"0.5\"" both))
    ;; the image itself unchanged
    (should (string-match-p "<image/>" both))
    (should (equal (plist-get (cdr image) :data) "<svg width=\"120\" height=\"120\"><image/></svg>"))))

(ert-deftest deltachat-test-media-thumbnails-made-once ()
  "Images show from their kept thumbnails; those not made yet are gray
squares until the helper made them.  The newest show first, the others once
core has them ready."
  (let* ((deltachat-config-dir (make-temp-file "deltachat-acc" t))
         (deltachat-webxdc-python '("/usr/bin/python3"))
         (deltachat--media-first 1)
         (made (deltachat--thumb-file "/blobs/old.jpg"))
         sent filter started)
    (make-directory (file-name-directory made) t)
    (write-region "jpeg" nil made nil 'silent)
    (deltachat-test--with-server
        (lambda (method params)
          (pcase method
            ("get_chat_media" '(5 6 7 8))
            ("get_messages"
             (cl-loop for id across (nth 1 params)
                      collect (cons (intern (number-to-string id))
                                    (deltachat-test--msg id 'viewType "Image"
                                                         'file (pcase id (7 "/blobs/old.jpg") (8 "/blobs/new.jpg")
                                                                 (_ (format "/blobs/%d.jpg" id)))
                                                         'fileName (format "%d.jpg" id)))))))
      (cl-letf (((symbol-function 'read-multiple-choice) (lambda (&rest _) '(?i)))
                ((symbol-function 'display-images-p) #'always)
                ((symbol-function 'image-type-available-p) #'always)
                ((symbol-function 'create-image) (lambda (data &rest props) `(image :type svg :data ,data ,@props)))
                ((symbol-function 'make-process)
                 (lambda (&rest args) (setq started args filter (plist-get args :filter))
                   (make-pipe-process :name "fake-thumbs" :noquery t)))
                ((symbol-function 'process-send-string) (lambda (_ s) (push s sent))))
        (let ((buf (deltachat--media 1 nil "Fay" nil)))
          (unwind-protect
              (with-current-buffer buf
                (let ((shows (lambda (id) (plist-get (cdr (get-text-property
                                                            (save-excursion
                                                              (goto-char (point-min))
                                                              (prop-match-beginning
                                                               (text-property-search-forward 'deltachat-msg id t)))
                                                            'display))
                                                      :data))))
                  ;; the newest asked first on its own, the other after
                  (should (equal (mapcar #'cdr (seq-filter (lambda (c) (equal (car c) "get_messages")) (reverse calls)))
                                 '((1 [8]) (1 [7 6 5]))))
                  ;; the thumbnails of those that came later are asked for too
                  (should (equal (sort (mapcar (lambda (j) (alist-get 'src (json-parse-string j :object-type 'alist))) sent)
                                       #'string<)
                                 '("/blobs/5.jpg" "/blobs/6.jpg" "/blobs/new.jpg")))
                  ;; gray squares side by side are each one of their own: the
                  ;; same object for two would show as one
                  (let ((at (lambda (id) (save-excursion
                                           (goto-char (point-min))
                                           (prop-match-beginning (text-property-search-forward 'deltachat-msg id t))))))
                    (should (equal (get-text-property (funcall at 6) 'display)
                                   (get-text-property (funcall at 5) 'display)))
                    (should-not (eq (get-text-property (funcall at 6) 'display)
                                    (get-text-property (funcall at 5) 'display))))
                  ;; the one made before shows from its thumbnail at once
                  (should (string-match-p (file-name-nondirectory made) (funcall shows 7)))
                  ;; the other is gray, and the helper is asked to make it
                  (should (string-match-p "fill=\"#808080\"" (funcall shows 8)))
                  (should (equal (plist-get (json-parse-string (car (last (plist-get started :command)))
                                                               :object-type 'plist)
                                            :mode)
                                 "thumbs"))
                  (let ((job (json-parse-string (car (last sent)) :object-type 'alist)))
                    (should (equal (alist-get 'src job) "/blobs/new.jpg"))
                    (should (equal (alist-get 'dst job) (deltachat--thumb-file "/blobs/new.jpg")))
                    ;; made, it shows
                    ;; the line can come in pieces
                    (let ((line (concat (json-serialize `((op . "thumb") (src . "/blobs/new.jpg")
                                                          (dst . ,(alist-get 'dst job)) (ok . t)))
                                        "\n")))
                      (funcall filter nil (substring line 0 10))
                      (should (string-match-p "fill=\"#808080\"" (funcall shows 8)))
                      (funcall filter nil (substring line 10)))
                    (should (string-match-p (file-name-nondirectory (alist-get 'dst job)) (funcall shows 8))))))
            (kill-buffer buf)
            (delete-directory deltachat-config-dir t)))))))

(ert-deftest deltachat-test-media-periods ()
  "The media are under when they were sent, the older by month."
  (let ((now (encode-time (list 0 0 12 25 10 2026 nil -1 nil)))
        (day (lambda (d m y) (encode-time (list 0 0 9 d m y nil -1 nil)))))
    (should (equal (deltachat--media-period (funcall day 25 10 2026) now) "Today"))
    (should (equal (deltachat--media-period (funcall day 24 10 2026) now) "Yesterday"))
    ;; the 7 days before today, as in the other clients
    (should (equal (deltachat--media-period (funcall day 18 10 2026) now) "Last week"))
    (should (equal (deltachat--media-period (funcall day 17 10 2026) now) "This month"))
    (should (equal (deltachat--media-period (funcall day 30 9 2026) now) "Last month"))
    (should (equal (deltachat--media-period (funcall day 14 8 2026) now) "August, 2026"))
    (should (equal (deltachat--media-period (funcall day 3 12 2025) now) "December, 2025"))
    ;; early in a month, the week before reaches into the last one
    (let ((now (encode-time (list 0 0 12 3 11 2026 nil -1 nil))))
      (should (equal (deltachat--media-period (funcall day 27 10 2026) now) "Last week"))
      (should (equal (deltachat--media-period (funcall day 26 10 2026) now) "Last month"))
      (should (equal (deltachat--media-period (funcall day 20 10 2026) now) "Last month"))
      (should (equal (deltachat--media-period (funcall day 20 1 2026) now) "January, 2026")))))

(ert-deftest deltachat-test-media-of-a-whole-profile ()
  (let (gone)
    (deltachat-test--with-server
        (lambda (method params)
          (pcase method
            ("get_all_account_ids" '(1 2))
            ("get_account_info" (if (eql (car params) 1) '((kind . "Configured") (displayName . "Work"))
                                  '((kind . "Configured") (displayName . "Home"))))
            ("get_chat_media" (and (eql (car params) 2) (eq (nth 1 params) :null) '(7 8)))
            ("get_messages"
             (cl-loop for id across (nth 1 params)
                      collect (cons (intern (number-to-string id))
                                    (deltachat-test--msg id 'chatId (if (eql id 7) 20 21) 'viewType "File"
                                                         'file (format "/blobs/%d.pdf" id)
                                                         'fileName (format "doc%d.pdf" id) 'fileBytes 1024))))))
      (cl-letf (((symbol-function 'read-multiple-choice) (lambda (&rest _) '(?f)))
                ((symbol-function 'deltachat--list-profile-at-point) (lambda () 2))
                ((symbol-function 'deltachat-open-chat) (lambda (a c) (setq gone (list a c)) (current-buffer)))
                ((symbol-function 'deltachat--goto-message) (lambda (id) (setq gone (append gone (list id))))))
        (should (eq (lookup-key deltachat-list-mode-map "G") #'deltachat-list-media))
        (with-current-buffer (deltachat-list-media)
          (unwind-protect
              (progn
                ;; null for the chat: the files of all chats of Home
                (should (equal (cdr (assoc "get_chat_media" calls)) '(2 :null "File" :null :null)))
                (should (equal (buffer-name) "*dc files: Home*"))
                ;; the newest first
                (should (string-match-p "doc8.pdf.*\n.*doc7.pdf" (buffer-string)))
                ;; j goes to the message in its own chat
                (deltachat-media-next)
                (deltachat-media-goto-message)
                (should (equal gone '(2 20 7))))
            (kill-buffer)))))))

(ert-deftest deltachat-test-record-a-voice-message ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1 'text "say something")))
        started)
    (deltachat-test--with-server (deltachat-test--answers 'deltachat-test--msgs)
      (cl-letf (((symbol-function 'deltachat--start-window)
                 (lambda (name file config on-line _on-exit)
                   (setq started (list name file config on-line))
                   (make-pipe-process :name "fake-voice" :noquery t))))
        (let ((buf (deltachat--chat-buffer 1 10 t)))
          (unwind-protect
              (with-current-buffer buf
                (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c M-v")) #'deltachat-record-voice))
                ;; a reply waits: the voice message answers it
                (goto-char (point-min)) (search-forward "say something") (deltachat-reply)
                (deltachat-record-voice)
                (pcase-let ((`(,_ ,file ,config ,on-line) started))
                  (should (string-match-p "voice-message_.*\\.m4a\\'" file))
                  (should (equal (alist-get 'mode config) "record"))
                  (should (equal (alist-get 'title config) "Voice message to Alice"))
                  ;; one recording at a time
                  (should-error (deltachat-record-voice) :type 'user-error)
                  ;; Send in the window: a voice message, answering
                  (funcall on-line nil (format "{\"op\":\"recorded\",\"file\":\"%s\",\"duration\":3200}" file))
                  (let ((data (nth 3 (assoc "send_msg" calls))))
                    (should (equal (alist-get 'viewtype data) "Voice"))
                    (should (equal (alist-get 'file data) file))
                    (should (eql (alist-get 'quotedMessageId data) 1)))
                  (should-not deltachat--quote)
                  ;; cancelled or failed, nothing is sent
                  (setq calls nil)
                  (funcall on-line nil "{\"op\":\"paused\"}")
                  (funcall on-line nil "{\"op\":\"resumed\"}")
                  (funcall on-line nil "{\"op\":\"cancelled\"}")
                  (funcall on-line nil "{\"op\":\"error\",\"text\":\"No microphone found\"}")
                  (should-not (assoc "send_msg" calls)))
                ;; done: another can start
                (should-not deltachat--recording))
            (let ((deltachat--process nil)) (kill-buffer buf))))))))

(ert-deftest deltachat-test-add-a-second-device ()
  (let (provided failed (deltachat--backup nil))
    (deltachat-test--with-server
        (lambda (method _params)
          (pcase method
            ("get_all_account_ids" '(1))
            ("get_account_info" '((kind . "Configured") (displayName . "Work")))
            ("get_backup_qr" "DCBACKUP9:not-a-real-code")
            ("create_qr_svg" "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"10\" height=\"10\"/>")))
      ;; providing answers only once the other device took the profile
      (cl-letf (((symbol-function 'deltachat-call)
                 (let ((orig (symbol-function 'deltachat-call)))
                   (lambda (method params &optional callback errback)
                     (if (equal method "provide_backup")
                         (progn (push (cons method params) calls) (setq provided callback failed errback))
                       (funcall orig method params callback errback))))))
        (should (eq (lookup-key deltachat-list-mode-map "T") #'deltachat-list-add-second-device))
        (should (fboundp 'deltachat-add-as-second-device))
        (let ((buf (deltachat-add-second-device 1)))
          (with-current-buffer buf
            (should (equal (cdr (assoc "provide_backup" calls)) '(1)))
            (should (string-match-p "Add as Second Device" (buffer-string)))
            ;; w copies the text of the code
            (deltachat-second-device-copy)
            (should (equal (car kill-ring) "DCBACKUP9:not-a-real-code")))
          ;; one at a time
          (should-error (deltachat-add-second-device 1) :type 'user-error)
          ;; the other device took it: the code goes, and nothing is stopped
          (setq calls nil)
          (funcall provided nil)
          (should-not (buffer-live-p buf))
          (should-not (assoc "stop_ongoing_process" calls))
          (should-not deltachat--backup))
        ;; q there stops offering the profile, at once
        (let ((buf (deltachat-add-second-device 1)))
          (should (eq (lookup-key deltachat-second-device-mode-map "q") #'deltachat-second-device-stop))
          (setq calls nil)
          (with-current-buffer buf (deltachat-second-device-stop))
          (should-not (buffer-live-p buf))
          (should (equal (cdr (assoc "stop_ongoing_process" calls)) '(1)))
          (should-not deltachat--backup)
          ;; so it can be offered again right away; core's late answer leaves that one alone
          (let* ((stopped failed) (stopped-ok provided)
                 (again (deltachat-add-second-device 1)))
            (funcall stopped '((message . "canceled")))
            (should deltachat--backup)
            ;; core may answer the stopped one as done, which also leaves the new one alone
            (funcall stopped-ok nil)
            (should deltachat--backup)
            (should (buffer-live-p again))
            ;; and T again shows its code, instead of offering twice
            (should-error (deltachat-add-second-device 1) :type 'user-error)
            (should (eq (window-buffer) again))
            (kill-buffer again)))))))

(ert-deftest deltachat-test-message-info ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs (list (deltachat-test--msg 1 'text "first") (deltachat-test--msg 2 'text "second"))))
    (deltachat-test--with-server
        (let ((answers (deltachat-test--answers 'deltachat-test--msgs)))
          (lambda (method params)
            (pcase method
              ("get_message_info" (format "Sent: 2026.10.24 16:45:01 by Bob\nDatabase ID: Msg#%d" (nth 1 params)))
              (_ (funcall answers method params)))))
      (let ((buf (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (with-current-buffer buf
              (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c M-i")) #'deltachat-message-info))
              (goto-char (point-min)) (search-forward "second")
              (with-current-buffer (deltachat-message-info)
                (should (equal (cdr (assoc "get_message_info" calls)) '(1 2)))
                (should (string-match-p "Database ID: Msg#2\n\\'" (buffer-string)))
                (should buffer-read-only)
                (kill-buffer)))
          (let ((deltachat--process nil)) (kill-buffer buf)))))))

(ert-deftest deltachat-test-profile-info ()
  (let (report)
    (deltachat-test--with-server
      (lambda (method _params)
        (pcase method
          ("get_all_account_ids" '(1))
          ("get_account_info" '((kind . "Configured") (displayName . "Work")))
          ("get_info" '((deltachat_core_version . "v2.62.0") (number_of_chats . "12")
                        (some_pw . "not-to-show") (sqlite_version . "3.45")))))
    ;; the storage report answers later, when the info shows already
    (cl-letf (((symbol-function 'deltachat--list-profile-at-point) (lambda () 1))
              ((symbol-function 'deltachat-call)
               (let ((orig (symbol-function 'deltachat-call)))
                 (lambda (method params &optional callback errback)
                   (if (equal method "get_storage_usage_report_string")
                       (progn (push (cons method params) calls) (setq report callback))
                     (funcall orig method params callback errback))))))
      (should (eq (lookup-key deltachat-list-mode-map "V") #'deltachat-list-info))
      (with-current-buffer (deltachat-list-info)
        (unwind-protect
            (progn
              (should (string-match-p "^sqlite_version +3.45\n\nMeasuring the storage…\n\\'" (buffer-string)))
              (should (equal (cdr (assoc "get_storage_usage_report_string" calls)) '(1)))
              (funcall report "Database: 12 MiB\nBlobs: 3 MiB")
              (should (string-match-p "^sqlite_version +3.45\n\nDatabase: 12 MiB\nBlobs: 3 MiB\n\\'" (buffer-string)))
              (should (equal (buffer-name) "*dc info: Work*"))
              (should (string-match-p "^deltachat_core_version +v2.62.0$" (buffer-string)))
              (should (string-match-p "^number_of_chats +12$" (buffer-string)))
              (should (string-match-p "^some_pw +\\*+$" (buffer-string)))
              (should-not (string-match-p "not-to-show" (buffer-string)))
              (should buffer-read-only))
          (kill-buffer)))))))

(ert-deftest deltachat-test-encryption-info ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs nil) (type "Single"))
    (deltachat-test--with-server
        (let ((answers (deltachat-test--answers 'deltachat-test--msgs)))
          (lambda (method params)
            (pcase method
              ((or "get_basic_chat_info" "get_full_chat_by_id")
               `((name . "Bob") (id . 10) (chatType . ,type) (contactIds . (1 11)) (canSend . t)))
              ("get_contact" '((displayName . "Bob")))
              ("get_contact_encryption_info"
               (and (equal params '(1 11))
                    "Messages are end-to-end encrypted.\nFingerprints:\n\nBob (bob123@relay.example):\nAAAA BBBB\n\nRelays:\nbob123@relay.example"))
              ("get_chat_encryption_info"
               (and (equal params '(1 10))
                    "End-to-end encryption available.\n\nBob (bob123@relay.example):\nAAAA BBBB\nCarol (carol9@other.example):\nCCCC DDDD"))
              (_ (funcall answers method params)))))
      (let ((buf (deltachat--chat-buffer 1 10 t)))
        (unwind-protect
            (with-current-buffer buf
              ;; E in the chat's profile, no longer a key of the chat
              (should-not (lookup-key deltachat-chat-mode-map (kbd "C-c M-k")))
              (should (eq (lookup-key deltachat-chat-profile-mode-map "E") #'deltachat-chat-profile-encryption-info))
              (should (eq (lookup-key deltachat-contacts-mode-map "E") #'deltachat-contacts-encryption-info))
              (with-current-buffer (let ((profile (deltachat-chat-profile)))
                                     (prog1 (with-current-buffer profile (deltachat-chat-profile-encryption-info))
                                       (kill-buffer profile)))
                (should (equal (buffer-name) "*dc encryption: Bob*"))
                (should (string-match-p "AAAA BBBB" (buffer-string)))
                ;; the relay, never the address
                (should (string-match-p "^Bob (relay.example):$" (buffer-string)))
                (should (string-match-p "^Relays:\nrelay.example$" (buffer-string)))
                (should-not (string-match-p "bob123" (buffer-string)))
                (kill-buffer))
              ;; in a group, its members', addresses cut to their relays
              (setq type "Group")
              (deltachat--load-info)
              (with-current-buffer (let ((profile (deltachat-chat-profile)))
                                     (prog1 (with-current-buffer profile (deltachat-chat-profile-encryption-info))
                                       (kill-buffer profile)))
                (should (string-match-p "^Carol (other.example):\nCCCC DDDD" (buffer-string)))
                (should-not (string-match-p "carol9\\|bob123" (buffer-string)))
                (kill-buffer))
              ;; E in every list of contacts: the members here
              (dolist (map (list deltachat-picker-mode-map
                                 deltachat-contact-pick-mode-map deltachat-reactions-mode-map))
                (should (eq (lookup-key map "E") #'deltachat-contacts-encryption-info)))
              (should (eq (lookup-key deltachat-chat-profile-mode-map "E") #'deltachat-chat-profile-encryption-info))
              (with-temp-buffer
                (deltachat-chat-profile-mode)
                (setq deltachat--account 1)
                (setq tabulated-list-format [("Member" 10 nil)] tabulated-list-entries '((11 ["Bob"])))
                (tabulated-list-init-header) (tabulated-list-print)
                (goto-char (point-min))
                (with-current-buffer (deltachat-chat-profile-encryption-info)
                  (should (string-match-p "AAAA BBBB" (buffer-string)))
                  (kill-buffer))))
          (let ((deltachat--process nil)) (kill-buffer buf)))))))

(defconst deltachat-test--store-index
  "[{\"app_id\": \"nelson9608-calculator-xdc\", \"tag_name\": \"V1.0.0\",
     \"url\": \"https://github.com/nelson9608/Calculator-xdc/releases/download/V1.0.0/Calculator-2.xdc\",
     \"date\": \"2023-08-26T05:20:39Z\",
     \"description\": \"Simple Calculator\\nUse this simple calculator app without needing to install extra apps.\",
     \"source_code_url\": \"https://github.com/nelson9608/Calculator-xdc\", \"name\": \"Calculator\",
     \"category\": \"tool\", \"cache_relname\": \"nelson9608-calculator-xdc-V1.0.0.xdc\", \"size\": 66332,
     \"icon_relname\": \"nelson9608-calculator-xdc-icon.png\"},
    {\"app_id\": \"webratte-event-countdown\", \"tag_name\": \"v1.1.1\",
     \"url\": \"https://github.com/webratte/Event-Countdown/releases/download/v1.1.1/Event-Countdown.xdc\",
     \"date\": \"2023-10-29T15:05:54Z\",
     \"description\": \"Event-Countdown\\nWith Event Countdown you count down the days \\ud83d\\ude1c\",
     \"source_code_url\": \"https://github.com/webratte/Event-Countdown\", \"name\": \"Event Countdown\",
     \"category\": \"tool\", \"cache_relname\": \"webratte-event-countdown-v1.1.1.xdc\", \"size\": 10097,
     \"icon_relname\": \"webratte-event-countdown-icon.png\"}]"
  "Two apps as the store's index lists them.")

(ert-deftest deltachat-test-app-store ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs nil) (deltachat-webxdc-store "https://store.example/apps/index.json")
        fetched (images nil))
    (deltachat-test--with-server
        (let ((answers (deltachat-test--answers 'deltachat-test--msgs)))
          (lambda (method params)
            (pcase method
              ("get_http_response"
               (push (nth 1 params) fetched)
               (let ((body (pcase (nth 1 params)
                             ("https://store.example/apps/index.json" (encode-coding-string deltachat-test--store-index 'utf-8))
                             ((pred (string-suffix-p "-icon.png")) "PNGICON")
                             ("https://store.example/apps/nelson9608-calculator-xdc-V1.0.0.xdc" "PK-THE-APP"))))
                 `((blob . ,(replace-regexp-in-string "=+\\'" "" (base64-encode-string body t))) (mimetype . "x"))))
              (_ (funcall answers method params)))))
      (cl-letf (((symbol-function 'display-images-p) (lambda (&rest _) images))
                ((symbol-function 'image-type-available-p) (lambda (&rest _) images))
                ((symbol-function 'create-image) (lambda (data &rest _) `(image :type svg :data ,data)))
                ;; at once, as if each timer already ran
                ((symbol-function 'run-at-time) (lambda (_time _repeat fn &rest args) (apply fn args) nil)))
        (let ((chat (deltachat--chat-buffer 1 10 t)))
          (unwind-protect
              (progn
                (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c M-x")) #'deltachat-app-store))
                (with-current-buffer (with-current-buffer chat (deltachat-app-store))
                  (should (equal (buffer-name) "*dc apps*"))
                  (should (member "https://store.example/apps/index.json" fetched))
                  ;; name and the first line of the description, author, category; the newest first
                  (should (string-match-p "Event Countdown  Event-Countdown +webratte +tool\n.*Calculator  Simple Calculator +nelson9608 +tool"
                                          (buffer-string)))
                  ;; / searches
                  (deltachat-app-store-search "countdown")
                  (should (equal (mapcar #'car tabulated-list-entries) '("webratte-event-countdown")))
                  (deltachat-app-store-search "")
                  ;; i: all about it
                  (goto-char (point-min))
                  (search-forward "Calculator")
                  (with-current-buffer (deltachat-app-store-info)
                    (should (string-match-p "Use this simple calculator" (buffer-string)))
                    (should (string-match-p "^Version +V1.0.0$" (buffer-string)))
                    (should (string-match-p "^Date +2023-08-26 05:20:39$" (buffer-string)))
                    (should (string-match-p "^Size +6[45][.0-9]*k$" (buffer-string)))
                    (should (string-match-p "^Source code +https://github.com/nelson9608/Calculator-xdc$" (buffer-string)))
                    (kill-buffer))
                  ;; with images, the icons come too, through core, and each app is a card
                  (setq images t)
                  (deltachat-app-store-refresh)
                  (should (member "https://store.example/apps/nelson9608-calculator-xdc-icon.png" fetched))
                  (let ((card (get-text-property (next-single-property-change (point-min) 'display) 'display)))
                    (should (string-match-p (regexp-quote (base64-encode-string "PNGICON"))
                                            (plist-get (cdr card) :data))))
                  ;; the card is drawn over its text, which C-s finds there
                  (goto-char (point-min))
                  (should (search-forward "Simple Calculator" nil t))
                  (should (eq (car-safe (get-text-property (1- (point)) 'display)) 'image))
                  (should (equal (tabulated-list-get-id) "nelson9608-calculator-xdc"))
                  ;; the author and the category at the columns of the header
                  (should (equal (get-text-property (point) 'display)
                                 `(space :align-to ,(+ tabulated-list-padding 1 (nth 1 (aref tabulated-list-format 0))))))
                  (goto-char (point-min))
                  (should (search-forward "Event Countdown" nil t))
                  (should (equal (tabulated-list-get-id) "webratte-event-countdown"))
                  ;; and the info page has the icon in front of the name
                  (goto-char (point-min))
                  (with-current-buffer (deltachat-app-store-info)
                    (goto-char (point-min))
                    (should (equal (plist-get (cdr (get-text-property (point) 'display)) :data) "PNGICON"))
                    (should (looking-at-p ". Event Countdown"))
                    (kill-buffer))
                  (setq images nil)
                  (deltachat-app-store-refresh)
                  ;; RET: the store's copy goes into the chat's draft as an app
                  (goto-char (point-min))
                  (search-forward "Calculator")
                  (deltachat-app-store-attach))
                ;; and the cursor at the end of the input
                (should (eq (window-buffer) chat))
                (should (= (window-point) (with-current-buffer chat (point-max))))
                (with-current-buffer chat
                  (should (equal (cdr deltachat--attachment) "Calculator-2.xdc"))
                  (let ((file (car deltachat--attachment)))
                    (should (equal (with-temp-buffer (set-buffer-multibyte nil)
                                                     (insert-file-contents-literally file)
                                                     (buffer-string))
                                   "PK-THE-APP")))
                  (setq calls nil)
                  (deltachat-send-input)
                  (should (equal (alist-get 'viewtype (nth 3 (assoc "send_msg" calls))) "Webxdc"))))
            (when (get-buffer "*dc apps*") (kill-buffer "*dc apps*"))
            (let ((deltachat--process nil)) (kill-buffer chat))))))))

(ert-deftest deltachat-test-the-map ()
  (defvar deltachat-test--msgs)
  (let ((deltachat-test--msgs nil) (deltachat--apps (make-hash-table :test #'equal))
        (deltachat-config-dir "/tmp/dc-accounts-for-the-test")
        (deltachat-webxdc-python '("/usr/bin/python3"))
        (version nil) integration started)
    (deltachat-test--with-server
        (let ((answers (deltachat-test--answers 'deltachat-test--msgs)))
          (lambda (method params)
            (pcase method
              ("get_config" (and (equal (nth 1 params) "ui.emacs_maps_version") version))
              ("set_config" (setq version (nth 2 params)) nil)
              ("set_webxdc_integration"
               (setq integration (with-temp-buffer (set-buffer-multibyte nil)
                                                   (insert-file-contents-literally (nth 1 params)) (buffer-string)))
               nil)
              ("init_webxdc_integration" (and (member params '((1 10) (1 :null))) 55))
              ("get_messages" `((,(intern (number-to-string (aref (nth 1 params) 0)))
                                 . ((id . ,(aref (nth 1 params) 0)) (file . "/blobs/maps.xdc")
                                    (viewType . "Webxdc")))))
              ("get_webxdc_info" '((name . "Maps") (internetAccess . t) (selfAddr . "x")))
              (_ (funcall answers method params)))))
      (cl-letf (((symbol-function 'make-process)
                 (lambda (&rest args) (setq started args) (make-pipe-process :name "fake-map" :noquery t))))
        (let ((buf (deltachat--chat-buffer 1 10 t)))
          (unwind-protect
              (with-current-buffer buf
                (should (eq (lookup-key deltachat-chat-mode-map (kbd "C-c M-l")) #'deltachat-open-map))
                (deltachat-open-map)
                ;; maps.xdc, next to deltachat.el, becomes the profile's map, once
                (should (string-prefix-p "PK" integration))
                (should (equal version deltachat--maps-version))
                (should (equal (cdr (assoc "init_webxdc_integration" calls)) '(1 10)))
                ;; it runs with the internet core grants it
                (let ((config (json-parse-string (nth 3 (plist-get started :command)) :object-type 'alist)))
                  (should (eq (alist-get 'internet config) t))
                  (should-not (alist-get 'query config))
                  (should (equal (alist-get 'title config) "Maps")))
                (setq calls nil)
                ;; closed, as its sentinel would forget it
                (let ((proc (gethash '(1 . 55) deltachat--apps)))
                  (remhash '(1 . 55) deltachat--apps)
                  (delete-process proc))
                (deltachat-open-map)
                (should-not (assoc "set_webxdc_integration" calls))
                ;; the chat list opens the map of the whole profile on the line
                (should (eq (lookup-key deltachat-list-mode-map (kbd "L")) #'deltachat-list-map))
                (let ((chat-map (gethash '(1 . 55) deltachat--apps)))
                  (cl-letf (((symbol-function 'deltachat--list-profile-at-point) (lambda () 1)))
                    (deltachat-list-map))
                  (should (equal (cdr (assoc "init_webxdc_integration" calls)) '(1 :null)))
                  ;; core has one map for all, which starts again for them
                  (should (eq (process-status chat-map) 'closed))
                  (should-not (eq (gethash '(1 . 55) deltachat--apps) chat-map))
                  (should (processp (gethash '(1 . 55) deltachat--apps)))))
            (maphash (lambda (_ p) (when (process-live-p p) (delete-process p))) deltachat--apps)
            (let ((deltachat--process nil)) (kill-buffer buf))))))))

(provide 'deltachat-test)
;;; deltachat-test.el ends here
