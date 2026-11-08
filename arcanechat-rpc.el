;;; arcanechat-rpc.el --- The connection of arcanechat.el to deltachat-rpc-server  -*- lexical-binding: t; -*-

;;; Commentary:

;; arcanechat.el talks to deltachat-rpc-server, which it runs as a
;; subprocess, in JSON-RPC 2.0: one JSON object per line each way.
;; `arcanechat-call' asks and hands the answer to a callback,
;; `arcanechat-call-sync' waits for it.  This file is that part, and
;; knows nothing of chats or buffers.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defcustom arcanechat-timeout 60
  "Seconds to wait for an answer of deltachat-rpc-server."
  :type 'number
  :group 'arcanechat)

;;;; JSON-RPC over the pipes of deltachat-rpc-server
;;
;; Callbacks run from the process filter, so they never wait for another
;; answer; arcanechat.el handles the events from a timer, where waiting
;; is allowed.

(defvar arcanechat--process nil)
(defvar arcanechat--next-id 0)
(defvar arcanechat--pending (make-hash-table))
(defvar arcanechat--partial nil "Chunks of an unfinished line, newest first.")
(defvar arcanechat--lines nil "Whole lines from the server not handled yet, oldest first.")
(defvar arcanechat--quitting nil)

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

(provide 'arcanechat-rpc)
;;; arcanechat-rpc.el ends here
