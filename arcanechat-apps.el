;;; arcanechat-apps.el --- The apps of arcanechat.el  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of arcanechat.el, which loads it: running apps (webxdc) in windows
;; of their own through arcanechat-webview.py, their cards, the map, and
;; the app store.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'tabulated-list)
(require 'arcanechat-rpc)
(require 'arcanechat-chat)
(require 'arcanechat-qt)

;; defined in the other files of arcanechat.el
(defvar arcanechat--account)
(defvar arcanechat--share)
(declare-function arcanechat--config-dir "arcanechat")
(declare-function arcanechat--file "arcanechat")
(declare-function arcanechat--forward-list "arcanechat-chatlist")
(declare-function arcanechat--list-profile-at-point "arcanechat-chatlist")
(declare-function arcanechat--print-keeping-place "arcanechat-chatlist")
(declare-function svg-create "svg")
(declare-function svg-embed "svg")
(declare-function svg-image "svg")

;;;; Settings of apps

(defcustom arcanechat-webxdc-store "https://apps.testrun.org/xdcget-lock.json"
  "The index of the store of apps (webxdc) that `arcanechat-app-store' lists.
Its icons and apps are named relative to it."
  :type 'string
  :group 'arcanechat)

(defface arcanechat-app-summary '((t :inherit shadow :height 0.85))
  "Face of the line under the name of an app in a chat, like \"3 votes\"."
  :group 'arcanechat)

;;;; The cards of apps

(defun arcanechat--app-info (account id &optional name)
  "Return (NAME SUMMARY ICON) of the app in the message ID of ACCOUNT, from
core; NAME stands in when core has none."
  (ignore-errors
    (let* ((info (arcanechat-call-sync "get_webxdc_info" account id))
           (icon (and (alist-get 'icon info) (arcanechat--images-p)
                      (ignore-errors (arcanechat--base64-bytes
                                      (arcanechat-call-sync "get_webxdc_blob" account id (alist-get 'icon info)))))))
      (list (arcanechat--app-name info name) (arcanechat--app-summary (alist-get 'summary info)) icon))))

(defun arcanechat--app-name (info &optional name)
  "Return the name of the app of INFO from core, NAME if it has none,
after the name of its document if it has one, as \"DOCUMENT - APP\"."
  (let ((app (or (alist-get 'name info) name "?")) (doc (alist-get 'document info)))
    (if (and doc (not (string-empty-p doc))) (concat doc " - " app) app)))

(defun arcanechat--app-summary (summary)
  "SUMMARY of an app, or App when it has none."
  (if (and summary (not (string-empty-p summary))) summary "App"))

(defun arcanechat--app-card (name summary icon &optional columns separator)
  "Return the card of an app: ICON, NAME and under it SUMMARY, drawn as one
image over the text NAME SUMMARY, which \\[isearch-forward] finds; without images the text,
NAME bold, SEPARATOR between, a space if nil.  With COLUMNS, both are cut
to fit them.  Its width in columns is its property `arcanechat-columns'."
  (let* ((cut (lambda (text width) (if columns (truncate-string-to-width text (max 1 width) nil nil "…") text)))
         (room (and columns (- columns (if icon (ceiling (arcanechat--card-width icon "" "") (frame-char-width)) 1))))
         (image (and (arcanechat--images-p t)
                     ;; the summary is smaller
                     (ignore-errors (arcanechat--card-image icon (funcall cut name room)
                                                           (funcall cut summary (and room (floor room 0.85))))))))
    (if image
        (propertize (concat name " " summary) 'display image
                    'arcanechat-columns (ceiling (/ (float (arcanechat--card-width icon name summary)) (frame-char-width))))
      (let ((name (funcall cut name columns)))
        (concat (propertize name 'face 'bold) (or separator " ")
                (propertize (funcall cut summary (and columns (- columns (string-width name) 1)))
                            'face 'arcanechat-app-summary))))))

(defun arcanechat--card-width (icon title subtitle)
  "Return how wide in pixels `arcanechat--card-image' draws ICON, TITLE, SUBTITLE."
  (let* ((char (frame-char-width))
         (left (if icon (+ (- (* 2 (frame-char-height)) 4) 8) 0)))
    (+ left 4 (* char (max (string-width title) (ceiling (* 0.85 (string-width subtitle))))))))

(defun arcanechat--card-image (icon title subtitle)
  "Return an image two lines high: ICON, image bytes or nil, then TITLE in bold
and SUBTITLE smaller and gray under it, in the colors of the text."
  (require 'svg)
  (let* ((line (frame-char-height))
         (char (frame-char-width))
         (height (* 2 line))
         (side (- height 4))
         (left (if icon (+ side 8) 0))
         (small 0.85)
         (width (arcanechat--card-width icon title subtitle))
         (family (arcanechat--color 'default :family))
         (size (min (or (and (fboundp 'font-info)
                             (ignore-errors (aref (funcall #'font-info (face-font 'default)) 2)))
                        (round (* 0.8 line)))
                    (floor char 0.6)))
         (svg (svg-create width height)))
    (when icon
      (svg-embed svg icon (arcanechat--mime-of-data icon) t :x 2 :y 2 :width side :height side
                 :preserveAspectRatio "xMidYMid slice"))
    (cl-flet ((put (text y fill scale &optional bold)
                (dom-append-child
                 svg (dom-node 'text `((x . ,left) (y . ,y)
                                       (textLength . ,(round (* scale (string-width text) char)))
                                       (lengthAdjust . "spacingAndGlyphs")
                                       (font-family . ,family) (font-size . ,(round (* scale size)))
                                       (fill . ,fill) ,@(when bold '((font-weight . "bold"))))
                               (arcanechat--svg-text text)))))
      (put title (round (* 0.8 line)) (arcanechat--color 'default :foreground) 1 t)
      (put subtitle (+ line (round (* 0.75 line))) (arcanechat--color 'shadow :foreground) small))
    (svg-image svg :ascent 'center :scale 1)))

;;;; Running apps
;;
;; An app (webxdc) is a zipped web page.  It runs in a window of its own,
;; made by a small Python program with Qt WebEngine, the same everywhere:
;; the page sees only its own files, every other request is blocked, and
;; WebRTC is gone.  The webxdc API in the page talks to that program, the
;; program to Emacs over its stdin and stdout, and Emacs to core.

(defvar arcanechat--apps (make-hash-table :test #'equal)
  "The running apps, (ACCOUNT . MSG) to their process.")

(defun arcanechat-open-app ()
  "Run the app (webxdc) of the message at point in a window of its own.
It runs already, its window comes to the front."
  (interactive)
  (arcanechat--open-app arcanechat--account (arcanechat--msg-at-point)))

(defun arcanechat--open-app (account msg)
  "Run the app MSG of ACCOUNT in a window of its own, or bring it to the front.
An app core grants the internet, like the maps, gets it; others never."
  (let* ((key (cons account msg))
         (proc (gethash key arcanechat--apps)))
    (if (and (processp proc) (process-live-p proc))
        (progn (arcanechat--app-send account msg '((op . "raise"))) proc)
      (let* ((data (arcanechat--fetch account msg))
             (file (or (alist-get 'file data) (user-error "This message has no app")))
             (info (arcanechat-call-sync "get_webxdc_info" account msg))
             (title (arcanechat--app-name info))
             (config `((title . ,title)
                       (name . ,(or (alist-get 'name info) title))
                       (selfAddr . ,(alist-get 'selfAddr info))
                       (selfName . ,(or (arcanechat-call-sync "get_config" account "displayname")
                                        (alist-get 'selfAddr info)))
                       (internet . ,(if (eq (alist-get 'internetAccess info) t) t :false))
                       (profile . ,(format "webxdc-%d-%d" account msg))
                       (storage . ,(expand-file-name (format "webxdc/%d-%d" account msg)
                                                     (arcanechat--config-dir)))))
             )
        (setq proc (arcanechat--start-window
                    (format "ac-app %s" title) file config
                    (lambda (_proc line) (arcanechat--app-message account msg line))
                    (lambda (proc)
                      (when (eq (gethash key arcanechat--apps) proc) (remhash key arcanechat--apps))
                      (ignore-errors (arcanechat-call "leave_webxdc_realtime" (list account msg))))))
        (puthash key proc arcanechat--apps)
        proc))))

(defun arcanechat--app-send (account msg message)
  "Send MESSAGE, an alist, to the app MSG of ACCOUNT if it runs."
  (let ((proc (gethash (cons account msg) arcanechat--apps)))
    (when (and (processp proc) (process-live-p proc))
      (process-send-string proc (concat (if (stringp message) message (json-serialize message)) "\n")))))

(defun arcanechat--app-message (account msg line)
  "Act on LINE from the app MSG of ACCOUNT: a call of the webxdc API."
  (let* ((m (condition-case nil
                (json-parse-string line :object-type 'alist :array-type 'array
                                   :null-object :null :false-object :false)
              (error nil)))
         (op (alist-get 'op m))
         (id (alist-get 'id m))
         (reply (lambda (result) (arcanechat--app-send account msg `((op . "result") (id . ,id) (result . ,result))))))
    (pcase op
      ("sendUpdate"
       (arcanechat-call "send_webxdc_status_update"
                       (list account msg (arcanechat--json-text (alist-get 'update m))
                             (let ((d (alist-get 'descr m))) (if (stringp d) d :null)))))
      ("getUpdates"
       (arcanechat-call "get_webxdc_status_updates" (list account msg (alist-get 'serial m))
                       ;; core hands over the updates as JSON text, with a line break
                       ;; between them, while the app reads a message a line; in
                       ;; JSON text a line break is only ever space between values
                       (lambda (json)
                         (arcanechat--app-send account msg (format "{\"op\":\"result\",\"id\":%d,\"result\":%s}"
                                                                  id (string-replace "\n" "" json))))))
      ("sendToChat" (arcanechat--app-send-to-chat account m) (funcall reply t))
      ("joinRealtime" (arcanechat-call "send_webxdc_realtime_advertisement" (list account msg)))
      ("sendRealtime" (arcanechat-call "send_webxdc_realtime_data" (list account msg (alist-get 'data m))))
      ("leaveRealtime" (arcanechat-call "leave_webxdc_realtime" (list account msg)))
      ("console" (arcanechat--log "app %d: %s" msg (alist-get 'text m)))
      (_ (arcanechat--log "app %d: %s" msg (truncate-string-to-width line 300 nil nil "…"))))))

(defun arcanechat--app-send-to-chat (account m)
  "Let the user choose a chat whose draft gets the text and file the app M
of ACCOUNT sends."
  (let* ((file (alist-get 'file m))
         (text (alist-get 'text m))
         (path (when (and (consp file) (stringp (alist-get 'name file)))
                 (let ((path (expand-file-name (file-name-nondirectory (alist-get 'name file))
                                               (make-temp-file "arcanechat-app-" t))))
                   (let ((coding-system-for-write 'no-conversion))
                     (write-region (base64-decode-string (alist-get 'base64 file)) nil path nil 'silent))
                   path)))
         (shared `((text . ,(and (stringp text) text)) (file . ,path)
                   (fileName . ,(and path (file-name-nondirectory path))))))
    (with-current-buffer (arcanechat--forward-list account nil)
      (setq arcanechat--share shared mode-name "Share from the app"))
    (select-frame-set-input-focus (selected-frame))
    (message "RET on a chat puts what the app sends into its draft, s saves its file, q cancels")))

;;;; The map

;; maps.xdc is the maps app of https://github.com/deltachat/maps (MPL-2.0),
;; built with its create-xdc.sh
(defconst arcanechat--maps-version "a1d6d76" "The commit of maps.xdc, the maps app.")

(defun arcanechat-open-map ()
  "Open the map of this chat: where its members are, and the places sent.
A long click on the map sends a place with a label to the chat.  It is the
maps app of Delta Chat, which core makes the profile's map and lets reach
the internet, for the map tiles."
  (interactive)
  (arcanechat--open-map arcanechat--account arcanechat--chat))

(defun arcanechat-list-map ()
  "Open the map of the profile on this line: the places of all its chats."
  (interactive)
  (arcanechat--open-map (arcanechat--list-profile-at-point) :null))

(defvar arcanechat--map-chats nil
  "The chat the map of each profile shows, as (ACCOUNT . CHAT).")

(defun arcanechat--open-map (account chat)
  "Open the map of CHAT of ACCOUNT, or of the whole profile for :null CHAT.
A profile has one map, which core tells what chat it shows; open for
another chat, it starts again for this one."
  (unless (equal (arcanechat-call-sync "get_config" account "ui.emacs_maps_version") arcanechat--maps-version)
    (arcanechat-call-sync "set_webxdc_integration" account (arcanechat--file "maps.xdc"))
    (arcanechat-call-sync "set_config" account "ui.emacs_maps_version" arcanechat--maps-version))
  (let ((msg (arcanechat-call-sync "init_webxdc_integration" account chat)))
    (unless msg (user-error "Core has no map for this profile"))
    (let ((proc (gethash (cons account msg) arcanechat--apps)))
      (when (and (processp proc) (not (equal (alist-get account arcanechat--map-chats) chat)))
        (delete-process proc)
        (remhash (cons account msg) arcanechat--apps)))
    (setf (alist-get account arcanechat--map-chats) chat)
    (arcanechat--open-app account msg)))

;;;; The app store

(defvar arcanechat-app-store-mode-map (make-sparse-keymap) "Keymap of `arcanechat-app-store-mode'.")

(let ((map arcanechat-app-store-mode-map))
  (set-keymap-parent map tabulated-list-mode-map)
  (define-key map (kbd "RET") #'arcanechat-app-store-attach)
  (define-key map (kbd "i") #'arcanechat-app-store-info)
  (define-key map (kbd "/") #'arcanechat-app-store-search)
  (define-key map (kbd "g") #'arcanechat-app-store-refresh))

(define-derived-mode arcanechat-app-store-mode tabulated-list-mode "ArcaneChat apps"
  "The apps of the store; RET puts the one on the line into the chat's draft,
i shows all about it, / searches.
\\{arcanechat-app-store-mode-map}"
  (setq tabulated-list-padding 1))

(defvar-local arcanechat--store-apps nil "The apps of the store, as its index lists them.")
(defvar-local arcanechat--store-icons nil "The icons of the apps fetched, by app id.")
(defvar-local arcanechat--store-query nil "What the list is narrowed to.")
(defvar-local arcanechat--store-chat nil "The chat buffer the store was opened from.")
(defvar-local arcanechat--store-timer nil)

(defun arcanechat--store-url (relname)
  "Return the address of RELNAME next to the store's index."
  (concat (file-name-directory arcanechat-webxdc-store) relname))

(defun arcanechat--http-bytes (account url k &optional errback)
  "Fetch URL through core for ACCOUNT, which caches, and call K with its bytes."
  (arcanechat-call "get_http_response" (list account url)
                  (lambda (response) (funcall k (arcanechat--base64-bytes (alist-get 'blob response))))
                  (or errback (lambda (failure) (arcanechat--log "store: %s: %s" url (alist-get 'message failure))))))

(defun arcanechat-app-store ()
  "List the apps of the store, `arcanechat-webxdc-store'; RET there puts one
into the draft of this chat."
  (interactive)
  (let ((chat (current-buffer))
        (account arcanechat--account)
        (buf (get-buffer-create "*ac apps*")))
    (with-current-buffer buf
      (arcanechat-app-store-mode)
      (setq arcanechat--account account arcanechat--store-chat chat)
      (let ((inhibit-read-only t)) (erase-buffer) (insert (propertize "Loading the apps…\n" 'face 'shadow))))
    (pop-to-buffer buf)
    (with-current-buffer buf (arcanechat-app-store-refresh))
    buf))

(defun arcanechat-app-store-refresh ()
  "Load the store's index again."
  (interactive)
  (let ((buf (current-buffer)))
    (arcanechat--http-bytes
     arcanechat--account arcanechat-webxdc-store
     (lambda (bytes)
       (arcanechat--in buf
         (setq arcanechat--store-apps
               (json-parse-string (decode-coding-string bytes 'utf-8) :object-type 'alist :array-type 'list
                                  :null-object nil :false-object nil))
         (unless arcanechat--store-icons (setq arcanechat--store-icons (make-hash-table :test #'equal)))
         (arcanechat--store-print)
         (arcanechat--store-fetch-icons)))
     (lambda (failure)
       (arcanechat--in buf
         (let ((inhibit-read-only t))
           (erase-buffer)
           (insert (format "Could not load %s: %s\n" arcanechat-webxdc-store (alist-get 'message failure)))))))))

(defun arcanechat--store-author (app)
  "Return who made APP: the owner in its source address, else the start of its id."
  (let ((source (or (alist-get 'source_code_url app) "")))
    (if (string-match "\\`https?://[^/]+/\\([^/]+\\)" source) (match-string 1 source)
      (car (split-string (or (alist-get 'app_id app) "?") "-")))))

(defun arcanechat--store-cell (app)
  "Return the cell showing APP: its icon, name and the first line of its
description, as the chat shows apps."
  (arcanechat--app-card (or (alist-get 'name app) (alist-get 'app_id app) "?")
                       (truncate-string-to-width (car (split-string (or (alist-get 'description app) "") "\n"))
                                                 48 nil nil "…")
                       (gethash (alist-get 'app_id app) arcanechat--store-icons) nil "  "))

(defun arcanechat--store-columns (cell)
  "How many columns CELL takes on the screen: its card's, or its text's."
  (or (get-text-property 0 'arcanechat-columns cell) (string-width cell)))

(defun arcanechat--store-print-entry (id cols)
  "Insert the row of the app ID with the cells COLS, the next ones at the
columns of the header: a card is wider or narrower than its text."
  (let ((beg (point)) (x 0) (format tabulated-list-format))
    (insert (make-string tabulated-list-padding ?\s))
    (setq x tabulated-list-padding)
    (dotimes (i (length cols))
      (let ((cell (aref cols i)) (width (nth 1 (aref format i))))
        (insert cell)
        (unless (= i (1- (length cols)))
          (setq x (+ x width 1))
          (insert (propertize " " 'display `(space :align-to ,x))))))
    (insert "\n")
    (add-text-properties beg (point) `(tabulated-list-id ,id tabulated-list-entry ,cols))))

(defun arcanechat--store-print ()
  "Show the apps, narrowed to the search, the newest first."
  (let* ((apps (seq-filter (lambda (app)
                             (or (null arcanechat--store-query)
                                 (cl-some (lambda (field)
                                            (string-match-p (regexp-quote arcanechat--store-query)
                                                            (or (alist-get field app) "")))
                                          '(name description category app_id))))
                           ;; dates in ISO 8601 sort as strings
                           (sort (copy-sequence arcanechat--store-apps)
                                 (lambda (a b) (string> (or (alist-get 'date a) "") (or (alist-get 'date b) ""))))))
         (rows (mapcar (lambda (app) (list (alist-get 'app_id app)
                                           (vector (arcanechat--store-cell app)
                                                   (arcanechat--store-author app)
                                                   (or (alist-get 'category app) ""))))
                       apps))
         (width (apply #'max 20 (mapcar (lambda (r) (arcanechat--store-columns (aref (cadr r) 0))) rows))))
    (setq tabulated-list-format (vector (list "App" width nil) '("Author" 20 nil) '("Category" 0 nil))
          tabulated-list-printer #'arcanechat--store-print-entry
          tabulated-list-entries rows
          mode-name (format "ArcaneChat apps[%d%s]" (length rows)
                            (if arcanechat--store-query (concat " " arcanechat--store-query) "")))
    (tabulated-list-init-header)
    (arcanechat--print-keeping-place)))

(defun arcanechat--store-fetch-icons ()
  "Fetch the icons not fetched yet; the list is drawn anew as they come."
  (let ((buf (current-buffer)))
    (when (arcanechat--images-p)
      (dolist (app arcanechat--store-apps)
        (let ((id (alist-get 'app_id app)) (rel (alist-get 'icon_relname app)))
          (when (and rel (not (gethash id arcanechat--store-icons)))
            (arcanechat--http-bytes arcanechat--account (arcanechat--store-url rel)
                                   (lambda (bytes)
                                     (arcanechat--in buf
                                       (puthash id bytes arcanechat--store-icons)
                                       ;; once for a burst of icons
                                       (unless arcanechat--store-timer
                                         (setq arcanechat--store-timer
                                               (run-at-time 0.3 nil (lambda ()
                                                                      (arcanechat--in buf
                                                                        (setq arcanechat--store-timer nil)
                                                                        (arcanechat--store-print)))))))))))))))

(defun arcanechat--store-app-at-point ()
  (let ((id (or (tabulated-list-get-id) (user-error "No app here"))))
    (seq-find (lambda (app) (equal (alist-get 'app_id app) id)) arcanechat--store-apps)))

(defun arcanechat-app-store-search (query)
  "Show only the apps whose name, description or category has QUERY; empty for all."
  (interactive (list (read-string "Search apps (empty shows all): ")))
  (setq arcanechat--store-query (unless (string-empty-p (string-trim query)) (string-trim query)))
  (arcanechat--store-print))

(defun arcanechat-app-store-info ()
  "Show all about the app on this line."
  (interactive)
  (let* ((app (arcanechat--store-app-at-point))
         (bytes (and arcanechat--store-icons (gethash (alist-get 'app_id app) arcanechat--store-icons)))
         (icon (and bytes (arcanechat--images-p)
                    (ignore-errors (create-image bytes nil t :height (- (* 2 (frame-char-height)) 4)
                                                 :ascent 'center)))))
    (arcanechat--with-text-buffer (format "*ac app: %s*" (alist-get 'name app))
      ;; the icon as big as in the list, in front of the name
      (when icon (insert-image icon) (insert " "))
      (insert (propertize (or (alist-get 'name app) "?") 'face 'bold) "\n\n"
              (or (alist-get 'description app) "") "\n\n")
      (dolist (field `(("Version" . ,(alist-get 'tag_name app))
                       ("Date" . ,(let ((date (alist-get 'date app)))
                                    (if (and date (string-match "\\`\\([0-9-]+\\)T\\([0-9:]+\\)" date))
                                        (concat (match-string 1 date) " " (match-string 2 date)) date)))
                       ("Size" . ,(and (alist-get 'size app) (file-size-human-readable (alist-get 'size app))))
                       ("Category" . ,(alist-get 'category app))
                       ("Author" . ,(arcanechat--store-author app))
                       ("Source code" . ,(alist-get 'source_code_url app))))
        (when (cdr field)
          (insert (propertize (format "%-12s" (car field)) 'face 'shadow) (cdr field) "\n"))))))

(defun arcanechat-app-store-attach ()
  "Download the app on this line and put it into the draft of the chat."
  (interactive)
  (let* ((app (arcanechat--store-app-at-point))
         (chat arcanechat--store-chat)
         (name (or (alist-get 'name app) "app"))
         (file (expand-file-name (file-name-nondirectory (or (alist-get 'url app) (alist-get 'cache_relname app)))
                                 (make-temp-file "arcanechat-app-" t)))
         (store (current-buffer))
         (done (lambda (bytes)
                 (let ((coding-system-for-write 'no-conversion)) (write-region bytes nil file nil 'silent))
                 (if (not (buffer-live-p chat))
                     (message "The chat is closed; %s is in %s" name file)
                   (with-current-buffer chat
                     (arcanechat--set-attachment (cons file (file-name-nondirectory file)) nil "Webxdc"))
                   (arcanechat--in store (quit-window))
                   (pop-to-buffer chat)
                   ;; at the end of the input, as after attaching a file
                   (goto-char (point-max))
                   (message "%s waits above the prompt; RET sends it" name)))))
    (unless (buffer-live-p chat) (user-error "The chat is closed"))
    (message "Downloading %s…" name)
    ;; the store's own copy first, else where the app is released
    (arcanechat--http-bytes arcanechat--account (arcanechat--store-url (alist-get 'cache_relname app)) done
                           (lambda (_)
                             (arcanechat--http-bytes arcanechat--account (alist-get 'url app) done
                                                    (lambda (failure)
                                                      (message "Could not download %s: %s" name
                                                               (alist-get 'message failure))))))))

(provide 'arcanechat-apps)
;;; arcanechat-apps.el ends here
