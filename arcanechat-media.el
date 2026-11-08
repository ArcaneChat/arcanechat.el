;;; arcanechat-media.el --- The media of chats and profiles in arcanechat.el  -*- lexical-binding: t; -*-

;;; Commentary:

;; Part of arcanechat.el, which loads it: the images, stickers, videos,
;; audio, apps and files of a chat or a whole profile, in lists of their
;; own, the images as square thumbnails, which arcanechat-qt.el makes.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'text-property-search)
(require 'arcanechat-rpc)
(require 'arcanechat-chat)
(require 'arcanechat-qt)
(require 'arcanechat-apps)

;; defined in the other files of arcanechat.el
(defvar arcanechat--account)
(defvar arcanechat-config-dir)
(defvar arcanechat-open-file-function)
(declare-function arcanechat--list-profile-at-point "arcanechat-chatlist")
(declare-function arcanechat--profile-name "arcanechat-chatlist")

;;;; The media of a chat

(defcustom arcanechat-thumbnail-size 120
  "The side of the square thumbnails of the images of a chat, in pixels."
  :type 'natnum
  :group 'arcanechat)

(defvar arcanechat-media-mode-map (make-sparse-keymap) "Keymap of `arcanechat-media-mode'.")

(let ((map arcanechat-media-mode-map))
  (define-key map (kbd "RET") #'arcanechat-media-open)
  (define-key map (kbd "C-c C-x") #'arcanechat-open-attachment-externally)
  (define-key map (kbd "j") #'arcanechat-media-goto-message)
  (define-key map (kbd "C-c C-j") #'arcanechat-media-goto-message)
  (define-key map (kbd "n") #'arcanechat-media-next)
  (define-key map (kbd "p") #'arcanechat-media-previous)
  (define-key map (kbd "C-c C-s") #'arcanechat-save-attachment)
  (define-key map (kbd "s") #'arcanechat-save-attachment)
  (define-key map (kbd "C-c C-k") #'arcanechat-media-delete)
  (define-key map (kbd "d") #'arcanechat-media-delete)
  (define-key map (kbd "C-c M-W") #'arcanechat-media-copy-image)
  (define-key map (kbd "w") #'arcanechat-media-copy-image))

(define-derived-mode arcanechat-media-mode special-mode "ArcaneChat media"
  "The images, stickers, videos, audio, apps or files of a chat.
RET opens one, an app it runs; \\<arcanechat-media-mode-map>\\[arcanechat-open-attachment-externally] opens it in its application,
j goes to its message in the chat.  s saves the file at point, or those
in the region, d deletes them.
\\{arcanechat-media-mode-map}"
  (setq-local nobreak-char-display nil)
  ;; the region shows on the files themselves, not as a band across the lines
  (setq-local face-remapping-alist (cons '(region . arcanechat-media-no-region) face-remapping-alist))
  (add-hook 'post-command-hook #'arcanechat--media-highlight nil t))

(defconst arcanechat--media-kinds
  '((?i "images" "Image" "Gif") (?s "stickers" "Sticker") (?v "videos" "Video") (?a "audio" "Audio" "Voice")
    (?x "apps" "Webxdc") (?f "files" "File"))
  "The kinds of media, each a key, its name and up to three view types.")

(defun arcanechat-media (&optional kind)
  "Show the images, stickers, videos, audio, apps or files of this chat.
KIND, one of `arcanechat--media-kinds', is asked with one key.
Images and stickers are square thumbnails, apps their cards, the others
the name, size and time of each file."
  (interactive)
  (arcanechat--media arcanechat--account arcanechat--chat (alist-get 'name arcanechat--info) kind))

(defun arcanechat-list-media (&optional kind)
  "Show the images, stickers, videos, audio, apps or files of all chats of
the profile on this line, KIND asked with one key, as `arcanechat-media'
does for a chat."
  (interactive)
  (let ((account (arcanechat--list-profile-at-point)))
    (arcanechat--media account nil
                      (arcanechat--profile-name account)
                      kind)))

(defvar-local arcanechat--media-shown nil
  "The kind and the messages of this media list, as (KIND . MSGS).")

(defvar-local arcanechat--media-apps nil
  "The name, summary and icon of each app of this media list, by message id.")

(defvar-local arcanechat--media-width nil "The width this media list was drawn for.")

(defvar-local arcanechat--media-thumb-at nil
  "Where each thumbnail of this media list wanted is, by its file: positions.")

(defvar-local arcanechat--media-thumbs nil
  "The process making the thumbnails of this media list.")

(defvar-local arcanechat--media-thumbs-sent nil
  "The files whose thumbnails the process was asked for and has not made yet.")

(defvar-local arcanechat--media-redraw nil "The timer that draws this media list anew.")

(defconst arcanechat--media-first 300
  "How many of the newest media a list shows before core has the others ready.")

(defun arcanechat--media (account chat title kind)
  "Show the media of KIND of CHAT of ACCOUNT, or of all its chats for nil.
TITLE names the buffer."
  (let* ((kind (or kind (assq (car (read-multiple-choice
                                     "Show"
                                     (append (mapcar (lambda (k) (list (car k) (cadr k))) arcanechat--media-kinds)
                                             '((?c "cancel")))))
                              arcanechat--media-kinds)
                   (user-error "Cancelled")))
         (types (cddr kind))
         (ids (arcanechat-call-sync "get_chat_media" account (or chat :null) (car types)
                                   (or (nth 1 types) :null) (or (nth 2 types) :null)))
         ;; core gives them oldest first; the newest come first here, and
         ;; the first of them are shown before core has the others ready
         (newest (reverse ids))
         (first (seq-take newest arcanechat--media-first))
         (rest (nthcdr arcanechat--media-first newest))
         (msgs (and ids (arcanechat-call-sync "get_messages" account (vconcat first))))
         (buf (get-buffer-create (format "*ac %s: %s*" (cadr kind) title))))
    (unless ids (user-error "No %s in %s" (cadr kind) (if chat "this chat" title)))
    (with-current-buffer buf
      (when (processp arcanechat--media-thumbs) (delete-process arcanechat--media-thumbs))
      (arcanechat-media-mode)
      (setq arcanechat--account account arcanechat--chat chat
            arcanechat--media-shown
            (cons kind (delq nil (mapcar (lambda (id) (arcanechat--lookup msgs id)) first)))
            arcanechat--media-apps (make-hash-table))
      (add-hook 'window-size-change-functions #'arcanechat--media-resized nil t))
    (pop-to-buffer buf)
    (arcanechat--media-draw buf (get-buffer-window buf))
    (when rest
      (arcanechat-call "get_messages" (list account (vconcat rest))
                      (lambda (more)
                        (when (buffer-live-p buf)
                          (with-current-buffer buf
                            (nconc arcanechat--media-shown
                                   (delq nil (mapcar (lambda (id) (arcanechat--lookup more id)) rest))))
                          (arcanechat--media-draw buf (get-buffer-window buf))))))
    buf))

(defun arcanechat--media-resized (window)
  "Draw the media list in WINDOW anew when the window got wider or narrower:
the thumbnails on a line and the cards of the apps fit it."
  (let ((buf (window-buffer window)))
    (unless (or (eql (window-body-width window) (buffer-local-value 'arcanechat--media-width buf))
                (buffer-local-value 'arcanechat--media-redraw buf))
      ;; after redisplay, which runs this: a buffer changed in the middle
      ;; of it can stay on the screen as it was
      (with-current-buffer buf
        (setq arcanechat--media-redraw
              (run-at-time 0 nil (lambda ()
                                   (when (buffer-live-p buf)
                                     (with-current-buffer buf (setq arcanechat--media-redraw nil))
                                     (when (window-live-p window)
                                       (arcanechat--media-draw buf window))))))))))

(defun arcanechat--media-at (pos)
  "The file at POS or the first after it, or nil."
  (or (get-text-property pos 'arcanechat-msg)
      (when-let* ((match (save-excursion (goto-char pos) (text-property-search-forward 'arcanechat-msg))))
        (prop-match-value match))))

(defun arcanechat--media-find (id)
  "Where the file ID starts, or nil."
  (save-excursion
    (goto-char (point-min))
    (when-let* ((match (text-property-search-forward 'arcanechat-msg id t)))
      (prop-match-beginning match))))

(defun arcanechat--media-draw (buf window)
  "Draw the media list BUF for the width of WINDOW.  Each window on it stays
on its files: the one at its top, under its heading if it is the first of
it, and the one point is on."
  (with-current-buffer buf
    (let* ((inhibit-read-only t)
           ;; thousands of images make much garbage at once
           (gc-cons-threshold (max gc-cons-threshold (* 64 1024 1024)))
           (kind (car arcanechat--media-shown))
           (msgs (cdr arcanechat--media-shown))
           (here (get-text-property (point) 'arcanechat-msg))
           (all (get-buffer-window-list buf nil t))
           (windows
            (mapcar (lambda (w)
                      ;; a window just split off has no start of its own yet:
                      ;; the start of the one it came from, on the same point
                      (let ((start (if (> (window-start w) (point-min)) (window-start w)
                                     (apply #'max (point-min)
                                            (mapcar #'window-start
                                                    (seq-filter (lambda (v) (eql (window-point v) (window-point w)))
                                                                all))))))
                        (list w (arcanechat--media-at start) (get-text-property (window-point w) 'arcanechat-msg))))
                    all))
           (width (if window (window-body-width window) 80)))
      (setq arcanechat--media-width width
            arcanechat--media-thumb-at (list nil))
      (erase-buffer)
      ;; under a heading for when they were sent: Today, ..., August, 2026
      (dolist (group (seq-group-by (lambda (msg) (arcanechat--media-period (alist-get 'timestamp msg))) msgs))
        (insert (propertize (concat (car group) "\n") 'face 'arcanechat-media-period))
        (pcase (car kind)
          ((or ?i ?s) (with-selected-window (or window (selected-window)) (arcanechat--insert-thumbnails (cdr group))))
          (?x (dolist (msg (cdr group))
                ;; the time at the right edge, the card cut to fit before it
                (let ((time (arcanechat--time (alist-get 'timestamp msg))))
                  (insert (arcanechat--media-item
                           msg (arcanechat--media-app-card arcanechat--account msg (- width (string-width time) 3))
                           (propertize " " 'display `(space :align-to (- right ,(1+ (string-width time))))))
                          "\n"))))
          (_ (dolist (msg (cdr group))
               (insert (arcanechat--media-item msg (arcanechat--media-file-line msg)) "\n")))))
      (goto-char (point-min))
      ;; on the file it was on, or the first, not its heading
      (when-let* ((match (if here (text-property-search-forward 'arcanechat-msg here t)
                           (text-property-search-forward 'arcanechat-msg))))
        (goto-char (prop-match-beginning match)))
      (dolist (w windows)
        (let ((top (and (cadr w) (arcanechat--media-find (cadr w))))
              (on (and (nth 2 w) (arcanechat--media-find (nth 2 w)))))
          (set-window-start (car w)
                            (if (not top) (point-min)
                              (save-excursion
                                (goto-char top)
                                (forward-line 0)
                                ;; the heading over the first of its files
                                (when (and (not (bobp))
                                           (eq (get-text-property (1- (point)) 'face) 'arcanechat-media-period))
                                  (forward-line -1))
                                (point))))
          (set-window-point (car w) (or on (point)))))
      (arcanechat--media-highlight)
      (arcanechat--make-thumbs buf))))

(defun arcanechat--media-props (msg)
  "Return the text properties that make the commands on files work on MSG."
  `(arcanechat-msg ,(alist-get 'id msg) arcanechat-media-chat ,(alist-get 'chatId msg)
                  arcanechat-file ,(alist-get 'file msg)
                  arcanechat-file-name ,(alist-get 'fileName msg)
                  arcanechat-external ,(arcanechat--external-p msg)
                  arcanechat-app ,(equal (alist-get 'viewType msg) "Webxdc")))

(defun arcanechat--external-p (msg)
  "Whether the file of MSG opens in its application: video and audio do,
which Emacs cannot play."
  (and (member (alist-get 'viewType msg) '("Video" "Audio" "Voice")) t))

(defface arcanechat-media-focus '((t :background "#1e90ff"))
  "The frame around the image or card at point in a media list; its background."
  :group 'arcanechat)

(defface arcanechat-media-current '((t :inherit highlight :extend t))
  "The line of the file at point in a media list."
  :group 'arcanechat)

(defface arcanechat-media-no-region '((t))
  "Nothing: what the region looks like in a media list, which marks the files."
  :group 'arcanechat)

(defface arcanechat-media-selected
  '((((background dark)) :background "#2d5a9a" :extend t) (t :background "#a9c8f0" :extend t))
  "The files in the region of a media list; its background tints images."
  :group 'arcanechat)

(defun arcanechat--media-mark-image (image focus selected)
  "Return IMAGE, an SVG image, tinted if SELECTED and framed if FOCUS."
  (let* ((data (plist-get (cdr image) :data))
         (num (lambda (attr) (and (string-match (concat attr "=\"\\([0-9.]+\\)") data)
                                  (string-to-number (match-string 1 data)))))
         (w (funcall num "width")) (h (funcall num "height"))
         (color (lambda (face fallback) (let ((c (face-background face nil t)))
                                          (if (and c (not (equal c "unspecified-bg"))) c fallback))))
         (marks (concat
                 (when selected
                   (format (concat "<rect x=\"0\" y=\"0\" width=\"%s\" height=\"%s\" fill=\"%s\" opacity=\"0.5\"/>"
                                   "<rect x=\"1\" y=\"1\" width=\"%s\" height=\"%s\" fill=\"none\" stroke=\"%s\" stroke-width=\"2\"/>")
                           w h (funcall color 'arcanechat-media-selected "#a9c8f0")
                           (- w 2) (- h 2) (funcall color 'arcanechat-media-focus "#1e90ff")))
                 ;; a thick frame with a white line inside, seen on dark and light images
                 (when focus
                   (format (concat "<rect x=\"2\" y=\"2\" width=\"%s\" height=\"%s\" fill=\"none\" stroke=\"%s\" stroke-width=\"4\"/>"
                                   "<rect x=\"4.5\" y=\"4.5\" width=\"%s\" height=\"%s\" fill=\"none\" stroke=\"white\" stroke-width=\"1\"/>")
                           (- w 4) (- h 4) (funcall color 'arcanechat-media-focus "#1e90ff") (- w 9) (- h 9))))))
    (if (not (and w h (string-match "</svg>[[:space:]]*\\'" data))) image
      (cons 'image (plist-put (copy-sequence (cdr image)) :data
                              (concat (substring data 0 (match-beginning 0)) marks "</svg>"))))))

(defun arcanechat--media-highlight ()
  "Show which file is at point and which are in the region: thumbnails
framed and tinted, the lines of the others highlighted."
  (remove-overlays (point-min) (point-max) 'arcanechat-media-mark t)
  (let ((here (or (get-text-property (point) 'arcanechat-msg)
                  (and (> (point) (point-min)) (get-text-property (1- (point)) 'arcanechat-msg))))
        (region (and (use-region-p) (cons (region-beginning) (region-end))))
        match)
    (save-excursion
      (goto-char (point-min))
      (while (setq match (text-property-search-forward 'arcanechat-msg nil (lambda (_ v) v)))
        (let* ((beg (prop-match-beginning match)) (end (prop-match-end match))
               (focus (eql (prop-match-value match) here))
               (selected (and region (< beg (cdr region)) (> end (car region))))
               ;; only thumbnails are framed; a card is a line, as a file is
               (image (and (memq (car (car arcanechat--media-shown)) '(?i ?s)) (get-text-property beg 'display))))
          (when (or focus selected)
            ;; a line to its end, across the window
            (let ((ov (make-overlay beg (if (and (not (eq (car-safe image) 'image)) (eql (char-after end) ?\n))
                                            (1+ end) end))))
              (overlay-put ov 'arcanechat-media-mark t)
              (overlay-put ov 'priority 100)
              (if (eq (car-safe image) 'image)
                  (overlay-put ov 'display (arcanechat--media-mark-image image focus selected))
                (overlay-put ov 'face (if selected 'arcanechat-media-selected 'arcanechat-media-current))))))))))

(defun arcanechat-media-delete (everyone)
  "Delete the message of the file at point, or of those in the region.
With prefix argument EVERYONE, delete them for all members."
  (interactive "P")
  (when-let* ((ids (arcanechat--delete-messages everyone)))
    (setcdr arcanechat--media-shown
            (seq-remove (lambda (msg) (memql (alist-get 'id msg) ids)) (cdr arcanechat--media-shown)))
    (arcanechat--media-draw (current-buffer) (get-buffer-window (current-buffer)))))

(defface arcanechat-media-period '((t :inherit header-line :weight bold :extend t))
  "The headings of the media lists, like Today or August, 2026, across the line."
  :group 'arcanechat)

(defun arcanechat--media-period (timestamp &optional now)
  "Return the heading for media sent at TIMESTAMP, as of NOW or the current time:
Today, Yesterday, Last week, This month, Last month, then the month, like
August, 2026."
  (let* ((now (or now (current-time)))
         (days (- (time-to-days now) (time-to-days timestamp)))
         (months (lambda (time) (let ((d (decode-time time))) (+ (* 12 (decoded-time-year d))
                                                                  (decoded-time-month d)))))
         (back (- (funcall months now) (funcall months timestamp))))
    (cond ((<= days 0) "Today")
          ((= days 1) "Yesterday")
          ((<= days 7) "Last week")
          ((= back 0) "This month")
          ((= back 1) "Last month")
          (t (let ((system-time-locale "C")) (format-time-string "%B, %Y" timestamp))))))

(defun arcanechat--media-item (msg text &optional space)
  "Return the line of MSG in a media list: TEXT, then the time it was sent.
SPACE goes between them, two spaces if nil."
  (let ((line (concat text (or space "  ") (propertize (arcanechat--time (alist-get 'timestamp msg)) 'face 'arcanechat-time))))
    (add-text-properties 0 (length line) (arcanechat--media-props msg) line)
    line))

(defun arcanechat--media-file-line (msg)
  ;; cut and padded to the same width, for the sizes and dates to line up
  (format "%s %6s" (truncate-string-to-width (or (alist-get 'fileName msg) "file") 40 nil ?\s "…")
          (file-size-human-readable (or (alist-get 'fileBytes msg) 0))))

(defun arcanechat--media-app-card (account msg columns)
  "Return the card of the app MSG of ACCOUNT, as the chat shows it, its name
and summary cut to fit COLUMNS."
  (let ((id (alist-get 'id msg)))
    (apply #'arcanechat--app-card
           (append (or (gethash id arcanechat--media-apps)
                       (puthash id (arcanechat--app-info account id (alist-get 'fileName msg)) arcanechat--media-apps))
                   (list columns)))))

(defcustom arcanechat-thumbnails t
  "Whether the thumbnails of the media lists are made once and kept.
They are small square files in the directory thumbnails next to the
profiles, made by the Python of `arcanechat-python', which reads a
photo at a fraction of its size.  Without them, or without that Python,
every thumbnail on the screen is drawn from the whole photo."
  :type 'boolean
  :group 'arcanechat)

(defun arcanechat--thumb-file (file)
  "Where the thumbnail of the image FILE is kept, or nil without them."
  (when (and arcanechat-thumbnails arcanechat-config-dir)
    (expand-file-name (format "%s-%d" (md5 file) arcanechat-thumbnail-size)
                      (expand-file-name "thumbnails" arcanechat-config-dir))))

(defun arcanechat--thumb-image (file &optional side)
  "Return a square thumbnail drawing the image FILE, or a gray square for nil,
SIDE pixels wide, `arcanechat-thumbnail-size' if nil.
The SVG is written out as text, which makes thousands of them quickly."
  (let ((side (or side arcanechat-thumbnail-size)))
    (if (not file)
        (create-image (format "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"%d\" height=\"%d\"><rect x=\"0\" y=\"0\" width=\"%d\" height=\"%d\" fill=\"#808080\" fill-opacity=\"0.3\"/></svg>"
                              side side side side)
                      'svg t :ascent 'center :scale 1)
      ;; the middle of the image, cut to a square; the image is referred
      ;; to, not copied into the SVG, which stays small however big it is
      (create-image (format "<svg xmlns=\"http://www.w3.org/2000/svg\" xmlns:xlink=\"http://www.w3.org/1999/xlink\" width=\"%d\" height=\"%d\"><image xlink:href=\"%s\" x=\"0\" y=\"0\" width=\"%d\" height=\"%d\" preserveAspectRatio=\"xMidYMid slice\"/></svg>"
                            side side (url-hexify-string (file-name-nondirectory file)) side side)
                    'svg t :ascent 'center :scale 1 :base-uri file))))

(defvar-local arcanechat--media-images nil
  "The thumbnail images of this media list, by file, kept for its redraws.")

(defun arcanechat--thumb-cached (file)
  "The thumbnail image of FILE, nil for a gray square, made once for this list;
drawn again, the same image is in Emacs's image cache already.  Each call
returns a copy of its own: two characters side by side with the same
object as their display show as one image."
  (unless arcanechat--media-images (setq arcanechat--media-images (make-hash-table :test #'equal)))
  (copy-sequence (or (gethash file arcanechat--media-images)
                     (puthash file (arcanechat--thumb-image file) arcanechat--media-images))))

(defun arcanechat--insert-thumbnails (msgs)
  "Insert the images MSGS as square thumbnails, as many on a line as fit.
A thumbnail not made yet is a gray square until it is."
  (let* ((side arcanechat-thumbnail-size)
         (images (arcanechat--images-p t))
         (per-line (max 1 (/ (window-body-width nil t) side)))
         (n 0))
    (if (not images)
        (dolist (msg msgs) (insert (arcanechat--media-item msg (arcanechat--media-file-line msg)) "\n"))
      (require 'svg)
      (dolist (msg msgs)
        (let* ((file (alist-get 'file msg))
               (thumb (arcanechat--thumb-file file))
               (ready (and thumb (file-exists-p thumb))))
          (when (and thumb (not ready))
            (push (point) (alist-get file (car arcanechat--media-thumb-at) nil nil #'equal)))
          (insert (apply #'propertize "#"
                         'display (arcanechat--thumb-cached (cond (ready thumb) (thumb nil) (t file)))
                         'help-echo (format "%s, %s" (or (alist-get 'fileName msg) "image")
                                            (arcanechat--time (alist-get 'timestamp msg)))
                         (arcanechat--media-props msg))
                  ;; side by side, with no space between them
                  (if (zerop (% (cl-incf n) per-line)) "\n" ""))))
      (unless (bolp) (insert "\n")))))

(defun arcanechat--make-thumbs (buf)
  "Have the thumbnails BUF waits for made, newest first, each shown when done.
Without a Python for them, the images themselves are drawn instead."
  (with-current-buffer buf
    (unless (and (processp arcanechat--media-thumbs) (process-live-p arcanechat--media-thumbs))
      (setq arcanechat--media-thumbs nil
            ;; what a helper gone was asked for, the next one is
            arcanechat--media-thumbs-sent (make-hash-table :test #'equal)))
    ;; those asked for already, before the list was drawn anew, come anyway
    (let ((wanted (seq-remove (lambda (w) (gethash (car w) arcanechat--media-thumbs-sent))
                              (reverse (car arcanechat--media-thumb-at)))))
      (when (and wanted (not arcanechat--media-thumbs))
        (if (not (setq arcanechat--media-thumbs
                       (arcanechat--thumbs-process arcanechat-thumbnail-size
                                                   (lambda (file thumb) (arcanechat--thumb-done buf file thumb)))))
            (dolist (w wanted) (arcanechat--thumb-done buf (car w) nil))
          (add-hook 'kill-buffer-hook (lambda () (when (processp arcanechat--media-thumbs)
                                                   (delete-process arcanechat--media-thumbs)))
                    nil t)))
      (when arcanechat--media-thumbs
        (dolist (w wanted)
          (puthash (car w) t arcanechat--media-thumbs-sent)
          (arcanechat--thumbs-make arcanechat--media-thumbs (car w) (arcanechat--thumb-file (car w))))))))

(defun arcanechat--thumb-done (buf file thumb)
  "Show THUMB, the thumbnail made of FILE, in the media list BUF; nil THUMB
means none could be made, and FILE itself is drawn."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (let ((inhibit-read-only t) marked)
        (remhash file arcanechat--media-thumbs-sent)
        (dolist (pos (alist-get file (car arcanechat--media-thumb-at) nil nil #'equal))
          (when (equal (get-text-property pos 'arcanechat-file) file)
            (put-text-property pos (1+ pos) 'display (arcanechat--thumb-cached (or thumb file)))
            (when (seq-some (lambda (o) (overlay-get o 'arcanechat-media-mark)) (overlays-at pos))
              (setq marked t))))
        (setf (alist-get file (car arcanechat--media-thumb-at) nil t #'equal) nil)
        (when marked (arcanechat--media-highlight))))))

(defun arcanechat-media-open ()
  "Open the file at point, a video or audio in its application, or run the app."
  (interactive)
  (cond ((get-text-property (point) 'arcanechat-app) (arcanechat-open-app))
        ((get-text-property (point) 'arcanechat-external) (arcanechat-open-attachment-externally))
        ((get-text-property (point) 'arcanechat-file)
         (funcall arcanechat-open-file-function (get-text-property (point) 'arcanechat-file)))
        (t (user-error "Nothing here"))))

(defun arcanechat-media-copy-image ()
  "Copy the image at point to the clipboard, as \\[arcanechat-copy-image] in a chat."
  (interactive)
  (let ((file (get-text-property (point) 'arcanechat-file)))
    (unless (and file (arcanechat--image-file-p file)) (user-error "No image here"))
    (arcanechat--copy-image file)))

(defun arcanechat-media-goto-message ()
  "Go to the message of the file at point in its chat."
  (interactive)
  (let ((id (or (get-text-property (point) 'arcanechat-msg) (user-error "Nothing here")))
        (account arcanechat--account)
        ;; from the media of all chats, the chat of the message
        (chat (or (get-text-property (point) 'arcanechat-media-chat) arcanechat--chat)))
    (with-current-buffer (arcanechat-open-chat account chat)
      (arcanechat--goto-message id))))

(defun arcanechat-media-next ()
  "Go to the next file."
  (interactive)
  (let* ((here (get-text-property (point) 'arcanechat-msg))
         (match (text-property-search-forward 'arcanechat-msg nil (lambda (_ v) (and v (not (eql v here)))))))
    (when match (goto-char (prop-match-beginning match)))))

(defun arcanechat-media-previous ()
  "Go to the previous file."
  (interactive)
  (let ((match (text-property-search-backward 'arcanechat-msg)))
    (when match (goto-char (prop-match-beginning match)))))

(provide 'arcanechat-media)
;;; arcanechat-media.el ends here
