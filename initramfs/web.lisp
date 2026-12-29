;;;; web.lisp — the web pane: a Chrome tab as a subject in the shell.
;;;;
;;;; doc/web-browser.org is the design; this is the code. In one
;;;; paragraph: a headless Google Chrome renders the page; Page.startScreencast makes
;;;; it send us a JPEG every time the page's pixels change; we decode the JPEG
;;;; (lol.image, through stb_image) and blit it into the pane like any other picture.
;;;; Going the other way, our keys and clicks become Input.dispatchKeyEvent /
;;;; Input.dispatchMouseEvent commands. The wire is web-cdp.lisp. Chrome never
;;;; touches /dev/fb0 or our input devices; the Lisp is still the only process that
;;;; draws, and Chrome is one more thing it draws (file:../doc/processes.org::#invariant-exactly-process-writes).
;;;;
;;;; THE SHAPE, top to bottom:
;;;;
;;;;   SUBJ-WEB          a subject, like a folder or a definition. PRESENT gives a view
;;;;                     of kind :WEB whose DATA is the WEB-TAB, so the shell's tab
;;;;                     strip, trails, breadcrumbs, menus and halo all apply to it.
;;;;   WEB-TAB           one Chrome tab (a CDP "target" we are attached to): its URL,
;;;;                     title, loading state, and the last frame, decoded.
;;;;   *WEB-CHROME*      the one Chrome process, started on first use.
;;;;   WEB-SERVICE       run by the browser's event loop every turn (WEB-LOOP-SERVICE,
;;;;                     registered as the :web entry of fb-browser.lisp's services, so
;;;;                     Chrome's pipe wakes the poll): read what Chrome sent, keep the
;;;;                     visible tab screencasting at the pane's size, decode its newest
;;;;                     frame, close tabs whose trail was closed. A new frame alone is
;;;;                     painted into its pane's canvas, wherever that pane is.
;;;;   DRAW-WEB-BODY     the toolbar (back, forward, reload/stop, address) + the frame.
;;;;   WEB-KEY, WEB-CLICK, WEB-DRAG, WEB-RELEASE, WEB-HOVER, WEB-WHEEL
;;;;                     input, translated into CDP.
;;;;
;;;; TABS ARE TRAILS. Each web tab is a trail of its own, so it sits in the one tab
;;;; strip with the Workspace and the file manager, SuperL-1…9 / SuperL-Tab reach it,
;;;; and SuperL-w closes it. Closing needs no hook in the shell: WEB-SERVICE notices a
;;;; tab no trail holds any more and closes its Chrome target (WEB-COLLECT-TABS). A
;;;; link that opens a new window (target=_blank, window.open, Ctrl-click) becomes a
;;;; new trail the same way, from Chrome's Target.targetCreated event.
;;;;
;;;; NOTHING BLOCKS. Starting Chrome takes a second on the laptop and many under QEMU,
;;;; so every conversation with it is a chain of CALLBACKS run from WEB-SERVICE as the
;;;; replies arrive; the browser keeps drawing (a "starting Chrome…" line) meanwhile.
;;;; Only the test and REPL helper WEB-JS waits for an answer.
;;;;
;;;; WHAT ELSE IS HERE, each a section below with its doc section beside it: the
;;;; history and the address prompt's candidates (paths and pages, with previews);
;;;; page zoom (an upscaled frame, then a sharp screenshot); reaping Chrome's
;;;; orphans; the loading strip; the PICKERS (<select>, colour, date: headless Chrome
;;;; draws those popups outside the screencast, so a page script hands them to our
;;;; chooser); the pointer's shape from the page's CSS cursor; UPLOADS
;;;; (<input type=file> through a minibuffer file dialog); the INSPECTOR (F12:
;;;; Chrome's own DevTools as one more tab, beside the page in the same pane); and
;;;; CALLS (camera and microphone asked for in the minibuffer, a shared screen
;;;; painted from the frame taps). WEB-SHUTDOWN lets Chrome flush its profile
;;;; before power-off.
;;;;
;;;; All original code, under this project's MIT licence.

(in-package :cl-user)

;;; ---- settings ---------------------------------------------------------------

(defvar *web-chrome-binary* "/usr/bin/google-chrome"
  "Chrome, as a path INSIDE the container it runs in (the host's Debian), or on the
   host itself when the environment runs there. /usr/bin/google-chrome is Debian's
   alternatives link to /opt/google/chrome/google-chrome, a shell script that execs
   the real binary next to it.")

(defvar *web-profile* nil
  "Chrome's profile directory (--user-data-dir): cookies, logins, history, cache. NIL
   means ~/.lol/web/chrome/ — OUR profile, not the one the host's own Chrome uses.
   Point it at ~/.config/google-chrome to reuse your desktop logins, but only while
   the desktop Chrome is NOT running (a profile is locked by the process using it),
   and see file:../doc/web-browser.org::#profile-ours-default-yours on why its saved cookies may not decrypt here.")

(defvar *web-search* "https://www.google.com/search?q=~a"
  "What a non-URL typed in the address bar becomes: FORMAT with the query, percent-
   encoded, as its one argument.")

(defvar *web-guide-index*
  ;; Frozen at BUILD time, the way sbcl-source.lisp finds ./sbcl: this file is being
  ;; loaded from <repo>/initramfs/web.lisp, so the guide is <repo>/doc/guide/. On the
  ;; laptop the repo is under the mounted /home, at the same path — and Chrome's
  ;; container sees the same /home, so a file:// URL works there too.
  (ignore-errors
    (namestring (merge-pathnames "../doc/guide/index.html"
                                 (make-pathname :name nil :type nil
                                                :defaults *load-truename*)))))

(defvar *web-home* nil
  "What a new tab shows when it is opened without a URL (the address prompt opens on
   top of it). NIL means the project's own guide (doc/guide/index.html) when this
   boot can see it, else about:blank — see WEB-HOME-URL. Set a URL string to override.")

(defun web-home-url ()
  "The home page: *WEB-HOME* if set, else the guide when its file exists (a diskless
   boot has no /home, so no repo), else about:blank."
  (or *web-home*
      (let ((g *web-guide-index*))
        (and g (probe-file g)
             (concatenate 'string "file://" (namestring (truename g)))))
      "about:blank"))

(defvar *web-sandbox* :auto
  "Chrome's own sandbox (renderers in namespaces, filtered by seccomp). T keeps it,
   NIL passes --no-sandbox, :AUTO keeps it on the host and inside a container that can
   provide it, and drops it where it cannot be had (file:../doc/web-browser.org::#chrome-s-sandbox-works).")

(defvar *web-extra-args* '()
  "More Chrome switches, appended last (e.g. \"--force-dark-mode\").")

(defvar *web-audio-device* :auto
  "The ALSA device Chrome plays and records with (file:../doc/web-browser.org::#video-calls-google-meet). ALSA's
   \"default\" is the host's PipeWire, which does not run in the image: Chrome then
   fails to open any sound (\"Host is down\"). :AUTO is the card itself, plughw:0,0 as
   the recorder uses it, unless a sound server IS running (a host test on Debian's
   desktop, where PipeWire holds the card); a string names a device; NIL leaves Chrome
   to its own choice.")

(defun web-audio-device ()
  (if (eq *web-audio-device* :auto)
      (let ((run (or (sb-ext:posix-getenv "XDG_RUNTIME_DIR")
                     (format nil "/run/user/~d" (sb-unix:unix-getuid)))))
        (unless (or (probe-file (format nil "~a/pipewire-0" run))
                    (probe-file (format nil "~a/pulse/native" run)))
          "plughw:0,0"))
      *web-audio-device*))

(defvar *web-zoom* 1
  "Device pixels per CSS pixel — the page zoom. C-+ / C-- / C-0 change it; it is a
   real deviceScaleFactor, so text is re-laid-out and re-rasterised larger, not a
   blurry enlargement of the frame.")

(defvar *web-quality* 80 "JPEG quality Chrome encodes screencast frames at (0-100).")

(defvar *web-devtools-dock* :right
  "Where DevTools sits in a web pane (F12, file:../doc/web-browser.org::#inspector-devtools): :RIGHT of
   the page or at its :BOTTOM. C-S-d switches.")

(defvar *web-devtools-share* 1/2
  "The part of a web pane's page area DevTools takes, across (:RIGHT) or down (:BOTTOM).
   Dragging the bar between the two sets it.")

(defvar *web-launcher* nil
  "A function of ARGV returning the argv that actually starts it — how Chrome gets
   into a container in the guest. NIL picks one (WEB-LAUNCH-PREFIX).")

;;; ---- the subject, and one tab ------------------------------------------------

(defstruct (web-tab (:constructor %make-web-tab))
  (url "")                ; what the address bar shows
  (title nil)             ; the page's <title>, once Chrome says
  target session          ; Chrome's targetId, and our session on it (NIL until attached)
  (state :new)            ; :new :creating :live :dead (closed or Chrome gone) :crashed
  loading                 ; T between frameStartedLoading and frameStoppedLoading
  frame-w frame-h frame-px ; the newest decoded frame: size + #x00RRGGBB pixels
  pending                 ; the newest UNDECODED frame's base64 string, or NIL
  pending-sharp           ; ... T when it is a screenshot: already device-sized (file:../doc/web-browser.org::#page-zoom-fills-pane)
  meta                    ; that frame's metadata (scroll offset, scale, device size)
  (want-w 0) (want-h 0)   ; the page rect the last draw gave this tab, in device px
  (sent-w 0) (sent-h 0) (sent-zoom 1) ; ... and what Chrome was last told
  screencasting           ; is Chrome streaming frames of this tab to us?
  (history nil)           ; (entries . current-index), refreshed after navigation
  status                  ; a line for the pane's foot: a download, an error
  open-url                ; a URL waiting to be loaded once the tab is attached
  (frames 0)              ; frames received, for the doc's measurements
  (cast-at 0)             ; internal-real-time the screencast was (re)started
  input-at                ; when the last input was sent, until a frame answers it
  (latencies '())         ; ms from an input to the frame after it, newest first (≤ 32)
  capturing               ; a Page.captureScreenshot is in flight (WEB-NUDGE, WEB-SHARPEN)
  soft                    ; T when the frame on show was UPSCALED (page zoom): sharpen it
  (frame-at 0)            ; internal-real-time the last screencast frame was decoded
  (last-frame-ms nil)     ; ms the last JPEG took to decode + convert
  ;; where the pane showing it last drew it, in that pane's coordinates (its
  ;; surface's: the screen's, or a window's) — what clicks and frames are placed by
  page-rect               ; (x y w h) of the page image
  progress-rect           ; (x y w h) of the loading strip between toolbar and page
  (progress-at 0)         ; internal-real-time the strip was last painted on its own
  (progress-ms 0)         ; ... and the clock in ms it was drawn for: the bar's place
  (bar-rects '())         ; ((:back x0 x1) (:forward …) (:reload …) (:address …))
  bar-y                   ; (y0 . y1) of the toolbar
  ;; the inspector (file:../doc/web-browser.org::#inspector-devtools): DevTools is a WEB-TAB too — its
  ;; own Chrome target, streamed and driven like a page — that hangs off the tab it
  ;; inspects and is drawn beside it in the same pane. It is never in *WEB-TABS*.
  devtools                ; the DevTools tab inspecting this page, or NIL
  inspects                ; on a DevTools tab: the page tab it inspects
  devtools-focus          ; T when keys go to DevTools rather than to the page
  area-rect               ; (x y w h) of the whole page area, before DevTools split it
  split-rect              ; (x y w h) of the bar between the page and DevTools
  (healed-at 0)           ; internal-real-time its stream was last re-sized (WEB-HEAL-STREAM)
  heal-due                ; ... and T when its last frame said it should be again
  (got-at 0)              ; internal-real-time the last screencast frame ARRIVED
  window                  ; on a DevTools tab: its own window's id, once it has one
  (window-asked-at 0))    ; ... and when we last asked Chrome for it

;;; A tab printed whole is a trap: FRAME-PX is the page's pixels (a million words),
;;; and a page with DevTools open points at it (DEVTOOLS) while it points back
;;; (INSPECTS), so the default printer never finishes — at the net REPL it would hold
;;; the environment's thread while it ran out of memory. So a tab prints as its
;;; state, its address and its role.
(defmethod print-object ((tab web-tab) stream)
  (print-unreadable-object (tab stream :type t :identity t)
    (format stream "~(~a~)~:[~; devtools~] ~s"
            (web-tab-state tab) (web-tab-inspects tab) (web-tab-url tab))))

(defstruct (subj-web (:constructor subj-web (tab))) tab)

(defvar *web-tabs* '() "Every WEB-TAB we hold, live or not.")
(defvar *web-chrome* nil "The Chrome process (a CHROME), or NIL before first use.")
(defvar *web-chrome-state* :off
  ":off — never started (or stopped); :starting — launched, no answer yet; :ready;
   :failed — it did not start (*WEB-ERROR* says why).")
(defvar *web-error* nil "Why Chrome is :failed or a tab could not be opened, for the pane.")
(defvar *web-ua* nil "Chrome's user agent with \"HeadlessChrome\" made plain \"Chrome\".")
(defvar *web-chrome-version* nil
  "Chrome's full version, \"148.0.7778.215\", from Browser.getVersion's product.")

(defvar *web-changed* nil "Something the pane SHOWS changed (a title, a load state): redraw.")
(defvar *web-adopt* '() "targetIds of pages Chrome opened on its own, to attach to.")
(defvar *web-focus-next* t "Should the next adopted page take focus? (NIL after a Ctrl-click.)")
(defvar *web-creating* 0 "How many Target.createTarget calls of OURS are in flight.")
(defvar *web-downloads* '() "(guid . plist) for every download this session.")

(defun web-tab-of (pane)
  "PANE's WEB-TAB when it is a web pane, else NIL."
  (and pane (eq (view-kind (pane-view pane)) :web) (view-data (pane-view pane))))

(defun web-pane-p (pane) (and (web-tab-of pane) t))

(defun web-visible-tab ()
  "The tab on screen: the current pane's, when the current pane is a web pane."
  (ignore-errors (web-tab-of (current-pane))))

(defun web-tab-label (tab)
  "The tab's page title, else its URL, else \"web\": a page Chrome opens on its own
   (a sign-in popup) can have neither yet, and a tab is never labelled \"\"."
  (let ((title (web-tab-title tab)) (url (web-tab-url tab)))
    (cond ((and title (plusp (length title))) title)
          ((and url (plusp (length url))) url)
          (t "web"))))

(defmethod present ((s subj-web))
  (let ((tab (subj-web-tab s)))
    (make-view :title (web-tab-label tab) :kind :web :data tab :subject s)))

(defun web-retitle (tab)
  "Chrome told us TAB's title or URL changed: every view showing it says so. Views
   are built once per pane, so the title is pushed into them rather than re-presented."
  (dolist (trail *trails*)
    (dolist (p trail)
      (when (eq (web-tab-of p) tab)
        (setf (view-title (pane-view p)) (web-tab-label tab)))))
  (setf *web-changed* t))

;;; ---- URLs -------------------------------------------------------------------

(defun url-encode (string)
  "STRING percent-encoded as a query component: unreserved characters as they are,
   every other UTF-8 octet as %XX."
  (with-output-to-string (o)
    (loop for b across (sb-ext:string-to-octets string :external-format :utf-8)
          do (if (or (<= 48 b 57) (<= 65 b 90) (<= 97 b 122) (member b '(45 46 95 126)))
                 (write-char (code-char b) o)
                 (format o "%~2,'0X" b)))))

(defun web-url-for (text)
  "What the address bar does with TEXT: a URL as it is; something shaped like a host
   (\"github.com/x\", \"localhost:3000\", \"10.0.2.2:8000/a\") gets a scheme — http for
   localhost and bare IPv4 addresses, where development servers live, https for
   everything else; any other text is a search."
  (let ((s (string-trim " " text)))
    (cond
      ((zerop (length s)) (web-home-url))
      ((search "://" s) s)
      ;; a path — / ~/ ./ ../ — is a file on the disk (it used to become a search)
      ((path-query-p s) (web-file-url (web-expand-path s)))
      ((some (lambda (p) (and (>= (length s) (length p)) (string-equal p s :end2 (length p))))
             '("about:" "data:" "file:" "chrome:" "view-source:" "javascript:"))
       s)
      ((and (not (find #\Space s))
            (let* ((host-end (or (position-if (lambda (c) (find c "/?#")) s) (length s)))
                   (host (subseq s 0 host-end))
                   (bare (subseq host 0 (or (position #\: host) (length host)))))
              (or (find #\. bare) (string-equal bare "localhost"))))
       (let* ((host (subseq s 0 (or (position-if (lambda (c) (find c ":/?#")) s) (length s)))))
         (format nil "~a://~a"
                 (if (or (string-equal host "localhost")
                         (every (lambda (c) (or (digit-char-p c) (char= c #\.))) host))
                     "http" "https")
                 s)))
      (t (format nil *web-search* (url-encode s))))))

(defun web-expand-path (text)
  "A typed path as an absolute one: ~ is the home folder, ./ and ../ are taken from
   it too (the address bar has no folder of its own), and a trailing slash is kept —
   it is how a folder was typed."
  (let* ((home (home-directory))
         (abs (cond ((char= (char text 0) #\/) text)
                    ((char= (char text 0) #\~) (concatenate 'string home (subseq text 1)))
                    (t (path-join home text))))
         (norm (normalize-path abs)))
    (if (and (> (length text) 1) (char= (char text (1- (length text))) #\/)
             (string/= norm "/"))
        (concatenate 'string norm "/")
        norm)))

(defun web-file-url (path)
  "The file:// URL for the absolute PATH: every octet but the unreserved characters
   and the slashes percent-encoded, so a space or a # in a file name stays part of it."
  (with-output-to-string (o)
    (write-string "file://" o)
    (loop for b across (sb-ext:string-to-octets path :external-format :utf-8)
          do (if (or (<= 48 b 57) (<= 65 b 90) (<= 97 b 122) (member b '(45 46 95 126 47)))
                 (write-char (code-char b) o)
                 (format o "%~2,'0X" b)))))

;;; ---- the history: every page you went to ------------------------------------------
;;; Chrome keeps a history of its own, in an SQLite file in the profile, which we would
;;; need an SQLite reader to use. Ours is the simplest thing that answers "where did I
;;; go?": one plist per URL — (:url :title :visits :last) — newest visit first, in
;;; ~/.lol/web/history.lisp as one READable list (0600: what you read is private). It
;;; is written at most every +WEB-HISTORY-SAVE-EVERY+ seconds and when Chrome is shut
;;; down, not on every visit: the write is fsync'd, on the environment's thread. A crash
;;; can lose the last few seconds of it; nothing else. A diskless boot keeps it in
;;; memory only.

(defparameter +web-history-max+ 2000 "Pages kept; the least recent go first.")
(defparameter +web-history-save-every+ 10 "Seconds between two writes of the file.")

(defvar *web-history* :unread
  "The history, newest first, or :UNREAD until it is first needed (WEB-HISTORY).")
(defvar *web-history-dirty* nil "Changed since it was last written?")
(defvar *web-history-saved-at* 0 "GET-UNIVERSAL-TIME of the last write.")

(defun web-history-path () (lol-path "web/history.lisp"))

(defun web-history ()
  "The history, read from the disk the first time. Never signals: an unreadable file
   is an empty history (and is left alone — it is written over only after a visit)."
  (when (eq *web-history* :unread)
    (setf *web-history*
          (let ((path (web-history-path)))
            (or (and path (path-exists-p path)
                     (ignore-errors
                       (with-open-file (s (native-path path) :external-format :utf-8)
                         (let* ((*read-eval* nil) (form (read s nil nil)))
                           (and (listp form)
                                (remove-if-not (lambda (e) (and (listp e) (stringp (getf e :url))))
                                               form))))))
                '()))))
  *web-history*)

(defun web-history-save (&key force)
  "Write the history when it changed — at once with FORCE, else only when the last
   write is +WEB-HISTORY-SAVE-EVERY+ seconds old. Never signals."
  (let ((path (web-history-path)) (now (get-universal-time)))
    (when (and path *web-history-dirty* (listp *web-history*)
               (or force (>= (- now *web-history-saved-at*) +web-history-save-every+)))
      (ignore-errors
        (let ((dir (path-parent path)))
          (loop for d in (list (path-parent dir) dir)
                unless (path-exists-p d) do (make-directory d)))
        (write-file-atomically
         path (sb-ext:string-to-octets
               (with-standard-io-syntax
                 (let ((*print-readably* nil))
                   (format nil ";; LoL web history — newest first; safe to edit or delete.~%~s~%"
                           *web-history*)))
               :external-format :utf-8))
        (set-mode path #o600)
        (setf *web-history-dirty* nil *web-history-saved-at* now)))))

(defun web-history-keeps-p (url)
  "Is URL worth remembering? Pages, yes; Chrome's own and the blank page, data: and
   javascript: URLs, and the home page (the guide, always one key away), no."
  (and (stringp url) (plusp (length url))
       (not (some (lambda (p) (and (>= (length url) (length p)) (string-equal p url :end2 (length p))))
                  '("about:" "data:" "chrome:" "chrome-error:" "devtools:" "javascript:" "view-source:")))
       (not (equal url (web-home-url)))))

(defun web-history-note (url &key title)
  "Chrome went to URL: count a visit and move it to the front. With TITLE, only name
   the entry (the title arrives after the visit, once the page says it)."
  (when (web-history-keeps-p url)
    (let* ((h (web-history))
           (e (find url h :key (lambda (e) (getf e :url)) :test #'string=)))
      (cond (title
             (when (and e (string/= title (or (getf e :title) "")))
               (setf (getf e :title) title *web-history-dirty* t)))
            (t
             (let ((e (or e (list :url url :title nil :visits 0 :last 0))))
               (incf (getf e :visits))
               (setf (getf e :last) (get-universal-time))
               (setf *web-history* (cons e (remove e h :test #'eq))
                     *web-history-dirty* t)
               (when (> (length *web-history*) +web-history-max+)
                 (setf *web-history* (subseq *web-history* 0 +web-history-max+)))))))
    (web-history-save)))

(defun web-history-forget (url)
  "Remove URL from the history (Shift-Delete on its row), and write that at once —
   a page you asked to forget should not wait on the disk."
  (when (listp (web-history))
    (setf *web-history* (remove url *web-history* :key (lambda (e) (getf e :url)) :test #'string=)
          *web-history-dirty* t)
    (web-history-save :force t)))

(defun web-url-sans-scheme (url)
  "\"https://www.example.org/a\" -> \"example.org/a\": what a person types of it."
  (let* ((s (let ((p (search "://" url))) (if p (subseq url (+ p 3)) url))))
    (if (and (> (length s) 4) (string-equal "www." s :end2 4)) (subseq s 4) s)))

(defun web-history-matches (query &key (limit 50))
  "The history entries QUERY finds, best first. Every space-separated word of it must
   occur in the URL or the title, ignoring case. Best is a blend of how recent and how
   often (Firefox calls it frecency): each visit counts as a day more recent, up to a
   month's worth, and a page whose address STARTS with what you typed (\"git\" for
   github.com) comes first — that is the page you are most likely typing."
  (let* ((words (loop with s = (string-trim " " query) and start = 0
                      for sp = (position #\Space s :start start)
                      for w = (subseq s start sp)
                      when (plusp (length w)) collect w
                      while sp do (setf start (1+ sp))))
         (first-word (first words))
         (scored '()))
    (dolist (e (web-history))
      (let ((url (getf e :url)) (title (or (getf e :title) "")))
        (when (every (lambda (w) (or (search w url :test #'char-equal) (search w title :test #'char-equal)))
                     words)
          (let ((bare (web-url-sans-scheme url)))
            (push (cons (+ (getf e :last 0)
                           (* 86400 (min 30 (getf e :visits 1)))
                           (if (and first-word (>= (length bare) (length first-word))
                                    (string-equal first-word bare :end2 (length first-word)))
                               (* 86400 365) 0))
                        e)
                  scored)))))
    (let ((sorted (mapcar #'cdr (stable-sort (nreverse scored) #'> :key #'car))))
      (if (> (length sorted) limit) (subseq sorted 0 limit) sorted))))

;;; ---- the address prompt's candidates ----------------------------------------------
;;; What MINIBUFFER-READ's candidate panel (poc/shell.lisp) shows under C-l, decided by
;;; the first characters typed: a path (/ ~/ ./ ../ file://) lists the folder it is in,
;;; like a small file manager — folders first, then files with their size and date;
;;; anything else lists the history. Tab on a folder's row goes into it, Enter opens
;;; the row (a folder opens as Chrome's listing of it).

;;; One subtlety: the panel lists files as WE see them, but Chrome opens them inside its
;;; container (doc/containers.org), whose root is the host's Debian. The two views
;;; agree only where lol-ct.c binds our folders in — /home, /tmp, /dev, /sys. In the
;;; guest every other absolute path is listed from /mnt/host, the host's root as we
;;; mount it, so /usr/share/doc/ shows what Chrome will open there and not the
;;; initramfs's own few files. (The container's overlays can add to what /mnt/host
;;; shows; for a listing, that is close enough.)

(defun web-chrome-root ()
  "Where Chrome's / is in our file system when they differ: /mnt/host in the guest,
   NIL on the host (there Chrome runs in the same root as we do)."
  (and (web-in-guest-p) (path-exists-p "/mnt/host/usr") "/mnt/host"))

(defun web-shared-path-p (abs)
  "Is the absolute path ABS one Chrome's container sees exactly as we do?"
  (some (lambda (d) (or (string= abs d)
                        (and (> (length abs) (length d)) (string= d abs :end2 (length d))
                             (char= (char abs (length d)) #\/))))
        '("/home" "/tmp" "/dev" "/sys")))

(defun web-path-candidates (text)
  "The folder entries a path TEXT could complete to, as candidate plists; and the
   panel's title, which says which folder they are in. An absolute path outside the
   shared folders is listed from Chrome's root (WEB-CHROME-ROOT, above)."
  (let* ((root (and (char= (char text 0) #\/) (not (web-shared-path-p (web-expand-path text)))
                    (web-chrome-root)))
         (query (if root (concatenate 'string root text) text))
         (unroot (lambda (s) (if (and root (>= (length s) (length root)) (string= root s :end2 (length root)))
                                 (subseq s (length root)) s))))
    (multiple-value-bind (dir partial prefix) (parse-path-query query :home (home-directory))
      (let ((rows (path-completions query :home (home-directory) :limit 300)))
        (values
       (mapcar (lambda (r)
                 (destructuring-bind (name dir-p full label) r
                   (setf label (funcall unroot label))
                   (let ((e (and (not dir-p) (ignore-errors (file-entry full)))))
                     (list :label (if dir-p (concatenate 'string name "/") name)
                           :detail (cond (dir-p "folder")
                                         (e (format nil "~a  ~a"
                                                    (human-size (if (eq (fentry-type e) :symlink)
                                                                    (fentry-target-size e)
                                                                    (fentry-size e)))
                                                    (format-mtime (fentry-mtime e))))
                                         (t ""))
                           :text label
                           :group (if dir-p "Folders" "Files")
                           :stripe (and dir-p *ui-accent*)
                           :match (and (plusp (length partial)) partial)
                           ;; the file beside the list while its row is chosen (shell.lisp,
                           ;; MINIBUFFER-PREVIEW-PANE) — FULL is the path as we see it
                           :preview (and (not dir-p) (lambda () (subj-file full)))))))
               rows)
         ;; the folder as you typed it (~ stays ~), like the rows' own text
         (if dir (format nil "files in ~a" (funcall unroot prefix)) "no such folder"))))))

(defun web-address-candidates (tab)
  "The candidate function for TAB's address prompt (see above). The URL the prompt
   opened with lists nothing — it is the page you are on — until you edit it."
  (let ((opened-with (web-tab-url tab)))
    (lambda (text)
      (let ((q (string-trim " " text)))
        (cond
          ((path-query-p q) (web-path-candidates q))
          ((equal text opened-with) nil)
          (t (values
              (mapcar (lambda (e)
                        (let ((url (getf e :url)) (title (getf e :title)))
                          (list :label (if (and title (plusp (length title))) title (web-url-sans-scheme url))
                                :detail (format nil "~a~@[  · ~d visits~]" (web-url-sans-scheme url)
                                                (let ((v (getf e :visits 1))) (and (> v 1) v)))
                                :text url
                                :match (and (plusp (length q)) (not (find #\Space q)) q)
                                :forget (lambda () (web-history-forget url)))))
                      (web-history-matches q))
              (if (zerop (length q)) "recent pages" (format nil "history matching ~s" q)))))))))

;;; ---- starting Chrome ----------------------------------------------------------

(defun web-home-dir ()
  (let ((h (sb-ext:posix-getenv "HOME")))
    (string-right-trim "/" (if (and h (plusp (length h))) h "/tmp"))))

(defun web-profile-dir ()
  "~/.lol/web/chrome (LOL-PATH); on a diskless boot /tmp/lol-web/chrome, which the
   container shares with us (lol-ct.c binds /tmp)."
  (or *web-profile* (lol-path "web/chrome") "/tmp/lol-web/chrome"))

(defun web-downloads-dir () (format nil "~a/Downloads" (web-home-dir)))

(defun web-in-guest-p ()
  "Are we the image (PID 1 on the bare machine) rather than a host SBCL? The image has
   no /bin/sh of its own, which is exactly what decides how Chrome is launched."
  (not (probe-file "/bin/sh")))

(defun web-launch-prefix ()
  "How to start a program in the host's userland. On the host: directly. In the
   guest: through the containers module when it is loaded (CONTAINER-COMMAND-LINE,
   initramfs/containers.lisp — the host's Debian as the root, our /home, our network),
   and otherwise not at all: Chrome needs the host's whole userland (its libraries,
   fonts, fontconfig, /proc/self/exe), which only a container can hand it."
  (cond (*web-launcher*)
        ((not (web-in-guest-p)) #'identity)
        ;; its own container, "web", so Chrome's writes to / (none expected: its
        ;; profile is in /home, its scratch in /tmp and /dev/shm) never mix with the
        ;; ones a project's container keeps. lol-ct builds the program's environment
        ;; afresh, so what Chrome needs from ours travels as -e arguments.
        ((fboundp 'container-command-line)
         (lambda (argv)
           (funcall 'container-command-line argv :name "web"
                                                 :env (list "LANG=C.UTF-8"))))
        (t nil)))

(defun web-sandbox-p ()
  (case *web-sandbox*
    ((t) t)
    ((nil) nil)
    ;; :auto — on the host Chrome's own sandbox works as it does on any desktop; in
    ;; the guest it needs user namespaces INSIDE the container (tag #26 has USER_NS)
    ;; and Chrome refuses it when it runs as root of its namespace. We try it unless
    ;; told the container maps us to root.
    (t (not (and (boundp '*web-container-root*) (symbol-value '*web-container-root*))))))

(defun web-chrome-argv (w h)
  "The Chrome command line, in a W x H window. Each switch earns its place:"
  (append
   (list *web-chrome-binary*
         ;; the modern headless mode: the real browser, with no window — not the old
         ;; separate "headless shell", which renders differently
         "--headless=new"
         ;; CDP on fds 3/4 (web-cdp.lisp) instead of a TCP port
         "--remote-debugging-pipe"
         (format nil "--user-data-dir=~a" (web-profile-dir))
         ;; no welcome tab, no "make me your default browser", no sync promo
         "--no-first-run" "--no-default-browser-check"
         ;; saved passwords and cookie keys in the profile itself: there is no GNOME
         ;; keyring or KWallet in the image to hold them (file:../doc/web-browser.org::#profile-ours-default-yours)
         "--password-store=basic"
         ;; the window. Pages are laid out at the pane's size (WEB-SYNC-SCREENCAST),
         ;; so this is only what outerWidth/outerHeight say: the screen's size, since
         ;; a window smaller than the page inside it is a headless tell (file:../doc/web-browser.org::#saying-chrome-user-agent)
         (format nil "--window-size=~d,~d" (max 200 w) (max 200 h))
         ;; nothing to talk to: no D-Bus, no GPU. These only quieten the log.
         "--disable-gpu" "--disable-features=MediaRouter,DialMediaRouteProvider"
         ;; the DevTools pipe marks every page as automated: navigator.webdriver is
         ;; true (measured, Chrome 148; false without the pipe). Google's sign-in
         ;; refuses such a browser ("may not be secure") and its search answers it
         ;; with captchas. We are a person's browser, driven by their keys (file:../doc/web-browser.org::#saying-chrome-user-agent).
         "--disable-blink-features=AutomationControlled")
   ;; a page's sound and the microphone: ALSA, on the card itself (*WEB-AUDIO-DEVICE*)
   (let ((dev (web-audio-device)))
     (when dev
       (list (format nil "--alsa-output-device=~a" dev)
             (format nil "--alsa-input-device=~a" dev))))
   (unless (web-sandbox-p) (list "--no-sandbox"))
   *web-extra-args*
   (list "about:blank")))

(defun web-start-chrome (&optional w h)
  "Launch Chrome (asynchronously: the handshake finishes in WEB-SERVICE), its window
   W x H, by default the screen's (WEB-SCREEN-SIZE)."
  (multiple-value-bind (sw sh) (web-screen-size 1024 700)
    (setf w (or w sw) h (or h sh)))
  (let ((prefix (web-launch-prefix)))
    (unless prefix
      (setf *web-chrome-state* :failed
            *web-error* (concatenate 'string
                                     "Chrome runs from the host's Debian inside a container, "
                                     "and no container launcher is loaded "
                                     "(containers.lisp — file:../doc/web-browser.org::#running-guest)."))
      (return-from web-start-chrome nil))
    (handler-case
        (progn
          (ensure-directories-exist (format nil "~a/" (web-profile-dir)))
          (setf *web-chrome* (start-chrome-process
                              (web-chrome-argv w h)
                              :prefix prefix :env (web-environment)
                              :log (format nil "/tmp/lol-chrome-~d.log" (sb-unix:unix-getpid)))
                *web-chrome-state* :starting
                *web-error* nil)
          ;; the SYMBOL, not #'web-event: a function object is the definition of the
          ;; moment, kept for Chrome's whole life, so a WEB-EVENT redefined live (C-c
          ;; C-c, a patch) would never see its events. A symbol is looked up on each
          ;; call — the cursor patch of 2026-10-20 did nothing until this.
          (setf (chrome-on-event *web-chrome*) 'web-event)
          ;; the first answer is the handshake: once Chrome replies, it is up
          (cdp-send *web-chrome* "Browser.getVersion" nil :callback #'web-chrome-ready)
          t)
      (error (e)
        (setf *web-chrome-state* :failed *web-error* (format nil "could not start Chrome: ~a" e))
        nil))))

(defun web-environment ()
  "Chrome's environment: ours, plus a HOME (the container maps /home) and the XDG
   variables a desktop session would set, so its caches land under the profile's
   home rather than in /."
  (let ((home (web-home-dir)))
    (remove-duplicates
     (append (list (format nil "HOME=~a" home)
                   (format nil "XDG_CONFIG_HOME=~a/.config" home)
                   (format nil "XDG_CACHE_HOME=~a/.cache" home)
                   "LANG=C.UTF-8")
             (sb-ext:posix-environ))
     :key (lambda (s) (subseq s 0 (or (position #\= s) (length s))))
     :test #'string= :from-end t)))

(defun web-ua-metadata ()
  "The User-Agent Client Hints that go WITH *WEB-UA* (Emulation.setUserAgentOverride's
   userAgentMetadata). Overriding the UA string ALONE blanks them: navigator.userAgentData
   .brands becomes [] and no Sec-CH-UA header is sent — measured on Chrome 148 — and a
   Chrome that sends no client hints is an automation fingerprint. Google's sign-in
   refuses such a browser (\"This browser or app may not be secure\"). So we send the
   hints a desktop Chrome on Linux sends: the brands the headless Chrome itself
   reports (Chromium, Google Chrome, and the GREASE brand), its full version, Linux, x86."
  (let* ((full (or *web-chrome-version* "0.0.0.0"))
         (major (subseq full 0 (or (position #\. full) (length full)))))
    (flet ((brand (b v) (jobj "brand" b "version" v)))
      (jobj "brands" (vector (brand "Chromium" major) (brand "Google Chrome" major)
                             (brand "Not/A)Brand" "99"))
            "fullVersionList" (vector (brand "Chromium" full) (brand "Google Chrome" full)
                                      (brand "Not/A)Brand" "99.0.0.0"))
            "fullVersion" full
            "platform" "Linux" "platformVersion" "" "architecture" "x86" "bitness" "64"
            "model" "" "mobile" :false "wow64" :false))))

(defun web-chrome-ready (reply)
  "Chrome answered Browser.getVersion: it is up. Learn its user agent, turn on the
   events we live by, and open every tab that was waiting for it."
  (let ((ua (jget reply "result" "userAgent"))
        (product (jget reply "result" "product")))       ; "HeadlessChrome/148.0.7778.215"
    ;; Some sites refuse, or serve a lesser page to, a browser that says it is
    ;; HEADLESS. It is not, from the user's side, so we say what it is: Chrome — and
    ;; send the client hints to match (WEB-UA-METADATA), or Google sign-in refuses us.
    (setf *web-ua* (and ua (let ((i (search "HeadlessChrome" ua)))
                             (if i (concatenate 'string (subseq ua 0 i) (subseq ua (+ i 8))) ua)))
          *web-chrome-version* (and product (position #\/ product)
                                    (subseq product (1+ (position #\/ product))))))
  (setf *web-chrome-state* :ready *web-changed* t)
  (let ((c *web-chrome*))
    ;; the sites you always allow the microphone or camera (WEB-GRANT-SAVED)
    (web-grant-saved)
    ;; Target.* events about every tab: created (a popup), info changed (a title),
    ;; destroyed (window.close())
    (cdp-send c "Target.setDiscoverTargets" (jobj "discover" t))
    ;; downloads go to ~/Downloads under their own names, and we hear about them
    (ensure-directories-exist (format nil "~a/" (web-downloads-dir)))
    (cdp-send c "Browser.setDownloadBehavior"
              (jobj "behavior" "allow" "downloadPath" (web-downloads-dir) "eventsEnabled" t))
    ;; The about:blank Chrome opened with is closed — our tabs are the ones we
    ;; create — and only THEN are the waiting tabs created, so the one list of
    ;; targets this asks for cannot contain one of ours.
    (cdp-send c "Target.getTargets" nil
              :callback (lambda (r)
                          (loop for ti across (or (jget r "result" "targetInfos") #())
                                when (equal (jget ti "type") "page")
                                  do (cdp-send c "Target.closeTarget"
                                               (jobj "targetId" (jget ti "targetId"))))
                          (dolist (tab *web-tabs*)
                            (when (member (web-tab-state tab) '(:new :dead))
                              (web-create-target tab)))))))

;;; ---- tabs: create, attach, adopt, close ----------------------------------------

(defun web-create-target (tab)
  "Ask Chrome for a new page for TAB, then attach to it (see WEB-ATTACH)."
  (setf (web-tab-state tab) :creating)
  (incf *web-creating*)
  (cdp-send *web-chrome* "Target.createTarget" (jobj "url" "about:blank")
            :callback (lambda (r)
                        (decf *web-creating*)
                        (let ((tid (jget r "result" "targetId")))
                          (if tid
                              (progn (setf (web-tab-target tab) tid) (web-attach tab))
                              (setf (web-tab-state tab) :dead
                                    (web-tab-status tab) (format nil "Chrome would not open a tab: ~a"
                                                                 (jget r "error" "message"))))))))

(defun web-attach (tab)
  "Attach to TAB's target. flatten: the tab's traffic then travels on OUR pipe tagged
   with its sessionId, instead of being nested inside Target.sendMessageToTarget."
  (cdp-send *web-chrome* "Target.attachToTarget" (jobj "targetId" (web-tab-target tab) "flatten" t)
            :callback (lambda (r)
                        (let ((sid (jget r "result" "sessionId")))
                          (if sid
                              (progn (setf (web-tab-session tab) sid (web-tab-state tab) :live)
                                     (web-tab-setup tab))
                              (setf (web-tab-state tab) :dead))))))

(defun web-tab-setup (tab)
  "A freshly attached tab: enable the event domains we read, present ourselves as
   Chrome, and load whatever it was opened for."
  (let ((c *web-chrome*) (s (web-tab-session tab)))
    (cdp-send c "Page.enable" nil :session s)
    ;; <input type=file>: headless Chrome has no dialog to show, so without this a
    ;; click on one is silently cancelled; with it, Chrome tells us instead
    ;; (Page.fileChooserOpened) and we ask in the minibuffer (WEB-FILE-CHOOSER-OPENED)
    (cdp-send c "Page.setInterceptFileChooserDialog" (jobj "enabled" t) :session s)
    ;; the UA string AND its client hints: the string alone blanks Sec-CH-UA, which
    ;; Google's sign-in reads as an automated browser (WEB-UA-METADATA)
    (when *web-ua*
      (cdp-send c "Emulation.setUserAgentOverride"
                (jobj "userAgent" *web-ua* "userAgentMetadata" (web-ua-metadata)) :session s))
    ;; the pickers headless Chrome draws where the screencast cannot see them
    ;; (WEB-PICKER-SETUP, "pickers" below)
    (web-picker-setup tab)
    ;; the microphone, the camera and the screen, for calls (WEB-MEDIA-SETUP, "calls")
    (web-media-setup tab)
    ;; the pointer's shape over the page (WEB-CURSOR-SETUP, file:../doc/web-browser.org::#pointer-s-shape-follows)
    (web-cursor-setup tab)
    (setf (web-tab-sent-w tab) 0 (web-tab-screencasting tab) nil)
    ;; an ADOPTED page (a popup) was already loading before we attached, so its
    ;; load events are gone: ask for what they would have told us
    (web-refresh-title tab)
    (web-refresh-history tab)
    (let ((url (shiftf (web-tab-open-url tab) nil)))
      (when (and url (not (string= url "about:blank")))
        (web-navigate tab url)))))

(defun web-new-tab (&optional url &key (focus t))
  "Open URL (or the home page) in a new web tab — a new trail — and start Chrome if
   this is the first. -> the WEB-TAB."
  (let ((tab (%make-web-tab :url (or url (web-home-url)) :open-url (or url (web-home-url)))))
    (push tab *web-tabs*)
    (let ((was *active*))
      (new-trail (subj-web tab))
      (unless focus (setf *active* was)))
    (case *web-chrome-state*
      ((:off :failed) (web-start-chrome))
      (:ready (web-create-target tab)))
    tab))

(defun web-adopt-target (tid)
  "A page WE did not create appeared (a popup, target=_blank, Ctrl-click): give it a
   tab and a trail, and attach."
  (let ((tab (%make-web-tab :url "" :target tid :state :creating)))
    (push tab *web-tabs*)
    (let ((was *active*))
      (new-trail (subj-web tab))
      (unless (shiftf *web-focus-next* t) (setf *active* was)))
    (web-attach tab)))

(defun web-tab-referenced-p (tab)
  (some (lambda (trail) (some (lambda (p) (eq (web-tab-of p) tab)) trail)) *trails*))

(defun web-collect-tabs ()
  "Close the Chrome page of every tab no trail holds any more (SuperL-w, the tab's ×,
   or leaving and re-entering the environment). This is how closing a web tab works
   without the shell knowing web tabs exist."
  (dolist (tab *web-tabs*)
    (unless (web-tab-referenced-p tab)
      (web-devtools-close tab)                 ; its DevTools goes with it
      (when (and *web-chrome* (web-tab-target tab) (eq (web-tab-state tab) :live))
        (ignore-errors (cdp-send *web-chrome* "Target.closeTarget"
                                 (jobj "targetId" (web-tab-target tab)))))
      (setf (web-tab-state tab) :dead
            *web-tabs* (remove tab *web-tabs*)))))

;;; ---- navigation -----------------------------------------------------------------

(defun web-send (tab method &optional params callback)
  "Send METHOD to TAB's page, if it is attached. -> T when sent."
  (when (and *web-chrome* (eq (web-tab-state tab) :live) (web-tab-session tab))
    (ignore-errors (cdp-send *web-chrome* method params :session (web-tab-session tab)
                                                        :callback callback))
    t))

(defun web-navigate (tab text)
  "Load what TEXT means (WEB-URL-FOR) in TAB."
  (let ((url (web-url-for text)))
    (setf (web-tab-url tab) url (web-tab-status tab) nil (web-tab-loading tab) t)
    (web-retitle tab)
    (unless (web-send tab "Page.navigate" (jobj "url" url)
                      (lambda (r)
                        (let ((err (or (jget r "result" "errorText") (jget r "error" "message"))))
                          (when err
                            (setf (web-tab-status tab) (format nil "~a: ~a" url err)
                                  (web-tab-loading tab) nil *web-changed* t)))))
      (setf (web-tab-open-url tab) url))))      ; not attached yet: load on attach

(defun web-refresh-title (tab)
  "Ask the page for its title. Target.targetInfoChanged carries titles too, but not
   reliably: for a file:// page Chrome 148 kept reporting the file name (verified with
   tests/host/web-test.lisp), so the title is also read straight from the document whenever
   a load settles."
  (web-send tab "Runtime.evaluate" (jobj "expression" "document.title" "returnByValue" t)
            (lambda (r)
              (let ((title (jget r "result" "result" "value")))
                (when (and (stringp title) (plusp (length title))
                           (not (equal title (web-tab-title tab))))
                  (setf (web-tab-title tab) title)
                  (web-history-note (web-tab-url tab) :title title)
                  (web-retitle tab))))))

(defun web-refresh-history (tab)
  (web-send tab "Page.getNavigationHistory" nil
            (lambda (r)
              (let ((res (jget r "result")))
                (when res
                  (setf (web-tab-history tab)
                        (cons (jget res "entries") (jget res "currentIndex"))
                        *web-changed* t))))))

(defun web-can-go-p (tab delta)
  (let ((h (web-tab-history tab)))
    (and h (< -1 (+ (cdr h) delta) (length (car h))))))

(defun web-go (tab delta)
  "Back (DELTA -1) or forward (+1) through TAB's session history. The history is
   asked for afresh rather than taken from the copy the toolbar draws from: that copy
   is refreshed when a load settles, and a key pressed before then would step from
   the page BEFORE the one on screen."
  (unless (web-send tab "Page.getNavigationHistory" nil
                    (lambda (r)
                      (let* ((entries (jget r "result" "entries"))
                             (i (jget r "result" "currentIndex")))
                        (when entries
                          (setf (web-tab-history tab) (cons entries i)))
                        (if (and entries i (< -1 (+ i delta) (length entries)))
                            (web-send tab "Page.navigateToHistoryEntry"
                                      (jobj "entryId" (jget (aref entries (+ i delta)) "id")))
                            (setf *browser-status* (if (minusp delta) "nothing to go back to"
                                                       "nothing to go forward to")
                                  *web-changed* t)))))
    (setf *browser-status* "this tab is not open in Chrome")))

(defun web-reload (tab)
  (setf (web-tab-loading tab) t *web-changed* t)
  (web-send tab "Page.reload" (jobj "ignoreCache" :false)))

(defun web-stop (tab)
  (web-send tab "Page.stopLoading")
  (setf (web-tab-loading tab) nil *web-changed* t))

;;; ---- events: what Chrome tells us ---------------------------------------------

(defun web-all-tabs ()
  "Every tab we are attached to or opening: *WEB-TABS* and their DevTools."
  (append *web-tabs* (remove nil (mapcar #'web-tab-devtools *web-tabs*))))

(defun web-tab-by-session (session)
  (and session (find session (web-all-tabs) :key #'web-tab-session :test #'equal)))

(defun web-tab-by-target (tid)
  (and tid (find tid (web-all-tabs) :key #'web-tab-target :test #'equal)))

;; (before WEB-EVENT and WEB-SERVICE, their first users; the pickers section is below)
(defvar *web-picks* '()
  "(tab payload context-id) for every picker a page asked for, oldest first. Filled by
   WEB-EVENT, emptied by WEB-SERVICE: the chooser is MODAL, so it must not run while
   WEB-EVENT is still inside the dispatch loop of CDP-PUMP.")
(defparameter +web-picker-binding+ "__lolPicker"
  "The name of the binding the page script reports through.")
(defparameter +web-cursor-binding+ "__lolCursor"
  "The binding a page reports the cursor its element under the pointer asks for
   through (WEB-CURSOR-SETUP, file:../doc/web-browser.org::#pointer-s-shape-follows).")
(defparameter +web-devtools-copy-binding+ "__lolCopy"
  "DevTools' \"Copy …\" commands hand their text to us through this binding.")
(defparameter +web-devtools-open-binding+ "__lolOpen"
  "DevTools' links (a request's URL, a source file's) open a web tab through this one.")
(defvar *web-open-links* '()
  "URLs DevTools asked to open (WEB-DEVTOOLS-OPEN-LINK), opened by WEB-SERVICE once the
   dispatch that brought them is over.")
(defparameter +web-media-binding+ "__lolMedia"
  "The binding the calls' page script reports through (\"calls\" below, file:../doc/web-browser.org::#video-calls-google-meet).")
(defvar *web-media-asks* '()
  "(tab payload context-id) for every question a page's media script asked, oldest
   first. Filled by WEB-EVENT, answered by WEB-SERVICE (like *WEB-PICKS*).")
(defvar *web-file-choosers* '()
  "(tab . plist) for every <input type=file> a page opened, oldest first (the plist:
   :NODE :MULTIPLE :ACCEPT :FOLDER). Filled by WEB-FILE-CHOOSER-OPENED once the
   input's attributes are read, asked by WEB-SERVICE (like *WEB-MEDIA-ASKS*).")
(defvar *web-grants* '()
  "(origin . permission names) granted in THIS Chrome's life — Browser.grantPermissions
   lasts until Chrome exits, and REPLACES an origin's set, so the whole set is sent
   each time.")
(defvar *web-share* nil "The screen being shared into a page (a WEB-SHARE), or NIL.")
(defvar *frame-taps* '()
  "fb-browser.lisp's list of functions told what each repair presented — defined
   there; again here for the host, where it is not loaded.")
(defvar *web-pump-thread* nil
  "The thread that runs WEB-SERVICE, i.e. the one that reads Chrome's pipe.")

(defun web-event (method params session)
  "Chrome's events. Each case is a fact about a page; none of them draws — they set
   state, and WEB-SERVICE decides whether the screen needs redoing."
  (let ((tab (web-tab-by-session session)))
    (cond
      ;; A NEW FRAME. Acknowledge it at once: Chrome sends the next frame only after
      ;; the previous one was acked, which is the protocol's flow control — a slow
      ;; consumer (us, under QEMU) gets fewer frames rather than a backlog. Only the
      ;; newest undecoded frame is kept; a frame superseded before we drew it is
      ;; never decoded at all.
      ((string= method "Page.screencastFrame")
       (when tab
         (web-send tab "Page.screencastFrameAck" (jobj "sessionId" (jget params "sessionId")))
         (setf (web-tab-pending tab) (jget params "data")
               (web-tab-meta tab) (jget params "metadata"))
         (web-heal-stream tab)
         (incf (web-tab-frames tab))
         (setf (web-tab-got-at tab) (get-internal-real-time))
         ;; FRAME LATENCY: input sent -> the first frame after it arrives. What the
         ;; doc's measurements report (plus the decode, WEB-TAB-LAST-FRAME-MS).
         (let ((t0 (shiftf (web-tab-input-at tab) nil)))
           (when t0
             (push (round (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second)
                   (web-tab-latencies tab))
             (when (> (length (web-tab-latencies tab)) 32)
               (setf (web-tab-latencies tab) (subseq (web-tab-latencies tab) 0 32)))))))
      ;; titles and URLs, for every page — Target.setDiscoverTargets turned these on
      ((string= method "Target.targetInfoChanged")
       (let* ((ti (jget params "targetInfo")) (tb (web-tab-by-target (jget ti "targetId"))))
         (when tb
           (setf (web-tab-title tb) (jget ti "title"))
           (let ((u (jget ti "url"))) (when (and u (plusp (length u))) (setf (web-tab-url tb) u)))
           (web-retitle tb))))
      ;; A page we did not ask for: a popup, a target=_blank link, a Ctrl-click.
      ;; Such a page has an OPENER — the page that opened it. That test matters:
      ;; setDiscoverTargets also reports every page that already exists, Chrome's
      ;; own about:blank included, and those must not become tabs.
      ((string= method "Target.targetCreated")
       (let ((ti (jget params "targetInfo")))
         (when (and (equal (jget ti "type") "page")
                    (jget ti "openerId")
                    ;; ... but not a page DevTools opens for itself (its device-mode
                    ;; frame, devtools://…/device_mode_emulation_frame.html, has the
                    ;; DevTools page as its opener): that one became a phantom web tab
                    (not (find (jget ti "openerId") *web-tabs*
                               :key (lambda (tb) (let ((dt (web-tab-devtools tb))) (and dt (web-tab-target dt))))
                               :test #'equal))
                    (not (eql 0 (search "devtools:" (or (jget ti "url") ""))))
                    (zerop *web-creating*)
                    (eq *web-chrome-state* :ready)
                    (not (web-tab-by-target (jget ti "targetId"))))
           (push (jget ti "targetId") *web-adopt*))))
      ;; window.close(), or Chrome closing the page itself
      ((string= method "Target.targetDestroyed")
       (let ((tb (web-tab-by-target (jget params "targetId"))))
         (cond ((null tb))
               ;; DevTools went (its page closed, or Chrome closed it): the pane is
               ;; the page's alone again
               ((web-tab-inspects tb) (web-devtools-forget (web-tab-inspects tb)))
               ((eq (web-tab-state tb) :live)
                (setf (web-tab-state tb) :dead (web-tab-status tb) "the page closed itself"
                      *web-changed* t)))))
      ((string= method "Inspector.targetCrashed")
       (when tab
         (setf (web-tab-state tab) :crashed (web-tab-status tab) "the page crashed — r reloads it"
               *web-changed* t)))
      ((null tab) (web-browser-event method params))
      ((string= method "Page.frameStartedLoading")
       (when (equal (jget params "frameId") (web-tab-target tab))
         (setf (web-tab-loading tab) t *web-changed* t)))
      ((string= method "Page.frameStoppedLoading")
       (when (equal (jget params "frameId") (web-tab-target tab))
         (setf (web-tab-loading tab) nil *web-changed* t)
         (web-refresh-title tab)
         (web-refresh-history tab)))
      ((string= method "Page.domContentEventFired") (web-refresh-title tab))
      ((string= method "Page.frameNavigated")
       (let ((fr (jget params "frame")))
         (unless (jget fr "parentId")             ; the main frame, not an iframe
           (setf (web-tab-url tab) (jget fr "url"))
           (web-history-note (web-tab-url tab))
           (web-retitle tab)
           (web-refresh-history tab))))
      ((string= method "Page.navigatedWithinDocument")  ; a single-page app's pushState
       (setf (web-tab-url tab) (jget params "url"))
       (web-history-note (web-tab-url tab))
       (web-retitle tab)
       (web-refresh-title tab)
       (web-refresh-history tab))
      ((string= method "Page.javascriptDialogOpening")
       (web-dialog tab params))
      ;; a click on an <input type=file> (WEB-FILE-CHOOSER-OPENED)
      ((string= method "Page.fileChooserOpened")
       (when tab (web-file-chooser-opened tab params)))
      ;; the page script asked for a picker (a <select> was clicked): queued, and
      ;; shown by WEB-SERVICE once this dispatch is over (WEB-PICK)
      ((string= method "Runtime.bindingCalled")
       (let ((entry (list tab (jget params "payload") (jget params "executionContextId"))))
         (cond ((equal (jget params "name") +web-picker-binding+)
                (setf *web-picks* (append *web-picks* (list entry))))
               ;; a call asked for the microphone, the camera or the screen (WEB-ASK-MEDIA)
               ((equal (jget params "name") +web-media-binding+)
                (setf *web-media-asks* (append *web-media-asks* (list entry))))
               ;; the cursor under the pointer changed (WEB-CURSOR): drawn at once
               ((equal (jget params "name") +web-cursor-binding+)
                (web-cursor tab (jget params "payload")))
               ;; DevTools copied something, or opened a link (WEB-DEVTOOLS-SETUP)
               ((equal (jget params "name") +web-devtools-copy-binding+)
                (web-devtools-copied (jget params "payload")))
               ((equal (jget params "name") +web-devtools-open-binding+)
                (setf *web-open-links* (append *web-open-links* (list (jget params "payload")))))))))))

(defun web-browser-event (method params)
  "Events that belong to the browser rather than to a tab: downloads."
  (cond
    ((string= method "Browser.downloadWillBegin")
     (push (cons (jget params "guid")
                 (list :name (jget params "suggestedFilename") :url (jget params "url")
                       :state "starting" :got 0 :total 0))
           *web-downloads*)
     (setf *browser-status* (format nil "downloading ~a to ~~/Downloads"
                                    (jget params "suggestedFilename"))
           *web-changed* t))
    ((string= method "Browser.downloadProgress")
     (let ((d (assoc (jget params "guid") *web-downloads* :test #'equal)))
       (when d
         (setf (getf (cdr d) :state) (jget params "state")
               (getf (cdr d) :got) (or (jget params "receivedBytes") 0)
               (getf (cdr d) :total) (or (jget params "totalBytes") 0))
         (let ((st (jget params "state")))
           (unless (equal st "inProgress")
             (setf *browser-status*
                   (format nil "download ~a: ~a~@[ (~/web-bytes/)~]"
                           (getf (cdr d) :name)
                           (if (equal st "completed") "saved in ~/Downloads" st)
                           (and (equal st "completed") (getf (cdr d) :got)))
                   *web-changed* t))))))))

(defun web-bytes (stream n &rest ignore)
  (declare (ignore ignore))
  (cond ((< n 1024) (format stream "~d B" n))
        ((< n (* 1024 1024)) (format stream "~,1f KB" (/ n 1024.0)))
        (t (format stream "~,1f MB" (/ n 1048576.0)))))

(defun web-dialog (tab params)
  "alert(), confirm(), prompt() and the leave-this-page question. The page is FROZEN
   until it is answered, so it is answered in the minibuffer, at once: Enter is OK
   (with the typed text, for a prompt), Esc / C-g is Cancel."
  (let* ((type (jget params "type"))
         (msg (substitute #\Space #\Newline (or (jget params "message") "")))
         (answer (lambda (accept &optional text)
                   (web-send tab "Page.handleJavaScriptDialog"
                             (apply #'jobj "accept" (if accept t :false)
                                    (and text (list "promptText" text)))))))
    (minibuffer-read (format nil "page ~a: ~a ~a" type (lol.widgets:clip-text msg 80)
                             (if (equal type "prompt") "" "[Enter OK / C-g cancel]"))
                     (lambda (text) (funcall answer t (and (equal type "prompt") text)))
                     :initial (if (equal type "prompt") (or (jget params "defaultPrompt") "") "")
                     :on-cancel (lambda () (funcall answer nil))
                     ;; the page is paused until answered: a click on it must not
                     ;; dismiss the question (only Enter, Esc or C-g do)
                     :sticky t)
    (setf *web-changed* t)))

;;; ---- the service: one turn of the browser's loop ---------------------------------

(defun web-chrome-gone ()
  "Chrome exited (crashed, was killed, or never really started): every tab is dead,
   and says so; the next thing that wants a page starts a new Chrome."
  (let ((log (and *web-chrome* (chrome-log *web-chrome*))))
    (ignore-errors (chrome-close *web-chrome* :grace 0))
    (setf *web-error* (format nil "Chrome exited~:[~; while starting~] — r restarts it~@[ (its log: ~a)~]"
                              (eq *web-chrome-state* :starting) log)
          *web-chrome* nil *web-chrome-state* :failed *web-changed* t)
  ;; grants die with Chrome, and so does a shared screen's page
  (setf *web-grants* '() *web-share* nil *web-media-asks* '() *web-file-choosers* '())
    (dolist (tab *web-tabs*)
      (setf (web-tab-state tab) :dead (web-tab-session tab) nil (web-tab-screencasting tab) nil
            (web-tab-open-url tab) (web-tab-url tab)
            (web-tab-devtools tab) nil (web-tab-devtools-focus tab) nil))))

(defun web-activate (tab)
  "Make TAB Chrome's foreground page. Without a window Chrome still keeps ONE page in
   front, the newest unless told otherwise, and only that one runs its compositor:
   a background page takes clicks and keys (the main thread handles those) but a
   mouseWheel sent to it never completes and the page never scrolls. Measured
   against the host's Chrome 148 on 2026-10-16: a second tab opened, the wheel on
   the first hung; after Target.activateTarget it scrolled 100 px. Called whenever
   a tab starts streaming, which is whenever it comes on screen."
  ;; never DevTools: its window would come in front of the page's (WEB-DEVTOOLS-FIT-WINDOW)
  (when (and *web-chrome* (web-tab-target tab) (not (web-tab-inspects tab)))
    (ignore-errors (cdp-send *web-chrome* "Target.activateTarget"
                             (jobj "targetId" (web-tab-target tab))))))

(defun web-screen-size (w h)
  "The screen a page should see, in device pixels: the world's size (the canvas the
   environment draws), never smaller than the W x H pane."
  (let ((b (and (boundp '*world*) (symbol-value '*world*)
                (lol.morph:morph-bounds (symbol-value '*world*)))))
    (values (max w (or (third b) 0)) (max h (or (fourth b) 0)))))

(defun web-sync-screencast (tab visible)
  "Keep TAB streaming exactly while it is VISIBLE, at the size its pane last drew.
   Hidden tabs cost nothing: no frames are encoded, sent or decoded for them."
  (cond
    ;; not drawn yet: the pane has not said how big it is, so there is nothing to ask for
    ((and visible (< (min (web-tab-want-w tab) (web-tab-want-h tab)) 50)) nil)
    ((not visible)
     (when (web-tab-screencasting tab)
       (web-send tab "Page.stopScreencast")
       (setf (web-tab-screencasting tab) nil)))
    ((or (/= (web-tab-want-w tab) (web-tab-sent-w tab))
         (/= (web-tab-want-h tab) (web-tab-sent-h tab))
         (/= *web-zoom* (web-tab-sent-zoom tab)))
     (let* ((z *web-zoom*) (w (web-tab-want-w tab)) (h (web-tab-want-h tab)))
       (when (and (> w 50) (> h 50))
         ;; THE VIEWPORT: lay the page out as if the window were the pane, in CSS
         ;; pixels (device pixels / zoom), and rasterise at Z device pixels each.
         ;; The SCREEN too: headless says 800 x 600 whatever the window, a screen
         ;; smaller than the window a page sits in — a headless tell (file:../doc/web-browser.org::#saying-chrome-user-agent). Ours is
         ;; the world's, which holds the pane.
         (multiple-value-bind (sw sh) (web-screen-size w h)
           (web-send tab "Emulation.setDeviceMetricsOverride"
                     (jobj "width" (floor w z) "height" (floor h z)
                           "deviceScaleFactor" z "mobile" :false
                           "screenWidth" (floor sw z) "screenHeight" (floor sh z))))
         ;; DevTools, undocked, is a WINDOW of its own, and its frames are the whole
         ;; window, whatever the viewport says: so the window is sized too
         (when (web-tab-inspects tab) (web-devtools-fit-window tab (floor w z) (floor h z)))
         ;; THE STREAM, restarted at the new size: maxWidth/maxHeight cap the frame
         (when (web-tab-screencasting tab) (web-send tab "Page.stopScreencast"))
         (unless (web-tab-screencasting tab) (web-activate tab))
         (web-send tab "Page.startScreencast"
                   (jobj "format" "jpeg" "quality" *web-quality*
                         "maxWidth" w "maxHeight" h "everyNthFrame" 1))
         (setf (web-tab-screencasting tab) t (web-tab-cast-at tab) (get-internal-real-time)
               (web-tab-sent-w tab) w (web-tab-sent-h tab) h (web-tab-sent-zoom tab) z))))
    ((not (web-tab-screencasting tab))
     (web-activate tab)
     (web-send tab "Page.startScreencast"
               (jobj "format" "jpeg" "quality" *web-quality*
                     "maxWidth" (web-tab-want-w tab) "maxHeight" (web-tab-want-h tab)
                     "everyNthFrame" 1))
     (setf (web-tab-screencasting tab) t (web-tab-cast-at tab) (get-internal-real-time)))))

(defparameter +web-nudge-ms+ 700
  "How long a newly streaming tab may go without its first frame before we ask for one.")

(defun web-nudge (tab)
  "A screencast sends a frame when the page REPAINTS. Starting one usually forces a
   repaint, but not always: in about one run in twenty of tests/host/web-test.lisp a static
   page started streaming and sent nothing, leaving the pane blank until something
   moved. So a tab with no frame +WEB-NUDGE-MS+ after its stream started gets one
   screenshot (Page.captureScreenshot, the same JPEG) to show meanwhile."
  (when (and (null (web-tab-frame-px tab)) (null (web-tab-pending tab))
             (web-tab-screencasting tab) (not (web-tab-capturing tab))
             (> (- (get-internal-real-time) (web-tab-cast-at tab))
                (* +web-nudge-ms+ (/ internal-time-units-per-second 1000))))
    (setf (web-tab-capturing tab) t)
    (web-send tab "Page.captureScreenshot" (jobj "format" "jpeg" "quality" *web-quality*)
              (lambda (r)
                (setf (web-tab-capturing tab) nil)
                (let ((data (jget r "result" "data")))
                  (when (and data (null (web-tab-frame-px tab)) (null (web-tab-pending tab)))
                    (setf (web-tab-pending tab) data (web-tab-pending-sharp tab) t)))))))

;;; ---- page zoom: upscale, then sharpen (file:../doc/web-browser.org::#page-zoom-fills-pane) ----------------
;;; C-+ zooms the way Chrome's own Ctrl-+ does: the page is laid out in fewer CSS
;;; pixels (the pane's width / the zoom) and rasterised at ZOOM device pixels each
;;; (WEB-SYNC-SCREENCAST's deviceScaleFactor), so window.innerWidth shrinks and text
;;; is drawn larger, not enlarged. But a SCREENCAST frame comes at CSS-pixel size —
;;; Chrome ignores the scale factor there: measured with Chrome 148, a 1256 x 677
;;; pane at 150% gets 837 x 451 frames — and the blit is 1:1, so the page used to sit
;;; in the top-left two thirds of the pane with white around it. A SCREENSHOT does
;;; honour it (1256 x 677), but costs ~54 ms on the dev laptop: too slow for every
;;; frame. So each frame is scaled up at once (bilinear: soft, but the pane is full
;;; while you scroll), and once the page has been still for +WEB-SHARPEN-MS+ one
;;; screenshot replaces it, crisp.
;;;
;;; Ruled out, measured the same day: setDeviceMetricsOverride's "scale" changes
;;; nothing in the frames; CSS zoom on the root element gives full, crisp frames for
;;; free but is not Chrome's zoom (the page still sees the full-width viewport, so a
;;; narrow layout never kicks in), and was declined for that.

(defparameter +web-sharpen-ms+ 150
  "How long a zoomed page must go without a new frame before it is sharpened.")

(defun web-upscale (w h px tw th)
  "The W x H #x00RRGGBB pixels PX scaled to TW x TH, bilinear (each output pixel a
   weighted mix of the four source pixels around where it falls). Fixed point: 16
   fraction bits, so the inner loop is integer arithmetic only."
  (declare (type fixnum w h tw th) (type (simple-array (unsigned-byte 32) (*)) px)
           (optimize (speed 3) (safety 0)) (sb-ext:muffle-conditions sb-ext:compiler-note))
  (let ((out (make-array (* tw th) :element-type '(unsigned-byte 32)))
        ;; the source step per output pixel, rounded so the last output pixel lands
        ;; on the last source pixel (floored, it fell short and the edge darkened)
        (sx (round (* (max 1 (1- w)) 65536) (max 1 (1- tw))))
        (sy (round (* (max 1 (1- h)) 65536) (max 1 (1- th)))))
    (declare (type fixnum sx sy))
    (dotimes (y th out)
      (let* ((fy (* y sy)) (y0 (min (1- h) (ash fy -16))) (y1 (min (1- h) (1+ y0)))
             (wy (logand fy #xFFFF)) (r0 (* y0 w)) (r1 (* y1 w)) (o (* y tw)))
        (declare (type fixnum fy y0 y1 wy r0 r1 o))
        (dotimes (x tw)
          (let* ((fx (* x sx)) (x0 (min (1- w) (ash fx -16))) (x1 (min (1- w) (1+ x0)))
                 (wx (logand fx #xFFFF))
                 (a (aref px (+ r0 x0))) (b (aref px (+ r0 x1)))
                 (c (aref px (+ r1 x0))) (d (aref px (+ r1 x1)))
                 (ix (- 65536 wx)) (iy (- 65536 wy)))
            (declare (type fixnum fx x0 x1 wx ix iy) (type (unsigned-byte 32) a b c d))
            ;; one channel: mix along x on both rows, then along y (written out three
            ;; times rather than looped over the shifts — the loop doubled the cost)
            (macrolet ((channel (shift)
                         `(let ((top (+ (* (ldb (byte 8 ,shift) a) ix) (* (ldb (byte 8 ,shift) b) wx)))
                                (bot (+ (* (ldb (byte 8 ,shift) c) ix) (* (ldb (byte 8 ,shift) d) wx))))
                            (declare (type fixnum top bot))
                            (min 255 (ash (+ (* (ash top -8) iy) (* (ash bot -8) wy) #x800000) -24)))))
              (setf (aref out (+ o x))
                    (logior (ash (channel 16) 16) (ash (channel 8) 8) (channel 0))))))))))

(defun web-pad (w h px tw th)
  "The W x H pixels PX grown to TW x TH by repeating the last column and row. For a
   screenshot of a zoomed page: Chrome renders floor(width / zoom) CSS pixels, so at
   150% a 1256-pixel pane gets a 1255-pixel picture, and resampling it to fill that
   last pixel would blur the crisp image the screenshot was taken for."
  (declare (type fixnum w h tw th) (type (simple-array (unsigned-byte 32) (*)) px))
  (let ((out (make-array (* tw th) :element-type '(unsigned-byte 32))))
    (dotimes (y th out)
      (let ((sy (min y (1- h))))
        (dotimes (x tw)
          (setf (aref out (+ (* y tw) x)) (aref px (+ (* sy w) (min x (1- w))))))))))

(defun web-zoomed-size (tab w h)
  "The size a W x H screencast frame of TAB should be shown at: the pane's page rect
   when the frame is that rect divided by the zoom (give or take a pixel of rounding
   per zoom step), else W x H as it is — a frame from before a resize, which the blit
   shows 1:1 rather than stretching a stale picture."
  (let ((z (web-tab-sent-zoom tab)) (ww (web-tab-want-w tab)) (wh (web-tab-want-h tab)))
    (if (and (/= z 1) (< w ww)
             (<= (abs (- (* w z) ww)) (+ 2 z)) (<= (abs (- (* h z) wh)) (+ 2 z)))
        (values ww wh)
        (values w h))))

(defun web-sharpen (tab)
  "A zoomed page showing an upscaled frame (WEB-TAB-SOFT) that has been still for
   +WEB-SHARPEN-MS+ gets one screenshot, which Chrome renders at device size. It is
   kept only if no newer frame arrived while it was being taken: a page that moved
   on stays with its newer (soft) frame and is sharpened when it stops again."
  (when (and (web-tab-soft tab) (not (web-tab-capturing tab)) (null (web-tab-pending tab))
             (eq (web-tab-state tab) :live)
             (> (- (get-internal-real-time) (web-tab-frame-at tab))
                (* +web-sharpen-ms+ (/ internal-time-units-per-second 1000))))
    (let ((asked-at (web-tab-frame-at tab)) (zoom (web-tab-sent-zoom tab)))
      (setf (web-tab-capturing tab) t)
      (web-send tab "Page.captureScreenshot" (jobj "format" "jpeg" "quality" *web-quality*)
                (lambda (r)
                  (setf (web-tab-capturing tab) nil)
                  (let ((data (jget r "result" "data")))
                    (if (and data (= asked-at (web-tab-frame-at tab))
                             (= zoom (web-tab-sent-zoom tab)) (null (web-tab-pending tab)))
                        (setf (web-tab-pending tab) data (web-tab-pending-sharp tab) t)
                        ;; superseded: try again once the page is still
                        nil)))))))

(defun web-decode-pending (tab)
  "Decode TAB's newest frame, if one is waiting. -> T when the frame changed.
   base64 -> JPEG octets -> stb_image -> #x00RRGGBB pixels, the canvas's own format."
  (let ((data (shiftf (web-tab-pending tab) nil))
        (sharp (shiftf (web-tab-pending-sharp tab) nil)))
    (when data
      (let ((t0 (get-internal-real-time)))
        (multiple-value-bind (w h px) (lol.image:decode-image (base64-decode data) :orient nil)
          (when w
            ;; a zoomed page's screencast frame is CSS-sized: scale it up to the pane
            ;; (file:../doc/web-browser.org::#page-zoom-fills-pane); a screenshot is already device-sized
            (multiple-value-bind (tw th) (if sharp (values w h) (web-zoomed-size tab w h))
              (let ((soft (and (not sharp) (or (/= tw w) (/= th h)))))
                (when soft (setf px (web-upscale w h px tw th) w tw h th))
                ;; a sharp one a pixel or two short of the pane (rounding): pad it
                (let ((ww (web-tab-want-w tab)) (wh (web-tab-want-h tab)) (z (web-tab-sent-zoom tab)))
                  (when (and sharp (/= z 1) (<= 0 (- ww w) 2) (<= 0 (- wh h) 2)
                             (or (< w ww) (< h wh)))
                    (setf px (web-pad w h px ww wh) w ww h wh)))
                (setf (web-tab-soft tab) soft)
                (unless sharp (setf (web-tab-frame-at tab) (get-internal-real-time)))))
            (setf (web-tab-frame-w tab) w (web-tab-frame-h tab) h (web-tab-frame-px tab) px
                  (web-tab-last-frame-ms tab)
                  (round (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second))
            t))))))

(defun web-service ()
  "One turn: talk to Chrome, keep the visible tab streaming, decode its new frame.
   -> :REDRAW when the pane's chrome changed (redraw the browser), :FRAME when only
   the page's pixels did (WEB-PRESENT-FRAME can send just that rectangle), else NIL."
  (setf *web-pump-thread* sb-thread:*current-thread*)
  (let ((c *web-chrome*) (frame nil))
    (when c
      (when (or (eq (ignore-errors (cdp-pump c)) :eof) (not (chrome-alive-p c)))
        (web-chrome-gone)
        (return-from web-service :redraw))
      (loop for tid = (pop *web-adopt*) while tid
            do (unless (web-tab-by-target tid) (web-adopt-target tid) (setf *web-changed* t)))
      (web-collect-tabs)
      (let* ((vis (web-visible-tab)) (shown (web-shown-tabs vis)))
        ;; a page streams while its pane is on screen, and so does its DevTools,
        ;; which is drawn in the same pane
        (dolist (tab *web-tabs*)
          (when (eq (web-tab-state tab) :live)
            (web-sync-screencast tab (eq tab vis)))
          (let ((dt (web-tab-devtools tab)))
            (when (and dt (eq (web-tab-state dt) :live))
              (web-sync-screencast dt (eq tab vis)))))
        (dolist (tb shown)
          (web-heal-due tb)
          (web-keep-streaming tb)
          (when (web-tab-inspects tb) (web-devtools-find-window tb))
          (web-nudge tb) (web-sharpen tb)
          (when (web-decode-pending tb) (setf frame t)))
        ;; a picker the page asked for, shown now that no dispatch is running
        (loop for (tab payload ctx) = (pop *web-picks*)
              while tab
              do (when (and (member tab shown) (eq (web-tab-state tab) :live))
                   (web-pick tab payload ctx)
                   (setf *web-changed* t))))
      ;; links DevTools opened, each a tab of ours (WEB-DEVTOOLS-OPEN-LINK)
      (loop for url = (pop *web-open-links*) while url do (web-devtools-open-link url))
      ;; a call's questions, from ANY tab (a call goes on in the background); one
      ;; that must wait for the minibuffer stays first in line
      (loop while *web-media-asks*
            do (destructuring-bind (tab payload ctx) (first *web-media-asks*)
                 (if (or (not (eq (web-tab-state tab) :live))
                         (web-ask-media tab payload ctx))
                     (progn (pop *web-media-asks*) (setf *web-changed* t))
                     (return))))
      ;; a file chooser a page opened, asked about once the minibuffer is free
      (loop while *web-file-choosers*
            do (destructuring-bind (tab . ask) (first *web-file-choosers*)
                 (if (or (not (eq (web-tab-state tab) :live))
                         (web-upload-ask tab ask))
                     (progn (pop *web-file-choosers*) (setf *web-changed* t))
                     (return))))
      ;; the shared screen's changes, into its page
      (web-share-step))
    (web-reap-orphans)
    (cond ((shiftf *web-changed* nil) :redraw)
          (frame :frame))))

(defun web-js (expression &key (tab (web-visible-tab)) (timeout 10))
  "Evaluate the JavaScript EXPRESSION in TAB's page and return its value — for tests
   and the REPL. From the thread that reads the pipe this simply waits for the reply
   (CDP-EVAL); from any OTHER thread (the net REPL) reading the pipe would race the
   browser's loop, so it sends with a callback and waits for the loop to deliver it."
  (unless (and tab (web-tab-session tab) *web-chrome*) (error "no live web tab"))
  (if (or (null *web-pump-thread*) (eq *web-pump-thread* sb-thread:*current-thread*))
      (cdp-eval *web-chrome* (web-tab-session tab) expression :timeout timeout)
      (let ((box (list :waiting)))
        (cdp-send *web-chrome* "Runtime.evaluate"
                  (jobj "expression" expression "returnByValue" t "awaitPromise" t)
                  :session (web-tab-session tab)
                  :callback (lambda (r) (setf (car box) r)))
        (loop repeat (* timeout 50) while (eq (car box) :waiting) do (sleep 0.02))
        (when (eq (car box) :waiting) (error "no answer from the page in ~ds" timeout))
        (let ((r (car box)))
          (when (jget r "result" "exceptionDetails")
            (error "page script failed: ~a" (jget r "result" "exceptionDetails" "text")))
          (jget r "result" "result" "value")))))

(defun web-wait-fd ()
  "The fd the browser's poll should watch for us (Chrome's end of the pipe), or NIL."
  (and *web-chrome* (chrome-from-fd *web-chrome*)))

(defun web-timeout ()
  "How soon the loop must run WEB-SERVICE even with nothing to read: never (-1) when
   all is quiet — a frame or a title arrives on the pipe, which wakes the poll. A tab
   waiting to have its size synced needs a prompt second look, one waiting for its
   first frame a slower one, a zoomed page showing an upscaled frame one when it
   is due to be sharpened, and a loading page one per step of its strip (50 ms)."
  (let* ((vis (web-visible-tab))
         (base (web-timeout-1 vis)))
    (if (and vis (web-tab-loading vis))
        (if (minusp base) 50 (min base 50))
        base)))

(defun web-timeout-1 (vis)
  "WEB-TIMEOUT for everything but the loading strip."
  (if (some (lambda (tb)
              (and (eq (web-tab-state tb) :live)
                   (or (/= (web-tab-want-w tb) (web-tab-sent-w tb))
                       (/= (web-tab-want-h tb) (web-tab-sent-h tb))
                       (not (web-tab-screencasting tb)))))
            (web-shown-tabs vis))
      10
      (cond ((some (lambda (tb) (and (eq (web-tab-state tb) :live)
                                     (or (null (web-tab-frame-px tb))
                                         (web-tab-heal-due tb)         ; WEB-HEAL-DUE
                                         (and (web-tab-inspects tb)    ; WEB-DEVTOOLS-FIND-WINDOW
                                              (null (web-tab-window tb))))))
                   (web-shown-tabs vis))
             100)                      ; waiting for a first frame: see WEB-NUDGE
            ;; a shared screen's next update (WEB-SHARE-STEP)
            ((web-share-timeout))
            ;; a call's question or a file chooser waiting for the minibuffer
            ((or *web-media-asks* *web-file-choosers*) 100)
            ((and vis (web-tab-soft vis) (not (web-tab-capturing vis)))
             ;; a zoomed page showing an upscaled frame: wake when it is due to be
             ;; sharpened (WEB-SHARPEN)
             (max 1 (- +web-sharpen-ms+
                       (round (* 1000 (- (get-internal-real-time) (web-tab-frame-at vis)))
                              internal-time-units-per-second))))
            ((and vis (web-tab-devtools vis)) 500)   ; DevTools open: WEB-KEEP-STREAMING
            (t -1))))

;;; ---- reaping: PID 1's duty to Chrome's orphans --------------------------------
;;; When a process dies its children are re-parented to PID 1, and a dead child stays
;;; a ZOMBIE (a process-table entry holding its exit status) until its parent WAITs
;;; for it. SBCL's RUN-PROGRAM waits for the processes it started, and only those. A
;;; Chrome that runs outside a PID namespace (on the host there is no problem: the
;;; host's init reaps; in a container, the container's init does) can leave
;;; grandchildren — renderers, the zygote — to us. So: look at every waitable child
;;; WITHOUT reaping it (waitid with WNOWAIT), and reap it only if SBCL does not know
;;; it, so RUN-PROGRAM's own bookkeeping (exit codes) is never stolen from.

(sb-alien:define-alien-routine ("waitid" %web-waitid) sb-alien:int
  (idtype sb-alien:int) (id sb-alien:int) (info (* sb-alien:unsigned-char)) (options sb-alien:int))
(sb-alien:define-alien-routine ("waitpid" %web-waitpid) sb-alien:int
  (pid sb-alien:int) (status (* sb-alien:int)) (options sb-alien:int))

(defun web-reap-orphans ()
  "Reap every exited child SBCL did not start. -> how many. Only PID 1 inherits
   orphans, so elsewhere this finds nothing."
  (let ((n 0))
    (when (= 1 (sb-unix:unix-getpid))
      (sb-alien:with-alien ((info (sb-alien:array sb-alien:unsigned-char 128)))
        (loop
          (dotimes (i 128) (setf (sb-alien:deref info i) 0))
          ;; P_ALL (0), WEXITED (4) | WNOHANG (1) | WNOWAIT (#x01000000): peek only
          (when (minusp (%web-waitid 0 0 (sb-alien:cast info (* sb-alien:unsigned-char))
                                     (logior 4 1 #x01000000)))
            (return))
          ;; siginfo_t: si_pid is the int at byte 16 on x86-64; 0 = nobody waitable
          (let ((pid (logior (sb-alien:deref info 16) (ash (sb-alien:deref info 17) 8)
                             (ash (sb-alien:deref info 18) 16) (ash (sb-alien:deref info 19) 24))))
            (when (or (zerop pid)
                      (find pid (ignore-errors (symbol-value (find-symbol "*ACTIVE-PROCESSES*" "SB-IMPL")))
                            :key #'sb-ext:process-pid)
                      ;; a terminal's program (pty.lisp spawns those itself and waits
                      ;; for them, to show "exited with code N"; doc/terminal.org)
                      (and (fboundp 'pty-child-p) (funcall 'pty-child-p pid)))
              (return))                   ; nothing, or SBCL's own: its handler reaps it
            (%web-waitpid pid nil 1)
            (incf n)))))
    n))

;;; ---- drawing ---------------------------------------------------------------------

(defun web-bar-h () (+ (lol.canvas:font-ch *bfont*) 10))

(defun web-progress-h ()
  "The loading strip's height: a few pixels, more with a bigger font."
  (max 3 (floor (lol.canvas:font-ch *bfont*) 6)))

(defparameter +web-progress-period-ms+ 1200
  "How long the loading strip's bar takes to cross the pane once.")

(defun draw-web-progress (canvas tab)
  "The strip between the toolbar and the page. While TAB is LOADING — from
   Page.frameStartedLoading, which arrives within ~10 ms of the click, to
   frameStoppedLoading — a bar a third of the pane wide slides across it, its place
   taken from the last step's clock (WEB-TAB-PROGRESS-MS, moved on by
   WEB-LOOP-SERVICE), never from the clock now: whoever draws it between two steps
   (the pane, a repair, a fresh paint) draws the same picture. Chrome draws no such thing in headless (no window, no tab
   strip), and a page that keeps showing the old picture for the seconds a server
   takes to answer looked frozen. -> the strip's rect."
  (destructuring-bind (x y w h) (web-tab-progress-rect tab)
    (lol.canvas:fill-rect canvas x y w h *ui-bg*)
    (when (web-tab-loading tab)
      (let* ((ms (web-tab-progress-ms tab))
             (bw (max 20 (floor w 3)))
             ;; its centre crosses from the left edge to the right one, so at least
             ;; half of it always shows — the first picture too, drawn before any
             ;; step (MS 0), when a bar entering from off the edge showed nothing
             (bx (+ x (- (floor bw 2)) (floor (* w (mod ms +web-progress-period-ms+))
                                              +web-progress-period-ms+)))
             (x0 (max x bx)) (x1 (min (+ x w) (+ bx bw))))
        (when (> x1 x0)
          (lol.canvas:fill-rect canvas x0 y (- x1 x0) h *ui-accent*))))
    (list x y w h)))

(defun web-progress-due-p (tab)
  "Is TAB's strip loading and due a new picture (20 a second)?"
  (and tab (web-tab-loading tab) (web-tab-progress-rect tab)
       (>= (- (get-internal-real-time) (web-tab-progress-at tab))
           (floor internal-time-units-per-second 20))))

(defun draw-web-button (canvas label x y h enabled)
  "A text button; -> its right edge."
  (let* ((cw (lol.canvas:font-cw *bfont*))
         (w (+ 12 (* cw (length label)))))
    (lol.canvas:fill-rect canvas x y w h *ui-panel*)
    (lol.canvas:draw-rect canvas x y w h *ui-rule*)
    (lol.canvas:draw-string canvas *bfont* label (+ x 6) (+ y 5) (if enabled *ui-text* *ui-dim*))
    (+ x w)))

(defun draw-web-body (canvas pane x y w h)
  "Render a :WEB view: the toolbar, then the page's newest frame, scaled 1:1 — and,
   when DevTools is open, its frame beside the page's, the bar between them."
  (let* ((tab (web-tab-of pane))
         (bh (web-bar-h))
         (cw (lol.canvas:font-cw *bfont*))
         (gap 6) (bx x)
         (rects '()))
    ;; --- the toolbar: back, forward, reload or stop, the address ---
    (lol.canvas:fill-rect canvas x y w bh *ui-bg*)
    (flet ((button (key label enabled)
             (let ((x1 (draw-web-button canvas label bx (+ y 2) (- bh 4) enabled)))
               (push (list key bx x1) rects)
               (setf bx (+ x1 gap)))))
      (button :back "<" (web-can-go-p tab -1))
      (button :forward ">" (web-can-go-p tab 1))
      (if (web-tab-loading tab)
          (button :stop "stop" t)
          (button :reload "reload" t)))
    (let* ((ax bx) (aw (- (+ x w) ax))
           (url (web-tab-url tab))
           (secure (and (>= (length url) 8) (string-equal "https://" url :end2 8))))
      (lol.canvas:fill-rect canvas ax (+ y 2) aw (- bh 4) *ui-panel*)
      (lol.canvas:draw-rect canvas ax (+ y 2) aw (- bh 4) *ui-rule*)
      (lol.canvas:draw-string canvas *bfont*
                              (clip-text url (max 4 (floor (- aw 12) cw)))
                              (+ ax 6) (+ y 7) (if secure *ui-text* *ui-dim*))
      (push (list :address ax (+ ax aw)) rects))
    (setf (web-tab-bar-rects tab) rects (web-tab-bar-y tab) (cons y (+ y bh)))
    ;; --- the loading strip: still while the page is, a sliding bar while it loads ---
    (let ((sh (web-progress-h)))
      (setf (web-tab-progress-rect tab) (list x (+ y bh) w sh))
      (draw-web-progress canvas tab))
    ;; --- the page, and DevTools beside it when it is open ---
    (let* ((ay (+ y bh (web-progress-h))) (ah (- h bh (web-progress-h))))
      (setf (web-tab-area-rect tab) (list x ay w ah))
      (destructuring-bind ((px py pw ph) &optional dev bar) (web-split-area tab x ay w ah)
        (setf (web-tab-page-rect tab) (list px py pw ph)
              (web-tab-want-w tab) pw (web-tab-want-h tab) ph
              (web-tab-split-rect tab) bar)
        (flet ((show (tb placeholder)
                 (destructuring-bind (rx ry rw rh) (web-tab-page-rect tb)
                   (if (web-tab-frame-px tb)
                       (web-blit canvas tb)
                       (progn
                         (lol.canvas:fill-rect canvas rx ry rw rh !#FFFFFF)
                         (lol.canvas:draw-string canvas *bfont* placeholder (+ rx 12) (+ ry 12)
                                                 !#606060))))))
          (show tab (web-placeholder tab))
          (when dev
            (let ((dt (web-tab-devtools tab)))
              (setf (web-tab-page-rect dt) dev
                    (web-tab-want-w dt) (third dev) (web-tab-want-h dt) (fourth dev))
              (show dt (if (eq (web-tab-state dt) :live) "starting DevTools ..." "opening DevTools ...")))
            ;; the bar between them: drag it to share the area otherwise (WEB-DRAG)
            (destructuring-bind (bx by bw bhh) bar
              (lol.canvas:fill-rect canvas bx by bw bhh *ui-panel*)
              (if (eq *web-devtools-dock* :right)
                  (lol.canvas:fill-rect canvas (+ bx (floor bw 2)) by 1 bhh *ui-rule*)
                  (lol.canvas:fill-rect canvas bx (+ by (floor bhh 2)) bw 1 *ui-rule*))))))
      (setf x (first (web-tab-page-rect tab)) w (third (web-tab-page-rect tab)))
      ;; a status for this tab (an error, a crash) sits over the page's foot
      (let ((msg (or (web-tab-status tab)
                     (and (member *web-chrome-state* '(:failed)) *web-error*)))
            (py ay) (ph (fourth (web-tab-page-rect tab))))
        (when msg
          (lol.canvas:fill-rect canvas x (- (+ py ph) +bar-h+) w +bar-h+ *ui-hi*)  ; font-sized strip
          (lol.canvas:draw-string canvas *bfont* (clip-text msg (max 4 (floor (- w 12) cw)))
                                  (+ x 6) (+ (- (+ py ph) +bar-h+) (text-dy +bar-h+)) *ui-amber*))))))

(defparameter +web-split-bar+ 6 "The bar between a page and its DevTools, in pixels.")

(defun web-split-area (tab x y w h)
  "The page area X Y W H shared between TAB's page and its DevTools, if open ->
   ((page rect) devtools-rect bar-rect), or ((page rect)) alone. Each side keeps at
   least a fifth of the area, so neither can be dragged out of sight."
  (if (null (web-tab-devtools tab))
      (list (list x y w h))
      (let ((g +web-split-bar+))
        (if (eq *web-devtools-dock* :right)
            (let* ((dw (max (floor w 5) (min (- w (floor w 5)) (round (* w *web-devtools-share*)))))
                   (pw (max 1 (- w dw g))))
              (list (list x y pw h) (list (+ x pw g) y (- w pw g) h) (list (+ x pw) y g h)))
            (let* ((dh (max (floor h 5) (min (- h (floor h 5)) (round (* h *web-devtools-share*)))))
                   (ph (max 1 (- h dh g))))
              (list (list x y w ph) (list x (+ y ph g) w (- h ph g)) (list x (+ y ph) w g)))))))

(defmethod subject-signature ((s subj-web) pane)
  "What a web pane draws beyond the page's frame (which the service paints itself):
   the toolbar — back, forward, reload or stop, the address — and the placeholder or
   the status over the page's foot. When one of these changes the desk draws the pane
   again (poc/morphic.lisp)."
  (declare (ignore pane))
  (let* ((tab (subj-web-tab s)) (dt (web-tab-devtools tab)))
    (list (web-tab-url tab) (web-tab-loading tab) (web-tab-state tab) (web-tab-status tab)
          (web-can-go-p tab -1) (web-can-go-p tab 1) *web-chrome-state* *web-error*
          (null (web-tab-frame-px tab))
          ;; DevTools: open or not, where, how big, and its placeholder or frame
          (and dt (list (web-tab-state dt) (null (web-tab-frame-px dt))
                        *web-devtools-dock* *web-devtools-share*)))))

(defun web-placeholder (tab)
  "What an empty page area says while there is no frame yet."
  (case *web-chrome-state*
    (:off "Chrome is not running.")
    (:starting "starting Chrome ...")
    (:failed (or *web-error* "Chrome is not running."))
    (t (case (web-tab-state tab)
         ((:new :creating) "opening a tab ...")
         (:dead (or (web-tab-status tab) "this tab is closed — r reopens it"))
         (:crashed "the page crashed — r reloads it")
         (t (format nil "loading ~a ..." (web-tab-url tab)))))))

(defun web-blit (canvas tab)
  "Copy TAB's frame into the page rect: 1:1, top-left anchored, clipped; whatever the
   frame does not cover (it lags a resize by one frame) is page-white."
  (destructuring-bind (x y w h) (web-tab-page-rect tab)
    (let* ((fw (web-tab-frame-w tab)) (fh (web-tab-frame-h tab))
           (src (web-tab-frame-px tab))
           (cw (lol.canvas:canvas-w canvas))
           (cols (max 0 (min fw w (- cw x))))
           (rows (max 0 (min fh h (- (lol.canvas:canvas-h canvas) y)))))
      (declare (type (simple-array (unsigned-byte 32) (*)) src)
               (type fixnum fw cols rows cw x y))
      ;; through BLIT-PIXELS, so the copy honours the canvas's clip (a damage repair,
      ;; a window over the page — file:../doc/morphic.org::#canvas-clip-rectangle); row by row it is the same
      ;; REPLACE this used to do itself
      (lol.canvas:blit-pixels canvas src fw fh x y :w cols :h rows)
      (when (< cols w) (lol.canvas:fill-rect canvas (+ x cols) y (- w cols) h !#FFFFFF))
      (when (< rows h) (lol.canvas:fill-rect canvas x (+ y rows) cols (- h rows) !#FFFFFF)))))

(defparameter +web-selection-js+
  "(function(){var r=document,a=r.activeElement;
     while(a&&a.shadowRoot&&a.shadowRoot.activeElement){r=a.shadowRoot;a=r.activeElement;}
     if(a&&(a.tagName=='TEXTAREA'||a.tagName=='INPUT')&&typeof a.selectionStart=='number')
       return a.value.substring(a.selectionStart,a.selectionEnd);
     return String(r.getSelection?r.getSelection():window.getSelection());})()"
  "The page's selected text: the selection inside a focused text field (which
   getSelection() does not see), else the document's — or the shadow root's, when the
   focus is inside one: DevTools is built of web components, and its editors' text
   is selected in a shadow root that document.getSelection() does not reach.")

;;; ---- pickers: the popups headless Chrome draws where we cannot see them ---------
;;; A <select>'s list of options is not part of the PAGE. Chrome draws it as a
;;; separate POPUP WIDGET — on a desktop, a little borderless window of its own, so it
;;; can hang below the page's edge — with its own compositor frame. Page.startScreencast
;;; streams the page's frames only, so in a headless Chrome the popup opens (the
;;; <select> matches :open, and it takes the keys) and is never in a frame we get.
;;; Measured in the guest, 2026-10-13 (Chrome 148): after a real click the select
;;; matched :open, the screencast frame held 0 pixels of the popup's highlight blue,
;;; and Page.captureScreenshot — which does composite popups — held 2809
;;; (file:../doc/web-browser.org::#pickers-popups-screencast-cannot). <input type=color> is the same; date/time inputs and <datalist> open
;;; NOTHING headless — Chrome has no picker UI to show.
;;;
;;; So we draw them. A page script, installed into every document (Page.
;;; addScriptToEvaluateOnNewDocument, and once into the one already loaded), catches
;;; the gesture that would open a popup in the CAPTURE phase — before the page's own
;;; handlers, before Chrome's default action — cancels it, and reports the control
;;; through a BINDING: Runtime.addBinding puts a function on the page's window whose
;;; every call becomes a Runtime.bindingCalled event on our pipe, carrying one string.
;;; We show our own chooser (the right-button menu's card, poc/overlays.lisp:
;;; RUN-CHOOSER with kind :SELECT) or the minibuffer, and write the answer back with
;;; Runtime.evaluate IN THE SAME FRAME (the event names its execution context), firing
;;; the input and change events a real choice fires.

(defparameter +web-picker-js+
  "(function(){
if (window.__lolPickerInstalled) return;
window.__lolPickerInstalled = true;
/* element <-> small integer, so Lisp can name the control it answers about */
var ids = new WeakMap(), els = new Map(), next = 1;
function idOf(el){ var i = ids.get(el); if (!i) { i = next++; ids.set(el, i); }
  els.set(i, new WeakRef(el)); return i; }
/* the control's box in TOP-LEVEL viewport CSS px: up through same-origin frames,
   then the pinch-zoom of the visual viewport (1 here: we never pinch) */
function where(el){
  var r = el.getBoundingClientRect(), x = r.left, y = r.top, w = window;
  try { while (w.frameElement) {
    var f = w.frameElement.getBoundingClientRect(), cs = w.parent.getComputedStyle(w.frameElement);
    x += f.left + parseFloat(cs.borderLeftWidth) + parseFloat(cs.paddingLeft);
    y += f.top + parseFloat(cs.borderTopWidth) + parseFloat(cs.paddingTop);
    w = w.parent; } } catch (e) {}
  var vv = w.visualViewport, s = vv ? vv.scale : 1;
  return { x: (x - (vv ? vv.offsetLeft : 0)) * s, y: (y - (vv ? vv.offsetTop : 0)) * s,
           w: r.width * s, h: r.height * s };
}
function send(el, kind, extra){
  var m = where(el); m.kind = kind; m.id = idOf(el); m.value = el.value;
  for (var k in extra) m[k] = extra[k];
  try { window.__lolPicker(JSON.stringify(m)); } catch (e) {}
}
function selectable(el){ return el && el.tagName === 'SELECT' && !el.multiple && !el.disabled && !(el.size > 1); }
function options(el){
  var out = [];
  for (var i = 0; i < el.options.length; i++) {
    var o = el.options[i], g = o.parentNode && o.parentNode.tagName === 'OPTGROUP' ? o.parentNode : null;
    if (o.hidden) continue;
    out.push({ i: i, label: o.label || o.text, value: o.value,
               disabled: !!(o.disabled || (g && g.disabled)), group: g ? g.label : null });
  }
  return out;
}
function openSelect(el){ el.focus(); send(el, 'select', { sel: el.selectedIndex, options: options(el) }); }
var DATES = { date: 'yyyy-mm-dd', time: 'hh:mm', 'datetime-local': 'yyyy-mm-ddThh:mm',
              month: 'yyyy-mm', week: 'yyyy-Www' };
function pickerKind(el){
  if (!el || el.tagName !== 'INPUT' || el.disabled || el.readOnly) return null;
  if (el.type === 'color') return 'color';
  return DATES[el.type] ? 'date' : null;
}
/* A datalist's suggestions are browser UI, not page: headless they are invisible, and
   once typing opens them they swallow the arrow keys. Chrome only offers them to a
   FOCUSED input with a list attribute, so while one is focused the attribute is put
   aside (and put back on blur) and our own list stands in for Chrome's. */
function listOf(el){ return el.list || (el.__lolList ? document.getElementById(el.__lolList) : null); }
function hasList(el){ return el && el.tagName === 'INPUT' && !el.disabled && !el.readOnly && !!listOf(el); }
document.addEventListener('focusin', function(e){
  var t = e.target;
  if (t && t.tagName === 'INPUT' && t.getAttribute('list')) {
    t.__lolList = t.getAttribute('list'); t.removeAttribute('list'); }
}, true);
document.addEventListener('focusout', function(e){
  var t = e.target;
  if (t && t.__lolList) { t.setAttribute('list', t.__lolList); t.__lolList = null; }
}, true);
function openList(el){
  var v = el.value.toLowerCase(), out = [], all = listOf(el).options;
  for (var i = 0; i < all.length; i++) {
    var o = all[i], lab = o.label && o.label !== o.value ? o.value + '  ' + o.label : o.value;
    if (o.disabled) continue;
    if (!v || lab.toLowerCase().indexOf(v) >= 0) out.push({ i: i, label: lab, value: o.value, disabled: false, group: null });
  }
  if (!out.length) return false;
  send(el, 'datalist', { sel: -1, options: out }); return true;
}
/* the little arrow / calendar icon at the right end of the box */
function onIcon(el, e){ var r = el.getBoundingClientRect(); return e.clientX > r.right - Math.max(24, r.height); }
window.addEventListener('mousedown', function(e){
  if (e.button !== 0) return;
  var t = e.target, sel = t && t.closest ? t.closest('select') : null;
  if (selectable(sel)) { e.preventDefault(); openSelect(sel); return; }
  var k = pickerKind(t);
  if (k === 'color' || (k === 'date' && onIcon(t, e))) {
    e.preventDefault(); t.focus(); send(t, k, { type: t.type, format: DATES[t.type] || '#rrggbb' }); return; }
  if (hasList(t) && onIcon(t, e)) { t.focus(); if (openList(t)) e.preventDefault(); }
}, true);
/* a colour input opens its chooser on CLICK (activation), not on mousedown: that is
   cancelled too, or the invisible chooser opens anyway and swallows every key */
window.addEventListener('click', function(e){
  if (pickerKind(e.target) === 'color') e.preventDefault();
}, true);
window.addEventListener('keydown', function(e){
  var el = e.target, plain = !e.ctrlKey && !e.altKey && !e.metaKey;
  var opener = (e.altKey && (e.key === 'ArrowDown' || e.key === 'ArrowUp')) || e.key === 'F4';
  if (selectable(el) && (opener || (plain && (e.key === ' ' || e.key === 'Enter')))) {
    e.preventDefault(); openSelect(el); return; }
  var k = pickerKind(el);
  if (k && (opener || (k === 'color' && plain && (e.key === ' ' || e.key === 'Enter')))) {
    e.preventDefault(); send(el, k, { type: el.type, format: DATES[el.type] || '#rrggbb' }); return; }
  if (hasList(el) && (opener || (plain && e.key === 'ArrowDown')) && openList(el)) e.preventDefault();
}, true);
/* Lisp's answer: V is {index, value} for a list, {value} for a typed one */
window.__lolPickerApply = function(id, v){
  var r = els.get(id), el = r && r.deref();
  if (!el || !el.isConnected) return 'gone';
  if (el.tagName === 'SELECT') {
    var i = v.index;
    if (!(el.options[i] && el.options[i].value === v.value)) {
      i = -1; for (var j = 0; j < el.options.length; j++) if (el.options[j].value === v.value) { i = j; break; } }
    if (i < 0) return 'gone';
    el.focus();
    if (el.selectedIndex === i) return 'same';
    el.selectedIndex = i;
  } else {
    var before = el.value;
    el.value = v.value;
    if (v.value !== '' && el.value.toLowerCase() !== String(v.value).toLowerCase()) { el.value = before; return 'invalid'; }
    el.focus();
    if (el.value === before) return 'same';
  }
  el.dispatchEvent(new Event('input', { bubbles: true, composed: true }));
  el.dispatchEvent(new Event('change', { bubbles: true }));
  return 'ok';
};
})();"
  "The page script behind the pickers (see the section's header). Plain JavaScript in
   the page's own world, written to be read: the capture-phase listeners on WINDOW run
   before any of the page's, and only cancel the gestures that would open a popup.")

(defun web-picker-setup (tab)
  "Give TAB's page the binding and the script — for every document it will load, and
   for the one it already has (an adopted popup was loading before we attached)."
  (let ((s (web-tab-session tab)) (c *web-chrome*))
    ;; Runtime.bindingCalled is an event of the Runtime domain, and like every
    ;; domain's events it is only sent once the domain is enabled (without this the
    ;; script ran, cancelled the click, and its report went nowhere — the first run
    ;; of tests/host/web-test.lisp's picker checks). The cost: an executionContextCreated
    ;; per frame and a consoleAPICalled per console.log, which WEB-EVENT ignores.
    (cdp-send c "Runtime.enable" nil :session s)
    (cdp-send c "Runtime.addBinding" (jobj "name" +web-picker-binding+) :session s)
    (cdp-send c "Page.addScriptToEvaluateOnNewDocument" (jobj "source" +web-picker-js+) :session s)
    (cdp-send c "Runtime.evaluate" (jobj "expression" +web-picker-js+) :session s)))


;;; ---- the pointer's shape (file:../doc/web-browser.org::#pointer-s-shape-follows) ------------------------------
;;; A page says how the pointer should look over each of its parts — CSS cursor:
;;; pointer over a link or a button, text over what a click would select — and a
;;; desktop browser draws it. Headless Chrome works it out and draws nothing (it has
;;; no pointer), and the DevTools protocol has no event that tells. So the page does:
;;; on every mousemove (ours, WEB-HOVER's Input.dispatchMouseEvent) a capture-phase
;;; listener reads the cursor of the element under the pointer and, when it differs
;;; from the last, reports it through a binding. CSS "auto" — most of a page — is
;;; resolved as Chrome resolves it: the I-beam over an editable field or over a
;;; text node, the arrow elsewhere. We draw three shapes (fb-browser.lisp's
;;; *CURSOR-SHAPES*): the arrow, the hand, the I-beam; the rest of CSS's cursors
;;; (move, wait, resize ...) are the arrow. A cross-site frame inside the page has
;;; no script of ours (we do not attach to it): over it the shape stays as it was.

(defparameter +web-cursor-js+
  "(function(){
if (window.__lolCursorInstalled) return;
window.__lolCursorInstalled = true;
var last = '';
/* we lost track (the pointer came back, another tab was shown, a report went to an
   old handler): the next move reports whatever it finds */
window.__lolCursorReset = function(){ last = ''; };
function overText(ev){
  var r = document.caretRangeFromPoint && document.caretRangeFromPoint(ev.clientX, ev.clientY);
  if (!r || r.startContainer.nodeType !== 3) return false;
  /* the caret lands in the nearest text even from blank space: is the point ON it? */
  var whole = document.createRange();
  whole.selectNodeContents(r.startContainer);
  var rs = whole.getClientRects();
  for (var i = 0; i < rs.length; i++) {
    var q = rs[i];
    if (ev.clientX >= q.left && ev.clientX <= q.right && ev.clientY >= q.top && ev.clientY <= q.bottom)
      return true;
  }
  return false;
}
function cursorAt(ev){
  var el = ev.target;
  if (!el || el.nodeType !== 1) return 'default';
  var c = getComputedStyle(el).cursor;
  if (c && c !== 'auto') return c;
  if (el.isContentEditable || el.tagName === 'TEXTAREA') return 'text';
  if (el.tagName === 'INPUT' && /^(text|search|email|url|tel|password|number)$/.test(el.type)) return 'text';
  return overText(ev) ? 'text' : 'default';
}
document.addEventListener('mousemove', function(ev){
  var c = cursorAt(ev);
  if (c !== last) { last = c; try { window.__lolCursor(c); } catch (e) {} }
}, true);
})();"
  "The page script that reports the CSS cursor under the pointer (see above).")

(defvar *web-cursor* :arrow
  "The shape the page under the pointer last asked for: :arrow :hand or :text.")
(defvar *web-pointer-on-page* nil
  "The tab whose page the pointer was over at the last move, or NIL (off every page).")

(defun web-cursor-setup (tab)
  "Give TAB's page the cursor binding and script, as the pickers' (Runtime is
   enabled by WEB-PICKER-SETUP, which runs first)."
  (let ((s (web-tab-session tab)) (c *web-chrome*))
    (cdp-send c "Runtime.addBinding" (jobj "name" +web-cursor-binding+) :session s)
    (cdp-send c "Page.addScriptToEvaluateOnNewDocument" (jobj "source" +web-cursor-js+) :session s)
    (cdp-send c "Runtime.evaluate" (jobj "expression" +web-cursor-js+) :session s)))

(defun web-cursor-shape (css)
  "Our pointer shape for the CSS cursor CSS."
  (cond ((equal css "pointer") :hand)
        ((member css '("text" "vertical-text") :test #'equal) :text)
        (t :arrow)))

(defun web-show-cursor (shape)
  "Draw the pointer as SHAPE (fb-browser.lisp's SET-CURSOR-SHAPE; absent on the host)."
  (when (fboundp 'set-cursor-shape) (funcall 'set-cursor-shape shape)))

(defun web-cursor (tab css)
  "TAB's page reports CSS as the cursor under the pointer: draw it, if that page is
   the one under the pointer."
  (when (and (eq tab *web-pointer-on-page*) (stringp css))
    (setf *web-cursor* (web-cursor-shape css))
    (web-show-cursor *web-cursor*)))

(defun web-pick-anchor (tab msg)
  "The rectangle of the control MSG reports in TAB -> (values x y w h), from its
   CSS-pixel box: the page's origin plus CSS px times *WEB-ZOOM*, the same mapping
   WEB-PAGE-POINT inverts. In the coordinates TAB's page was drawn in."
  (destructuring-bind (px py pw ph) (or (web-tab-page-rect tab) (list 0 0 0 0))
    (declare (ignore pw ph))
    (flet ((n (k) (let ((v (jget msg k))) (if (realp v) v 0))))
      (values (round (+ px (* *web-zoom* (n "x"))))
              (round (+ py (* *web-zoom* (n "y"))))
              (round (* *web-zoom* (n "w")))
              (round (* *web-zoom* (n "h")))))))

(defun web-pick-entries (msg)
  "MSG's options as chooser entries: the label, the <optgroup> as the section, dim
   and unpickable when disabled, the current one :SELECTED. The entry's :ACTION is the
   (index . value) to write back."
  (loop for o across (or (jget msg "options") #())
        for i = (jget o "i")
        for group = (jget o "group")
        collect (list :label (let ((l (jget o "label"))) (if (stringp l) l ""))
                      :action (cons i (jget o "value"))
                      :group (and (stringp group) group)
                      :disabled (eq (jget o "disabled") t)
                      :selected (eql i (jget msg "sel")))))

(defun web-pick-apply (tab ctx id answer)
  "Write ANSWER (a JOBJ: index and value, or value alone) to control ID, in the frame
   whose execution context is CTX. The page answers ok / same / invalid / gone."
  (web-send tab "Runtime.evaluate"
            (apply #'jobj "expression"
                   (format nil "window.__lolPickerApply(~d, ~a)" id (json-string answer))
                   "returnByValue" t
                   (and ctx (list "contextId" ctx)))
            (lambda (r)
              (let ((v (jget r "result" "result" "value")))
                (cond ((equal v "invalid")
                       (setf *browser-status* "the page refused that value"))
                      ((not (member v '("ok" "same") :test #'equal))
                       (setf *browser-status* "that control has gone from the page")))
                (setf *web-changed* t)))))

(defun web-press ()
  "The press sent into a page whose release has not been sent yet — the hand's, while
   the button is held (shell.lisp's HAND-PRESS): a plist (:TAB :CX :CY :COUNT :MODS),
   or NIL."
  (let ((p (hand-press))) (and (eq (first p) :web) (rest p))))

(defun take-web-press ()
  "The pending web press (WEB-PRESS), taken off the hand: it is being released now."
  (let ((p (web-press)))
    (when p (setf (hand-press) nil))
    p))

(defun web-finish-press ()
  "The press that opened a picker has not been released to the page yet (the button
   is still down while the chooser comes up, and the chooser will eat its release):
   send the release now, so the page does not think the button is held."
  (let ((p (take-web-press)))
    (when p
      (web-mouse (getf p :tab) "mouseReleased" (getf p :cx) (getf p :cy) :button "left"
                 :count (getf p :count) :mods (getf p :mods)))))

(defun web-pick (tab payload ctx)
  "Show the picker the page asked for (PAYLOAD, the JSON string the script sent from
   execution context CTX), and write back what is chosen."
  (let* ((msg (ignore-errors (read-json (coerce payload 'simple-string))))
         (kind (jget msg "kind"))
         (id (jget msg "id")))
    (when (and msg (integerp id))
      (web-finish-press)
      (multiple-value-bind (x y w h) (web-pick-anchor tab msg)
        (cond
          ((member kind '("select" "datalist") :test #'equal)
           (let ((entries (web-pick-entries msg)))
             (cond
               ((null entries) (setf *browser-status* "that list has no options"))
               ((null *chooser*) (setf *browser-status* "no menus on this backend"))
               (t (let ((e (let ((*menu-width* (max w 60)))
                             (funcall *chooser* :select entries x (+ y h)))))
                    (when e
                      (web-pick-apply tab ctx id (jobj "index" (car (getf e :action))
                                                       "value" (cdr (getf e :action))))))))))
          ;; colour, date, time: Chrome has no picker to show (date) or shows one we
          ;; cannot see (colour); the value is a short string, so the minibuffer asks
          ((member kind '("color" "date") :test #'equal)
           (let ((format (or (jget msg "format") "")) (type (or (jget msg "type") kind)))
             (minibuffer-read (format nil "~a (~a): " type format)
                              (lambda (text)
                                (web-pick-apply tab ctx id (jobj "value" (string-trim " " text))))
                              :initial (let ((v (jget msg "value"))) (if (stringp v) v ""))
                              :hint "Enter sets it · C-g leaves it"))))))))

;;; ---- uploads: <input type=file> (file:../doc/web-browser.org::#uploads-file-inputs) ----------
;;; A click on a file input makes a desktop browser open its file dialog. Headless
;;; Chrome has none, so WEB-TAB-SETUP asks it to INTERCEPT the chooser instead
;;; (Page.setInterceptFileChooserDialog): the click then becomes an event,
;;; Page.fileChooserOpened, naming the input by its backendNodeId and saying whether
;;; it takes one file or several. We ask in the minibuffer, and answer with
;;; DOM.setFileInputFiles — the input's FileList set, its input and change events
;;; fired, exactly as if a person had chosen in a dialog. Answering nothing (C-g) is
;;; a cancelled dialog: the input keeps what it had.
;;;
;;; The prompt is a small file dialog: it has a CURRENT FOLDER (where the last upload
;;; came from, else ~), lists it in the candidate panel, and a name typed without a
;;; leading / or ~ is taken inside it. Enter on a folder walks into it; Enter on a
;;; file chooses it. An input with `multiple` keeps asking — each file chosen is added,
;;; a pattern with * or ? adds every file it matches, and Enter on an empty line sends
;;; them all. One with `webkitdirectory` wants a FOLDER: Enter on an empty line sends
;;; the current one. The input's `accept` (image/*, .pdf) narrows the panel, never
;;; what may be typed: the page checks what it gets anyway.
;;;
;;; PATHS. Chrome runs in its container (doc/containers.org), whose root is the
;;; host's Debian; it shares only /home, /tmp, /dev and /sys with us. The panel already
;;; lists everything else from Chrome's root (WEB-PATH-CANDIDATES), so what is typed is
;;; a path as CHROME sees it, and WEB-UPLOAD-PATHS gives the name we check it under.

(defvar *web-upload-dir* nil
  "The folder the last upload came from, as typed (\"~/Pictures/\"): the next file
   chooser opens there.")

(defun web-file-chooser-opened (tab params)
  "Page.fileChooserOpened: read the input's `accept` and `webkitdirectory` (the event
   carries neither) and queue the question for WEB-SERVICE. Asynchronous — two round
   trips through callbacks, so the pipe's dispatch never waits."
  (let ((c *web-chrome*) (s (web-tab-session tab))
        (node (jget params "backendNodeId"))
        (multiple (equal (jget params "mode") "selectMultiple")))
    (flet ((queue (&optional accept folder)
             (setf *web-file-choosers*
                   (append *web-file-choosers*
                           (list (list tab :node node :multiple multiple
                                            :accept (and (stringp accept) (plusp (length accept)) accept)
                                            :folder folder)))
                   *web-changed* t)))
      (if (not (integerp node))
          (setf *browser-status* "the page opened a file chooser without its input")
          (cdp-send c "DOM.resolveNode" (jobj "backendNodeId" node "objectGroup" "lol-upload")
                    :session s
                    :callback
                    (lambda (r)
                      (let ((obj (jget r "result" "object" "objectId")))
                        (if (not (stringp obj))
                            (queue)
                            (cdp-send c "Runtime.callFunctionOn"
                                      (jobj "objectId" obj "returnByValue" t
                                            "functionDeclaration"
                                            "function(){return [this.accept||'', !!this.webkitdirectory]}")
                                      :session s
                                      :callback
                                      (lambda (r)
                                        (let ((v (jget r "result" "result" "value")))
                                          (queue (jget v 0) (eq (jget v 1) t))
                                          (cdp-send c "Runtime.releaseObjectGroup"
                                                    (jobj "objectGroup" "lol-upload") :session s))))))))))))

;;; `accept` is a comma-separated list of extensions (.png) and media types
;;; (image/png, image/*). Extensions we compare as they are; a media type needs the
;;; file's type, which we guess from its extension with the short table below —
;;; enough for the panel, and a file it does not know is simply not shown.
(defparameter +web-media-types+
  '(("png" . "image/png") ("jpg" . "image/jpeg") ("jpeg" . "image/jpeg") ("gif" . "image/gif")
    ("webp" . "image/webp") ("svg" . "image/svg+xml") ("bmp" . "image/bmp") ("ico" . "image/x-icon")
    ("avif" . "image/avif") ("tif" . "image/tiff") ("tiff" . "image/tiff") ("heic" . "image/heic")
    ("mp4" . "video/mp4") ("webm" . "video/webm") ("mkv" . "video/x-matroska") ("mov" . "video/quicktime")
    ("ogv" . "video/ogg") ("avi" . "video/x-msvideo")
    ("mp3" . "audio/mpeg") ("wav" . "audio/wav") ("ogg" . "audio/ogg") ("oga" . "audio/ogg")
    ("flac" . "audio/flac") ("m4a" . "audio/mp4") ("opus" . "audio/opus") ("aac" . "audio/aac")
    ("txt" . "text/plain") ("md" . "text/markdown") ("csv" . "text/csv") ("html" . "text/html")
    ("htm" . "text/html") ("css" . "text/css") ("js" . "text/javascript") ("xml" . "text/xml")
    ("json" . "application/json") ("pdf" . "application/pdf") ("zip" . "application/zip")
    ("gz" . "application/gzip") ("tar" . "application/x-tar")
    ("doc" . "application/msword")
    ("docx" . "application/vnd.openxmlformats-officedocument.wordprocessingml.document")
    ("xlsx" . "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet")
    ("odt" . "application/vnd.oasis.opendocument.text"))
  "File extension -> media type, for matching an input's `accept` (WEB-ACCEPT-P).")

(defun web-accept-p (accept name)
  "Does the file NAME match the input's ACCEPT list? Always true without one."
  (or (null accept)
      (let* ((dot (position #\. name :from-end t))
             (ext (and dot (string-downcase (subseq name (1+ dot)))))
             (type (and ext (cdr (assoc ext +web-media-types+ :test #'string=)))))
        (some (lambda (tok)
                (let ((tok (string-downcase (string-trim " " tok))))
                  (cond ((zerop (length tok)) nil)
                        ((char= (char tok 0) #\.) (and ext (string= tok (subseq name dot)) t))
                        ((and type (> (length tok) 2) (string= "/*" tok :start2 (- (length tok) 2)))
                         (let ((major (subseq tok 0 (1- (length tok)))))   ; "image/"
                           (and (>= (length type) (length major)) (string= major type :end2 (length major)))))
                        (t (equal tok type)))))
              (split-string-on accept #\,)))))

(defun split-string-on (string char)
  (loop with start = 0
        for i = (position char string :start start)
        collect (subseq string start i)
        while i do (setf start (1+ i))))

(defun web-glob-p (name) (or (find #\* name) (find #\? name)))

(defun web-glob-match-p (pattern name &optional (p 0) (n 0))
  "Shell-style: * any run of characters, ? any one; a leading dot must be typed."
  (cond ((= p (length pattern)) (= n (length name)))
        ((char= (char pattern p) #\*)
         (loop for k from n to (length name)
                 thereis (web-glob-match-p pattern name (1+ p) k)))
        ((= n (length name)) nil)
        ((or (char= (char pattern p) #\?) (char= (char pattern p) (char name n)))
         (web-glob-match-p pattern name (1+ p) (1+ n)))))

(defun web-upload-query (cwd text)
  "TEXT as a path query: as it is when it starts with / or ~, else inside CWD."
  (if (and (plusp (length text)) (member (char text 0) '(#\/ #\~)))
      text
      (concatenate 'string cwd text)))

(defun web-query-folder (query)
  "The folder part of a path QUERY, with its slash: \"~/a/\" for \"~/a/b.png\"."
  (let ((i (position #\/ query :from-end t)))
    (if i (subseq query 0 (1+ i)) "~/")))

(defun web-upload-paths (query)
  "A path QUERY (as typed, in Chrome's view) -> (values OURS CHROME): the absolute
   path we check it under, and the one Chrome is told. See the section's PATHS."
  (let* ((abs (let ((e (web-expand-path query)))
                (if (and (> (length e) 1) (char= (char e (1- (length e))) #\/))
                    (string-right-trim "/" e) e)))
         (root (web-chrome-root)))
    (cond ((null root) (values abs abs))
          ((and (> (length abs) (length root)) (string= root abs :end2 (length root))
                (char= (char abs (length root)) #\/))
           (values abs (subseq abs (length root))))   ; /mnt/host/x typed: Chrome's /x
          ((web-shared-path-p abs) (values abs abs))
          (t (values (concatenate 'string root abs) abs)))))

(defun web-upload-ask (tab ask &optional chosen cwd (initial ""))
  "Ask for the file(s) the input ASK (a WEB-FILE-CHOOSERS plist) wants. CHOSEN are
   the Chrome paths picked so far (a `multiple` input), CWD the prompt's folder.
   -> NIL when it must wait (the minibuffer is busy), else T."
  (when *minibuffer* (return-from web-upload-ask nil))
  (destructuring-bind (&key node multiple accept folder) ask
    (declare (ignore node))
    (let ((cwd (or cwd *web-upload-dir* "~/")))
      (web-asking tab)
      (minibuffer-read
       (format nil "~a~@[ (~a)~] in ~a~@[ — ~a~]: "
               (cond (folder "upload a folder") (multiple "upload files") (t "upload a file"))
               accept cwd
               (and chosen (format nil "~d chosen: ~{~a~^, ~}" (length chosen)
                                   (mapcar #'path-name (last chosen 3)))))
       (lambda (text) (web-upload-answer tab ask chosen cwd (string-trim " " text)))
       :initial initial
       :completer (lambda (text)
                    (let ((q (web-upload-query cwd (string-trim " " text))))
                      (if (path-query-p q) (complete-path-query q :home (home-directory)) text)))
       :candidates (lambda (text)
                     (let ((q (web-upload-query cwd (string-trim " " text))))
                       (when (and (path-query-p q) (not (web-glob-p (path-name q))))
                         (multiple-value-bind (cands title) (web-path-candidates q)
                           (values (remove-if-not
                                    (lambda (c)
                                      (if (equal (getf c :group) "Folders")
                                          t
                                          (and (not folder) (web-accept-p accept (getf c :label)))))
                                    cands)
                                   title)))))
       :hint (cond (folder "Enter on a folder goes in · Enter on an empty line sends this one · C-g cancels")
                   (multiple "Enter adds a file · *.png adds many · Enter on an empty line sends · C-g cancels")
                   (t "Enter chooses · Tab completes · a folder goes in · C-g cancels"))
       :sticky t
       :on-cancel (lambda ()
                    (web-asking tab nil)
                    (setf *browser-status* "upload cancelled: the page got no file")))
      t)))

(defun web-upload-answer (tab ask chosen cwd text)
  "What was typed (or the row taken) at the upload prompt: send, walk into a folder,
   add to CHOSEN, or ask again saying why."
  (destructuring-bind (&key node multiple accept folder) ask
    (declare (ignore accept))
    (labels ((again (&key (chosen chosen) (cwd cwd) (initial "") why)
               (when why (setf *browser-status* why))
               (web-upload-ask tab ask chosen cwd initial))
             (send (paths)
               (setf *web-upload-dir* cwd)
               (web-upload-send tab node paths)))
      (let* ((query (web-upload-query cwd text))
             (here (web-query-folder query)))
        (cond
          ;; Enter on an empty line: done
          ((zerop (length text))
           (cond (folder (send (list (nth-value 1 (web-upload-paths cwd)))))
                 (chosen (send chosen))
                 (t (again :why "choose a file (Enter), or C-g to cancel"))))
          ;; a pattern: every file in its folder that matches
          ((web-glob-p (path-name query))
           (let* ((dir (nth-value 0 (web-upload-paths here)))
                  (names (sort (loop for e in (ignore-errors (list-directory dir))
                                     for name = (fentry-name e)
                                     when (and (eq (followed-type (path-join dir name)) :file)
                                               (or (char= (char (path-name query) 0) #\.)
                                                   (not (hidden-name-p name)))
                                               (web-glob-match-p (path-name query) name))
                                       collect name)
                               #'string<))
                  (paths (mapcar (lambda (n) (nth-value 1 (web-upload-paths (concatenate 'string here n))))
                                 names)))
             (cond ((null paths) (again :initial text :why (format nil "no file matches ~a" query)))
                   (folder (again :why "this input takes a folder"))
                   (multiple (again :chosen (append chosen paths) :cwd here))
                   ((null (rest paths)) (setf cwd here) (send paths))
                   (t (again :initial text
                             :why (format nil "~a matches ~d files; this input takes one"
                                          query (length paths)))))))
          (t
           (multiple-value-bind (ours chrome) (web-upload-paths query)
             (case (followed-type ours)
               (:directory (again :cwd (if (char= (char query (1- (length query))) #\/)
                                           query (concatenate 'string query "/"))))
               (:file (cond (folder (again :why "this input takes a folder: Enter on an empty line sends the one you are in"))
                            (multiple (again :chosen (append chosen (list chrome)) :cwd here))
                            (t (setf cwd here) (send (list chrome)))))
               (t (again :initial text :why (format nil "no such file: ~a" query)))))))))))

(defun web-upload-send (tab node paths)
  "Set the input NODE's files to PATHS (Chrome's view): DOM.setFileInputFiles fires
   its input and change events as a person's choice would."
  (web-asking tab nil)
  (when (and *web-chrome* (web-tab-session tab))
    (cdp-send *web-chrome* "DOM.setFileInputFiles"
              (jobj "files" (coerce paths 'vector) "backendNodeId" node)
              :session (web-tab-session tab)
              :callback (lambda (r)
                          (setf *browser-status*
                                (if (jget r "error")
                                    (format nil "upload refused: ~a" (jget r "error" "message"))
                                    (format nil "the page has ~{~a~^, ~}" (mapcar #'path-name paths)))
                                *web-changed* t)))))

;;; ---- the inspector: Chrome's own DevTools, beside the page (file:../doc/web-browser.org::#inspector-devtools) ----
;;; Chrome can open its DevTools for a page with no window and no debugging port:
;;; Target.openDevTools (measured on Chrome 148, --headless=new) answers with a new
;;; target whose page IS the DevTools frontend (devtools://devtools/bundled/
;;; devtools_app.html), already connected to the page through Chrome's own embedder
;;; channel. To us it is one more page: we attach to it, stream it and send it input
;;; exactly as we do a web page, and draw it in the same pane, beside the page it
;;; inspects (WEB-SPLIT-AREA). Both stream at once: the frontend lives in a window of
;;; its own, so it never takes the page's place as its window's foreground page
;;; (WEB-ACTIVATE explains why that would matter).
;;;
;;; The frontend expects to be inside a desktop Chrome, so three things are set from
;;; a script it runs (+WEB-DEVTOOLS-JS+), once its main view exists:
;;;   - UNDOCKED. It opens docked, leaving blank the part of its window where a
;;;     desktop Chrome draws the page over it; undocked it fills its window, and the
;;;     page is drawn by us instead.
;;;   - SOFT MENUS. A right-click asks the embedder for a native menu, which headless
;;;     Chrome never draws; the frontend's own in-page menus are drawn in its frames.
;;;   - COPY and OPEN. "Copy as cURL" and friends hand their text to the embedder's
;;;     copyText, and a link to openInNewTab: both are pointed at our bindings, so
;;;     the text lands in OUR clipboard and the link in a new web tab.
;;; These reach into the frontend's modules (ui/legacy/legacy.js), which are not an
;;; API: a later Chrome may move them, and then DevTools opens docked, with native
;;; menus — usable, but half blank. The script tries for 20 s and gives up quietly.

(defparameter +web-devtools-js+
  "(function(){
 if (window.__lolDevtools) return;
 var hook = function () {
   var H = window.InspectorFrontendHost; if (!H) return;
   H.copyText = function (t) { if (window.__lolCopy) window.__lolCopy(String(t == null ? '' : t)); };
   H.openInNewTab = function (u) { if (window.__lolOpen) window.__lolOpen(String(u)); };
 };
 var ready, tries = 0;
 window.__lolDevtools = new Promise(function (r) { ready = r; });
 var go = function () {
   import('./ui/legacy/legacy.js').then(function (m) {
     var I = m.InspectorView.InspectorView;
     if (!(I.maybeGetInspectorViewInstance && I.maybeGetInspectorViewInstance())) {
       if (++tries < 400) setTimeout(go, 50); return; }
     m.ContextMenu.ContextMenu.useSoftMenu = true;
     m.DockController.DockController.instance().setDockSide('undocked');
     hook(); ready(m);
   }, function () { if (++tries < 400) setTimeout(go, 50); });
 };
 go();
})()"
  "Run in the DevTools frontend: undock it, use its own menus, and hand copies and
   links to us — once its main view exists (see the section's comment).")

(defun web-in-rect-p (rect x y)
  (and rect (destructuring-bind (rx ry rw rh) rect
              (and (<= rx x (+ rx rw -1)) (<= ry y (+ ry rh -1))))))

(defun web-tab-at (tab x y)
  "What is at X,Y of TAB's pane: its DevTools when that is open there, else TAB."
  (let ((dt (web-tab-devtools tab)))
    (if (and dt (web-in-rect-p (web-tab-page-rect dt) x y)) dt tab)))

(defun web-shown-tabs (vis)
  "The tabs drawn in the pane on screen: VIS's page, and its DevTools when open."
  (and vis (cons vis (let ((dt (web-tab-devtools vis))) (and dt (list dt))))))

(defun web-inspect (tab &key search)
  "F12: open DevTools beside TAB's page, or close it. SEARCH (C-S-c): open it if
   needed and start picking an element in the page — the hover card is drawn in the
   page's own frames, a click selects the element in DevTools."
  (let ((dt (web-tab-devtools tab)))
    (cond ((not (and *web-chrome* (eq (web-tab-state tab) :live) (web-tab-target tab)))
           (setf *browser-status* "no page to inspect yet"))
          ((and dt (not search)) (web-devtools-close tab))
          (dt (setf (web-tab-devtools-focus tab) t)
              (web-devtools-action dt "elements.toggle-element-search"))
          (t (web-devtools-open tab search)))
    (setf *web-changed* t)))

(defun web-devtools-open (tab search)
  "Ask Chrome for DevTools on TAB, attach to it, set it up (WEB-DEVTOOLS-SETUP)."
  (let ((dt (%make-web-tab :url "devtools" :state :creating :inspects tab))
        (c *web-chrome*))
    (setf (web-tab-devtools tab) dt (web-tab-devtools-focus tab) t)
    (cdp-send c "Target.openDevTools" (jobj "targetId" (web-tab-target tab))
              :callback
              (lambda (r)
                (let ((tid (jget r "result" "targetId")))
                  (cond
                    ;; closed (F12 again, the tab gone) before Chrome answered
                    ((not (eq (web-tab-devtools tab) dt))
                     (when tid (cdp-send c "Target.closeTarget" (jobj "targetId" tid))))
                    ((null tid)
                     (web-devtools-forget tab)
                     (setf *browser-status* (format nil "Chrome would not open DevTools: ~a"
                                                    (jget r "error" "message"))))
                    (t
                     (setf (web-tab-target dt) tid)
                     (cdp-send c "Target.attachToTarget" (jobj "targetId" tid "flatten" t)
                               :callback
                               (lambda (r)
                                 (let ((sid (jget r "result" "sessionId")))
                                   (cond ((null sid) (web-devtools-close tab))
                                         (t (setf (web-tab-session dt) sid (web-tab-state dt) :live
                                                  *web-changed* t)
                                            (web-devtools-setup dt search)))))))))))))

(defun web-devtools-setup (dt search)
  "A freshly attached DevTools: the bindings and +WEB-DEVTOOLS-JS+ for this document
   and any it reloads into (Alt-R reloads the frontend), the pointer's shapes as on a
   page, and with SEARCH the element picker started."
  (let ((c *web-chrome*) (s (web-tab-session dt)))
    (cdp-send c "Page.enable" nil :session s)
    (cdp-send c "Runtime.enable" nil :session s)       ; for Runtime.bindingCalled
    (dolist (b (list +web-devtools-copy-binding+ +web-devtools-open-binding+ +web-cursor-binding+))
      (cdp-send c "Runtime.addBinding" (jobj "name" b) :session s))
    (dolist (js (list +web-devtools-js+ +web-cursor-js+))
      (cdp-send c "Page.addScriptToEvaluateOnNewDocument" (jobj "source" js) :session s)
      (cdp-send c "Runtime.evaluate" (jobj "expression" js) :session s))
    (setf (web-tab-sent-w dt) 0 (web-tab-screencasting dt) nil)
    (when search (web-devtools-action dt "elements.toggle-element-search"))))

(defun web-heal-stream (tab)
  "A frame of TAB came at the wrong size: say again what size we want. Only for a page
   with DevTools open, and DevTools itself. The frontend sets and clears device
   emulation through its own session as it works (opening the console was enough,
   measured on Chrome 148), and that resets the size of the view the screencast
   records to its window's (1280 x 713), while the page's layout keeps OUR viewport:
   innerWidth stays right, but each frame is then the whole window shrunk into the
   pane — the page at half size. A frame says how big the view was (its metadata's
   deviceWidth/Height): when that is not what we asked for, the size is sent again
   and the stream restarted (WEB-SYNC-SCREENCAST), at most once a second (WEB-HEAL-DUE),
   so a frame from before a resize cannot set off a loop."
  (when (and (or (web-tab-devtools tab) (web-tab-inspects tab))
             (plusp (web-tab-sent-w tab)))
    (let ((dw (jget (web-tab-meta tab) "deviceWidth")) (dh (jget (web-tab-meta tab) "deviceHeight"))
          (z (web-tab-sent-zoom tab)))
      (setf (web-tab-heal-due tab)
            (and (realp dw) (realp dh)
                 (or (> (abs (- dw (/ (web-tab-sent-w tab) z))) (+ 2 z))
                     (> (abs (- dh (/ (web-tab-sent-h tab) z))) (+ 2 z))))))))

(defun web-heal-due (tab)
  "WEB-SERVICE's half of WEB-HEAL-STREAM: re-size TAB's stream when its last frame was
   the wrong size and a second has passed since the last time. Run each turn, not
   when a frame comes, because a still page sends no more frames."
  (when (and (web-tab-heal-due tab)
             (> (- (get-internal-real-time) (web-tab-healed-at tab)) internal-time-units-per-second))
    (setf (web-tab-heal-due tab) nil
          (web-tab-healed-at tab) (get-internal-real-time)
          (web-tab-sent-w tab) 0)))

(defparameter +web-keepalive-ms+ 2000
  "With DevTools open, how long the page may send no frame before its stream is
   restarted (WEB-KEEP-STREAMING).")

(defun web-keep-streaming (tab)
  "TAB's page has DevTools open and has sent no frame for +WEB-KEEPALIVE-MS+: restart
   its stream (WEB-SYNC-SCREENCAST), which brings frames back. In about one test run
   in six, with DevTools open, a page stopped sending frames although it was visible,
   kept rendering (requestAnimationFrame fired) and changed; stopping and starting
   the screencast always revived it. Why it stops is not known — see
   file:../doc/web-browser.org::#inspector-devtools for what was ruled out — so this
   is a safety net: on a still page it costs a frame every two seconds, and only
   while DevTools is open."
  (when (and (web-tab-devtools tab) (eq (web-tab-state tab) :live) (web-tab-screencasting tab)
             (plusp (web-tab-sent-w tab))
             (> (- (get-internal-real-time) (max (web-tab-got-at tab) (web-tab-cast-at tab)))
                (* +web-keepalive-ms+ (/ internal-time-units-per-second 1000))))
    (setf (web-tab-sent-w tab) 0)))

(defun web-devtools-find-window (dt)
  "Until DevTools has a window of its own (it is undocked by +WEB-DEVTOOLS-JS+, once
   its view is ready: a moment after it opens), ask Chrome for it every 250 ms; once
   found, size it and stream it afresh (WEB-SYNC-SCREENCAST sizes it from then on)."
  (when (and (null (web-tab-window dt)) (eq (web-tab-state dt) :live) *web-chrome*
             (> (- (get-internal-real-time) (web-tab-window-asked-at dt))
                (floor internal-time-units-per-second 4)))
    (setf (web-tab-window-asked-at dt) (get-internal-real-time))
    (cdp-send *web-chrome* "Browser.getWindowForTarget" (jobj "targetId" (web-tab-target dt))
              :callback (lambda (r)
                          (let ((wid (jget r "result" "windowId")))
                            (when (and wid (null (web-tab-window dt)))
                              (setf (web-tab-window dt) wid
                                    (web-tab-sent-w dt) 0 *web-changed* t)))))))

(defun web-devtools-fit-window (dt w h)
  "Size DevTools' window to W x H (WEB-SYNC-SCREENCAST, as it sizes a page's viewport).
   Docked — until +WEB-DEVTOOLS-JS+ has run — it has no window of its own (Chrome
   answers \"Browser window not found\") and lives inside the page's, so a screencast
   of it was that whole window, the page's part blank. Undocked it is a 1280 x 800
   window (measured, Chrome 148): our viewport covered a corner of it and every frame
   came scaled down to fit, DevTools at half size. WEB-DEVTOOLS-FIND-WINDOW learns its
   id once it exists; until then this does nothing."
  (let ((wid (web-tab-window dt)))
    (when (and wid *web-chrome*)
      ;; placed clear of the page's window (at 10,10, the screen's size), never over it
      (cdp-send *web-chrome* "Browser.setWindowBounds"
                (jobj "windowId" wid
                      "bounds" (jobj "left" 20000 "top" 0
                                     "width" (max 100 w) "height" (max 100 h)))))))

(defun web-devtools-action (dt id)
  "Run DevTools' action ID (what its own key bindings run), once its view is ready."
  (web-send dt "Runtime.evaluate"
            (jobj "expression"
                  (format nil "(function f(n){ if (window.__lolDevtools) window.__lolDevtools.then(function (m) { m.ActionRegistry.ActionRegistry.instance().getAction(~a).execute(); }); else if (n < 100) setTimeout(function () { f(n + 1); }, 50); })(0)"
                          (js-string id)))))

(defun web-devtools-forget (tab)
  "TAB has no DevTools any more: the pane is the page's alone, and so are the keys."
  (when (web-tab-devtools tab)
    (setf (web-tab-devtools tab) nil (web-tab-devtools-focus tab) nil
          (web-tab-split-rect tab) nil *web-changed* t)))

(defun web-devtools-close (tab)
  "Close TAB's DevTools: its target, then the split."
  (let ((dt (web-tab-devtools tab)))
    (when dt
      (web-devtools-forget tab)
      (when (and *web-chrome* (web-tab-target dt))
        (ignore-errors (cdp-send *web-chrome* "Target.closeTarget"
                                 (jobj "targetId" (web-tab-target dt))))))))

(defun web-devtools-dock ()
  "C-S-d: DevTools to the right of the page, or below it."
  (setf *web-devtools-dock* (if (eq *web-devtools-dock* :right) :bottom :right)
        *web-changed* t
        *browser-status* (format nil "DevTools ~:[below~;on the right~]" (eq *web-devtools-dock* :right))))

(defun web-drag-split (tab x y)
  "The bar between TAB's page and its DevTools dragged to X,Y (pane coordinates)."
  (let ((area (web-tab-area-rect tab)))
    (when area
      (destructuring-bind (ax ay aw ah) area
        (let ((share (if (eq *web-devtools-dock* :right)
                         (/ (- (+ ax aw) x) (max 1 aw))
                         (/ (- (+ ay ah) y) (max 1 ah)))))
          (setf *web-devtools-share* (max 1/5 (min 4/5 share))
                *web-changed* t))))))

(defun web-right-press (pane x y)
  "A right-click at X,Y of web PANE. Over DevTools it is DevTools' own (its menus are
   drawn in its frames, +WEB-DEVTOOLS-JS+) -> T; over the page it is not ours to
   take -> NIL, and the environment's menu opens as on any pane."
  (let* ((tab (web-tab-of pane)) (dt (and tab (web-tab-at tab x y))))
    (when (and dt (not (eq dt tab)))
      (setf (web-tab-devtools-focus tab) t)
      (multiple-value-bind (cx cy) (web-page-point dt x y)
        (when cx
          (web-mouse dt "mousePressed" cx cy :button "right" :buttons 2 :count 1)
          (web-mouse dt "mouseReleased" cx cy :button "right" :count 1)))
      t)))

(defun web-devtools-copied (text)
  "DevTools copied TEXT (a selector, a request as cURL): into our clipboard."
  (when (and (stringp text) (plusp (length text)))
    (copy-to-clipboard text)
    (setf *browser-status* (format nil "copied ~a" (clip-text (substitute #\Space #\Newline text) 60))
          *web-changed* t)))

(defun web-devtools-open-link (url)
  "DevTools opened URL in a new tab: one of ours, in the background as Chrome does.
   Called by WEB-SERVICE once the dispatch that brought the URL is over, as the
   pickers' and the calls' questions are: opening a trail is not an event handler's
   business."
  (when (and (stringp url) (plusp (length url)))
    (web-new-tab url :focus nil)
    (setf *browser-status* (format nil "opened ~a in a new tab" url) *web-changed* t)))

;;; ---- calls: the microphone, the camera, sharing the screen (file:../doc/web-browser.org::#video-calls-google-meet) ---------------
;;; A video call (Google Meet) asks the browser for three things a desktop has and we
;;; must hand over on purpose:
;;;
;;; - SOUND. Chrome opens the card itself, through ALSA, once told which device
;;;   (WEB-CHROME-ARGV's --alsa-*-device): ALSA's "default" is the host's PipeWire,
;;;   which is not running here, and Chrome then fails with "Host is down".
;;; - PERMISSION for the microphone and camera. Chrome asks with a bubble in its
;;;   window, and headless has no window: an unanswered getUserMedia is simply
;;;   DENIED (measured, Chrome 148). So the page script below asks US first, through a
;;;   binding as the pickers do; we ask you in the minibuffer and grant the page's
;;;   origin with Browser.grantPermissions; then the page's own call goes through.
;;; - THE SCREEN. Chrome can only capture what it draws or a display it is shown, and
;;;   headless has neither: getDisplayMedia waits forever for a picker nobody sees.
;;;   So the page script answers getDisplayMedia ITSELF, with a canvas's stream, and
;;;   we paint our screen into that canvas: the rects each repair changed
;;;   (*FRAME-TAPS*, fb-browser.lisp) and the pointer, at most +WEB-SHARE-FPS+ times a
;;;   second. To Meet it is a screen like any other.
;;;
;;; A tab in a call is kept FOCUSED (Emulation.setFocusEmulationEnabled): it is
;;; rarely the tab on screen while you present, and a background page's timers run
;;; at about 1 Hz — measured, 5 ticks of a 100 ms interval in 5 s; with focus
;;; emulation 52. Its WebRTC frames keep flowing either way.

(defparameter +web-media-js+
  "(function(){
if (window.__lolMediaInstalled) return;
window.__lolMediaInstalled = true;
var md = navigator.mediaDevices;
if (!md) return;                  /* not a secure context: the page gets no media at all */
/* a question to Lisp, answered by __lolMediaAnswer(id, answer) */
var waiting = new Map(), next = 1;
function ask(msg){
  return new Promise(function(resolve){
    msg.id = next++; msg.origin = location.origin;
    waiting.set(msg.id, resolve);
    window.__lolMedia(JSON.stringify(msg));
  });
}
window.__lolMediaAnswer = function(id, answer){
  var r = waiting.get(id);
  if (r) { waiting.delete(id); r(answer); }
};
function denied(){ return new DOMException('Permission denied', 'NotAllowedError'); }
/* what the page did, for session.log: no answer, at most 100 lines a document,
   the first saying which document — only pages that touch the media are logged */
var notes = 0;
function note(what){
  if (notes++ >= 100) return;
  if (notes === 1) what = '(in ' + location.origin + location.pathname + ') ' + what;
  try {
    window.__lolMedia(JSON.stringify({kind: 'note', what: String(what).slice(0, 300),
                                      origin: location.origin, top: window === window.top}));
  } catch (e) {}
}
/* Wrapped on the PROTOTYPE, not on navigator.mediaDevices: a page can call
   MediaDevices.prototype.getUserMedia.call(...) and pass an instance property by */
var MD = MediaDevices.prototype;
/* the microphone and camera: ask first, then Chrome's own call (now granted) */
var gum = MD.getUserMedia;
MD.getUserMedia = function(c){
  c = c || {};
  var self = this;
  note('getUserMedia ' + JSON.stringify(c));
  return ask({kind: 'user', audio: !!c.audio, video: !!c.video}).then(function(ok){
    if (!ok) throw denied();
    return gum.call(self, c);
  }).then(function(s){
    note('getUserMedia ok: ' + s.getTracks().map(function(t){ return t.kind + ' ' + t.label; }).join(', '));
    return s;
  }, function(e){
    note('getUserMedia failed: ' + e.name + ' ' + e.message);
    throw e;
  });
};
/* the old callback forms, through the new one */
['getUserMedia', 'webkitGetUserMedia'].forEach(function(n){
  if (navigator[n]) navigator[n] = function(c, ok, fail){ md.getUserMedia(c).then(ok, fail); };
});
/* the screen: a canvas we paint, as a stream */
MD.getDisplayMedia = function(c){
  note('getDisplayMedia');
  return ask({kind: 'display'}).then(function(a){
    if (!a) throw denied();
    return share(a);
  });
};
/* What the page learns of its camera and microphone permissions. A site can have
   them BLOCKED in Chrome's profile (stored as a content setting when a request
   reached Chrome's own prompt, which headless cannot show, and was denied); a page
   that reads 'denied' then never calls getUserMedia (Meet shows its 'blocked'
   dialog). So the first 'denied' asks us — once a document, the camera and the
   microphone together — and after our grant the query is answered again: granted.
   A grant overrides the stored block, and the page's PermissionStatus fires
   'change' as well (measured, Chrome 148). */
if (window.Permissions) {
  var pq = Permissions.prototype.query, unblock = null;
  Permissions.prototype.query = function(d){
    var self = this, r = pq.call(this, d);
    if (!(d && /^(camera|microphone)$/.test(d.name))) return r;
    return r.then(function(p){
      note('permissions.query ' + JSON.stringify(d) + ' = ' + p.state);
      if (p.state !== 'denied') return p;
      if (!unblock) unblock = ask({kind: 'user', audio: true, video: true, blocked: true});
      return unblock.then(function(ok){ return ok ? pq.call(self, d) : p; });
    }, function(e){
      note('permissions.query ' + JSON.stringify(d) + ' failed: ' + e.name);
      throw e;
    });
  };
}

function share(a){
  var base = document.createElement('canvas'), out = document.createElement('canvas');
  base.width = out.width = a.w; base.height = out.height = a.h;
  var bg = base.getContext('2d'), og = out.getContext('2d');
  var stream = out.captureStream(), track = stream.getVideoTracks()[0];
  /* what a real screen's track says, for pages that look */
  var settings = track.getSettings.bind(track);
  track.getSettings = function(){
    var s = settings(); s.displaySurface = 'monitor'; s.logicalSurface = true; s.cursor = 'always';
    return s;
  };
  var me = {}, px = -100, py = -100, stop = track.stop.bind(track);
  /* the page stopped presenting: tell Lisp, which stops sending */
  track.stop = function(){
    if (window.__lolShare === me) {
      window.__lolShare = null; clearInterval(me.timer);
      window.__lolMedia(JSON.stringify({kind: 'stop', origin: location.origin}));
    }
    stop();
  };
  /* a still screen sends no frames; one a second keeps the receiver sure it is alive */
  me.timer = setInterval(function(){ if (track.readyState === 'live') track.requestFrame(); }, 1000);
  function pixels(b64, w, h){
    var img = new ImageData(w, h), d = img.data, n = w * h, i, j, k;
    if (Uint8Array.fromBase64) {        /* native decoding, where Chrome has it */
      var s = Uint8Array.fromBase64(b64);
      for (i = 0, j = 0, k = 0; i < n; i++, j += 3, k += 4) {
        d[k] = s[j]; d[k + 1] = s[j + 1]; d[k + 2] = s[j + 2]; d[k + 3] = 255;
      }
    } else {
      var t = atob(b64);
      for (i = 0, j = 0, k = 0; i < n; i++, j += 3, k += 4) {
        d[k] = t.charCodeAt(j); d[k + 1] = t.charCodeAt(j + 1); d[k + 2] = t.charCodeAt(j + 2); d[k + 3] = 255;
      }
    }
    return img;
  }
  function arrow(x, y){
    og.save(); og.translate(x, y); og.beginPath();
    og.moveTo(0, 0); og.lineTo(0, 17); og.lineTo(4, 13); og.lineTo(7, 20);
    og.lineTo(10, 19); og.lineTo(7, 12); og.lineTo(12, 12); og.closePath();
    og.fillStyle = '#fff'; og.strokeStyle = '#000'; og.fill(); og.stroke(); og.restore();
  }
  /* RECTS: [x, y, w, h, base64 of w*h RGB pixels]; X, Y: the pointer (-1: hidden).
     BASE holds the screen; OUT, the stream's canvas, is BASE plus the arrow. */
  me.put = function(rects, x, y){
    for (var i = 0; i < rects.length; i++) {
      var r = rects[i];
      bg.putImageData(pixels(r[4], r[2], r[3]), r[0], r[1]);
      og.drawImage(base, r[0], r[1], r[2], r[3], r[0], r[1], r[2], r[3]);
    }
    var bx = Math.max(0, px - 2), by = Math.max(0, py - 2);
    og.drawImage(base, bx, by, 18, 26, bx, by, 18, 26);
    px = x; py = y;
    if (x >= 0) arrow(x, y);
    return 'ok';
  };
  /* Lisp stopped sharing: end the track as a real one ends */
  me.end = function(){ track.stop(); track.dispatchEvent(new Event('ended')); };
  window.__lolShare = me;
  return stream;
}
})();"
  "The page script behind calls (see the section's header): getUserMedia asks us
   before Chrome is asked, and getDisplayMedia is answered with a canvas we paint.")

(defparameter +web-share-fps+ 10
  "At most this many updates a second go to a shared screen's page. Meet sends a
   screen at about 5 frames a second anyway.")

(defvar *web-share-canvas* nil
  "A function returning the canvas to share — NIL: the framebuffer's (*FB-CANVAS*).
   Set by tests/host/web-test.lisp, which has no framebuffer.")

(defstruct web-share
  tab ctx origin
  canvas                ; the canvas we read pixels from
  (damage '())          ; rects (x y w h) presented since the last send
  (full t)              ; ... or the whole canvas
  busy                  ; an update is in flight: the next waits for its answer
  (sent-at 0)           ; internal-real-time of the last send
  (px -2) (py -2)       ; the pointer as last sent
  (updates 0) (octets 0) ; sent so far, for the doc's numbers
  (last-ms 0))          ; ms the last update took to encode and write

(defun web-permissions-path () (lol-path "web/permissions.lisp"))

(defun web-saved-grants ()
  "The origins you said \"always\" to: ((origin . permissions) ...), from the disk."
  (let ((path (web-permissions-path)))
    (and path (path-exists-p path)
         (ignore-errors
           (with-open-file (s (native-path path) :external-format :utf-8)
             (let* ((*read-eval* nil) (form (read s nil nil)))
               (remove-if-not (lambda (e) (and (consp e) (stringp (car e)) (listp (cdr e))))
                              (and (listp form) form))))))))

(defun web-save-grant (origin perms)
  "Remember PERMS for ORIGIN in ~/.lol/web/permissions.lisp (0600). Never signals."
  (let* ((path (web-permissions-path))
         (all (web-saved-grants))
         (e (assoc origin all :test #'string=)))
    (when path
      (if e
          (setf (cdr e) (union (cdr e) perms :test #'string=))
          (push (cons origin perms) all))
      (ignore-errors
        (let ((dir (path-parent path)))
          (loop for d in (list (path-parent dir) dir)
                unless (path-exists-p d) do (make-directory d)))
        (write-file-atomically
         path (sb-ext:string-to-octets
               (with-standard-io-syntax
                 (format nil ";; LoL web: sites always allowed the microphone/camera; delete a line to be asked again.~%~s~%" all))
               :external-format :utf-8))
        (set-mode path #o600)))))

(defun web-grant (origin perms)
  "Grant ORIGIN PERMS (\"audioCapture\" \"videoCapture\") on top of what it has."
  (let ((e (assoc origin *web-grants* :test #'string=)))
    (if e
        (setf (cdr e) (union (cdr e) perms :test #'string=))
        (push (setf e (cons origin perms)) *web-grants*))
    (when *web-chrome*
      (cdp-send *web-chrome* "Browser.grantPermissions"
                (jobj "origin" origin
                      "permissions"
                      ;; the camera with its pan, tilt and zoom too: a page may ask
                      ;; permissions.query({name: 'camera', panTiltZoom: true}), which
                      ;; said DENIED with videoCapture alone (measured, Chrome 148).
                      ;; Chrome 148 calls it cameraPanTiltZoom; the protocol's older
                      ;; name, videoCapturePanTiltZoom, is refused ("Unknown permission
                      ;; type") and takes the WHOLE grant down with it
                      (coerce (if (member "videoCapture" (cdr e) :test #'string=)
                                  (adjoin "cameraPanTiltZoom" (cdr e) :test #'string=)
                                  (cdr e))
                              'vector))
                ;; a refused grant leaves the page denied: say why, in session.log
                :callback (lambda (r)
                            (let ((err (jget r "error" "message")))
                              (when err
                                (session-log "web: Chrome refused the grant to ~a: ~a"
                                             origin err))))))))

(defun web-granted-p (origin perms)
  (subsetp perms (cdr (assoc origin *web-grants* :test #'string=)) :test #'string=))

(defun web-grant-saved ()
  "At Chrome's start: grant again what you said \"always\" to."
  (setf *web-grants* '())
  (loop for (origin . perms) in (web-saved-grants) do (web-grant origin perms)))

(defun web-media-setup (tab)
  "Give TAB's page the media binding and script (Runtime is enabled by the pickers'
   WEB-PICKER-SETUP, which runs first)."
  (let ((s (web-tab-session tab)) (c *web-chrome*))
    (cdp-send c "Runtime.addBinding" (jobj "name" +web-media-binding+) :session s)
    (cdp-send c "Page.addScriptToEvaluateOnNewDocument" (jobj "source" +web-media-js+) :session s)
    (cdp-send c "Runtime.evaluate" (jobj "expression" +web-media-js+) :session s)))

(defun web-media-answer (tab ctx id answer)
  "Settle the page's question ID with ANSWER (a JSON value: T, :FALSE, a JOBJ)."
  (web-send tab "Runtime.evaluate"
            (apply #'jobj "expression"
                   (format nil "window.__lolMediaAnswer(~d, ~a)" id (json-string answer))
                   (and ctx (list "contextId" ctx)))))

(defun web-in-call (tab)
  "TAB now has the microphone, the camera or the screen: keep it focused, so its
   timers run at full speed when another pane is on screen (see the header)."
  (web-send tab "Emulation.setFocusEmulationEnabled" (jobj "enabled" t)))

(defun web-origin-host (origin)
  (let ((i (search "://" origin))) (if i (subseq origin (+ i 3)) origin)))

(defparameter +web-asking-note+
  "the page is waiting for your answer in the line below  ↓"
  "What the foot of a page says while one of its questions is in the minibuffer.")

(defun web-asking (tab &optional (on t))
  "Point at the question TAB's page is waiting on, over the page's own foot (the
   status strip DRAW-WEB-BODY draws): the minibuffer at the screen's bottom is easy
   to miss while the page shows a dialog of its own. ON nil takes the note away
   (only ours — an error the tab shows is left alone)."
  (cond (on (setf (web-tab-status tab) +web-asking-note+))
        ((equal (web-tab-status tab) +web-asking-note+) (setf (web-tab-status tab) nil)))
  (setf *web-changed* t))

(defun web-ask-media (tab payload ctx)
  "Answer one question of TAB's media script (PAYLOAD, its JSON). -> NIL when it must
   wait (the minibuffer is busy with another question)."
  (let* ((msg (ignore-errors (read-json (coerce payload 'simple-string))))
         (kind (jget msg "kind")) (id (jget msg "id"))
         (origin (let ((o (jget msg "origin"))) (and (stringp o) o))))
    (cond
      ((null msg) t)
      ;; what the page did with its media, for diagnosing a call (no answer wanted)
      ((equal kind "note")
       (session-log "web: page ~a~:[ (a frame)~;~]: ~a" origin (eq (jget msg "top") t)
                    (jget msg "what"))
       t)
      ((equal kind "stop")
       (when (and *web-share* (eq (web-share-tab *web-share*) tab))
         (web-share-stop :page t))
       t)
      ;; a file: page's origin is "null": a grant could only be for EVERY origin
      ((or (null origin) (equal origin "null"))
       (web-media-answer tab ctx id :false)
       (setf *browser-status* "a page with no origin (a file) cannot have the microphone, camera or screen")
       t)
      ((equal kind "user")
       (let ((perms (append (and (eq (jget msg "audio") t) (list "audioCapture"))
                            (and (eq (jget msg "video") t) (list "videoCapture")))))
         (cond
           ((or (null perms) (web-granted-p origin perms))
            (when perms (web-in-call tab))
            (web-media-answer tab ctx id t) t)
           (*minibuffer* nil)
           (t (session-log "web: ~a asks for ~{~a~^ and ~}~:[~; (blocked in the profile)~]"
                           origin perms (eq (jget msg "blocked") t))
              (web-asking tab)
              (minibuffer-read
               (format nil (if (eq (jget msg "blocked") t)
                               ;; the page found them blocked in Chrome's profile
                               "~a has your ~{~a~^ and ~} blocked:  y allow  ·  a always  ·  n keep blocked "
                               "~a wants your ~{~a~^ and ~}:  y allow  ·  a always  ·  n no ")
                       (web-origin-host origin)
                       (mapcar (lambda (p) (if (equal p "audioCapture") "microphone" "camera")) perms))
               (lambda (k)
                 (session-log "web: ~a answered ~s" origin k)
                 (web-asking tab nil)
                 (cond ((member k '(#\y #\Y #\a #\A))
                        (web-grant origin perms)
                        (when (member k '(#\a #\A)) (web-save-grant origin perms))
                        (web-in-call tab)
                        (web-media-answer tab ctx id t))
                       (t (web-media-answer tab ctx id :false))))
               :single-key t :sticky t
               :on-cancel (lambda ()
                            (session-log "web: ~a's question cancelled" origin)
                            (web-asking tab nil)
                            (web-media-answer tab ctx id :false)))
              t))))
      ((equal kind "display")
       (cond
         ((and *web-share* (not (eq (web-share-tab *web-share*) tab)))
          (web-media-answer tab ctx id :false)
          (setf *browser-status* "the screen is already shared with another page")
          t)
         (*minibuffer* nil)
         (t (web-asking tab)
            (minibuffer-read
             (format nil "~a wants to see your screen:  y share the whole screen  ·  n no "
                     (web-origin-host origin))
             (lambda (k)
               (web-asking tab nil)
               (if (member k '(#\y #\Y))
                   (web-share-start tab ctx origin id)
                   (web-media-answer tab ctx id :false)))
             :single-key t :sticky t
             :on-cancel (lambda ()
                          (web-asking tab nil)
                          (web-media-answer tab ctx id :false)))
            t)))
      (t t))))

;;; Sharing the screen: our pixels into the page's canvas

(defun web-share-source ()
  (if *web-share-canvas* (funcall *web-share-canvas*) (fb-var "*FB-CANVAS*")))

(defun web-share-start (tab ctx origin id)
  "Start sharing the screen with TAB's page: answer its getDisplayMedia with the
   screen's size, and send the whole screen first."
  (let ((canvas (web-share-source)))
    (cond
      ((null canvas)
       (web-media-answer tab ctx id :false)
       (setf *browser-status* "no screen to share"))
      (t
       (when *web-share* (web-share-stop))
       (setf *web-share* (make-web-share :tab tab :ctx ctx :origin origin :canvas canvas))
       (web-in-call tab)
       (web-media-answer tab ctx id (jobj "w" (lol.canvas:canvas-w canvas)
                                          "h" (lol.canvas:canvas-h canvas)))
       (setf *browser-status* (format nil "sharing the screen with ~a" (web-origin-host origin))
             *web-changed* t)))))

(defun web-share-stop (&key page)
  "Stop sharing. PAGE: the page stopped it (its track was stopped); else we tell the
   page, whose track then ends as a real screen's does."
  (let ((sh (shiftf *web-share* nil)))
    (when sh
      (unless page
        (let ((tab (web-share-tab sh)))
          (when (and (eq (web-tab-state tab) :live) *web-chrome*)
            (web-send tab "Runtime.evaluate"
                      (apply #'jobj "expression" "window.__lolShare && window.__lolShare.end()"
                             (and (web-share-ctx sh) (list "contextId" (web-share-ctx sh))))))))
      (setf *browser-status* "stopped sharing the screen" *web-changed* t))))

(defun web-share-note (rects full)
  "The frame tap (*FRAME-TAPS*): RECTS of the canvas were presented, or the whole of
   it (FULL). Kept until the next send."
  (let ((sh *web-share*))
    (when sh
      (if (or full (> (+ (length rects) (length (web-share-damage sh))) 32))
          (setf (web-share-full sh) t (web-share-damage sh) '())
          (unless (web-share-full sh)
            (setf (web-share-damage sh) (append rects (web-share-damage sh))))))))
(pushnew 'web-share-note *frame-taps*)

(defparameter +web-b64-octets+
  (map '(simple-array (unsigned-byte 8) (64)) #'char-code
       "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"))

(defun web-share-message (id session ctx rects canvas px py)
  "The framed Runtime.evaluate that calls __lolShare.put with RECTS of CANVAS and the
   pointer, built as octets directly (CDP-SEND-BUILT). Three bytes of colour are
   exactly four base64 characters, so each pixel becomes four octets with no
   carrying between pixels: what makes a 9 MB frame cost milliseconds, not seconds."
  (declare (optimize (speed 3) (safety 0)))
  (let* ((cw (lol.canvas:canvas-w canvas))
         (src (lol.canvas:canvas-pixels canvas))
         (head (sb-ext:string-to-octets
                (format nil "{\"id\":~d,\"sessionId\":~a,\"method\":\"Runtime.evaluate\",\"params\":{~@[\"contextId\":~d,~]\"expression\":\"window.__lolShare && window.__lolShare.put(["
                        id (json-string session) ctx)))
         (tail (sb-ext:string-to-octets (format nil "],~d,~d)\"}}" px py)))
         (pieces (loop for (x y w h) in rects
                       collect (sb-ext:string-to-octets (format nil "[~d,~d,~d,~d,'" x y w h))))
         (n (+ (length head) (length tail) 1
               (loop for (nil nil w h) in rects for p in pieces
                     sum (+ (length p) (* 4 w h) 2))
               (max 0 (1- (length rects)))))
         (out (make-array n :element-type '(unsigned-byte 8) :initial-element 0))
         (o 0)
         (b64 +web-b64-octets+))
    (declare (type (simple-array (unsigned-byte 8) (*)) out)
             (type (simple-array (unsigned-byte 8) (64)) b64)
             (type (simple-array (unsigned-byte 32) (*)) src)
             (type fixnum o cw))
    (flet ((put (octets) (replace out (the (simple-array (unsigned-byte 8) (*)) octets) :start1 o)
             (incf o (length (the (simple-array (unsigned-byte 8) (*)) octets)))))
      (put head)
      (loop for (x y w h) in rects for p in pieces for first = t then nil
            do (unless first (setf (aref out o) 44) (incf o))      ; ,
               (put p)
               (let ((x x) (y y) (w w) (h h))
                 (declare (type fixnum x y w h))
                 (dotimes (row h)
                   (let ((i (+ (* (+ y row) cw) x)))
                     (declare (type fixnum i))
                     (dotimes (col w)
                       (let ((v (aref src (+ i col))))
                         (setf (aref out o) (aref b64 (ldb (byte 6 18) v))
                               (aref out (+ o 1)) (aref b64 (ldb (byte 6 12) v))
                               (aref out (+ o 2)) (aref b64 (ldb (byte 6 6) v))
                               (aref out (+ o 3)) (aref b64 (ldb (byte 6 0) v)))
                         (incf o 4))))))
               (setf (aref out o) 39 (aref out (+ o 1)) 93) (incf o 2)) ; ']
      (put tail))
    out))                               ; ... and the last octet stays 0: the NUL frame end

(defun web-share-clip (rects cw ch)
  "RECTS clipped to the canvas, empty ones dropped."
  (loop for (x y w h) in rects
        for x0 = (max 0 x) for y0 = (max 0 y)
        for x1 = (min cw (+ x w)) for y1 = (min ch (+ y h))
        when (and (> x1 x0) (> y1 y0)) collect (list x0 y0 (- x1 x0) (- y1 y0))))

(defparameter +web-share-max-pixels+ (* 512 512)
  "The most pixels one update carries: 1 MB of base64. A bigger change — the whole
   screen, when you switch panes — goes as horizontal bands over the next updates
   (WEB-SHARE-TAKE), so neither Chrome nor the environment's thread ever has to
   swallow a whole 8.8 MB frame at once (a 1920 x 1200 screen: 9 updates, about a
   second at +WEB-SHARE-FPS+).")

(defun web-share-take (rects &optional (budget +web-share-max-pixels+))
  "Split RECTS into what one update carries — at most BUDGET pixels, a rect too big
   for what is left cut into a band of whole rows — and the rest.
   -> (values taken rest)."
  (let ((taken '()) (rest '()))
    (dolist (r rects)
      (destructuring-bind (x y w h) r
        (cond ((<= budget 0) (push r rest))
              ((<= (* w h) budget) (push r taken) (decf budget (* w h)))
              (t (let ((rows (max 1 (floor budget w))))
                   (push (list x y w (min h rows)) taken)
                   (when (> h rows) (push (list x (+ y rows) w (- h rows)) rest))
                   (setf budget 0))))))
    (values (nreverse taken) (nreverse rest))))

(defun web-share-pointer ()
  "The pointer as the shared screen shows it: (values x y), -1 -1 while it is hidden."
  (if (or (fb-var "*CURSOR-HIDDEN*") (not (fb-var "*FB-MOUSE*")))
      (values -1 -1)
      (values (or (fb-var "*CURSOR-X*") -1) (or (fb-var "*CURSOR-Y*") -1))))

(defun web-share-step ()
  "Send the shared screen's changes, if any, when the last update was answered and
   is at least 1/+WEB-SHARE-FPS+ s old. Called every turn by WEB-SERVICE."
  (let ((sh *web-share*))
    (when sh
      (let ((tab (web-share-tab sh)))
        (unless (and (eq (web-tab-state tab) :live) *web-chrome*)
          (setf *web-share* nil *browser-status* "stopped sharing the screen: the page is gone"
                *web-changed* t)
          (return-from web-share-step nil)))
      (multiple-value-bind (px py) (web-share-pointer)
        (let ((canvas (web-share-source)))
          (when (and canvas (not (eq canvas (web-share-canvas sh))))
            ;; a new canvas (the screen's size changed): all of it, and the page is told
            ;; nothing — its canvas keeps the size it was made with, and is cropped
            (setf (web-share-canvas sh) canvas (web-share-full sh) t))
          (when (and canvas (not (web-share-busy sh))
                     (or (web-share-full sh) (web-share-damage sh)
                         (/= px (web-share-px sh)) (/= py (web-share-py sh)))
                     (>= (- (get-internal-real-time) (web-share-sent-at sh))
                         (/ internal-time-units-per-second +web-share-fps+)))
            (let* ((cw (lol.canvas:canvas-w canvas)) (ch (lol.canvas:canvas-h canvas))
                   (todo (web-share-clip (if (web-share-full sh)
                                             (list (list 0 0 cw ch))
                                             (web-share-damage sh))
                                         cw ch))
                   (t0 (get-internal-real-time))
                   (tab (web-share-tab sh))
                   (bytes 0))
              ;; at most +WEB-SHARE-MAX-PIXELS+ now; the rest is the next update's
              (multiple-value-bind (rects rest) (web-share-take todo)
              (setf (web-share-full sh) nil (web-share-damage sh) rest
                    (web-share-busy sh) t (web-share-sent-at sh) t0
                    (web-share-px sh) px (web-share-py sh) py)
              (handler-case
                  (cdp-send-built *web-chrome*
                                  (lambda (id)
                                    (let ((m (web-share-message id (web-tab-session tab) (web-share-ctx sh)
                                                                rects canvas px py)))
                                      (setf bytes (length m))
                                      m))
                                  :callback (lambda (r)
                                              (setf (web-share-busy sh) nil)
                                              ;; the page navigated away, or its script is gone
                                              (unless (equal (jget r "result" "result" "value") "ok")
                                                (when (eq *web-share* sh)
                                                  (setf *web-share* nil *web-changed* t
                                                        *browser-status* "stopped sharing the screen: the page went away")))))
                (error (e)
                  (setf *web-share* nil *web-changed* t
                        *browser-status* (format nil "stopped sharing the screen: ~a" e))))
              (incf (web-share-updates sh))
              (incf (web-share-octets sh) bytes)
              (setf (web-share-last-ms sh)
                    (round (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second))))))))))

(defun web-share-timeout ()
  "ms until a pending shared-screen update may go, or NIL when none is pending."
  (let ((sh *web-share*))
    (when (and sh (not (web-share-busy sh))
               (or (web-share-full sh) (web-share-damage sh)
                   (multiple-value-bind (px py) (web-share-pointer)
                     (or (/= px (web-share-px sh)) (/= py (web-share-py sh))))))
      (max 1 (- (round 1000 +web-share-fps+)
                (round (* 1000 (- (get-internal-real-time) (web-share-sent-at sh)))
                       internal-time-units-per-second))))))

(defun web-call-tray-item ()
  "SHARING while the screen is shared — never silently (sysinfo.lisp's TRAY-ITEMS)."
  (when *web-share*
    (list :kind :sharing :tone :low
          :text (format nil "SHARING ~a" (web-origin-host (web-share-origin *web-share*))))))

;;; ---- input: pointer --------------------------------------------------------------

(defun fb-var (name)
  "The value of fb-browser.lisp's special NAME, or NIL where it is not loaded (the
   host renderer, tools/render-frame.lisp)."
  (let ((s (find-symbol name :cl-user)))
    (and s (boundp s) (symbol-value s))))

(defun web-page-point (tab x y)
  "X,Y (where TAB's page was drawn) -> CSS pixel coordinates in the page, or NIL
   outside it."
  (when (web-tab-page-rect tab)
    (destructuring-bind (px py pw ph) (web-tab-page-rect tab)
      (when (and (<= px x (+ px pw -1)) (<= py y (+ py ph -1)))
        (values (/ (- x px) *web-zoom* 1.0) (/ (- y py) *web-zoom* 1.0))))))

(defun web-modifiers (&key ctrl shift alt)
  "CDP's modifier bitfield: Alt 1, Ctrl 2, Meta 4, Shift 8."
  (logior (if alt 1 0) (if ctrl 2 0) (if shift 8 0)))


(defun web-note-input (tab)
  "Start the latency clock for TAB, unless an earlier input is still unanswered."
  (unless (web-tab-input-at tab) (setf (web-tab-input-at tab) (get-internal-real-time))))

(defun web-mouse (tab type cx cy &key (button "none") (buttons 0) (count 0) (mods 0)
                                      (dx 0) (dy 0))
  "Send TAB's page one mouse event at the CSS point CX,CY. \"force\" is what the page
   reads as PointerEvent.pressure. A mouse has no pressure sensor, and for such a
   device the Pointer Events spec wants 0.5 while a button is held and 0 otherwise.
   The protocol's default is 0 always, and a page that takes 0 for \"hovering\" ignores
   the whole drag (file:../doc/web-browser.org::#input)."
  (unless (string= type "mouseMoved") (web-note-input tab))
  (web-send tab "Input.dispatchMouseEvent"
            (apply #'jobj "type" type "x" cx "y" cy "modifiers" mods
                   "button" button "buttons" buttons "clickCount" count
                   "force" (if (zerop buttons) 0 0.5)
                   (and (string= type "mouseWheel") (list "deltaX" dx "deltaY" dy)))))

(defun web-click (pane x y &optional ctrl super)
  "A left press at X,Y in a web pane: a toolbar button, the address field, or the page.
   SuperL-click is the environment's \"open in a new trail\"; on a link it is sent as a
   Ctrl-click, which Chrome answers with a background tab (Target.targetCreated). A
   touchpad TAP has no release of its own, so it is sent as press + release at once."
  (let ((tab (web-tab-of pane)))
    (cond
      ((and (web-tab-bar-y tab) (<= (car (web-tab-bar-y tab)) y (cdr (web-tab-bar-y tab))))
       (let ((hit (find-if (lambda (r) (<= (second r) x (third r))) (web-tab-bar-rects tab))))
         (case (first hit)
           (:back (web-go tab -1))
           (:forward (web-go tab 1))
           (:reload (web-reload tab))
           (:stop (web-stop tab))
           (:address (web-prompt-address tab)))))
      ((member (web-tab-state tab) '(:dead :crashed))
       (web-revive tab))
      ;; the bar between the page and DevTools: held, it is dragged (WEB-DRAG)
      ((web-in-rect-p (web-tab-split-rect tab) x y)
       (when (fb-var "*BUTTON-DOWN*")
         (setf (hand-press) (list :web :tab tab :split t))))
      (t
       ;; the page, or its DevTools: the half clicked takes the keys from now on
       (let ((part (web-tab-at tab x y)))
         (when (web-tab-devtools tab)
           (setf (web-tab-devtools-focus tab) (not (eq part tab))))
         (setf tab part))
       (multiple-value-bind (cx cy) (web-page-point tab x y)
         (when cx
           ;; the click count — 2 for a double click, 3 and up for more, as Chrome wants
           ;; it — is the hand's to keep (LOL.MORPH:HAND-COUNT-CLICK), as for text
           (let* ((h (the-hand))
                  (count (if h
                             (min 3 (lol.morph:hand-count-click h tab x y :max most-positive-fixnum))
                             1))
                  (mods (web-modifiers :ctrl (or ctrl super) :shift (fb-var "*SHIFT-DOWN*")
                                       :alt (fb-var "*ALT-DOWN*"))))
             (when (or ctrl super) (setf *web-focus-next* (and super (not ctrl)) ))
             (web-mouse tab "mousePressed" cx cy :button "left" :buttons 1 :count count :mods mods)
             (if (fb-var "*BUTTON-DOWN*")
                 (setf (hand-press) (list :web :tab tab :cx cx :cy cy :count count :mods mods))
                 (web-mouse tab "mouseReleased" cx cy :button "left" :count count :mods mods)))))))))

(defun web-drag (x y)
  "The button is held and the pointer moved: a drag in the page (selecting text,
   moving a slider). -> NIL: the page answers with a frame, not us with a redraw."
  (let ((tab (getf (web-press) :tab)))
    (when (and tab (getf (web-press) :split))
      (multiple-value-bind (px py) (screen-to-pane (current-pane) x y)
        (web-drag-split tab px py))
      (setf tab nil))
    (when tab
      (when (web-tab-page-rect tab)
        (destructuring-bind (px py pw ph) (web-tab-page-rect tab)
          (let ((cx (/ (- (max px (min x (+ px pw -1))) px) *web-zoom* 1.0))
                (cy (/ (- (max py (min y (+ py ph -1))) py) *web-zoom* 1.0)))
            (web-mouse tab "mouseMoved" cx cy :button "left" :buttons 1))))))
  nil)

(defun web-release ()
  "The button came up: finish the click — and, as X does, a drag that selected text
   puts it in PRIMARY (lol.clipboard:clip-select), for a middle-click elsewhere."
  (let ((p (take-web-press)))
    (when (and p (not (getf p :split)))      ; the bar between page and DevTools: done
     (destructuring-bind (&key tab cx cy count mods) p
      (multiple-value-bind (rx ry) (multiple-value-call #'web-page-point tab
                                     (screen-to-pane (current-pane) (or (fb-var "*CURSOR-X*") -1)
                                                     (or (fb-var "*CURSOR-Y*") -1)))
        (web-mouse tab "mouseReleased" (or rx cx) (or ry cy) :button "left" :count count :mods mods))
      (web-send tab "Runtime.evaluate"
                (jobj "expression" +web-selection-js+ "returnByValue" t)
                (lambda (r)
                  (let ((s (jget r "result" "result" "value")))
                    (when (and (stringp s) (plusp (length (string-trim " " s))))
                      (lol.clipboard:clip-select s)))))))))

(defun web-hover (x y)
  "A bare pointer move to the screen point X,Y: over the page, Chrome needs it for
   hover menus, tooltips and cursors-that-highlight — wherever the pane is, a window
   included. The frame that may follow redraws; we do not. It also gives the pointer
   back its arrow when it leaves the page (file:../doc/web-browser.org::#pointer-s-shape-follows)."
  ;; a press in progress (a drag selecting text) is the press's: no hover, and the
  ;; shape stays the I-beam or hand it began on
  (when (and (web-visible-tab) (web-press)) (return-from web-hover nil))
  (let ((tab (web-visible-tab)))
    (multiple-value-bind (cx cy) (if tab
                                     (multiple-value-bind (px py) (screen-to-pane (current-pane) x y)
                                       ;; the page or its DevTools, whichever is under it
                                       (setf tab (web-tab-at tab px py))
                                       (web-page-point tab px py))
                                     (values nil nil))
      (let ((on (and cx tab)))
        ;; the pointer's shape: the page's while over it (its answer to this move
        ;; comes later, WEB-CURSOR), the arrow anywhere else. The page reports only
        ;; CHANGES, so on entering a page — or another tab's — it is told to forget
        ;; its last report: one lost on the way (an old handler, another tab shown)
        ;; would otherwise leave the arrow over a link until the cursor changed
        ;; again (2026-10-20, on the laptop). Sent before the move it is for.
        (unless (eq on *web-pointer-on-page*)
          (setf *web-pointer-on-page* on *web-cursor* :arrow)
          (when on
            (web-send on "Runtime.evaluate"
                      (jobj "expression" "window.__lolCursorReset && window.__lolCursorReset()")))
          (web-show-cursor :arrow))
        (when on (web-mouse tab "mouseMoved" cx cy))))))

(defun web-wheel (lines)
  "The wheel over a web pane: LINES as the shell counts them (+ = down), sent as a
   mouseWheel at the pointer — the page scrolls whatever is under it, as on a desktop.
   One notch (+WHEEL-LINES+ lines) is 100 CSS pixels, Chrome's own step on Linux."
  (let ((tab (web-visible-tab)))
    (when tab
      (multiple-value-bind (cx cy)
          (multiple-value-bind (px py) (screen-to-pane (current-pane) (or (fb-var "*CURSOR-X*") 0)
                                                       (or (fb-var "*CURSOR-Y*") 0))
            (setf tab (web-tab-at tab px py))        ; the page or its DevTools
            (web-page-point tab px py))
        (unless cx (setf cx 10.0 cy 10.0))
        (web-mouse tab "mouseWheel" cx cy :dy (round (* lines 100) (max 1 +wheel-lines+)))))))

;;; ---- input: keys -----------------------------------------------------------------
;;; A key reaches us as the shell decodes it: a character or a keyword, plus STATE
;;; (Shift 1, Ctrl 4, Meta/Alt 8, Super 64). CDP wants a DOM KeyboardEvent: "key" (what
;;; the key means: "a", "Enter"), "code" (which physical key: "KeyA"), the legacy
;;; windowsVirtualKeyCode most sites still read, and "text" when the key inserts
;;; something. A keyDown with text is what makes a character appear; a keyDown
;;; without (Ctrl-A, an arrow) is a command; every keyDown is followed by its keyUp.

(defparameter +web-special-keys+
  '((:return "Enter" "Enter" 13 #.(string #\Return))
    (:backspace "Backspace" "Backspace" 8 nil)
    (:tab "Tab" "Tab" 9 nil)
    (:escape "Escape" "Escape" 27 nil)
    (:delete "Delete" "Delete" 46 nil)
    (:insert "Insert" "Insert" 45 nil)
    (:left "ArrowLeft" "ArrowLeft" 37 nil) (:up "ArrowUp" "ArrowUp" 38 nil)
    (:right "ArrowRight" "ArrowRight" 39 nil) (:down "ArrowDown" "ArrowDown" 40 nil)
    (:home "Home" "Home" 36 nil) (:end "End" "End" 35 nil)
    (:page-up "PageUp" "PageUp" 33 nil) (:page-down "PageDown" "PageDown" 34 nil)
    ;; F4 opens a <select> or a date's picker on Windows and Linux; the page script
    ;; (+WEB-PICKER-JS+) listens for it
    (:f4 "F4" "F4" 115 nil)
    (:f10 "F10" "F10" 121 nil)
    (:f12 "F12" "F12" 123 nil))
  "(KEY dom-key dom-code virtual-keycode text) for the keys that are not characters.")

(defun web-char-code-name (ch)
  "The DOM \"code\" and virtual keycode of the US-layout key that types CH."
  (let ((up (char-upcase ch)))
    (cond ((char<= #\A up #\Z) (values (format nil "Key~a" up) (char-code up)))
          ((char<= #\0 ch #\9) (values (format nil "Digit~a" ch) (char-code ch)))
          ((char= ch #\Space) (values "Space" 32))
          (t (let ((e (assoc ch '((#\- "Minus" 189) (#\= "Equal" 187) (#\[ "BracketLeft" 219)
                                  (#\] "BracketRight" 221) (#\\ "Backslash" 220) (#\; "Semicolon" 186)
                                  (#\' "Quote" 222) (#\, "Comma" 188) (#\. "Period" 190)
                                  (#\/ "Slash" 191) (#\` "Backquote" 192)))))
               (if e (values (second e) (third e)) (values "" 0)))))))

(defun web-dispatch-key (tab key state)
  "Send KEY (with the shell's STATE) to TAB's page as keyDown + keyUp."
  (let* ((ctrl (logbitp 2 state)) (shift (logbitp 0 state)) (alt (logbitp 3 state))
         (mods (web-modifiers :ctrl ctrl :shift shift :alt alt))
         (special (assoc key +web-special-keys+)))
    (multiple-value-bind (dkey code vk text)
        (cond (special (values (second special) (third special) (fourth special)
                               (and (not ctrl) (not alt) (fifth special))))
              ((characterp key)
               (multiple-value-bind (code vk) (web-char-code-name key)
                 (values (string key) code vk
                         ;; Ctrl-a is a COMMAND (select all), not the letter a
                         (and (not ctrl) (not alt) (string key)))))
              (t (return-from web-dispatch-key nil)))
      (web-note-input tab)
      (web-send tab "Input.dispatchKeyEvent"
                (apply #'jobj "type" (if text "keyDown" "rawKeyDown")
                       "modifiers" mods "key" dkey "code" code
                       "windowsVirtualKeyCode" vk "nativeVirtualKeyCode" vk
                       (and text (list "text" text "unmodifiedText" text))))
      (web-send tab "Input.dispatchKeyEvent"
                (jobj "type" "keyUp" "modifiers" mods "key" dkey "code" code
                      "windowsVirtualKeyCode" vk "nativeVirtualKeyCode" vk)))))

(defun web-copy (tab &optional cut)
  "C-c / Ctrl-Insert (C-x cuts): the page's selection into OUR clipboard history —
   Chrome's own clipboard lives in a headless process nobody else can paste from.
   The key is ALSO sent to the page, so a site with its own copy handler still sees it."
  (web-send tab "Runtime.evaluate" (jobj "expression" +web-selection-js+ "returnByValue" t)
            (lambda (r)
              (let ((s (jget r "result" "result" "value")))
                (if (and (stringp s) (plusp (length s)))
                    (copy-to-clipboard s)
                    (setf *browser-status* "copy: nothing selected in the page"))
                (setf *web-changed* t))))
  (when cut
    (web-send tab "Runtime.evaluate"
              (jobj "expression" "document.execCommand('delete')" "returnByValue" t))))

(defun web-paste (tab &optional (text (lol.clipboard:clip-yank)))
  "C-v / Shift-Insert: our newest clipboard entry, typed into the focused field as
   one insertion (Input.insertText: the way an input method commits text)."
  (if text
      (web-send tab "Input.insertText" (jobj "text" text))
      (setf *browser-status* "paste: the clipboard is empty")))

(defun web-prompt-address (tab)
  "C-l, or a click on the address: edit the URL in the minibuffer; Enter loads it.
   C-y / C-v pastes a copied URL, C-u or the ✕ clears it (MINIBUFFER-KEY). Above the
   line, the candidates (WEB-ADDRESS-CANDIDATES): a folder's files once the text is a
   path, else the history — Down / C-n chooses one, Tab takes it into the line."
  (minibuffer-read "url, path or search: " (lambda (text) (web-navigate tab text))
                   :initial (if (member (web-tab-url tab) (list "about:blank" (web-home-url)) :test #'equal)
                                 "" (web-tab-url tab))  ; a blank or home tab: an empty prompt
                   :completer (lambda (text)
                                (let ((q (string-trim " " text)))
                                  (if (path-query-p q) (complete-path-query q :home (home-directory)) text)))
                   :candidates (web-address-candidates tab)
                   :hint "Enter loads · / or ~/ a file · C-u clears · C-g cancels"))

(defvar *web-find* "" "The last find-in-page query.")

(defun web-find (tab)
  "C-f: find in the page as you type (window.find highlights and scrolls to it);
   Enter keeps it, C-f again with the same text finds the next one."
  (flet ((find-js (q from-top)
           (web-send tab "Runtime.evaluate"
                     (jobj "expression"
                           (format nil "~:[~;window.getSelection().removeAllRanges();~]window.find(~a,false,false,true)"
                                   from-top (js-string q))
                           "returnByValue" t)
                     (lambda (r)
                       (unless (eq (jget r "result" "result" "value") t)
                         (setf *browser-status* (format nil "find: ~s not found" q)
                               *web-changed* t))))))
    (minibuffer-read "find in page: "
                     (lambda (text) (setf *web-find* text)
                       (when (plusp (length text)) (find-js text nil)))
                     :initial *web-find*
                     :on-change (lambda (text) (when (plusp (length text)) (find-js text t)))
                     :hint "Enter: next match")))

(defun web-revive (tab)
  "r / a click on a dead or crashed tab: reopen it at its last URL."
  (setf (web-tab-status tab) nil (web-tab-open-url tab) (web-tab-url tab))
  (case *web-chrome-state*
    ((:off :failed) (setf (web-tab-state tab) :new) (web-start-chrome))
    (:ready (if (eq (web-tab-state tab) :crashed)
                (progn (setf (web-tab-state tab) :live) (web-reload tab))
                (web-create-target tab))))
  (setf *web-changed* t))

(defun web-zoom (delta)
  (setf *web-zoom* (if (zerop delta) 1 (max 1/2 (min 3 (+ *web-zoom* (* delta 1/4))))))
  (setf *browser-status* (format nil "page zoom ~d%" (round (* 100 *web-zoom*)))))

(defun web-key (pane key state)
  "A key while a web pane has focus. The environment keeps SuperL-* (handled before
   this is reached) and a handful of browser chords; everything else is the page's.

     C-l        the address          SuperL-Left/Right back / forward (M-Left/Right too,
                                     where they arrive: not on the console, see shell)
     C-r        reload               Esc (loading)     stop
     C-f        find in the page     C-c / C-x / C-v   copy / cut / paste, via OUR clipboard
     C-+ C-- C-0  zoom               Shift-Insert / Ctrl-Insert  paste / copy (X style)
     Shift-F10 / Menu  the environment's menu
     F12 / C-S-i  DevTools, beside the page   C-S-c  pick an element to inspect
     C-S-d        DevTools to the right or below"
  (let* ((tab (web-tab-of pane))
         (ctrl (logbitp 2 state)) (meta (logbitp 3 state)) (shift (logbitp 0 state))
         (dt (web-tab-devtools tab))
         ;; DevTools has the keys when it was the half last clicked (or just opened)
         (dev (and dt (web-tab-devtools-focus tab) (eq (web-tab-state dt) :live) dt)))
    (cond
      ;; the inspector (file:../doc/web-browser.org::#inspector-devtools). C-S-i reaches the console as Tab
      ;; (Ctrl-I is byte 9) with Ctrl and Shift from the evdev; C-S-c as C-c + Shift.
      ((or (eq key :f12) (and ctrl shift (member key '(#\i #\I :tab))))
       (web-inspect tab))
      ((and ctrl shift (member key '(#\c #\C))) (web-inspect tab :search t))
      ((and ctrl shift dt (member key '(#\d #\D))) (web-devtools-dock))
      ((and (eq key :f10) shift) (if dev (web-dispatch-key dev key state) (keyboard-context-menu)))
      ((member (web-tab-state tab) '(:dead :crashed))
       (when (member key '(#\r :return)) (web-revive tab)))
      ((and ctrl (member key '(#\l #\L))) (web-prompt-address tab))
      ;; DevTools focused: the zoom and our clipboard as for a page, and every other
      ;; key its own (Esc its drawer, C-f its search, C-r reloading the page)
      ((and dev (not (and ctrl (member key '(#\+ #\= #\_ #\- #\0 #\c #\C #\x #\X #\v #\V :insert))))
            (not (and shift (eq key :insert))))
       (web-dispatch-key dev key state))
      ((and meta (eq key :left)) (web-go tab -1))
      ((and meta (eq key :right)) (web-go tab 1))
      ((and ctrl (member key '(#\r #\R))) (web-reload tab))
      ((and (eq key :escape) (web-tab-loading tab)) (web-stop tab))
      ((and ctrl (member key '(#\f #\F))) (web-find tab))
      ((and ctrl (member key '(#\+ #\=))) (web-zoom 1))
      ((and ctrl (member key '(#\_ #\-))) (web-zoom -1))
      ((and ctrl (eql key #\0)) (web-zoom 0))
      ((and ctrl (member key '(#\c #\C))) (web-copy (or dev tab)) (web-dispatch-key (or dev tab) key state))
      ((and ctrl (member key '(#\x #\X))) (web-copy (or dev tab) t))
      ((and ctrl (member key '(#\v #\V))) (web-paste (or dev tab)))
      ((and shift (eq key :insert)) (web-paste (or dev tab)))
      ((and ctrl (eq key :insert)) (web-copy (or dev tab)))
      (t (web-dispatch-key tab key state))))
  nil)

;;; ---- the subject's verbs, hints and the Spotter -----------------------------------

(defmethod commands-for ((s subj-web))
  (let ((tab (subj-web-tab s)))
    (remove nil
     (list (make-command :label "Address..." :key "C-l" :surfaces '(:menu :halo)
                         :action (lambda () (web-prompt-address tab)))
           (make-command :label "Back" :key "SuperL-left" :surfaces '(:menu)
                         :action (lambda () (web-go tab -1)))
           (make-command :label "Forward" :key "SuperL-right" :surfaces '(:menu)
                         :action (lambda () (web-go tab 1)))
           (make-command :label "Reload" :key "C-r" :surfaces '(:menu :halo)
                         :action (lambda () (web-reload tab)))
           (make-command :label "Find in page..." :key "C-f" :surfaces '(:menu)
                         :action (lambda () (web-find tab)))
           (make-command :label (if (web-tab-devtools tab) "Close DevTools" "Inspect (DevTools)")
                         :key "F12" :surfaces '(:menu :halo)
                         :action (lambda () (web-inspect tab)))
           (make-command :label "Inspect an element" :key "C-S-c" :surfaces '(:menu)
                         :action (lambda () (web-inspect tab :search t)))
           (make-command :label "Copy page URL" :surfaces '(:menu :halo)
                         :action (lambda () (copy-to-clipboard (web-tab-url tab))))
           (make-command :label "Duplicate tab" :surfaces '(:menu)
                         :action (lambda () (web-new-tab (web-tab-url tab))))
           (make-command :label "New web tab" :key "SuperL-b" :surfaces '(:menu)
                         :action (lambda () (web-open)))
           (make-command :label "Downloads folder" :surfaces '(:menu)
                         :action (lambda () (funcall 'open-files (web-downloads-dir))))
           (when *web-share*
             (make-command :label "Stop sharing the screen" :surfaces '(:menu :halo)
                           :action #'web-share-stop))))))

(defmethod subject-hints ((s subj-web) pane)
  (declare (ignore pane))
  '(("C-l" . "address") ("SuperL-left/right" . "back/fwd") ("C-r" . "reload")
    ("C-f" . "find") ("C-c/C-v" . "copy/paste") ("F12" . "devtools") ("SuperL-b" . "new tab")))

(defun web-open (&optional url)
  "SuperL-b, the Spotter, a command: a new web tab, with the address prompt open when
   no URL was given."
  (let ((tab (web-new-tab (and url (web-url-for url)))))
    (unless url (web-prompt-address tab))
    tab))

(defun web-url-like-p (q)
  "Does the Spotter query Q look like an address rather than a name to find?"
  (let ((q (string-trim " " q)))
    (and (> (length q) 3) (not (find #\Space q))
         (or (search "://" q)
             (and (find #\. q) (not (find #\( q))
                  (alpha-char-p (char q (1- (length q))))
                  (let ((dot (position #\. q :from-end t)))
                    (and (< dot (1- (length q))) (plusp dot))))
             (and (>= (length q) 9) (string-equal "localhost" q :end2 9))))))

(defstruct (subj-web-open (:constructor subj-web-open (url))) url)

(defmethod present ((s subj-web-open))
  ;; a Spotter row's subject is OPENED with NEW-TRAIL, so presenting this one IS
  ;; the act of opening the page: it becomes a real web tab in that same trail
  (let ((tab (%make-web-tab :url (web-url-for (subj-web-open-url s))
                            :open-url (web-url-for (subj-web-open-url s)))))
    (push tab *web-tabs*)
    (case *web-chrome-state*
      ((:off :failed) (web-start-chrome))
      (:ready (web-create-target tab)))
    (present (subj-web tab))))

(defun web-spotter-rows (query)
  "The Spotter's web rows for QUERY: \"open\" when it looks like an address, \"search
   the web\" for any other text of two or more characters, the open tabs whose title
   or URL contains it, and up to five pages from the history that no tab shows."
  (let ((q (string-trim " " query)) (out '()))
    (when (web-url-like-p q)
      (push (list :label (format nil "open ~a" (web-url-for q)) :detail "web page"
                  :group "web" :kind :restart :subject (subj-web-open q))
            out))
    (dolist (tab *web-tabs*)
      (when (and (plusp (length q))
                 (or (search q (web-tab-url tab) :test #'char-equal)
                     (search q (or (web-tab-title tab) "") :test #'char-equal)))
        (push (list :label (web-tab-label tab) :detail (format nil "web tab · ~a" (web-tab-url tab))
                    :group "web" :kind :restart :subject (subj-web tab))
              out)))
    ;; pages from the history that no open tab shows, the five best
    (when (and (>= (length q) 2) (not (path-query-p q)))   ; a path has rows of its own
      (loop for e in (web-history-matches q :limit 20)
            for url = (getf e :url)
            with shown = 0
            while (< shown 5)
            unless (find url *web-tabs* :key #'web-tab-url :test #'equal)
              do (incf shown)
                 (push (list :label (or (getf e :title) (web-url-sans-scheme url))
                             :detail (format nil "history · ~a" (web-url-sans-scheme url))
                             :group "web" :kind :restart :subject (subj-web-open url))
                       out)))
    (when (and (>= (length q) 2) (not (web-url-like-p q)))
      (push (list :label (format nil "search the web for ~s" q) :detail "web search"
                  :group "web" :kind :restart :subject (subj-web-open (format nil *web-search* (url-encode q))))
            out))
    (nreverse out)))

;;; ---- the event-loop service, for fb-browser.lisp ----------------------------------

(defun web-present-frame (canvas)
  "Only the page's pixels changed: blit the new frame straight into the canvas its
   pane draws into — the screen's, or a window's backing store — and hand that one
   rectangle to the world (poc/morphic.lisp, PANE-PAINTED): on the screen it
   composites whatever lies over the page (a window, an overlay's scrim) and sends
   just that rect; in a window it copies just that rect. The economy the systray and
   the pointer already use, so a scrolling page costs a JPEG decode and one rectangle,
   not a repaint. With no world (a host test), it is sent straight away."
  (let ((tabs (remove-if-not (lambda (tb) (and (web-tab-page-rect tb) (web-tab-frame-px tb)))
                             ;; the page and, beside it, its DevTools
                             (web-shown-tabs (web-visible-tab)))))
    (dolist (tab tabs)
      (if (and (fboundp 'pane-painted) (boundp '*world*) (symbol-value '*world*))
          (funcall 'pane-painted (current-pane) canvas
                   (lambda (c) (web-blit c tab) (list (web-tab-page-rect tab))))
          (destructuring-bind (x y w h) (web-tab-page-rect tab)
            (web-blit canvas tab)
            ;; by name: lol.fb (poc/fb.lisp) exists in the image, not in a host test
            (funcall (find-symbol "PRESENT-FB-RECT" "LOL.FB") canvas x y w h)
            (when (and (fb-var "*FB-MOUSE*") (not (fb-var "*CURSOR-HIDDEN*")))
              (funcall 'put-cursor canvas (fb-var "*CURSOR-X*") (fb-var "*CURSOR-Y*"))))))))

(defun web-loop-service (canvas dirty)
  "fb-browser.lisp's per-turn hook (see *FB-SERVICES*). -> :REDRAW when what the pane
   shows besides the page changed (a title, the address, a load state — the desk
   finds which morph, by its signature); a frame alone is painted here, wherever the
   pane is, and composited by the world even when other damage is pending."
  (declare (ignore dirty))
  (let ((r (web-service)))
    (when (eq r :frame) (web-present-frame canvas))
    ;; the loading strip's next step, painted alone like a frame (a few rows of
    ;; pixels, not the pane)
    (let ((tab (web-visible-tab)))
      (when (and (not (eq r :redraw)) (web-progress-due-p tab)
                 (fboundp 'pane-painted) (boundp '*world*) (symbol-value '*world*))
        (setf (web-tab-progress-at tab) (get-internal-real-time)
              (web-tab-progress-ms tab) (round (* 1000 (get-internal-real-time))
                                               internal-time-units-per-second))
        (funcall 'pane-painted (current-pane) canvas
                 (lambda (c) (list (draw-web-progress c tab))))))
    (and (eq r :redraw) :redraw)))

(defun web-shutdown ()
  "Close Chrome cleanly: Browser.close lets it flush the profile (cookies, history)
   to disk before the disk is remounted read-only at power-off."
  (web-history-save :force t)              ; before the disk goes read-only
  (when *web-chrome*
    ;; let go of it FIRST, so the browser's loop stops reading a pipe being closed
    (let ((c (shiftf *web-chrome* nil)))
      (setf *web-chrome-state* :off)
      (ignore-errors (chrome-close c)))
    (dolist (tab *web-tabs*)
      (setf (web-tab-state tab) :dead (web-tab-session tab) nil
            (web-tab-devtools tab) nil (web-tab-devtools-focus tab) nil))
    (web-reap-orphans)))

;;; The browser's event loop (fb-browser.lisp) learns about us here, and only here:
;;; Chrome's pipe joins its poll, and each turn runs WEB-LOOP-SERVICE. In a host
;;; test there is no loop, and nothing to register with.
(when (fboundp 'fb-register-service)
  (funcall 'fb-register-service :web
           :fd 'web-wait-fd :timeout 'web-timeout :run 'web-loop-service :motion 'web-hover))
