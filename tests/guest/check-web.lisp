;;;; check-web.lisp — assert the WEB PANE in the booted guest: Chrome in a container.
;;;;
;;;;     LOL_GUEST_HOSTROOT=1 LOL_PORT=4015 sbcl --script tests/guest/check-web.lisp   ; exits 0 if all pass
;;;;
;;;; Needs the build host's real root shared into the guest (LOL_GUEST_HOSTROOT=1:
;;;; virtio-9p, read-only, doc/storage.org), because Chrome is the HOST's
;;;; /usr/bin/google-chrome, run inside a container whose root is that Debian
;;;; (lol-ct, doc/containers.org). file:../../doc/web-browser.org::#tests-measurements is what this checks:
;;;;
;;;;   - SuperL-b (a real held Super) opens a web tab with the address prompt;
;;;;   - an address typed over QMP loads a page this script serves on the host
;;;;     (QEMU's user network reaches it at 10.0.2.2), and its title reaches the
;;;;     tab strip;
;;;;   - a real pointer click on a link navigates; SuperL-Left goes back (Alt-Left
;;;;     switches virtual terminals on the console, so it never reaches us);
;;;;   - keys typed into a focused input reach it (read back with Runtime.evaluate);
;;;;   - the wheel scrolls the page;
;;;;   - a real click on a <select> opens OUR chooser (Chrome's own popup is drawn
;;;;     where the screencast cannot see it, file:../../doc/web-browser.org::#pickers-popups-screencast-cannot), arrows skip a disabled option,
;;;;     Enter changes the value and runs onchange, Esc changes nothing;
;;;;   - a public HTTPS page loads, when the guest has a resolver (it is skipped and
;;;;     says so when /etc/resolv.conf is missing — DNS is another track's);
;;;;   - a page torn off into a window (file:../../doc/morphic.org::#tests): an address loads in it,
;;;;     its viewport is the window's pane, its frames reach the window's store and the
;;;;     screen, the wheel scrolls it, a click and keys land in it, and after the window
;;;;     is dragged elsewhere the page and a click follow it;
;;;;   - C-l's candidate panel: a path typed over QMP lists the folder as Chrome sees
;;;;     it, Down/Tab take a row, Enter opens the folder in Chrome; the history offers
;;;;     the test page back and C-n, Enter loads it (file:../../doc/web-browser.org::#address-prompt-knows-paths);
;;;;   - power-off's WEB-SHUTDOWN ends every Chrome process and leaves no zombie.
;;;;
;;;; It also prints what the doc records: Chrome's memory (PSS over its processes,
;;;; read from the guest's /proc), time to first page, input-to-frame latency and
;;;; the JPEG decode cost. LOL_SHOTS=DIR keeps screendumps. LOL_QEMU_MEM raises the
;;;; guest's RAM if 2 GB proves too small.
;;;;
;;;; All original code, under this project's MIT licence.

(load (merge-pathnames "../support/guest-harness.lisp"
                       (make-pathname :directory (pathname-directory *load-truename*))))
(in-package :lol.guest)

(defun row (label value)
  (format t "~&  ~44a ~a~%" label value)
  (finish-output)
  value)

(defun shot (name)
  (let ((dir (sb-posix:getenv "LOL_SHOTS")))
    (when (and dir (plusp (length dir)))
      (qmp (format nil "{\"execute\":\"screendump\",\"arguments\":{\"filename\":\"~a/~a.ppm\"}}"
                   (string-right-trim "/" dir) name)))))

;;; ---- a tiny HTTP server on the host, for the pages the guest loads ---------------

(defparameter *http-port* (+ 1000 (or (ignore-errors (parse-integer (sb-posix:getenv "LOL_PORT"))) 4005))
  "Where the test pages are served: LOL_PORT + 1000, so two runs never collide.")

(defparameter *pages*
  `(("/index.html" . "<!doctype html><title>LoL test index</title>
<body style='font:20px sans-serif;margin:30px'>
<h1>The web pane, in the guest</h1>
<p><a id=go href='/two.html' style='font-size:40px'>go to page two</a></p>
<p><input id=q style='font-size:20px;width:300px'></p>
<div style='height:3000px;background:linear-gradient(#fff,#88a)'>tall</div></body>")
    ("/two.html" . "<!doctype html><title>LoL page two</title><h1>Page two</h1>")
    ;; file:../../doc/web-browser.org::#pickers-popups-screencast-cannot: a <select> whose options Chrome would draw in a popup
    ;; the screencast never shows — with optgroups, a disabled option, and an onchange
    ;; that writes the title and counts
    ("/pick.html" . "<!doctype html><title>LoL pickers</title>
<body style='font:20px sans-serif;margin:30px'>
<p><select id=s style='font-size:20px' onchange='window.changes=(window.changes||0)+1;document.title=\"picked \"+this.value'>
<optgroup label=Fruit><option value=a>Apple<option value=b>Banana</optgroup>
<optgroup label=Roots><option value=c disabled>Carrot<option value=d>Daikon</optgroup></select></p></body>")))

(defun serve-one (stream)
  (let* ((line (read-line stream nil ""))
         (path (second (split-sequence #\Space line)))
         (body (cdr (assoc path *pages* :test #'equal))))
    (loop for l = (read-line stream nil "") until (<= (length (string-trim '(#\Return) l)) 0))
    (format stream "HTTP/1.0 ~a~c~%Content-Type: text/html; charset=utf-8~c~%Content-Length: ~d~c~%~c~%~a"
            (if body "200 OK" "404 Not Found") #\Return #\Return
            (length (sb-ext:string-to-octets (or body "") :external-format :utf-8)) #\Return #\Return
            (or body ""))
    (finish-output stream)))

(defun split-sequence (ch s)
  (loop with start = 0 for pos = (position ch s :start start)
        collect (subseq s start pos) while pos do (setf start (1+ pos))))

(defun start-http ()
  (let ((sock (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (setf (sb-bsd-sockets:sockopt-reuse-address sock) t)
    (sb-bsd-sockets:socket-bind sock #(127 0 0 1) *http-port*)
    (sb-bsd-sockets:socket-listen sock 8)
    ;; one thread PER CONNECTION: Chrome opens connections it does not use at once (a
    ;; preconnect, an idle keep-alive), and a server that served one connection at a
    ;; time sat reading a request line that never came while the real request waited
    ;; behind it — a page load that never finished, which first looked like Chrome
    ;; hanging a page torn off into a window (file:../../doc/morphic.org::#tests)
    (sb-thread:make-thread
     (lambda ()
       (loop (let ((c (sb-bsd-sockets:socket-accept sock)))
               (sb-thread:make-thread
                (lambda ()
                  (ignore-errors
                    (let ((s (sb-bsd-sockets:socket-make-stream c :input t :output t
                                                                  :external-format :utf-8)))
                      (serve-one s)))
                  (ignore-errors (sb-bsd-sockets:socket-close c)))
                :name "http connection"))))
     :name "http")))

;;; ---- driving --------------------------------------------------------------------

(defun qmp-move (dx dy)
  (qmp-events (format nil "{\"type\":\"rel\",\"data\":{\"axis\":\"x\",\"value\":~d}}" dx)
              (format nil "{\"type\":\"rel\",\"data\":{\"axis\":\"y\",\"value\":~d}}" dy)))

(defun glide-to (x y)
  "Move the guest's pointer to X,Y with real relative motion, correcting twice (a
   PS/2 mouse has no absolute position to jump to)."
  (dotimes (pass 3)
    (let ((cx (probe-int "*cursor-x*")) (cy (probe-int "*cursor-y*")))
      (when (and cx cy (or (/= cx x) (/= cy y)))
        (dotimes (i 4) (qmp-move (round (- x cx) 4) (round (- y cy) 4)) (sleep 0.15))
        (sleep 0.5)))))

(defun click ()
  (qmp-events "{\"type\":\"btn\",\"data\":{\"down\":true,\"button\":\"left\"}}") (sleep 0.3)
  (qmp-events "{\"type\":\"btn\",\"data\":{\"down\":false,\"button\":\"left\"}}") (sleep 0.8))

(defun type-text (string)
  "Type STRING over QMP, with the shifted characters an address needs."
  (loop for ch across string
        do (case ch
             (#\: (qmp-hold "shift" "semicolon"))
             (#\/ (qmp-key "slash")) (#\. (qmp-key "dot")) (#\- (qmp-key "minus"))
             (#\Space (qmp-key "spc"))
             (t (qmp-key (string-downcase (string ch)))))
           (sleep 0.08)))

(defun js (expr &optional (seconds 15))
  "The visible tab's page evaluates EXPR; its value, printed (\"?\" on any failure)."
  (probe (format nil "(web-js ~s)" expr) seconds))

(defun wait-until (seconds fn)
  (loop repeat (* 2 seconds)
        thereis (funcall fn)
        do (sleep 0.5)))

(defun title () (probe "(let ((tb (web-visible-tab))) (and tb (web-tab-title tb)))"))

(defun element-center (id)
  "The screen point at the middle of element ID, worked out IN the guest from the
   page's own layout (getBoundingClientRect) and the pane's rect."
  (let ((s (probe (format nil "(let* ((r (read-json (coerce (web-js \"JSON.stringify(document.getElementById('~a').getBoundingClientRect())\") 'simple-string)))) (list (round (+ (first (web-tab-page-rect (web-visible-tab))) (* *web-zoom* (+ (jget r \"x\") (/ (jget r \"width\") 2))))) (round (+ (second (web-tab-page-rect (web-visible-tab))) (* *web-zoom* (+ (jget r \"y\") (/ (jget r \"height\") 2)))))))" id)
                      15)))
    (ignore-errors (let ((*read-eval* nil)) (read-from-string s)))))

(defun screen-octets ()
  "The guest's screen as QEMU sees it (a screendump into this run's scratch dir)."
  (let ((f (path "screen-now.ppm")))
    (ignore-errors (delete-file f))
    (qmp (format nil "{\"execute\":\"screendump\",\"arguments\":{\"filename\":\"~a\"}}" f))
    (sleep 0.5)
    (with-open-file (s f :element-type '(unsigned-byte 8) :if-does-not-exist nil)
      (and s (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
               (read-sequence v s) v)))))

(defun chooser () (probe "(getf *chooser-state* :kind)"))
(defun chooser-label () (probe "(getf *chooser-state* :label)"))

(defun chrome-pss-mb ()
  (probe "(let ((total 0)) (dolist (d (directory \"/proc/*/\")) (ignore-errors (let ((cmd (with-open-file (s (merge-pathnames \"cmdline\" d)) (read-line s nil \"\")))) (when (search \"chrome\" cmd) (with-open-file (s (merge-pathnames \"smaps_rollup\" d)) (loop for l = (read-line s nil) while l when (and (> (length l) 4) (string= \"Pss:\" l :end2 4)) do (incf total (parse-integer l :start 4 :junk-allowed t)))))))) (round total 1024))" 30))

(defun mem-available-mb ()
  (probe "(with-open-file (s \"/proc/meminfo\") (loop for l = (read-line s nil) while l when (search \"MemAvailable\" l) return (round (parse-integer l :start 13 :junk-allowed t) 1024)))"))

;;; ---- a page in a window (file:../../doc/morphic.org::#tests) --------------------------------------
;;; A web pane torn off into a trail window: its page is drawn into the window's
;;; backing store, at the window's own coordinates, and the window is copied to the
;;; screen. Everything that maps between the page and the screen must therefore add the
;;; window's corner: the frames painted (WEB-PRESENT-FRAME, into the store), the clicks
;;; and keys sent in (the body morph under the pointer, in its surface's coordinates),
;;; the wheel (the hand's point, made the pane's). This drives all of it by real input.

(defun page-origin ()
  "Where the visible tab's page coordinates start on the SCREEN: its pane's surface
   corner (a window's) plus the page rect's corner."
  (read-list (probe "(let* ((p (current-pane)) (r (web-tab-page-rect (web-visible-tab)))) (multiple-value-bind (ox oy) (lol.morph:surface-origin (pane-body p)) (list (+ ox (first r)) (+ oy (second r)))))")))

(defun read-list (s) (and s (ignore-errors (let ((*read-eval* nil)) (read-from-string s)))))

(defun element-on-screen (id)
  "The SCREEN point at the middle of element ID — in a window too (ELEMENT-CENTER
   gives it where the pane draws)."
  (let ((xy (element-center id))
        (o (read-list (probe "(multiple-value-list (lol.morph:surface-origin (pane-body (current-pane))))"))))
    (and xy o (list (+ (first xy) (first o)) (+ (second xy) (second o))))))

(defun screen-points (points)
  "The #xRRGGBB the guest's display shows at each (x y) of POINTS (one screendump)."
  (let ((v (screen-octets)))
    (when v
      ;; P6 header: "P6\nW H\n255\n"
      (let* ((nl1 (position 10 v)) (nl2 (position 10 v :start (1+ nl1))) (nl3 (position 10 v :start (1+ nl2)))
             (dims (map 'string #'code-char (subseq v (1+ nl1) nl2)))
             (w (parse-integer dims :junk-allowed t))
             (base (1+ nl3)))
        (loop for (x y) in points
              collect (let ((i (+ base (* 3 (+ (* y w) x)))))
                        (logior (ash (aref v i) 16) (ash (aref v (+ i 1)) 8) (aref v (+ i 2)))))))))

(defun window-store-points (points)
  "The same points, read from the focused window's backing store in the guest."
  (read-list (probe (format nil "(let* ((w (focused-window)) (b (lol.morph:surface-backing w)) (o (lol.morph:morph-bounds w))) (mapcar (lambda (p) (aref (lol.canvas:canvas-pixels b) (+ (* (- (second p) (second o)) (lol.canvas:canvas-w b)) (- (first p) (first o))))) '~s))" points) 10)))

(defun page-points (n)
  "N screen points spread over the visible page, avoiding the pointer."
  (let ((r (read-list (probe "(let* ((p (current-pane)) (r (web-tab-page-rect (web-visible-tab)))) (multiple-value-bind (ox oy) (lol.morph:surface-origin (pane-body p)) (list (+ ox (first r)) (+ oy (second r)) (third r) (fourth r))))")))
        (cx (probe-int "*cursor-x*")) (cy (probe-int "*cursor-y*")))
    (when r
      (destructuring-bind (x y w h) r
        (loop for i from 1 below (* 3 n)
              for px = (+ x 4 (mod (* i 131) (max 1 (- w 8))))
              for py = (+ y 4 (mod (* i 71) (max 1 (- h 8))))
              unless (and cx cy (< (abs (- px cx)) 40) (< (abs (- py cy)) 40))
                collect (list px py) into pts
              when (>= (length pts) n) return pts
              finally (return pts))))))

(defun address-prompt ()
  "C-l's candidate panel (file:../../doc/web-browser.org::#address-prompt-knows-paths), by real keys: a path lists the
   folder as CHROME sees it (from /mnt/host outside /home and /tmp), Tab takes a row,
   Enter opens the folder in Chrome; then the history offers the test page back."
  (format t "~&~%== the address prompt: paths and the history ==~%")
  (check "the test page is in the history, with its title"
         (search "LoL test index" (or (probe "(getf (first (web-history-matches \"10.0.2.2\")) :title)") "")))
  (qmp-hold "ctrl" "l") (sleep 0.6)
  (qmp-hold "ctrl" "u") (sleep 0.4)
  (type-text "/usr/sh") (sleep 0.6)
  (row "candidates for /usr/sh" (probe "(mapcar (lambda (c) (getf c :text)) (mb-cands *minibuffer*))"))
  (check "/usr/sh lists /usr/share/ (Chrome's root: the host's /usr, not the initramfs's)"
         (search "\"/usr/share/\"" (or (probe "(mapcar (lambda (c) (getf c :text)) (mb-cands *minibuffer*))") "")))
  (check "the panel is on screen, a morph of the desk"
         (string= "T" (probe "(and (find-if (lambda (m) (typep m 'minibuffer-panel)) (lol.morph:morph-children *world*)) t)")))
  (qmp-key "down") (sleep 0.4) (qmp-key "tab") (sleep 0.6)
  (check "Down, Tab: the line holds /usr/share/"
         (string= "\"/usr/share/\"" (probe "(mb-text *minibuffer*)")))
  (type-text "doc/") (sleep 0.6)
  (shot "web-address-path")
  (qmp-key "ret")
  (check "Enter opens the folder in Chrome (its own listing of file:///usr/share/doc/)"
         (wait-until 30 (lambda () (search "/usr/share/doc/" (or (title) "")))))
  (check "the prompt and its panel are gone"
         (string= "NIL" (probe "(or *minibuffer* (find-if (lambda (m) (typep m 'minibuffer-panel)) (lol.morph:morph-children *world*)))")))
  (qmp-hold "ctrl" "l") (sleep 0.6)
  (qmp-hold "ctrl" "u") (sleep 0.4)
  (type-text "lol test") (sleep 0.6)
  (row "candidates for \"lol test\"" (probe "(mapcar (lambda (c) (getf c :label)) (mb-cands *minibuffer*))"))
  (shot "web-address-history")
  (qmp-hold "ctrl" "n") (sleep 0.4)
  (qmp-key "ret")
  (check "C-n, Enter: the page from the history loads"
         (wait-until 30 (lambda () (search "LoL test index" (or (title) ""))))))

(defun page-in-a-window ()
  (format t "~&~%== a page in a window ==~%")
  (probe (format nil "(web-navigate (web-visible-tab) \"http://10.0.2.2:~d/two.html\")" *http-port*))
  (row "page two loaded (tiled)" (wait-until 30 (lambda () (search "LoL page two" (title)))))
  (qmp-hold "meta_l" "g") (sleep 1.2) (qmp-key "esc") (sleep 0.6)
  (probe "(progn (lol.morph:set-morph-bounds (focused-window) (list 120 90 900 600)) t)")
  (sleep 1.0)
  (check "SuperL-g tears the web tab off into a window, focused"
         (string= (probe "(let ((w (focused-window))) (and w (eq :web (view-kind (pane-view (window-pane w)))) (typep (pane-body (window-pane w)) 'web-body)))") "T"))
  ;; load a page from the keys, in the window: C-l, an address, Return
  (qmp-hold "ctrl" "l") (sleep 0.8)
  (check "C-l in the window opens the address prompt" (string= (probe "(and *minibuffer* t)") "T"))
  (qmp-hold "ctrl" "u") (sleep 0.4)                  ; it holds the current address: clear it
  (type-text (format nil "10.0.2.2:~d/index.html" *http-port*))
  (row "the prompt holds" (probe "(and *minibuffer* (mb-text *minibuffer*))"))
  (qmp-key "ret")
  (check "an address typed in the window loads the page there"
         (wait-until 30 (lambda () (search "LoL test index" (title)))))
  (row "title, url, state" (probe "(let ((tb (web-visible-tab))) (list (web-tab-title tb) (web-tab-url tb) (web-tab-state tb) (current-pane)))"))
  (let ((f0 (probe-int "(web-tab-frames (web-visible-tab))")))
    (wait-until 20 (lambda () (let ((f (probe-int "(web-tab-frames (web-visible-tab))"))) (and f f0 (> f f0)))))
    (sleep 1.5)
    (check "the page's viewport is the window's pane (innerWidth = the page rect's width)"
           (let ((iw (ignore-errors (parse-integer (js "window.innerWidth") :junk-allowed t)))
                 (pw (probe-int "(round (third (web-tab-page-rect (web-visible-tab))) *web-zoom*)")))
             (format t "~&  innerWidth ~a, page rect width ~a~%" iw pw)
             (and iw pw (<= (abs (- iw pw)) 2))))
    (let* ((pts (page-points 24)) (store (window-store-points pts)) (shown (screen-points pts)))
      (check "frames are painted into the window's store, and the screen shows them there"
             (and pts store shown (equal store shown)
                  ;; (not all one colour: the page really is in them)
                  (> (length (remove-duplicates store)) 1)))))
  ;; scroll: the wheel over the page in the window
  (let ((o (page-origin)))
    (when o (glide-to (+ (first o) 200) (+ (second o) 200))))
  (qmp-wheel "down" 3)
  (check "the wheel over the page in the window scrolls it"
         (wait-until 20 (lambda () (let ((y (ignore-errors (parse-integer (js "window.scrollY") :junk-allowed t))))
                                     (and y (> y 50))))))
  ;; back to the top, and settled there before the link is measured
  (sleep 2.0) (js "window.scrollTo(0,0)")
  (wait-until 10 (lambda () (equal "0" (js "window.scrollY"))))
  (sleep 1.0)
  (probe "(progn (defvar *zz-m* nil) (setf *zz-m* nil) (sb-int:encapsulate 'web-mouse 'zz (lambda (f tab type cx cy &rest r) (unless (equal type \"mouseMoved\") (push (list type (round cx) (round cy)) *zz-m*)) (apply f tab type cx cy r))) t)")
  ;; click: the link, at its place on the screen inside the window
  (let ((xy (element-on-screen "go")))
    (format t "~&  link 'go' on the screen at ~a, scrollY ~a~%" xy (js "window.scrollY"))
    (when xy (glide-to (first xy) (second xy)) (click)))
  (row "sent to the page" (probe "(let ((*print-pretty* nil)) (prin1-to-string (reverse *zz-m*)))"))
  (probe "(sb-int:unencapsulate 'web-mouse 'zz)")
  (check "a real click on a link in the window navigates"
         (wait-until 30 (lambda () (search "LoL page two" (title)))))
  (sleep 1) (qmp-hold "meta_l" "left")
  (wait-until 30 (lambda () (search "LoL test index" (title))))
  (sleep 1.5)
  ;; type: into the input, clicked in the window
  (let ((xy (element-on-screen "q")))
    (when xy (glide-to (first xy) (second xy)) (click)))
  (wait-until 10 (lambda () (search "q" (js "document.activeElement.id"))))
  (type-text "in a window")
  (check "keys typed in the window reach the page's focused input"
         (wait-until 20 (lambda () (search "in a window" (js "document.getElementById('q').value")))))
  ;; move the window by its title bar: the page goes with it, and clicks still land
  (let ((b0 (read-list (probe "(lol.morph:morph-bounds (focused-window))"))))
    (when b0
      (glide-to (+ (first b0) 80) (+ (second b0) 6))
      (qmp-events "{\"type\":\"btn\",\"data\":{\"down\":true,\"button\":\"left\"}}") (sleep 0.3)
      (dotimes (i 4) (qmp-move 30 20) (sleep 0.3))
      (qmp-events "{\"type\":\"btn\",\"data\":{\"down\":false,\"button\":\"left\"}}") (sleep 1.0))
    (let ((b1 (read-list (probe "(lol.morph:morph-bounds (focused-window))"))))
      (format t "~&  window moved ~a -> ~a~%" b0 b1)
      (check "the window moved by its title bar, the page with it"
             (and b0 b1 (= (first b1) (+ (first b0) 120)) (= (second b1) (+ (second b0) 80))))
      (sleep 1.0)
      (let* ((pts (page-points 24)) (store (window-store-points pts)) (shown (screen-points pts)))
        (check "... the screen shows the page at the window's new place (= its store)"
               (and pts store shown (equal store shown))))
      (let ((xy (element-on-screen "go")))
        (format t "~&  link 'go' now at ~a~%" xy)
        (when xy (glide-to (first xy) (second xy)) (click)))
      (check "... and a click on the link at its new place still navigates"
             (wait-until 30 (lambda () (search "LoL page two" (title)))))))
  (shot "web-in-window")
  ;; back into the tab strip for what follows
  (qmp-hold "meta_l" "g") (sleep 0.6) (qmp-key "t") (sleep 1.0)
  (check "SuperL-g t re-tiles the web window" (string= (probe "(desk-windows)") "NIL")))

;;; ---- the checks -------------------------------------------------------------------

(defun checks ()
  (unless (equal (sb-posix:getenv "LOL_GUEST_HOSTROOT") "1")
    (format t "~&LOL_GUEST_HOSTROOT=1 is not set — Chrome lives on the host's root.~%"))
  (start-http)
  (quiet-kernel-console)
  (wait-for-browser)
  (format t "~&~%== where Chrome comes from ==~%")
  (row "/mnt/host/usr/bin/google-chrome" (probe "(and (probe-file \"/mnt/host/usr/bin/google-chrome\") t)"))
  (row "container launcher loaded" (probe "(fboundp 'container-command-line)"))
  (row "MemAvailable before (MB)" (mem-available-mb))

  (format t "~&~%== SuperL-b, an address, a page ==~%")
  (let ((t0 (get-internal-real-time)))
    (qmp-hold "meta_l" "b") (sleep 1.5)
    (check "SuperL-b opens a web tab" (string= (probe "(and (web-visible-tab) t)") "T"))
    (check "... with the address prompt open" (string= (probe "(and *minibuffer* t)") "T"))
    (type-text (format nil "10.0.2.2:~d/index.html" *http-port*))
    (qmp-key "ret")
    (check "the page loads; its title is read back"
           (wait-until 180 (lambda () (search "LoL test index" (title)))))
    (row "seconds to first page (Chrome cold start)"
         (round (- (get-internal-real-time) t0) internal-time-units-per-second)))
  (row "Chrome state" (probe "*web-chrome-state*"))
  (row "error, if any" (probe "*web-error*"))
  (row "sandbox" (probe "(web-sandbox-p)"))
  ;; the home page is the project's own guide (LOL_GUEST_HOSTROOT: the repo is under
  ;; the shared /home at the same path the build froze)
  (row "home" (probe "(web-home-url)"))
  (check "a tab with no URL opens the guide (doc/guide/index.html)"
         (and (search "doc/guide/index.html" (or (probe "(web-home-url)") ""))
              (progn (probe "(progn (web-new-tab) t)")
                     (wait-until 60 (lambda () (search "Lisp-over-Linux guide" (title)))))))
  ;; back to the test page's tab: every check below means IT (the guide tab, focused
  ;; now, made them all fail from 374c1e6 to 2026-10-16)
  (probe "(progn (activate-trail (position-if (lambda (tr) (search \"LoL test index\" (trail-title tr))) *trails*)) t)")
  (qmp-key "esc")
  (check "a frame arrived and was decoded"
         (wait-until 30 (lambda () (string= (probe "(and (web-tab-frame-px (web-visible-tab)) t)") "T"))))
  (check "the tab strip shows the page title"
         (wait-until 10 (lambda () (search "LoL test index" (probe "(trail-title (current-trail))")))))
  (shot "web-index")

  (format t "~&~%== the pointer and the keys ==~%")
  (let ((xy (element-center "go")))
    (row "link 'go' at" xy)
    (when xy (glide-to (first xy) (second xy)) (click)))
  (check "a real click on a link navigates"
         (wait-until 30 (lambda () (search "LoL page two" (title)))))
  (sleep 1)
  (qmp-hold "meta_l" "left")
  (check "SuperL-Left goes back"
         (wait-until 30 (lambda () (search "LoL test index" (title)))))
  (sleep 1)
  (let ((xy (element-center "q")))
    (when xy (glide-to (first xy) (second xy)) (click)))
  (wait-until 10 (lambda () (search "q" (js "document.activeElement.id"))))
  (type-text "hello web")
  (check "typed keys reach the focused input"
         (wait-until 20 (lambda () (search "hello web" (js "document.getElementById('q').value")))))
  ;; with two tabs open (the guide's, above), the wheel only scrolls the one Chrome
  ;; has in front (WEB-ACTIVATE): this check failed for that reason once the index
  ;; tab was refocused
  (qmp-wheel "down" 3)
  (check "the wheel scrolls the page"
         (wait-until 20 (lambda () (let ((y (ignore-errors (parse-integer (js "window.scrollY") :junk-allowed t))))
                                     (and y (> y 50))))))
  (shot "web-scrolled")
  (row "input -> frame latencies (ms, newest first)" (probe "(web-tab-latencies (web-visible-tab))"))
  (row "last JPEG decode (ms)" (probe "(web-tab-last-frame-ms (web-visible-tab))"))
  (row "frame size" (probe "(list (web-tab-frame-w (web-visible-tab)) (web-tab-frame-h (web-visible-tab)))"))
  (row "frames received" (probe "(web-tab-frames (web-visible-tab))"))
  (row "Chrome PSS, all its processes (MB)" (chrome-pss-mb))
  (row "MemAvailable with one page (MB)" (mem-available-mb))

  (format t "~&~%== a <select>: the popup headless Chrome draws where we cannot see ==~%")
  (probe (format nil "(web-navigate (web-visible-tab) \"http://10.0.2.2:~d/pick.html\")" *http-port*))
  (check "the picker page loads"
         (wait-until 30 (lambda () (search "LoL pickers" (js "document.title")))))
  (wait-until 15 (lambda () (string= (js "typeof window.__lolPickerApply") "\"function\"")))
  (sleep 2)
  (let ((before (screen-octets))
        (xy (element-center "s")))
    (row "select 's' at" xy)
    (when xy (glide-to (first xy) (second xy)) (click))
    (check "a real click on the <select> opens OUR chooser"
           (wait-until 15 (lambda () (string= (chooser) ":SELECT"))))
    (check "... on the current option (Apple)" (search "Apple" (chooser-label)))
    (shot "web-select-open")
    (check "... and it is on the screen (the screendump changed)"
           (let ((after (screen-octets))) (and before after (not (equalp before after)))))
    ;; (Not asked here whether Chrome's own popup stayed shut: WEB-JS from this REPL
    ;; thread waits for the browser's loop to deliver the answer, and the loop is
    ;; inside the modal chooser — so the question times out. tests/host/web-test.lisp, with
    ;; no modal loop, asserts the select is not :open.)
    )
  (qmp-key "down") (sleep 0.6)
  (row "after Down" (chooser-label))
  (qmp-key "down") (sleep 0.6)
  (check "Down skips the disabled Carrot (Banana -> Daikon)" (search "Daikon" (chooser-label)))
  (qmp-key "ret")
  (check "Enter chooses: the chooser closes"
         (wait-until 10 (lambda () (string= (chooser) "NIL"))))
  (check "... the page's value is d and its onchange ran (the title)"
         (wait-until 15 (lambda () (and (search "picked d" (js "document.title"))
                                        (search "d" (js "document.getElementById('s').value"))))))
  (sleep 1)
  (let ((xy (element-center "s")))
    (when xy (glide-to (first xy) (second xy)) (click)))
  (wait-until 15 (lambda () (string= (chooser) ":SELECT")))
  (check "the chooser reopens on the current value (Daikon)" (search "Daikon" (chooser-label)))
  (qmp-key "up") (sleep 0.4)
  (qmp-key "esc")
  (check "Esc closes it ..." (wait-until 10 (lambda () (string= (chooser) "NIL"))))
  (sleep 1)
  (check "... and changes nothing (still d, one change event)"
         (and (search "d" (js "document.getElementById('s').value"))
              (string= (js "window.changes") "1")))
  (qmp-key "spc")
  (check "Space on the focused select opens it from the keyboard"
         (wait-until 10 (lambda () (string= (chooser) ":SELECT"))))
  (qmp-key "esc")
  (wait-until 10 (lambda () (string= (chooser) "NIL")))

  (page-in-a-window)
  (address-prompt)

  (format t "~&~%== the public web, and the sandbox ==~%")
  ;; No precondition on OUR /etc/resolv.conf: lol-ct gives the container one (ours,
  ;; else the host's), and Chrome resolves inside the container.
  (probe "(web-navigate (web-visible-tab) \"https://example.com/\")")
  (check "a public HTTPS page loads (example.com)"
         (wait-until 60 (lambda () (search "Example Domain" (title)))))
  (shot "web-example")
  ;; chrome://sandbox is Chrome's own report on its renderers' confinement
  (probe "(web-navigate (web-visible-tab) \"chrome://sandbox\")")
  (wait-until 20 (lambda () (search "Sandbox" (title))))
  (sleep 2)
  (let ((text (row "chrome://sandbox says"
                   (js "document.body.innerText.split('\\n').filter(l=>/sandbox|Namespace|Seccomp|Layer/i.test(l)).join(' | ')"))))
    (check "Chrome's own sandbox is on inside the container (chrome://sandbox)"
           (search "adequately sandboxed" text)))

  (format t "~&~%== shutting Chrome down ==~%")
  (probe "(web-shutdown)" 30)
  (sleep 2)
  (check "WEB-SHUTDOWN leaves no Chrome process"
         (string= "0" (probe "(count-if (lambda (d) (ignore-errors (search \"chrome\" (with-open-file (s (merge-pathnames \"cmdline\" d)) (read-line s nil \"\"))))) (directory \"/proc/*/\"))")))
  (check "... and no zombie child of PID 1"
         (string= "0" (probe "(count-if (lambda (d) (ignore-errors (with-open-file (s (merge-pathnames \"stat\" d)) (let ((l (read-line s nil \"\"))) (search \") Z \" l))))) (directory \"/proc/*/\"))"))))

(run-guest-checks "web" #'checks)
