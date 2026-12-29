;;;; run-browser.lisp — the drill-down code browser, live in an X11 window.
;;;;
;;;;   sbcl --script host/run-browser.lisp
;;;;
;;;; Wires the real headless layers (registry -> model -> present, from src/)
;;;; to the pixel toolkit (canvas/x11/textview/widgets) via the shell and the desk's
;;;; morphs (morph/morphic/overlays) — build.sh's LISP_SOURCES order, minus what needs
;;;; the guest. It load-RECORDS the whole stack — including the browser's own source —
;;;; so you can browse the browser: a CL-USER tab and a Workspace tab, drill a
;;;; definition, read its code, drill its senders.
;;;;
;;;; Keys: up/down move · Enter drill · Backspace back · click a breadcrumb to pop
;;;; to that level · PageUp/PageDown and the mouse WHEEL scroll · SuperL-q quits (q is back).
;;;;
;;;; Esc does NOT quit — it is the Emacs Meta prefix (so Esc . is M-., jump to
;;;; definition, and Esc , is M-, Senders). Quit with SuperL-q from anywhere: the
;;;; leave menu opens, and any choice in it ends the window (there is nothing here to
;;;; power off).
;;;;
;;;; Every overlay works here as in the guest — the Spotter, the menus and the halo, the
;;;; value prompt, the clipboard manager, the cheatsheet, the debugger — because they
;;;; are morphs in the same world, and the ones that wait for an answer turn THIS
;;;; backend's loop while they wait: HOST-CYCLE, one turn of it, is installed as
;;;; *WORLD-CYCLE*, the X11 twin of the guest's FB-CYCLE (file:../doc/morphic.org::#backends, doc/x11.org).
;;;; fb-browser.lisp is loaded for the debugger and the cheatsheet it defines; nothing
;;;; in it touches /dev/fb0 until RUN-BROWSER-FB, which this file never calls.
;;;;
;;;; A host test loads this file as a library (CL-USER::*RUN-BROWSER-LIBRARY* bound
;;;; first): then no display is opened, and HOST-CYCLE can be turned with any event
;;;; source and presenter (tests/host/x11-test.lisp).
;;;;
;;;; The web pane works here too (SuperL-b, or the Spotter's "web"): web.lisp starts
;;;; the host's /usr/bin/google-chrome directly, headless, and its pipe wakes this loop
;;;; as it wakes the guest's — the services of fb-browser.lisp (*FB-SERVICES*). So a
;;;; page and its DevTools (F12, file:../doc/web-browser.org::#inspector-devtools) can be
;;;; tried by hand without booting anything. Its Chrome profile is
;;;; ~/.lol/web/chrome-host, not the environment's ~/.lol/web/chrome: a Chrome that
;;;; died with the environment leaves a lock naming another host, and the two are never
;;;; meant to share one. LOL_WEB_PROFILE=DIR picks another; LOL_HOST_SIZE=WxH sizes the
;;;; window (1000x720 by default — DevTools wants more).

(require :sb-bsd-sockets) (require :sb-introspect) (require :sb-posix)

(let* ((here (make-pathname :directory (pathname-directory *load-truename*))))
  (flet ((f (p) (merge-pathnames p here)))
    (handler-bind ((warning #'muffle-warning))
      ;; the session log first (agent.lisp names its locks to the stall watcher at
      ;; load time), then the registry, which DEFINES load-recording (plain load)
      (load (f "../tests/support/host-logging.lisp"))
      (load (f "../src/image/registry.lisp"))
      ;; everything else is loaded AND source-captured, so it is all browsable. The
      ;; list is render-frame.lisp's *STACK* (the guest's LISP_SOURCES minus what
      ;; wants hardware) plus x11.lisp, fb.lisp and fb-browser.lisp (for the debugger
      ;; and the cheatsheet) and the web pane (lol-home.lisp for its files, then
      ;; web-cdp.lisp and web.lisp AFTER fb-browser.lisp, so it registers its
      ;; service); keep the two in step.
      (dolist (m '("../src/system/lol-home.lisp" "../src/image/sbcl-source.lisp" "../src/image/model.lisp"
                   "../src/browser/present.lisp" "../src/browser/tour.lisp"
                   "../src/browser/examples.lisp" "../src/browser/stage.lisp"
                   "../src/graphics/ttf.lisp" "../src/graphics/canvas.lisp" "x11.lisp" "../src/graphics/textview.lisp" "../src/graphics/widgets.lisp" "../src/graphics/morph.lisp"
                   "../src/graphics/fb.lisp" "../src/editor/ansi.lisp" "../src/editor/line-editor.lisp"
                   "../src/editor/clipboard.lisp" "../src/editor/paredit.lisp" "../src/editor/org.lisp" "../src/system/sysinfo.lisp"
                   "../src/formats/inflate.lisp" "../src/formats/image.lisp"
                   "../src/files/files.lisp" "../src/terminal/terminal.lisp" "../src/terminal/pty.lisp"
                   "../src/files/file-views.lisp"
                   "../src/browser/shell.lisp" "../src/files/file-manager.lisp" "../src/editor/org-mode.lisp" "../src/terminal/runs.lisp"
                   "../src/terminal/containers.lisp" "../src/formats/json.lisp"
                   "../src/agent/agent-wire.lisp" "../src/agent/agent.lisp"
                   "../src/agent/agent-ui.lisp" "../src/terminal/terminal-pane.lisp" "../src/browser/morphic.lisp"
                   "../src/browser/overlays.lisp" "../src/graphics/framebuffer.lisp" "../src/system/meminfo.lisp"
                   "../src/browser/fb-browser.lisp"
                   "../src/web/web-cdp.lisp" "../src/web/web.lisp"))
        (load-recording (f m))))))

(in-package :cl-user)

;;; ---- the host's loop, one turn at a time ------------------------------------------
;;; The guest's loop (FB-CYCLE) polls evdev and the console; this one reads X events.
;;; Otherwise they are the same turn: repair what is damaged and send it, wait for
;;; something (input, or the earliest step deadline), turn it into the world's events
;;; and route them, step what steps. The X specifics are three functions, so a test
;;; can turn the very same cycle with a scripted event source and no display.

(defvar *host-canvas* nil "The canvas the world repairs into: the window's pixels.")
(defvar *host-next-event* nil
  "(lambda (wait-ms)) -> the next X event (lol.x11's EVENT), NIL when none came within
   WAIT-MS (-1: wait for one), or :CLOSED when the display went away.")
(defvar *host-present* nil "(lambda (canvas)): show the canvas (X: PutImage).")
(defvar *host-decode* nil "(lambda (keycode state)) -> a key: a character or a keyword.")

(defun x11-world-events (e)
  "X event E as the world's events (src/graphics/morph.lisp): a key, the buttons (X has no
   scroll axis: the wheel is BUTTONS 4 (up) and 5 (down), one press per notch — the
   host's counterpart of the guest's evdev REL_WHEEL record, file:../doc/input.org::#same-gesture-host-x11), a
   release, a drag (motion with button 1 held: Button1Mask, #x100) or a bare move."
  (flet ((ev (kind &rest args)
           (list (apply #'lol.morph:make-event :kind kind
                        :x (or (lol.x11:event-x e) 0) :y (or (lol.x11:event-y e) 0)
                        :state (lol.x11:event-state e) args))))
    (case (lol.x11:event-kind e)
      (:key-press
       (let ((key (funcall *host-decode* (lol.x11:event-detail e) (lol.x11:event-state e))))
         (and key (ev :key :key key))))
      (:button-press
       (case (lol.x11:event-detail e)
         (1 (ev :down))
         (2 (ev :middle))                      ; paste PRIMARY / the halo
         (3 (ev :right))                       ; the context menu
         (4 (ev :wheel :notches 1))
         (5 (ev :wheel :notches -1))))
      (:button-release (and (= 1 (lol.x11:event-detail e)) (ev :up)))
      (:motion (if (logtest #x100 (lol.x11:event-state e)) (ev :drag) (ev :move)))
      ;; part of the window was uncovered: X says which rect; that, and no more
      (:expose (lol.morph:invalidate *world* (list (lol.x11:event-x e) (lol.x11:event-y e)
                                                   (lol.x11:event-w e) (lol.x11:event-h e)))
               nil)
      (:error (format t "~&X11 error ~a~%" (lol.x11:event-detail e)) nil)
      (t nil))))

(defun host-cycle ()
  "One turn of the X11 host's loop (installed as *WORLD-CYCLE*, so an overlay that waits
   turns it too): repair and present; wait for an X event, a service's fd or the
   earliest deadline (a step's, a service's); route what came, and whatever else is
   already pending; run the services (a web page's frames, the terminals: what
   fb-browser.lisp's FB-CYCLE does with *FB-SERVICES*); step. -> :QUIT when the display
   went away or the environment asked to end."
  (when (lol.morph:world-repair *world* *host-canvas*)
    ;; X takes the whole canvas (PutImage in bands): on the host that is cheap enough
    ;; not to send rects
    (funcall *host-present* *host-canvas*))
  (let ((e (funcall *host-next-event*
                    (apply #'earliest-timeout (lol.morph:world-step-timeout *world*)
                           (fb-service-call :timeout)))))
    (loop while e
          do (when (eq e :closed) (return-from host-cycle :quit))
             (dolist (we (x11-world-events e))
               (when (or (eq :quit (lol.morph:world-dispatch *world* we)) *world-quit*)
                 (return-from host-cycle :quit))
               ;; a bare move: a web page under the pointer hears it (its hover, the
               ;; element DevTools' picker lights) unless an overlay has the pointer
               (when (and (eq (lol.morph:event-kind we) :move) (not (top-overlay)))
                 (fb-service-call :motion (lol.morph:event-x we) (lol.morph:event-y we))))
             (setf e (funcall *host-next-event* 0))))
  ;; a frame is painted where its pane is (PAINT-INTO) and sent by the next repair;
  ;; what else a service changed, the desk finds by the morphs' signatures
  (when (member :redraw (fb-service-call :run *host-canvas* (lol.morph:world-damaged-p *world*)))
    (environment-changed))
  (lol.morph:world-step *world*)
  nil)

(sb-alien:define-alien-routine ("poll" %host-poll) sb-alien:int
  (fds (sb-alien:* sb-alien:unsigned-char)) (nfds sb-alien:unsigned-long) (timeout sb-alien:int))

(defun host-poll (fds timeout-ms)
  "poll(2) FDS for input (POLLIN) for at most TIMEOUT-MS (-1: no limit). -> the fds
   that are readable or hung up, NIL when the time ran out. Each pollfd is 8 octets:
   int fd, short events, short revents."
  (let* ((n (length fds))
         (buf (make-array (* 8 (max n 1)) :element-type '(unsigned-byte 8) :initial-element 0)))
    (loop for fd in fds for o from 0 by 8
          do (setf (sb-sys:sap-ref-32 (sb-sys:vector-sap buf) o) fd
                   (aref buf (+ o 4)) 1))                     ; POLLIN
    (sb-sys:with-pinned-objects (buf)
      (%host-poll (sb-sys:vector-sap buf) n timeout-ms))
    (loop for fd in fds for o from 0 by 8
          unless (zerop (logand (aref buf (+ o 6)) #b11001))  ; POLLIN POLLHUP POLLERR
            collect fd)))

(defun x11-next-event-fn (d)
  "*HOST-NEXT-EVENT* over display D: the next X event; NIL when WAIT-MS ran out first
   or a service's fd (Chrome's pipe, a terminal's pty: FB-SERVICE-FDS) became
   readable, so the turn runs the services; :CLOSED when the display went away. One
   poll(2) over the X socket and those fds, as the guest's loop polls its devices —
   idle costs nothing. lol.x11's stream may hold an event already read off the
   socket, so it is asked first."
  (let ((xfd (lol.x11:display-fd d)))
    (lambda (wait-ms)
      (or (lol.x11:next-event d :wait nil)
          (let ((ready (and (/= wait-ms 0) (host-poll (cons xfd (fb-service-fds)) wait-ms))))
            (cond ((not (member xfd ready)) nil)
                  ;; readable, yet no whole event in the stream: the server hung up
                  ((lol.x11:next-event d :wait nil))
                  (t :closed)))))))

(defun install-host-backend (w h)
  "The world, the overlays' hooks and the loop for a W x H host screen."
  (setf *host-canvas* (lol.canvas:make-canvas w h)
        *world* (make-desk w h)
        *value-prompt* 'run-value-prompt     ; the shell asks; an overlay reads
        *chooser* 'run-chooser               ; ... and shows its menus and halos
        *world-cycle* 'host-cycle            ; what a waiting overlay turns
        *world-quit* nil))

(unless (and (boundp '*run-browser-library*) (symbol-value '*run-browser-library*))
  ;; the font: $LOL_FONT, else the host's Cascadia Mono NF or DejaVu Sans Mono, else the bitmap —
  ;; resizable at run time with SuperL-= / SuperL-- / SuperL-0 (doc/fonts.org)
  (set-browser-font
   (open-browser-font (list (sb-ext:posix-getenv "LOL_FONT")
                            "/usr/share/fonts/truetype/cascadia-code/CascadiaMonoNF.ttf"
                            "/usr/share/fonts/truetype/dejavu/DejaVuSansMono.ttf")
                      (merge-pathnames "../initramfs/cozette.lolf"
                                       (make-pathname :directory
                                                      (pathname-directory *load-truename*)))
                      :fallbacks (host-symbol-fonts)))
  (let* ((size (let ((s (sb-ext:posix-getenv "LOL_HOST_SIZE")))
                 (and s (let ((x (position #\x s)))
                          (and x (list (parse-integer s :end x :junk-allowed t)
                                       (parse-integer s :start (1+ x) :junk-allowed t)))))))
         (w (or (first size) 1000)) (h (or (second size) 720))
         (d (lol.x11:open-display w h :title "lol - code browser")))
    ;; the web pane's own Chrome profile (see the header)
    (setf *web-profile* (or (sb-ext:posix-getenv "LOL_WEB_PROFILE")
                            (lol-path "web/chrome-host") "/tmp/lol-web/chrome-host"))
    (open-environment (find-package :cl-user))           ; browser + Workspace tabs
    (format t "~&Code browser open. up/down move · Enter drill · Backspace back · SuperL-q quits (q is back).~%")
    (format t "Try: drill DRAW-ALIEN for its source, back out, drill a class, inspect a value.~%")
    (finish-output)
    (setf *host-next-event* (x11-next-event-fn d)
          *host-present* (lambda (canvas) (lol.x11:present d canvas))
          *host-decode* (lambda (code state) (lol.x11:decode-key d code state)))
    (install-host-backend w h)
    (unwind-protect
         (loop until (or (eq :quit (host-cycle)) *world-quit*))
      (setf *world-cycle* nil)
      (web-shutdown)                    ; Chrome closed, its profile flushed
      (lol.x11:close-display d)))
  (format t "~&bye.~%"))
