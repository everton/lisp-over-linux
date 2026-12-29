;;;; check-morphic.lisp — the World, in the booted guest (file:../../doc/morphic.org::#core-lol-morph through file:../../doc/morphic.org::#stepping).
;;;;
;;;;     sbcl --script tests/guest/check-morphic.lisp        ; LOL_PORT=4111 to run beside another
;;;;
;;;; A. The world (step 1, and file:../../doc/morphic.org::#shell-tree-morphs: the shell is a tree of morphs). The environment is
;;;;    a DESK whose only child is the tiled shell, covering the screen: a tab strip,
;;;;    the trail area holding the trail's panes, the status line; the keyboard focus is
;;;;    the expanded pane. A key in it repairs that pane and nothing else (the shell's
;;;;    own morph does not draw), a bare pointer move repairs nothing; the halo's
;;;;    outermost layer is the SHELL-MORPH instance.
;;;;
;;;; B. Windows (step 2), every step by real input: SuperL-g on the only tab refuses;
;;;;    on a second it tears the trail off and grabs it, arrows move it a cell, Ctrl-
;;;;    arrows resize; the title bar DRAGGED with QEMU's left button moves it by exactly
;;;;    the pointer's travel, opaquely (copied at every step, never redrawn), and the
;;;;    screendump shows the region it uncovered repaired — pixel for pixel the shell
;;;;    drawn fresh — and the window where it now is; a key in the window repairs its
;;;;    pane's rect and nothing else: the pane redrawn in the window's store, copied out
;;;;    (the per-rect records say which morph drew); a bare move over it repairs
;;;;    nothing; the grip resizes; a click raises the
;;;;    window under it; SuperL-g t re-tiles; a tab dragged out of the strip becomes a
;;;;    window under the pointer, one dropped on the strip re-tiles, the close box
;;;;    closes; the window keys are in the SuperL-? cheatsheet; and, for the record,
;;;;    what a full repair, a window move and a key in a window cost in this guest.
;;;;
;;;; C. A live pane in a window: a terminal (on a diskless guest it runs the image's
;;;;    own REPL) torn off; keys reach its program, the answer comes back through the
;;;;    terminal service, painted into the window's store and copied out; SuperL-w
;;;;    closes it and hangs it up.
;;;;
;;;; D. The halo acts on the window (step 3): the middle button and Up reach its layer;
;;;;    Move and Resize follow QEMU's pointer with no button held and a click / Return
;;;;    puts it down; Inspect, the BOUNDS row, C-c C-c and a typed list move it, and the
;;;;    screendump shows it there; the handles are in the cheatsheet.
;;;;
;;;; E. The overlays are morphs (step 4): the old modal loops are gone; a terminal
;;;;    printing on its own keeps printing behind an open Spotter and an open menu (the
;;;;    screendump shows its grid changing under the menu); keys reach the overlay.
;;;;
;;;; F. Stepping (step 5): idle, the loop turns about once a second (the clock); a
;;;;    running stage's pane steps by itself and each of its repairs is its body alone,
;;;;    drawn by that pane alone; paused, the step deadline is -1 again. Prints what a
;;;;    body-only step costs against a full repair.
;;;;
;;;; G. file:../../doc/morphic.org::#pane-s-body-morph, file:../../doc/morphic.org::#hand-press-progress-drag: a pane's body is a morph (the tiled list's LIST-BODY, the window's
;;;;    TEXT-BODY; a key typed into the window's text repairs one line of it), and drag
;;;;    and drop by QEMU's pointer — a row into a Workspace in a window, onto the tab
;;;;    strip, onto an inspector field — and by keys (SuperL-p, SuperL-d, Esc,
;;;;    SuperL-S-d); the keys are in the cheatsheet.
;;;;
;;;; H. What it costs in this guest, 50-run averages, each a real event or a damage,
;;;;    repaired and sent: a key in a text view beside a list, a key in a window, a full
;;;;    repair, a stage step (file:../../doc/morphic.org::#costs).
;;;;
;;;; I. More tabs than fit (file:../../doc/code-browser.org::#environment-trails-spotter-tiled): sixteen more tabs, and the
;;;;    focused one still has its tab with a … button before the run; SuperL-Tab wraps
;;;;    to the first and the run slides back, the button now after it; QEMU's pointer
;;;;    pressing … opens every tab as a menu, whose 3 picks tab 3; SuperL-t opens it
;;;;    too, on the current tab, Up and Return pick the one before; SuperL-t is in the
;;;;    cheatsheet.
;;;;
;;;; Evidence is read back over the net REPL — the world's own counters (each morph's
;;;; MORPH-DRAWS, the world's LAST-REPAIR) — and input is real: QMP keys and pointer
;;;; motion, through evdev, as a hand would make them.

(load (merge-pathnames "../support/guest-harness.lisp"
                       (make-pathname :directory (pathname-directory *load-truename*))))
(handler-bind ((warning #'muffle-warning))
  (load (merge-pathnames "../../host-client/png.lisp"
                         (make-pathname :directory (pathname-directory *load-truename*)))))

(in-package :lol.guest)

(defun qmp-move (dx dy)
  "Move the emulated PS/2 mouse by DX,DY — real EV_REL records in the guest."
  (qmp-events (format nil "{\"type\":\"rel\",\"data\":{\"axis\":\"x\",\"value\":~d}}" dx)
              (format nil "{\"type\":\"rel\",\"data\":{\"axis\":\"y\",\"value\":~d}}" dy)))

(defun shell-draws () (probe-int "(lol.morph:morph-draws (desk-shell *world*))"))
(defun pane-draws () (probe-int "(lol.morph:morph-draws (pane-body (holder-pane (desk-shell *world*))))"))
(defun repairs () (probe-int "(lol.morph:world-repairs *world*)"))

(defun section-a ()
  (format t "~&~%== A. the world with one morph ==~%")
  (check "the environment runs in a desk" (string= (probe "(typep *world* 'desk)") "T"))
  (check "... whose only child is the tiled shell"
         (string= (probe "(mapcar (lambda (m) (type-of m)) (lol.morph:morph-children *world*))")
                  "(SHELL-MORPH)"))
  (check "... covering the whole screen"
         (string= (probe "(equal (lol.morph:morph-bounds (desk-shell *world*)) (list 0 0 *fb-xres* *fb-yres*))")
                  "T"))
  (check "... a tree: the tab strip (the tray its child), the trail area, the status line"
         (string= (probe "(list (mapcar (lambda (m) (type-of m)) (lol.morph:morph-children (desk-shell *world*))) (mapcar (lambda (m) (type-of m)) (lol.morph:morph-children (shell-strip (desk-shell *world*)))))")
                  "((TAB-STRIP TRAIL-AREA STATUS-LINE) (TRAY))"))
  (check "... the trail area's children are the tiled trail's panes, the last expanded"
         (string= (probe "(let ((a (shell-area (desk-shell *world*)))) (and (equal (lol.morph:morph-children a) (nth (tiled-index) *trails*)) (eq (pane-mode (car (last (lol.morph:morph-children a)))) :expanded)))") "T"))
  (check "... and the keyboard focus is that expanded pane"
         (string= (probe "(eq (lol.morph:world-focus *world*) (holder-pane (desk-shell *world*)))") "T"))
  (let ((d0 (shell-draws)) (r0 (repairs)) (p0 (pane-draws)))
    (dotimes (i 4) (qmp-move 15 9) (sleep 0.3))
    (sleep 1.0)
    (let ((d1 (shell-draws)) (r1 (repairs)))
      (format t "~&  shell draws ~a -> ~a, repairs ~a -> ~a across a bare move~%" d0 d1 r0 r1)
      (check "a bare pointer move repairs nothing" (and d0 (eql d0 d1) (eql r0 r1))))
    (qmp-key "down") (sleep 1.5)
    (let ((d2 (shell-draws)) (p2 (pane-draws))
          (last (read-list (probe "(let* ((r (lol.morph:world-last-repair *world*)) (b (pane-body (holder-pane (desk-shell *world*))))) (list (getf r :rects) (mapcar (lambda (e) (symbol-name (type-of (car e)))) (getf r :drawn)) (lol.morph:morph-bounds b) (lol.textview:tv-line-height (pane-tv (holder-pane (desk-shell *world*))))))"))))
      (format t "~&  after a key: shell draws ~a -> ~a, text body draws ~a -> ~a; last repair ~a~%" d0 d2 p0 p2 last)
      (check "a key in the Workspace repairs its text view (the body morph draws again)" (and p2 p0 (> p2 p0)))
      (check "... the two lines the caret left and entered, drawn by the TEXT-BODY alone"
             (and last (= 1 (length (first last)))
                  (= (fourth (first (first last))) (* 2 (fourth last)))
                  (equal (second last) '("TEXT-BODY"))
                  (eql d2 d0)))))
  ;; the halo, asked directly for the layers under a point in the pane
  (let ((last (probe "(let ((l (car (last (halo-layers 300 300))))) (type-of (getf l :object)))")))
    (format t "~&  the halo's outermost layer is about: ~a~%" last)
    (check "the halo's outermost layer is the SHELL-MORPH" (string= last "SHELL-MORPH")))
  ;; ... and the real one, opened with QEMU's middle button and walked out with Up
  (qmp-events "{\"type\":\"btn\",\"data\":{\"down\":true,\"button\":\"middle\"}}")
  (qmp-events "{\"type\":\"btn\",\"data\":{\"down\":false,\"button\":\"middle\"}}")
  (sleep 1.5)
  ;; Up walks out one layer at a time (and wraps after the outermost, so stop there)
  (let ((n (probe-int "(length (halo-layers *cursor-x* *cursor-y*))")) (seen '()))
    (when n
      (dotimes (i (1- n))
        (qmp-key "up") (sleep 0.4)
        (push (probe "(type-of (getf (chooser-layer (top-overlay)) :object))") seen)))
    (format t "~&  ~a layers; walked out through: ~{~a~^ < ~}~%" n (reverse seen))
    (check "walking a real halo OUT ends on the shell morph"
           (equal (first seen) "SHELL-MORPH")))
  (qmp-key "esc") (sleep 1.0))

(defun cursor () (list (probe-int "*cursor-x*") (probe-int "*cursor-y*")))

(defun glide-to (x y &key (step 40))
  "Move the real pointer to X,Y in steps of at most STEP pixels, like a hand."
  (loop repeat 40
        for (cx cy) = (cursor)
        while (and cx cy (or (/= cx x) (/= cy y)))
        do (qmp-move (max (- step) (min step (- x cx))) (max (- step) (min step (- y cy))))
           (sleep 0.12))
  (sleep 0.4))

(defun button (down)
  (qmp-events (format nil "{\"type\":\"btn\",\"data\":{\"down\":~a,\"button\":\"left\"}}"
                      (if down "true" "false")))
  (sleep 0.5))

(defun click-at (x y) (glide-to x y) (button t) (button nil) (sleep 0.6))

(defun drag-to (x1 y1 x2 y2 &key (steps 5))
  "Press at X1,Y1, glide held to X2,Y2 in STEPS, release."
  (glide-to x1 y1) (button t)
  (loop for i from 1 to steps
        do (glide-to (+ x1 (round (* i (- x2 x1)) steps)) (+ y1 (round (* i (- y2 y1)) steps)) :step 60))
  (button nil) (sleep 0.8))

(defun read-list (string)
  (and string (ignore-errors (let ((*read-eval* nil)) (read-from-string string)))))
(defun nwin () (probe-int "(length (desk-windows))"))
(defun wbounds (&optional (n 0))
  (read-list (probe (format nil "(lol.morph:morph-bounds (nth ~d (desk-windows)))" n))))
(defun renders (&optional (n 0))
  (probe-int (format nil "(window-renders (nth ~d (desk-windows)))" n)))

(defun screen-pixels (points)
  "The #xRRGGBB the guest's display shows at each (x y) of POINTS, from one screendump."
  (let ((ppm (namestring (path "screen.ppm"))))
    (qmp (format nil "{\"execute\":\"screendump\",\"arguments\":{\"filename\":\"~a\"}}" ppm))
    (sleep 0.5)
    (multiple-value-bind (w h rgb) (lol.png:read-ppm ppm)
      (declare (ignore h))
      (loop for (x y) in points
            collect (let ((i (* 3 (+ (* y w) x))))
                      (logior (ash (aref rgb i) 16) (ash (aref rgb (+ i 1)) 8) (aref rgb (+ i 2))))))))

(defun sample-points (rect n &key avoid)
  "N points spread over RECT (x y w h), none within 40 px of AVOID (the arrow)."
  (destructuring-bind (x y w h) rect
    (let ((pts '()))
      (loop for i from 0 below (* 4 n)
            for px = (+ x 2 (mod (* i 97) (max 1 (- w 4))))
            for py = (+ y 2 (mod (* i 53) (max 1 (- h 4))))
            while (< (length pts) n)
            unless (and avoid (< (abs (- px (first avoid))) 40) (< (abs (- py (second avoid))) 40))
              do (push (list px py) pts))
      (nreverse pts))))

(defun rect-minus (a b)
  "A minus B as at most four rects (the host's copy of lol.morph:rect-subtract)."
  (destructuring-bind (ax ay aw ah) a
    (destructuring-bind (bx by bw bh) b
      (let ((x0 (max ax bx)) (y0 (max ay by)) (x1 (min (+ ax aw) (+ bx bw))) (y1 (min (+ ay ah) (+ by bh))))
        (if (or (>= x0 x1) (>= y0 y1))
            (list a)
            (remove-if (lambda (r) (or (<= (third r) 0) (<= (fourth r) 0)))
                       (list (list ax ay aw (- y0 ay))
                             (list ax y1 aw (- (+ ay ah) y1))
                             (list ax y0 (- x0 ax) (- y1 y0))
                             (list x1 y0 (- (+ ax aw) x1) (- y1 y0)))))))))

(defun section-b ()
  (format t "~&~%== B. windows ==~%")
  (let ((cw (probe-int "(char-w)")) (lh (probe-int "(line-h)")) (bar (probe-int "+bar-h+")))
    ;; the last tiled trail stays tiled: SuperL-g on the lone Workspace refuses
    (qmp-hold "meta_l" "g") (sleep 1.0)
    (check "SuperL-g on the only tab refuses (the shell keeps one), and says so"
           (and (eql (nwin) 0)
                (string= (probe "(and (search \"last tab\" (or *browser-status* \"\")) t)") "T")))
    (qmp-hold "meta_l" "m") (sleep 2.0)                       ; the module index, a 2nd tab
    (qmp-hold "meta_l" "g") (sleep 1.5)
    (check "SuperL-g tears the module index off into a window" (eql (nwin) 1))
    (check "... focused (its pane holds the keys) and grabbed"
           (string= (probe "(list (eq (morph-holder (lol.morph:world-focus *world*)) (first (desk-windows))) (eq (desk-grab *world*) (first (desk-windows))))")
                    "(T T)"))
    (check "... its own pane morphs, moved into the window's trail area"
           (string= (probe "(let ((w (first (desk-windows)))) (equal (lol.morph:morph-children (window-area w)) (window-trail w)))") "T"))
    (check "... and gone from the tab strip" (eql (probe-int "(length (strip-tabs (shell-strip (desk-shell *world*))))") 1))
    (let ((b0 (wbounds)))
      (qmp-key "right") (sleep 0.5) (qmp-key "right") (sleep 0.5) (qmp-key "down") (sleep 0.8)
      (let ((b1 (wbounds)))
        (format t "~&  grab mode: ~a -> ~a (cell ~ax~a)~%" b0 b1 cw lh)
        (check "in grab mode the arrows move it a cell"
               (and b0 b1 (= (first b1) (+ (first b0) (* 2 cw))) (= (second b1) (+ (second b0) lh)))))
      (qmp-hold "ctrl" "right") (sleep 0.8)
      (let ((b2 (wbounds)))
        (check "... and Ctrl-arrows resize it" (and b0 b2 (= (third b2) (+ (third b0) cw)))))
      (qmp-key "esc") (sleep 0.6)
      (check "Esc ends the grab" (string= (probe "(desk-grab *world*)") "NIL")))
    ;; ---- an opaque drag by the title bar, with the real pointer
    (probe "(progn (defvar *zz-repairs* nil) (setf *zz-repairs* nil) (sb-int:encapsulate 'lol.morph:world-repair 'rec (lambda (f &rest a) (let ((n (lol.morph:world-repairs *world*))) (multiple-value-prog1 (apply f a) (unless (= n (lol.morph:world-repairs *world*)) (push (lol.morph:world-last-repair *world*) *zz-repairs*)))))) t)")
    (let* ((b0 (wbounds)) (r0 (renders)) (dx -150) (dy 90))
      (destructuring-bind (x y w h) b0
        (drag-to (+ x 60) (+ y 6) (+ x 60 dx) (+ y 6 dy))
        (let ((b1 (wbounds)) (r1 (renders))
              (n (probe-int "(length *zz-repairs*)"))
              (full (probe "(count-if (lambda (r) (getf r :full)) *zz-repairs*)"))
              (shell-max (probe-int "(reduce #'max (mapcar (lambda (r) (loop for (rect . ms) in (getf r :per-rect) when (some (lambda (m) (eq (morph-holder m) (desk-shell *world*))) ms) sum (lol.morph:rect-area rect))) *zz-repairs*) :initial-value 0)")))
          (format t "~&  drag: ~a -> ~a; ~a repairs (~a full), largest shell area ~a px, renders ~a -> ~a~%"
                  b0 b1 n full shell-max r0 r1)
          (check "dragging the title bar moves the window by the pointer's travel"
                 (and b1 (= (first b1) (+ x dx)) (= (second b1) (+ y dy)) (= (third b1) w) (= (fourth b1) h)))
          (check "... opaquely: repaired along the way, never as the full screen"
                 (and n (>= n 3) (equal full "0")))
          (check "... copied, never redrawn (its renders did not move)" (eql r0 r1))
          (check "... and the shell redrew no more than the strips it uncovered"
                 (and shell-max (< shell-max (* w (+ (abs dy) 30)))))
          ;; the screen: the uncovered region shows the shell exactly as drawn fresh,
          ;; and the window's new place shows the window
          (when b1
            (let* ((cur (cursor))
                   (old-only (first (sort (rect-minus b0 b1) #'> :key (lambda (r) (* (third r) (fourth r))))))
                   (pts (sample-points old-only 24 :avoid cur))
                   (fresh (read-list (probe (format nil "(let ((c (lol.canvas:make-canvas *fb-xres* *fb-yres*))) (lol.morph:world-paint *world* c :exclude (lambda (m) (typep m 'trail-window))) (mapcar (lambda (p) (aref (lol.canvas:canvas-pixels c) (+ (* (second p) *fb-xres*) (first p)))) '~s))" pts) 10)))
                   (wpts (sample-points b1 24 :avoid cur))
                   (wfresh (read-list (probe (format nil "(let ((b (lol.morph:surface-backing (first (desk-windows)))) (o (lol.morph:morph-bounds (first (desk-windows))))) (mapcar (lambda (p) (aref (lol.canvas:canvas-pixels b) (+ (* (- (second p) (second o)) (lol.canvas:canvas-w b)) (- (first p) (first o))))) '~s))" wpts) 10)))
                   (shown (screen-pixels (append pts wpts))))
              (format t "~&  uncovered strip ~a: ~a points; window: ~a points~%" old-only (length pts) (length wpts))
              (check "the screendump shows the uncovered region repaired (= the shell drawn fresh)"
                     (and pts fresh (equal (subseq shown 0 (length pts)) fresh)))
              (check "... and the window at its new place (= its backing store)"
                     (and wpts wfresh (equal (subseq shown (length pts)) wfresh))))))))
    ;; ---- only the damaged morphs draw: a key in the window
    (probe "(setf *zz-repairs* nil)")
    (qmp-key "down") (sleep 1.0)
    (let ((r (read-list (probe "(let ((r (first (last *zz-repairs*))) (w (first (desk-windows)))) (list (mapcar (lambda (e) (list (car e) (mapcar (lambda (m) (symbol-name (type-of m))) (cdr e)))) (getf r :per-rect)) (lol.morph:morph-bounds (pane-body (window-pane w))) (and (assoc (pane-body (window-pane w)) (getf r :drawn)) t) (and (assoc (window-title w) (getf r :drawn)) t) (lol.morph:morph-bounds (window-pane w))))"))))
      (format t "~&  a key in the window: ~a~%" (and r (first r)))
      (check "a key in the window repairs its list body's rect (and the preview, the header), each copied from the window"
             (and r (find (second r) (first r) :key #'first :test #'equal)
                  (every (lambda (e) (equal (second e) '("TRAIL-WINDOW"))) (first r))
                  (every (lambda (e) (destructuring-bind (px py pw ph) (fifth r)
                                       (destructuring-bind (x y w h) (first e)
                                         (and (<= px x) (<= py y) (<= (+ x w) (+ px pw)) (<= (+ y h) (+ py ph))))))
                         (first r))))
      (check "... the list body redrawn in the window's store, its title bar not, the shell not"
             (and r (third r) (not (fourth r)))))
    (probe "(sb-int:unencapsulate 'lol.morph:world-repair 'rec)")
    ;; ---- a bare move over the window draws nothing
    (let ((n (probe-int "(lol.morph:world-repairs *world*)")))
      (destructuring-bind (x y w h) (wbounds)
        (glide-to (+ x (floor w 2)) (+ y (floor h 2))))
      (check "a bare pointer move over a window repairs nothing"
             (eql n (probe-int "(lol.morph:world-repairs *world*)"))))
    ;; ---- the grip
    (destructuring-bind (x y w h) (wbounds)
      (drag-to (+ x w -4) (+ y h -4) (+ x w 56) (+ y h 36))
      (let ((b (wbounds)))
        (format t "~&  grip: ~a -> ~a~%" (list x y w h) b)
        (check "dragging the corner grip resizes the window"
               (and b (= (third b) (+ w 60)) (= (fourth b) (+ h 40))))))
    ;; ---- a second window, and raise on click
    (qmp-hold "meta_l" "l") (sleep 2.0)
    (qmp-hold "meta_l" "g") (sleep 1.2) (qmp-key "esc") (sleep 0.5)
    (check "a second window (CL-USER), on top"
           (and (eql (nwin) 2)
                (string= (probe "(eq (car (last (lol.morph:morph-children *world*))) (second (desk-windows)))") "T")))
    (let ((pt (read-list (probe "(let ((w1 (first (desk-windows))) (w2 (second (desk-windows)))) (destructuring-bind (x y w h) (lol.morph:morph-bounds w1) (loop for yy from (+ y +bar-h+ 30) below (min (+ y h) *fb-yres*) by 9 thereis (loop for xx from (+ x 10) below (min (+ x w) *fb-xres*) by 9 unless (lol.morph:rect-contains-point-p (lol.morph:morph-bounds w2) xx yy) return (list xx yy)))))"))))
      (when pt (click-at (first pt) (second pt)))
      (check "a click on the window underneath raises it and gives it the focus"
             (and pt (string= (probe "(let ((w (car (last (lol.morph:morph-children *world*))))) (and (typep w 'trail-window) (eq w (morph-holder (lol.morph:world-focus *world*))) (eq (window-root w) (first (nth *active* *trails*)))))") "T"))))
    ;; ---- re-tile with the keyboard: SuperL-g then t
    (qmp-hold "meta_l" "g") (sleep 0.8) (qmp-key "t") (sleep 1.2)
    (check "SuperL-g then t re-tiles the focused window" (eql (nwin) 1))
    ;; ---- a tab dragged out of the strip
    (let* ((tab (read-list (probe "(car (last (sort (copy-list (strip-tabs (shell-strip (desk-shell *world*)))) #'< :key #'car)))")))
           (tx (and tab (+ (cadr tab) 30))))
      (when tx (drag-to tx (floor bar 2) 640 420 :steps 6))
      (check "a tab dragged down out of the strip becomes a window" (eql (nwin) 2))
      (check "... under the pointer"
             (string= (probe "(lol.morph:rect-contains-point-p (lol.morph:morph-bounds (second (desk-windows))) *cursor-x* *cursor-y*)") "T")))
    ;; ---- dropped back on the strip, it re-tiles
    (let ((b (wbounds 1)))
      (when b (drag-to (+ (first b) 40) (+ (second b) 6) (+ (first b) 40) (floor bar 2))))
    (check "a window dropped on the tab strip re-tiles" (eql (nwin) 1))
    ;; ---- the close box
    (let ((n (probe-int "(length *trails*)")) (b (wbounds)))
      (when b (click-at (+ (first b) (third b) -8) (+ (second b) (floor bar 2))))
      (check "the title bar's close box closes the window's trail"
             (and (eql (nwin) 0) n (eql (probe-int "(length *trails*)") (1- n)))))
    (check "every window key is in the SuperL-? cheatsheet"
           (string= (probe "(let ((s (format nil \"~s\" *cheatsheet*))) (and (search \"Super-g\" s) (search \"C-arrows\" s) (search \"re-tile\" s) (search \"drag a tab down\" s) (search \"the corner\" s) t))") "T"))
    ;; ---- the record: what a repair costs in this guest
    (qmp-hold "meta_l" "m") (sleep 2.0) (qmp-hold "meta_l" "g") (sleep 1.0) (qmp-key "esc") (sleep 0.5)
    (format t "~&  full repair (shell + window, drawn and sent): ~a us~%"
            (probe "(let ((t0 (get-internal-real-time))) (dotimes (i 50) (lol.morph:invalidate *world*) (multiple-value-call #'present-repair *fb-canvas* (lol.morph:world-repair *world* *fb-canvas*))) (round (* 1000000 (- (get-internal-real-time) t0)) (* 50 internal-time-units-per-second)))" 300))
    (format t "~&  window moved 10 px (repaired and sent):       ~a us~%"
            (probe "(let ((w (first (desk-windows))) (t0 (get-internal-real-time))) (dotimes (i 50) (destructuring-bind (x y ww wh) (lol.morph:morph-bounds w) (declare (ignore ww wh)) (lol.morph:move-morph w (+ x (if (evenp i) 10 -10)) y)) (multiple-value-call #'present-repair *fb-canvas* (lol.morph:world-repair *world* *fb-canvas*))) (round (* 1000000 (- (get-internal-real-time) t0)) (* 50 internal-time-units-per-second)))" 300))
    (format t "~&  a key in the window (its body, copied out):  ~a us~%"
            (probe "(let ((w (first (desk-windows))) (t0 (get-internal-real-time))) (dotimes (i 50) (lol.morph:invalidate (pane-body (window-pane w))) (multiple-value-call #'present-repair *fb-canvas* (lol.morph:world-repair *world* *fb-canvas*))) (round (* 1000000 (- (get-internal-real-time) t0)) (* 50 internal-time-units-per-second)))" 300))
    (format t "~&  a key in the tiled pane (its body):           ~a us~%"
            (probe "(let ((p (holder-pane (desk-shell *world*))) (t0 (get-internal-real-time))) (dotimes (i 50) (lol.morph:invalidate (pane-body p)) (multiple-value-call #'present-repair *fb-canvas* (lol.morph:world-repair *world* *fb-canvas*))) (round (* 1000000 (- (get-internal-real-time) t0)) (* 50 internal-time-units-per-second)))" 300))
    (format t "~&  draw-browser alone (the old full frame's draw): ~a us~%"
            (probe "(let ((t0 (get-internal-real-time))) (dotimes (i 50) (draw-browser *fb-canvas* *fb-xres* *fb-yres*)) (round (* 1000000 (- (get-internal-real-time) t0)) (* 50 internal-time-units-per-second)))" 300))
    (probe "(progn (lol.morph:invalidate *world*) t)")))

(defun section-c ()
  "A live pane in a window: a terminal (diskless, it runs the image's own REPL)."
  (format t "~&~%== C. a terminal in a window ==~%")
  (qmp-hold "meta_l" "ret") (sleep 4.0)
  (qmp-hold "meta_l" "g") (sleep 1.2) (qmp-key "esc") (sleep 0.5)
  (check "a terminal torn off into a window, focused"
         (string= (probe "(let ((w (focused-window))) (and w (terminal-pane-p (car (last (window-trail w)))) t))") "T"))
  (probe "(progn (defvar *zz-wins* 0) (setf *zz-wins* 0) (sb-int:encapsulate 'lol.morph:world-repair 'win (lambda (f &rest a) (let ((n (lol.morph:world-repairs *world*))) (multiple-value-prog1 (apply f a) (unless (= n (lol.morph:world-repairs *world*)) (when (assoc (focused-window) (getf (lol.morph:world-last-repair *world*) :drawn)) (incf *zz-wins*))))))) t)")
  (qmp-type "4242") (qmp-key "ret") (sleep 3.0)
  (let ((hits (probe-int "(let ((p (car (last (window-trail (focused-window)))))) (count-if (lambda (l) (search \"4242\" l)) (lol.terminal:term-screen-text (term-session-term (pane-session p)))))"))
        (copies (probe-int "*zz-wins*")))
    (probe "(sb-int:unencapsulate 'lol.morph:world-repair 'win)")
    (format t "~&  lines with 4242: ~a; repairs that copied the window out: ~a~%" hits copies)
    (check "keys typed into the window reach the program, and its answer comes back"
           (and hits (>= hits 2)))
    (check "... painted into the window's store and copied out (the service woke it)"
           (and copies (plusp copies))))
  (let ((n (probe-int "(length *terminals*)")) (nw (probe-int "(length (desk-windows))")))
    (qmp-hold "meta_l" "w") (sleep 1.5)
    (let ((n1 (probe-int "(length *terminals*)")) (nw1 (probe-int "(length (desk-windows))"))
          (left (probe "(some (lambda (tr) (terminal-pane-p (car (last tr)))) *trails*)")))
      (format t "~&  terminals ~a -> ~a, windows ~a -> ~a, a terminal trail left: ~a~%" n n1 nw nw1 left)
      (check "SuperL-w in the window closes its trail and hangs the terminal up"
             (and n nw (eql n1 (1- n)) (eql nw1 (1- nw)) (string= left "NIL"))))))

;;; ---- steps 3-5 -------------------------------------------------------------------

(defun type-expr (string)
  "Type STRING, the parentheses as the Shift chords a keyboard makes of them."
  (loop for ch across string
        do (case ch
             (#\( (qmp-hold "shift" "9"))
             (#\) (qmp-hold "shift" "0"))
             (t (qmp-type (string ch))))
           (sleep 0.05)))

(defun halo-to-window ()
  "Open the halo with QEMU's middle button where the pointer is, and walk OUT (Up)
   until it is about the window. -> T when it got there."
  (qmp-events "{\"type\":\"btn\",\"data\":{\"down\":true,\"button\":\"middle\"}}")
  (qmp-events "{\"type\":\"btn\",\"data\":{\"down\":false,\"button\":\"middle\"}}")
  (sleep 1.2)
  (loop repeat 12
        until (string= (probe "(type-of (getf (chooser-layer (top-overlay)) :object))") "TRAIL-WINDOW")
        do (qmp-key "up") (sleep 0.5))
  (string= (probe "(type-of (getf (chooser-layer (top-overlay)) :object))") "TRAIL-WINDOW"))

(defun qmp-chord (modifier qcode)
  "MODIFIER+QCODE in one send-key — a chord the TTY spells as one byte (C-c is 3)."
  (qmp (format nil "{\"execute\":\"send-key\",\"arguments\":{\"keys\":[{\"type\":\"qcode\",\"data\":\"~a\"},{\"type\":\"qcode\",\"data\":\"~a\"}]}}"
               modifier qcode))
  (sleep 0.4))

(defun right-click ()
  (qmp-events "{\"type\":\"btn\",\"data\":{\"down\":true,\"button\":\"right\"}}")
  (qmp-events "{\"type\":\"btn\",\"data\":{\"down\":false,\"button\":\"right\"}}")
  (sleep 1.0))

(defun carrying () (probe "(and (lol.morph:hand-carrying (lol.morph:world-hand *world*)) t)"))

(defun section-d ()
  "Step 3: the halo's handles act on the window; Inspect sets its bounds."
  (format t "~&~%== D. the halo acts on morphs ==~%")
  (when (eql (nwin) 0)                                    ; a window to act on
    (qmp-hold "meta_l" "m") (sleep 2.0) (qmp-hold "meta_l" "g") (sleep 1.0) (qmp-key "esc") (sleep 0.5))
  (destructuring-bind (x y w h) (wbounds)
    (glide-to (+ x (floor w 2)) (+ y (floor h 2)))
    (check "the middle button, then Up: the halo reaches the window's layer" (halo-to-window))
    (let ((labels (read-list (probe "(mapcar (lambda (e) (getf e :label)) (halo-entries (chooser-layer (top-overlay))))"))))
      (format t "~&  the window's handles: ~a~%" labels)
      (check "... whose first handles are Move, Resize, Raise, Close, Re-tile"
             (equal (subseq labels 0 (min 5 (length labels))) '("Move" "Resize" "Raise" "Close" "Re-tile"))))
    (qmp-key "1") (sleep 1.0)                                  ; Move
    (check "1 (Move): the hand carries the window, no button held" (string= (carrying) "T"))
    (let ((b0 (wbounds)))
      (glide-to (+ x (floor w 2) 90) (+ y (floor h 2) 45))
      (let ((b1 (wbounds)))
        (format t "~&  halo Move: ~a -> ~a~%" b0 b1)
        (check "... the pointer's travel moves it" (and b0 b1 (= (first b1) (+ (first b0) 90))
                                                        (= (second b1) (+ (second b0) 45)))))
      (button t) (button nil) (sleep 0.6)
      (check "a click puts it down, and ends the grab"
             (and (string= (carrying) "NIL") (string= (probe "(desk-grab *world*)") "NIL"))))
    ;; Resize by the halo, finished with Return
    (destructuring-bind (x y w h) (wbounds)
      (glide-to (+ x (floor w 2)) (+ y (floor h 2)))
      (halo-to-window)
      (qmp-key "2") (sleep 1.0)                                ; Resize
      (glide-to (+ x (floor w 2) 60) (+ y (floor h 2) 30))
      (qmp-key "ret") (sleep 0.8)
      (let ((b (wbounds)))
        (format t "~&  halo Resize: ~a -> ~a~%" (list x y w h) b)
        (check "2 (Resize): the pointer's travel resizes it; Return ends it"
               (and b (= (third b) (+ w 60)) (= (fourth b) (+ h 30)) (string= (carrying) "NIL")))))
    ;; Inspect: the window's own fields, BOUNDS set with C-c C-c
    (destructuring-bind (x y w h) (wbounds)
      (glide-to (+ x (floor w 2)) (+ y (floor h 2)))
      (halo-to-window)
      (let ((i (probe-int "(1+ (position \"Inspect\" (halo-entries (chooser-layer (top-overlay))) :key (lambda (e) (getf e :label)) :test (function string=)))")))
        (qmp-key (princ-to-string i)) (sleep 1.5))
      (check "Inspect: the window shows the TRAIL-WINDOW instance itself"
             (string= (probe "(eq (subject-value (pane-subject (window-pane (first (desk-windows))))) (first (desk-windows)))") "T"))
      (let ((row (probe-int "(position-if (lambda (it) (search \"BOUNDS\" (princ-to-string (item-label it)))) (view-items (pane-view (window-pane (first (desk-windows))))))")))
        (qmp-key "home") (sleep 0.3)
        (dotimes (k (or row 0)) (qmp-key "down") (sleep 0.15))
        (sleep 0.5)
        (check "... its BOUNDS row selected"
               (string= (probe "(let ((it (selected-item (window-pane (first (desk-windows)))))) (and it (search \"BOUNDS\" (princ-to-string (item-label it))) t))") "T"))
        (qmp-chord "ctrl" "c") (qmp-chord "ctrl" "c") (sleep 1.0)
        (check "C-c C-c asks for the value in the prompt overlay"
               (string= (probe "(type-of (top-overlay))") "PROMPT-OVERLAY"))
        (type-expr "(list 60 90 700 420)") (sleep 0.3)
        (qmp-key "ret") (sleep 1.5)
        (let ((b (wbounds)))
          (format t "~&  bounds set from the inspector: ~a~%" b)
          (check "... and the window moves and resizes on screen to the typed bounds"
                 (equal b '(60 90 700 420)))
          (when (equal b '(60 90 700 420))
            (let* ((cur (cursor))
                   (wpts (sample-points b 24 :avoid cur))
                   (wfresh (read-list (probe (format nil "(let ((b (lol.morph:surface-backing (first (desk-windows)))) (o (lol.morph:morph-bounds (first (desk-windows))))) (mapcar (lambda (p) (aref (lol.canvas:canvas-pixels b) (+ (* (- (second p) (second o)) (lol.canvas:canvas-w b)) (- (first p) (first o))))) '~s))" wpts) 10)))
                   (shown (screen-pixels wpts)))
              (check "... the screendump shows it there (= its backing store)"
                     (and wfresh (equal shown wfresh)))))))
      (qmp-chord "ctrl" "g") (sleep 0.8)))
  (check "the halo's window handles are in the SuperL-? cheatsheet"
         (string= (probe "(let ((s (format nil \"~s\" *cheatsheet*))) (and (search \"Move Resize Raise Close Re-tile\" s) (search \"Inspect, bounds\" s) t))") "T")))

(defun section-e ()
  "Step 4: the overlays are morphs, and the world goes on behind them."
  (format t "~&~%== E. the overlays are morphs ==~%")
  (check "the modal loops are gone (RUN-SPOTTER-FB, RUN-CHOOSER-FB, RUN-CLIPBOARD-FB, RUN-CHEATSHEET-FB)"
         (string= (probe "(notany (function fboundp) '(run-spotter-fb run-chooser-fb run-clipboard-fb run-cheatsheet-fb run-frame-source-fb dbg-prompt-value))") "T"))
  ;; a terminal printing on its own, tiled; then the Spotter over it
  (qmp-hold "meta_l" "ret") (sleep 4.0)
  (type-expr "(dotimes (i 40) (print i) (finish-output) (sleep 0.25))") (qmp-key "ret") (sleep 1.0)
  (qmp-hold "meta_l" "spc") (sleep 1.5)
  (check "SuperL-Space: the Spotter is an overlay in the world"
         (string= (probe "(type-of (top-overlay))") "SPOTTER-OVERLAY"))
  ;; how far the terminal's output has got: its cursor row plus the lines scrolled off
  (flet ((term-lines () (probe-int "(let ((term (term-session-term (pane-session (holder-pane (desk-shell *world*)))))) (+ (lol.terminal:term-scrollback-count term) (lol.terminal:term-cy term)))")))
    (let ((t0 (term-lines)))
      (sleep 2.5)
      (let ((t1 (term-lines)))
        (format t "~&  terminal lines behind the Spotter: ~a -> ~a~%" t0 t1)
        (check "a terminal behind the open Spotter keeps printing" (and t0 t1 (> t1 t0)))
        (check "... while the Spotter is still up, taking the keys"
               (string= (probe "(type-of (top-overlay))") "SPOTTER-OVERLAY"))))
    (qmp-type "draw") (sleep 1.0)
    (check "typing reaches the Spotter's query, not the terminal"
           (string= (probe "(spotter-query (top-overlay))") "\"draw\""))
    (qmp-key "esc") (sleep 1.0)
    (check "Esc closes it" (string= (probe "(top-overlay)") "NIL"))
    ;; a menu waits for its pick, and the terminal goes on behind that too
    (type-expr "(dotimes (i 40) (print i) (finish-output) (sleep 0.25))") (qmp-key "ret") (sleep 1.0)
    (glide-to 300 300)
    (right-click)
    ;; the screen: the terminal's grid, OFF the menu's card (the Spotter's card covers
    ;; nearly all of it, so the pixels are looked at here), under the menu's scrim
    (let* ((t0 (term-lines))
           ;; the grid's first six columns, every pixel across and every other row
           ;; down — where the numbers are printed (most of each line is blank)
           (rect (read-list (probe "(let ((g (term-session-geometry (pane-session (holder-pane (desk-shell *world*)))))) (list (first g) (second g) (* 6 (fifth g)) (* (fourth g) (sixth g))))")))
           (card (read-list (probe "(chooser-rect (top-overlay))")))
           (cur (cursor))
           (pts (and rect card
                     (destructuring-bind (rx ry rw rh) rect
                       (loop for yy from ry below (+ ry rh) by 2
                             append (loop for xx from rx below (+ rx rw)
                                          unless (or (and (<= (- (first card) 2) xx (+ (third card) 8))
                                                          (<= (- (second card) 2) yy (+ (fourth card) 8)))
                                                     (and (< (abs (- xx (first cur))) 40)
                                                          (< (abs (- yy (second cur))) 40)))
                                            collect (list xx yy))))))
           (s0 (and pts (screen-pixels pts))))
      (sleep 2.0)
      (let ((t1 (term-lines)) (s1 (and pts (screen-pixels pts))))
        (format t "~&  behind the menu: terminal ~a -> ~a; ~a screen points looked at~%" t0 t1 (length pts))
        (check "a right-click menu is an overlay that waits; the terminal still prints behind it"
               (and (string= (probe "(type-of (top-overlay))") "CHOOSER-OVERLAY") t0 t1 (> t1 t0)))
        (check "... and the screen shows it (the grid's pixels changed under the open menu)"
               (and s0 s1 (not (equal s0 s1))))))
    (qmp-key "esc") (sleep 1.0)
    (check "Esc: the menu has gone" (string= (probe "(top-overlay)") "NIL"))
    (qmp-hold "meta_l" "w") (sleep 1.5)))

(defun section-f ()
  "Step 5: a running stage steps, damaging only its body; idle sleeps."
  (format t "~&~%== F. stepping ==~%")
  (probe "(progn (defvar *zz-cycles* 0) (setf *zz-cycles* 0) (sb-int:encapsulate 'fb-cycle 'zz (lambda (f &rest a) (incf *zz-cycles*) (apply f a))) t)")
  (check "nothing steps: the poll's step deadline is -1"
         (eql (probe-int "(lol.morph:world-step-timeout *world*)") -1))
  (sleep 0.5) (probe "(setf *zz-cycles* 0)") (sleep 5.0)
  (let ((n (probe-int "*zz-cycles*")))
    (format t "~&  loop turns in 5 idle seconds: ~a (the clock's seconds, the pointer's hide)~%" n)
    (check "idle, the loop wakes only for the clock (about once a second)" (and n (<= n 8))))
  ;; the stage, running, from the REPL (as check-worker opens its panes)
  (probe "(progn (new-trail (lol.stage:subj-stage 'lol.examples:collide)) (setf (lol.stage:stage-running (view-data (pane-view (current-pane)))) t) (lol.morph:invalidate *world*) t)" 5.0)
  (sleep 2.0)
  (probe "(progn (defvar *zz-reps* nil) (setf *zz-reps* nil) (sb-int:encapsulate 'lol.morph:world-repair 'rec (lambda (f &rest a) (let ((n (lol.morph:world-repairs *world*))) (multiple-value-prog1 (apply f a) (unless (= n (lol.morph:world-repairs *world*)) (push (lol.morph:world-last-repair *world*) *zz-reps*)))))) (setf *zz-cycles* 0) t)")
  (let ((s0 (probe-int "(lol.morph:morph-steps (holder-pane (desk-shell *world*)))")))
    (sleep 2.0)
    (let ((s1 (probe-int "(lol.morph:morph-steps (holder-pane (desk-shell *world*)))"))
          (body (probe "(let* ((p (holder-pane (desk-shell *world*))) (sb (pane-body p)) (b (lol.morph:morph-bounds sb)) (rs (mapcar (lambda (r) (getf r :rects)) *zz-reps*))) (list (length rs) (count (list b) rs :test (function equal)) (count-if (lambda (r) (getf r :full)) *zz-reps*) (count-if (lambda (r) (every (lambda (e) (member (car e) (list p sb))) (getf r :drawn))) *zz-reps*)))"))
          (ms (probe "(let ((ms (mapcar (lambda (r) (getf r :ms)) *zz-reps*))) (and ms (/ (round (* 100 (/ (reduce (function +) ms) (length ms)))) 100.0)))")))
      (format t "~&  stage steps in 2 s: ~a -> ~a; repairs (all, body-only, full): ~a; ~a ms a repair~%" s0 s1 body ms)
      (check "a running stage on screen steps by itself (~30 a second)"
             (and s0 s1 (>= (- s1 s0) 30)))
      (let ((b (read-list body)))
        (check "... each step repairs only the stage's body, never the whole screen"
               (and b (plusp (first b)) (>= (second b) (floor (* 9 (first b)) 10)) (zerop (third b))))
        (check "... drawn by the stage's body morph (over its pane's panel) alone (not the strip, the breadcrumbs, the status)"
               (and b (>= (fourth b) (floor (* 9 (first b)) 10)))))))
  (probe "(sb-int:unencapsulate 'lol.morph:world-repair 'rec)")
  (format t "~&  a stage step, repaired and sent (body only):  ~a us~%"
          (probe "(let ((p (holder-pane (desk-shell *world*))) (t0 (get-internal-real-time))) (dotimes (i 50) (lol.morph:invalidate (pane-body p)) (multiple-value-call #'present-repair *fb-canvas* (lol.morph:world-repair *world* *fb-canvas*))) (round (* 1000000 (- (get-internal-real-time) t0)) (* 50 internal-time-units-per-second)))" 300))
  (format t "~&  the same as a full repair (what step 2 did):  ~a us~%"
          (probe "(let ((t0 (get-internal-real-time))) (dotimes (i 50) (lol.morph:invalidate *world*) (multiple-value-call #'present-repair *fb-canvas* (lol.morph:world-repair *world* *fb-canvas*))) (round (* 1000000 (- (get-internal-real-time) t0)) (* 50 internal-time-units-per-second)))" 300))
  (qmp-key "spc") (sleep 1.0)                              ; Space pauses the stage
  (check "Space pauses it: nothing steps, the deadline is -1 again"
         (and (string= (probe "(lol.stage:stage-running (view-data (pane-view (current-pane))))") "NIL")
              (eql (probe-int "(lol.morph:world-step-timeout *world*)") -1)))
  (probe "(sb-int:unencapsulate 'fb-cycle 'zz)")
  (qmp-hold "meta_l" "w") (sleep 1.0))

;;; ---- file:../../doc/morphic.org::#pane-s-body-morph, file:../../doc/morphic.org::#hand-press-progress-drag: a pane's body is a morph; drag and drop ---------------------------------

(defun qmp-hold2 (m1 m2 qcode)
  "QCODE pressed while M1 and M2 are both held (SuperL-Shift-d)."
  (qmp-events (key-event t m1)) (sleep 0.15)
  (qmp-events (key-event t m2)) (sleep 0.15)
  (qmp-events (key-event t qcode)) (sleep 0.1)
  (qmp-events (key-event nil qcode)) (sleep 0.15)
  (qmp-events (key-event nil m2)) (sleep 0.15)
  (qmp-events (key-event nil m1)))

(defun row-point (pane-form index)
  "The screen point of row INDEX of the list body of the pane PANE-FORM names."
  (read-list (probe (format nil "(let* ((p ~a) (b (pane-body p)) (hit (find ~d (pane-rows p) :key (function cdr)))) (multiple-value-bind (ox oy) (lol.morph:surface-origin b) (list (+ ox (first (lol.morph:morph-local-bounds b)) 40) (+ oy (car hit) 4))))" pane-form index))))

(defun ws-text () (probe "(lol.textview:tv-text (pane-tv (window-pane (focused-window))))"))

(defun section-g ()
  "Bodies are morphs (a key in a text view beside a list), and drag and drop by
   QEMU's pointer and by keys."
  (format t "~&~%== G. bodies are morphs; drag and drop ==~%")
  (qmp-key "esc") (sleep 0.3)
  ;; a list, tiled; a Workspace in a window at a known place, holding "(list )"
  (qmp-hold "meta_l" "l") (sleep 2.0)
  (probe "(progn (defvar zz-g-root nil) (setf zz-g-root (first (nth *active* *trails*))) t)")
  (qmp-hold "meta_l" "e") (sleep 1.5) (qmp-hold "meta_l" "g") (sleep 1.0) (qmp-key "esc") (sleep 0.5)
  (probe "(let ((w (focused-window))) (lol.textview:tv-set-text (pane-tv (window-pane w)) (format nil \"(list )~%\")) (lol.morph:set-morph-bounds w (list 700 300 560 380)) (setf *active* (position zz-g-root *trails* :key (function first))) t)")
  (sleep 1.0)
  (check "the tiled list pane's body is a LIST-BODY morph, its child; the window's a TEXT-BODY"
         (string= (probe "(let ((p (holder-pane (desk-shell *world*)))) (list (type-of (pane-body p)) (eq (lol.morph:morph-owner (pane-body p)) p) (type-of (pane-body (window-pane (first (desk-windows)))))))")
                  "(LIST-BODY T TEXT-BODY)"))
  ;; ---- by the pointer: press on a row, glide into the window's text, let go
  (let* ((row 2)
         (pt (row-point "(holder-pane (desk-shell *world*))" row))
         (ref (probe (format nil "(drop-reference (item-subject (nth ~d (view-items (pane-view (holder-pane (desk-shell *world*)))))))" row)))
         (n0 (probe-int "(length (nth (position zz-g-root *trails* :key (function first)) *trails*))"))
         (tx (+ 700 (or (probe-int "(lol.textview::x-of-col (pane-tv (window-pane (first (desk-windows)))) 6)") 80)))
         (ty (+ 300 (or (probe-int "(+ (lol.textview::tv-y (pane-tv (window-pane (first (desk-windows))))) 12)") 40))))
    (format t "~&  row ~a at ~a, its reference ~a; the text at ~a,~a~%" row pt ref tx ty)
    (when pt
      (glide-to (first pt) (second pt)) (button t)
      (glide-to (+ (first pt) 30) (+ (second pt) 20) :step 15)
      (check "a press on a row that moves is a pick-up: the hand carries its subject"
             (string= (probe "(and (lol.morph:hand-payload (lol.morph:world-hand *world*)) t)") "T"))
      (glide-to tx ty :step 60) (button nil) (sleep 1.0))
    (let ((text (ws-text)))
      (format t "~&  the Workspace now: ~a~%" text)
      (check "let go over the Workspace in the window: the reference is inserted where it landed"
             (and ref text (search (string-trim "\"" ref) text)
                  (string= (probe "(lol.morph:hand-payload (lol.morph:world-hand *world*))") "NIL")))
      (check "... the list did not drill (a pick-up is not a click)"
             (eql n0 (probe-int "(length (nth (position zz-g-root *trails* :key (function first)) *trails*))"))))
    ;; a key typed into that text view now repairs a line of it, copied out of the window
    (probe "(progn (defvar *zz-g* nil) (setf *zz-g* nil) (sb-int:encapsulate 'lol.morph:world-repair 'g (lambda (f &rest a) (let ((n (lol.morph:world-repairs *world*))) (multiple-value-prog1 (apply f a) (unless (= n (lol.morph:world-repairs *world*)) (push (lol.morph:world-last-repair *world*) *zz-g*)))))) t)")
    (qmp-type "z") (sleep 1.0)
    (let ((r (read-list (probe "(let* ((r (first *zz-g*)) (w (focused-window)) (b (pane-body (window-pane w)))) (list (getf r :rects) (lol.morph:morph-bounds b) (lol.textview:tv-line-height (pane-tv (window-pane w))) (mapcar (lambda (e) (symbol-name (type-of (car e)))) (getf r :drawn))))"))))
      (format t "~&  a key in the window's text: ~a~%" r)
      (check "a key in the window's text view repairs one line of it — the text body alone (the frame's outline over it), copied out"
             (and r (= 1 (length (first r))) (= (fourth (first (first r))) (third r))
                  (equal (sort (copy-list (fourth r)) #'string<) '("TEXT-BODY" "TRAIL-WINDOW" "WINDOW-FRAME")))))
    (qmp-key "backspace") (sleep 0.5)
    (probe "(sb-int:unencapsulate 'lol.morph:world-repair 'g)")
    ;; ---- onto the tab strip
    (probe "(setf *active* (position zz-g-root *trails* :key (function first)))") (sleep 0.6)
    (let ((nt (probe-int "(length *trails*)")) (pt (row-point "(holder-pane (desk-shell *world*))" row))
          (bar (probe-int "+bar-h+")))
      (when pt
        (glide-to (first pt) (second pt)) (button t)
        (glide-to (+ (first pt) 30) (+ (second pt) 20) :step 15)
        (glide-to 500 (floor bar 2) :step 60) (button nil) (sleep 1.2))
      (check "dropped on the tab strip by the pointer: a new tab"
             (eql (probe-int "(length *trails*)") (and nt (1+ nt))))
      (qmp-hold "meta_l" "w") (sleep 1.0)))
  ;; ---- by the keys: SuperL-p on the selected row, SuperL-d at the window's text
  (probe "(progn (setf *active* (position zz-g-root *trails* :key (function first))) (set-pane-sel (current-pane) 3) t)")
  (sleep 0.6)
  (let ((ref (probe "(drop-reference (item-subject (selected-item (current-pane))))")))
    (qmp-hold "meta_l" "p") (sleep 0.6)
    (check "SuperL-p: the hand picks up the selected row's subject; the status line says so"
           (string= (probe "(list (and (lol.morph:hand-payload (lol.morph:world-hand *world*)) t) (first (status-line-content (current-pane))))") "(T :CARRYING)"))
    (probe "(setf *active* (window-trail-index (first (desk-windows))))") (sleep 0.6)
    (qmp-hold "meta_l" "d") (sleep 1.0)
    (check "SuperL-d at the Workspace's caret: the reference is inserted there"
           (let ((text (ws-text))) (and ref text (search (string-trim "\"" ref) text))))
    ;; Esc puts back, Shift drops on the tabs
    (probe "(setf *active* (position zz-g-root *trails* :key (function first)))") (sleep 0.5)
    (qmp-hold "meta_l" "p") (sleep 0.4) (qmp-key "esc") (sleep 0.5)
    (check "Esc puts back what the hand carries"
           (string= (probe "(lol.morph:hand-payload (lol.morph:world-hand *world*))") "NIL"))
    (let ((nt (probe-int "(length *trails*)")))
      (qmp-hold "meta_l" "p") (sleep 0.4) (qmp-hold2 "meta_l" "shift" "d") (sleep 1.2)
      (check "SuperL-S-d drops it on the tab strip: a new tab"
             (eql (probe-int "(length *trails*)") (and nt (1+ nt))))
      (qmp-hold "meta_l" "w") (sleep 1.0)))
  ;; ---- an inspector field takes the value, through its setter (by the pointer)
  (probe "(progn (defvar zz-g-target 0) (setf zz-g-target 0) (new-trail 'zz-g-target) t)") (sleep 1.0)
  (qmp-hold "meta_l" "g") (sleep 1.0) (qmp-key "esc") (sleep 0.5)
  (probe "(progn (lol.morph:set-morph-bounds (focused-window) (list 700 100 560 300)) (setf *active* (position zz-g-root *trails* :key (function first))) t)")
  (sleep 1.0)
  (let* ((vrow (probe-int "(position-if (lambda (it) (search \":VALUE\" (princ-to-string (item-label it)))) (view-items (pane-view (window-pane (car (last (desk-windows)))))))"))
         (vpt (and vrow (row-point "(window-pane (car (last (desk-windows))))" vrow)))
         (pt (row-point "(holder-pane (desk-shell *world*))" 2))
         (want (probe "(prin1-to-string (drop-value (item-subject (nth 2 (view-items (pane-view (holder-pane (desk-shell *world*))))))))")))
    (when (and pt vpt)
      (glide-to (first pt) (second pt)) (button t)
      (glide-to (+ (first pt) 30) (+ (second pt) 20) :step 15)
      (glide-to (first vpt) (second vpt) :step 60) (button nil) (sleep 1.2))
    (format t "~&  zz-g-target = ~a (want ~a)~%" (probe "(prin1-to-string zz-g-target)") want)
    (check "dropped on an inspector's settable field: the field is set (its setter, as C-c C-c)"
           (and want (string= (probe "(prin1-to-string zz-g-target)") want))))
  (check "the drag-and-drop keys are in the SuperL-? cheatsheet"
         (string= (probe "(let ((s (format nil \"~s\" *cheatsheet*))) (and (search \"Super-p\" s) (search \"Super-d / Super-S-d\" s) (search \"drag a row\" s) t))") "T"))
  ;; tidy: close the inspector's and the Workspace's windows, and the list
  (probe "(progn (dolist (w (desk-windows)) (close-window-trail w)) (setf *active* (or (position zz-g-root *trails* :key (function first)) 0)) (close-trail) t)")
  (sleep 1.0))

(defun measure (label form)
  (format t "~&  ~42a ~a us~%" label (probe form 300)))

(defun section-h ()
  "What each kind of repair costs in this guest, drawn and sent, averaged over 50 —
   file:../../doc/morphic.org::#costs's table."
  (format t "~&~%== H. what it costs (50-run averages, drawn and sent) ==~%")
  (qmp-hold "meta_l" "l") (sleep 2.0)
  (qmp-key "down") (qmp-hold "shift" "ret") (sleep 1.5)     ; a list with source pinned beside
  (probe "(progn (defvar *zz-t* nil) (defun zz-time (fn) (let ((t0 (get-internal-real-time))) (dotimes (i 50) (funcall fn) (multiple-value-call #'present-repair *fb-canvas* (lol.morph:world-repair *world* *fb-canvas*))) (round (* 1000000 (- (get-internal-real-time) t0)) (* 50 internal-time-units-per-second)))) t)")
  (check "a list with an editable text view beside it, the text focused"
         (string= (probe "(let ((p (current-pane))) (list (type-of (pane-body p)) (and (pane-side p) (type-of (pane-body (pane-side p)))) (pane-editing-side p)))") "(LIST-BODY TEXT-BODY T)"))
  (measure "a key in a text view beside a list" "(zz-time (let ((i 0)) (lambda () (lol.morph:world-dispatch *world* (lol.morph:make-event :kind :key :key (if (evenp (incf i)) :backspace #\\x) :state 0)))))")
  (format t "~&  (each a real key through the world: a character, then its backspace)~%")
  (probe "(let ((r (lol.morph:world-last-repair *world*))) (setf *zz-t* (list (getf r :rects) (mapcar (lambda (e) (type-of (car e))) (getf r :drawn)))))")
  (format t "~&  its last repair: ~a~%" (probe "*zz-t*"))
  (check "... each repaired a line of the text view, and nothing of the list"
         (string= (probe "(let* ((p (current-pane)) (tb (pane-body (pane-side p))) (r (lol.morph:world-last-repair *world*))) (and (= 1 (length (getf r :rects))) (every (lambda (e) (eq (car e) tb)) (getf r :drawn))))") "T"))
  (qmp-hold "meta_l" "g") (sleep 1.0) (qmp-key "esc") (sleep 0.5)
  (measure "a key in a window (its list, moved)" "(zz-time (let ((i 0)) (lambda () (setf (pane-editing-side (current-pane)) nil) (lol.morph:world-dispatch *world* (lol.morph:make-event :kind :key :key (if (evenp (incf i)) :up :down) :state 0)))))")
  (measure "a full repair (shell + window)" "(zz-time (lambda () (lol.morph:invalidate *world*)))")
  (probe "(progn (dolist (w (desk-windows)) (close-window-trail w)) t)")
  (probe "(progn (new-trail (lol.stage:subj-stage 'lol.examples:collide)) (setf (lol.stage:stage-running (view-data (pane-view (current-pane)))) nil) t)" 5.0)
  (sleep 1.5)
  (measure "a stage step (its body)" "(zz-time (let ((p (current-pane))) (lambda () (lol.stage:step-stage (view-data (pane-view p))) (lol.morph:invalidate (pane-body p)))))")
  (qmp-hold "meta_l" "w") (sleep 1.0))

(defun strip-probe (form)
  "FORM evaluated in the guest with S bound to the tab strip."
  (probe (format nil "(let ((s (shell-strip (desk-shell *world*)))) ~a)" form)))

(defun section-i ()
  (format t "~&~%== I. more tabs than fit ==~%")
  (let ((n0 (probe-int "(length *trails*)")) (bar (probe-int "+bar-h+")))
    (probe "(progn (dolist (w (desk-windows)) (close-window-trail w)) (dotimes (i 16) (new-trail (subj-workspace))) t)" 10.0)
    (sleep 1.5)
    (format t "~&  ~a trails; tabs drawn ~a; … buttons ~a~%" (probe "(length *trails*)")
            (strip-probe "(mapcar #'car (strip-tabs s))") (strip-probe "(strip-more s)"))
    (check "sixteen more tabs: the focused (newest) one has its tab, a … button before the run"
           (string= (strip-probe "(list (and (assoc *active* (strip-tabs s)) t) (length (strip-more s)) (< (car (first (strip-more s))) (reduce #'min (mapcar #'cadr (strip-tabs s)))))")
                    "(T 1 T)"))
    (check "... fewer tabs drawn than there are"
           (string= (strip-probe "(< (length (strip-tabs s)) (length *trails*))") "T"))
    (qmp-hold "meta_l" "tab") (sleep 1.0)                      ; wraps round to tab 1
    (check "SuperL-Tab wraps to tab 1: it has its tab, the … button now after the run"
           (string= (strip-probe "(list *active* (and (assoc 0 (strip-tabs s)) t) (length (strip-more s)) (> (car (first (strip-more s))) (reduce #'max (mapcar #'cddr (strip-tabs s)))))")
                    "(0 T 1 T)"))
    (let ((more (first (read-list (strip-probe "(strip-more s)")))))
      (when more (click-at (floor (+ (car more) (cdr more)) 2) (floor bar 2)))
      (sleep 0.8)
      (check "pressing … with the pointer lists every tab as a menu"
             (string= (probe "(let ((o (top-overlay))) (and o (list (type-of o) (= (length (chooser-entries o)) (length *trails*)))))")
                      "(CHOOSER-OVERLAY T)"))
      (qmp-type "3") (sleep 1.0)
      (check "... its 3 picks tab 3, and the menu is gone"
             (string= (probe "(list *active* (null (top-overlay)))") "(2 T)")))
    (qmp-hold "meta_l" "t") (sleep 1.0)
    (check "SuperL-t opens the same menu, on the current tab"
           (string= (probe "(let ((o (top-overlay))) (and o (list (length (chooser-entries o)) (chooser-sel o))))")
                    (format nil "(~d 2)" (probe-int "(length *trails*)"))))
    (qmp-key "up") (sleep 0.4) (qmp-key "ret") (sleep 1.0)
    (check "... Up and Return pick the tab before it"
           (string= (probe "(list *active* (null (top-overlay)))") "(1 T)"))
    (check "SuperL-t is in the SuperL-? cheatsheet"
           (string= (probe "(and (search \"Super-t\" (format nil \"~s\" *cheatsheet*)) t)") "T"))
    (probe (format nil "(progn (loop while (> (length *trails*) ~d) do (setf *active* (1- (length *trails*))) (close-trail)) t)" (or n0 1)) 10.0)
    (sleep 1.0)
    (check "closed again: no … buttons" (string= (strip-probe "(strip-more s)") "NIL"))))

(defun checks ()
  (quiet-kernel-console)
  (wait-for-browser)
  (section-a)
  (section-b)
  (section-c)
  (section-d)
  (section-e)
  (section-f)
  (section-g)
  (section-h)
  (section-i)
  t)

(run-guest-checks "check-morphic" #'checks)
