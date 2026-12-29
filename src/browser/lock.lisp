;;;; lock.lisp — the screensaver, the screen lock, and blanking the panel when idle
;;;;
;;;; THE SCREENSAVER is the COLLIDE stage (stage.lisp) played full screen: its own
;;;; stage, never the one a pane shows, its sprites drawn by the shell's
;;;; DRAW-STAGE-SPRITE. It is an OVERLAY (src/browser/morphic.lisp) that is opaque and covers
;;;; the screen, opened with OPEN-OVERLAY — not RUN-OVERLAY, whose wait would stop
;;;; every step, its own included — and it steps itself every +SAVER-FRAME-MS+,
;;;; damaging only the boxes its sprites left and entered, so the panel is not resent
;;;; whole thirty times a second.
;;;;
;;;; A contact on the stage can SIGNAL — two ships, where COLLIDE has no method either
;;;; way, is the point of the stage in a pane, where it opens the debugger. Here
;;;; nobody is watching: SAVER-TICK takes the stage's own PASS-THROUGH restart, and
;;;; anything else that goes wrong only ends that tick.
;;;;
;;;; THE LOCK is the screensaver with a password line. It unlocks with the user's own
;;;; Debian password: preinit.c's lol-rootd checks it with the host's unix_chkpwd
;;;; (ROOTD_SIG_AUTH, the one request that carries data — a FIFO, below). The check
;;;; runs on a thread, so the stage keeps moving while it takes its time (a wrong
;;;; password costs two seconds there, on purpose). Locking needs a lol-rootd, which a
;;;; diskless boot does not have: there is no password to check, so it refuses.
;;;;
;;;; THE LOCK OWNS THE INPUT. Something may open another overlay while the screen is
;;;; locked — a debugger from a background stage, a web page's question. The desk
;;;; hands every event to *MODAL-OWNER* when there is one (src/browser/morphic.lisp's
;;;; HANDLE-EVENT) and OPEN-OVERLAY raises it back on top, so nothing opened behind
;;;; it can be seen or typed into until it is unlocked. What it does not cover: the
;;;; volume, brightness and layout keys (fb-browser.lisp acts on those before any
;;;; overlay, which is what you want), the network REPL if you switched it on, and
;;;; the disk, which Debian can read whenever it is booted.
;;;;
;;;; IDLE: every key, click and pointer move stamps *INPUT-ACTIVE-AT* (fb-browser.lisp).
;;;; The :IDLE service wakes the loop when the next threshold comes round:
;;;;   :SCREENSAVER-MINUTES (5)  the screensaver — the LOCK when :LOCK-ON-IDLE (t)
;;;;   :BLANK-MINUTES (10)       the panel's light off (lol-rootd, backlight.lisp) and
;;;;                             the stage stopped: nothing is drawn while nobody looks
;;;; and any input lights it again. Suspending when idle on battery is power.lisp's.
;;;; Nothing idles while the recorder records, a page shares the screen, or the
;;;; player has it.  file:../../doc/storage.org::#password-check

(defparameter +saver-frame-ms+ 33 "The stage's tick in a pane, kept here.")
(defparameter +rootd-sig-auth+ 45 "preinit.c's ROOTD_SIG_AUTH.")
(defparameter *auth-fifo* "/tmp/lol-auth")
(defparameter *auth-status-file* "/tmp/lol-auth.status")

(defvar *saver* nil "The screensaver or lock overlay on screen, or NIL.")

(defun screen-locked-p () (and *saver* (typep *saver* 'lock-overlay)))

;;; ---- the overlays --------------------------------------------------------------

(defclass saver-overlay (overlay)
  ((stage   :initform nil :accessor saver-stage)
   (boxes   :initform '() :accessor saver-boxes
            :documentation "The screen rects the sprites were last drawn in.")
   (clock   :initform "" :accessor saver-clock)
   (blanked :initform nil :accessor saver-blanked
            :documentation "The panel is dark: nothing steps, nothing is drawn."))
  (:default-initargs :opaque t)
  (:documentation "The COLLIDE stage, full screen, under a clock. Any input ends it
   (the :IDLE service closes it when *INPUT-ACTIVE-AT* moves)."))

(defclass lock-overlay (saver-overlay)
  ((buf      :initform (make-array 0 :element-type 'character :adjustable t :fill-pointer t)
             :accessor lock-buf)
   (message  :initform nil :accessor lock-message)
   (checking :initform nil :accessor lock-checking
             :documentation "The thread checking the password, while it runs.")
   (answer   :initform nil :accessor lock-answer
             :documentation "(:ok) / (:fail) / (:error why), set by the thread."))
  (:documentation "The screensaver with a password line: the screen stays covered
   and every event is the lock's until the user's Debian password is typed."))

(defmethod lol.morph:morph-name ((o lock-overlay)) "overlay · screen lock")

(defmethod lol.morph:morph-step-ms ((o saver-overlay))
  (and (not (saver-blanked o)) (not (overlay-done o)) +saver-frame-ms+))

(defun saver-screen-size ()
  (destructuring-bind (x y w h) (lol.morph:morph-bounds *world*)
    (declare (ignore x y))
    (values w h)))

(defun saver-tick (stage)
  "One tick of the screensaver's stage. A signalling contact takes the stage's own
   PASS-THROUGH restart (the two bodies drift on); any other error ends the tick only."
  (handler-case
      (handler-bind ((serious-condition
                       (lambda (c)
                         (let ((r (find-restart 'lol.stage::pass-through c)))
                           (when r (invoke-restart r))))))
        (lol.stage:step-stage stage))
    (serious-condition () nil)))

(defun saver-sprite-box (b)
  "The screen rect body B and its name may paint (DRAW-STAGE-SPRITE: the outline,
   the selection ring, the name beside or below it)."
  (let* ((r (+ (lol.stage:body-r b) 10))
         (npx (+ 8 (lol.canvas:string-px *bfont* (lol.examples:name (lol.stage:body-obj b))))))
    (list (- (lol.stage:body-x b) r npx) (- (lol.stage:body-y b) r)
          (+ (* 2 r) (* 2 npx)) (+ (* 2 r) (line-h) 8))))

(defun saver-text-band ()
  "The rect of the clock and the lock's lines: a band across the middle third."
  (multiple-value-bind (w h) (saver-screen-size)
    (list 0 (floor h 3) w (+ (* 6 (line-h)) (* 5 (lol.canvas:font-ch *bfont*))))))

(defun saver-time () (subseq (clock-string) 11 16)) ; "2026-11-22 14:05:09" -> "14:05"

(defun open-saver (class)
  "Cover the screen with a new saver of CLASS, on top, owning the input."
  (multiple-value-bind (w h) (saver-screen-size)
    (let ((o (make-instance class))
          (st (lol.stage:make-collide-stage :w w :h h)))
      (lol.stage:stage-resize st w h)
      (setf (saver-stage o) st
            (saver-boxes o) (mapcar #'saver-sprite-box (lol.stage:stage-bodies st))
            (saver-clock o) (saver-time)
            *saver* o
            *modal-owner* o)
      (open-overlay o)
      o)))

(defun close-saver ()
  "Take the screensaver (or the lock, once it has said yes) off the screen."
  (let ((o *saver*))
    (when o
      (when (saver-blanked o) (unblank-panel o))
      (setf *saver* nil)
      (when (eq *modal-owner* o) (setf *modal-owner* nil))
      (close-overlay o)
      (environment-changed))))

(defmethod lol.morph:step-morph ((o saver-overlay) now)
  (declare (ignore now))
  (let ((st (saver-stage o)))
    (dolist (r (saver-boxes o)) (overlay-changed o r))
    (saver-tick st)
    (setf (saver-boxes o) (mapcar #'saver-sprite-box (lol.stage:stage-bodies st)))
    (dolist (r (saver-boxes o)) (overlay-changed o r))
    (let ((now (saver-time)))
      (unless (string= now (saver-clock o))
        (setf (saver-clock o) now)
        (overlay-changed o (saver-text-band))))
    (when (typep o 'lock-overlay) (lock-collect o))))

(defmethod lol.morph:draw-morph ((o saver-overlay) canvas clip)
  ;; the canvas is clipped to CLIP already; filling only CLIP keeps a step's repair
  ;; to the boxes it damaged
  (destructuring-bind (cx cy cw ch) clip
    (lol.canvas:fill-rect canvas cx cy cw ch !#0E1013))
  (unless (saver-blanked o)
    (let ((st (saver-stage o)))
      (dolist (b (lol.stage:stage-bodies st))
        (draw-stage-sprite canvas b st 0 0))))
  (saver-draw-text o canvas))

(defun center-string (canvas text y color &key (scale 1))
  (multiple-value-bind (w) (saver-screen-size)
    (let ((px (* scale (lol.canvas:string-px *bfont* text))))
      (lol.canvas:draw-string canvas *bfont* text (max 0 (floor (- w px) 2)) y color :scale scale))))

(defgeneric saver-draw-text (o canvas)
  (:method ((o saver-overlay) canvas)
    (destructuring-bind (x y w h) (saver-text-band)
      (declare (ignore x w h))
      (center-string canvas (saver-clock o) y *ui-dim* :scale 4))))

(defmethod saver-draw-text ((o lock-overlay) canvas)
  (call-next-method)
  (destructuring-bind (x y w h) (saver-text-band)
    (declare (ignore x w h))
    (let ((y (+ y (* 4 (lol.canvas:font-ch *bfont*)) (* 2 (line-h)))))
      (center-string canvas (format nil "Locked. Type ~a's password, then Enter."
                                    (or (sb-posix-getenv "USER") "your"))
                     y *ui-text*)
      (center-string canvas (if (lock-checking o)
                                "checking ..."
                                (format nil "~v,,,'*a_" (length (lock-buf o)) ""))
                     (+ y (line-h) 6) *ui-accent*)
      (when (lock-message o)
        (center-string canvas (lock-message o) (+ y (* 2 (+ (line-h) 6))) *ui-amber*)))))

(defun sb-posix-getenv (name) (sb-ext:posix-getenv name))

;;; ---- the lock's keys --------------------------------------------------------------

(defun lock-wipe (o)
  "Overwrite the typed password before letting it go."
  (let ((b (lock-buf o)))
    (fill b #\Nul)
    (setf (fill-pointer b) 0)))

(defmethod overlay-event ((o saver-overlay) e)
  ;; any key or click ends the screensaver (a move does too: the :IDLE service sees
  ;; *INPUT-ACTIVE-AT* change)
  (when (member (lol.morph:event-kind e) '(:key :down :right :middle))
    (close-saver)))

(defmethod overlay-event ((o lock-overlay) e)
  (when (saver-blanked o) (unblank-panel o))
  (multiple-value-bind (key state) (overlay-key e)
    (when (and key (not (lock-checking o)))
      (let ((buf (lock-buf o)))
        (cond
          ((eq key :escape) (lock-wipe o) (setf (lock-message o) nil))
          ((member key '(:return #\Return #\Newline))
           (if (zerop (length buf))
               (setf (lock-message o) "Type the password first.")
               (lock-start-check o)))
          ((member key '(:backspace #\Backspace #\Rubout))
           (when (plusp (length buf)) (setf (char buf (1- (length buf))) #\Nul) (decf (fill-pointer buf))))
          ;; C-u, as at a login prompt: start again
          ((and (lol.canvas:ctrl-p state) (member key '(#\u #\U))) (lock-wipe o))
          ((and (characterp key) (graphic-char-p key) (not (lol.canvas:super-p state))
                (< (length buf) 500))
           (vector-push-extend key buf)))
        (overlay-changed o (saver-text-band))))))

(defun lock-start-check (o)
  "Hand the typed password to a thread that asks lol-rootd; wipe ours."
  (let* ((octets (sb-ext:string-to-octets (lock-buf o) :external-format :utf-8)))
    (lock-wipe o)
    (setf (lock-message o) nil (lock-answer o) nil
          (lock-checking o)
          (sb-thread:make-thread
           (lambda ()
             (unwind-protect
                  (setf (lock-answer o) (multiple-value-list (check-password octets)))
               (fill octets 0)))
           :name "lock: password check"))))

(defun lock-collect (o)
  "The check finished: unlock, or say why not. Called by the lock's step."
  (let ((th (lock-checking o)))
    (when (and th (not (sb-thread:thread-alive-p th)))
      (setf (lock-checking o) nil)
      (destructuring-bind (&optional verdict why) (lock-answer o)
        (case verdict
          (:ok (session-log "lock: unlocked")
               (close-saver))
          (:fail (session-log "lock: wrong password")
                 (setf (lock-message o) "Wrong password."))
          (t (session-log "lock: password check failed: ~a" why)
             (setf (lock-message o) (format nil "Cannot check the password: ~a" why)))))
      (overlay-changed o (saver-text-band)))))

;;; ---- asking lol-rootd ----------------------------------------------------------------

(sb-alien:define-alien-routine ("mkfifo" %mkfifo) sb-alien:int
  (path sb-alien:c-string) (mode sb-alien:unsigned-int))

(defun rootd-await-status (file seconds)
  "The first line of FILE once lol-rootd has written it, or NIL after SECONDS."
  (loop repeat (ceiling seconds 0.05)
        do (let ((line (ignore-errors
                        (with-open-file (in file :if-does-not-exist nil)
                          (and in (read-line in nil nil))))))
             (when line (return (string-trim '(#\Space #\Newline) line))))
           (sleep 0.05)))

(defun check-password (octets)
  "Is OCTETS (the UTF-8 of a typed password) the user's Debian password? Asks
   lol-rootd (ROOTD_SIG_AUTH): makes the FIFO, signals, writes the octets into it.
   -> (values :OK) | (values :FAIL) | (values NIL WHY)."
  (let ((pid (rootd-pid)))
    (unless pid
      (return-from check-password (values nil "no lol-rootd (a diskless boot)")))
    (ignore-errors (delete-file *auth-status-file*))
    (ignore-errors (delete-file *auth-fifo*))
    (unless (zerop (%mkfifo *auth-fifo* #o600))
      (return-from check-password
        (values nil (format nil "mkfifo: ~a" (sb-int:strerror (sb-alien:get-errno))))))
    (unless (zerop (%sigqueue pid +rootd-sig-auth+ 0))
      (return-from check-password (values nil (sb-int:strerror (sb-alien:get-errno)))))
    ;; lol-rootd opens the reading end on its next wake (the signal causes it); until
    ;; then a non-blocking open for writing fails with ENXIO — so try for a while
    ;; rather than block forever on a lol-rootd that never comes
    (let ((fd (loop repeat 60
                    for fd = (sb-unix:unix-open *auth-fifo*
                                                (logior sb-unix:o_wronly #o4000) 0) ; O_NONBLOCK (wifi.lisp says why the number)
                    when fd return fd
                    do (sleep 0.05))))
      (unless fd
        (ignore-errors (delete-file *auth-fifo*))
        (return-from check-password (values nil "lol-rootd did not open the FIFO (an image older than its ROOTD_SIG_AUTH?)")))
      (unwind-protect
           (sb-sys:with-pinned-objects (octets)
             (sb-unix:unix-write fd octets 0 (length octets)))
        (sb-unix:unix-close fd)))
    (let ((line (rootd-await-status *auth-status-file* 20)))
      (cond ((null line) (values nil "lol-rootd did not answer"))
            ((string= line "ok") (values :ok))
            ((string= line "fail") (values :fail))
            ((and (> (length line) 7) (string= "error: " line :end2 7))
             (values nil (subseq line 7)))
            (t (values nil (format nil "unreadable answer ~s" line)))))))

;;; ---- the entry points ------------------------------------------------------------

(defun idle-inhibited-p ()
  "Is something going on that a screensaver must not cover? A recording, a shared
   screen, the player's full screen."
  (or (and (fboundp 'rec-active-p) (funcall 'rec-active-p))
      (and (boundp '*web-share*) (symbol-value '*web-share*))
      *screen-lent*))

(defun lock-screen ()
  "Lock the screen (SuperL-S-l, the idle timer, a closed lid). -> a message for the
   status line when it cannot."
  (cond
    ((screen-locked-p) nil)
    ((null (rootd-pid))
     "Cannot lock: no lol-rootd to check a password (a diskless boot)")
    ((null *world*) "Cannot lock: no environment on screen")
    (t
     ;; the player has the screen: end it as its q does (player.lisp hands the
     ;; screen back on its next run, and the lock is what is drawn then)
     (when (and *screen-lent* (fboundp 'player-send))
       (funcall 'player-send "quit")
       (setf (symbol-value '*player-quit-at*) (get-internal-real-time)))
     (when *saver* (close-saver))
     (open-saver 'lock-overlay)
     (session-log "lock: locked")
     nil)))

(defun show-screensaver ()
  (unless *saver* (open-saver 'saver-overlay)))

;;; ---- blanking -------------------------------------------------------------------------

(defvar *brightness-before-blank* nil)

(defun blank-panel (o)
  "Switch the panel's light off and stop drawing (backlight.lisp's lol-rootd request)."
  (unless (saver-blanked o)
    (setf *brightness-before-blank* (or *brightness* (ignore-errors (backlight-request -1))))
    (when (backlight-request 0)
      (setf (saver-blanked o) t)
      (session-log "idle: panel off"))))

(defun unblank-panel (o)
  (when (saver-blanked o)
    (setf (saver-blanked o) nil)
    (backlight-request (or *brightness-before-blank* 500))
    (overlay-changed o)
    (session-log "idle: panel on")))

;;; ---- the idle service ---------------------------------------------------------------

(defun idle-setting-ms (key default)
  (let ((m (setting key default)))
    (and (realp m) (plusp m) (round (* m 60000)))))

(defun idle-ms ()
  (round (* 1000 (- (get-internal-real-time) *input-active-at*)) internal-time-units-per-second))

(defvar *idle-seen-active-at* nil "*INPUT-ACTIVE-AT* as the :IDLE service last saw it.")

(defun idle-timeout ()
  "Ms until the next idle threshold, or until the next look while something is up."
  (cond
    ((null *world*) -1)
    ;; input arrived since the last run: run now (to end the screensaver / light up)
    ((and *saver* (not (eql *idle-seen-active-at* *input-active-at*))) 0)
    (t (let* ((idle (idle-ms))
              (next (loop for (key def) in '((:screensaver-minutes 5) (:blank-minutes 10))
                          for ms = (idle-setting-ms key def)
                          when (and ms (> ms idle)) minimize (- ms idle))))
         (if next (max 0 next) -1)))))

(defun idle-run (canvas dirty)
  (declare (ignore canvas dirty))
  (let ((moved (not (eql *idle-seen-active-at* *input-active-at*)))
        (idle (idle-ms)))
    (setf *idle-seen-active-at* *input-active-at*)
    (cond
      ;; input since the last look: the panel lights, the screensaver goes; the lock
      ;; stays, waiting for its password
      ((and moved *saver* (< idle 2000))
       (when (saver-blanked *saver*) (unblank-panel *saver*))
       (unless (screen-locked-p) (close-saver)))
      ((idle-inhibited-p) nil)
      (t
       (let ((saver (idle-setting-ms :screensaver-minutes 5))
             (blank (idle-setting-ms :blank-minutes 10)))
         (when (and saver (>= idle saver) (null *saver*))
           (if (and (setting :lock-on-idle t) (rootd-pid))
               (lock-screen)
               (show-screensaver)))
         (when (and blank (>= idle blank) *saver* (not (saver-blanked *saver*)))
           (blank-panel *saver*))))))
  nil)

(fb-register-service :idle :timeout 'idle-timeout :run 'idle-run)
