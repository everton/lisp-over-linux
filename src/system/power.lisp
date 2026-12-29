;;;; power.lisp — suspend, the lid and the power buttons, the battery running low
;;;;
;;;; SUSPEND (tag #35, file:../../doc/kernel-config.org::#suspend-new-tag-35) is
;;;; suspend-to-idle: lol-rootd writes "freeze" to /sys/power/state
;;;; (preinit.c's ROOTD_SIG_SUSPEND, 44 — the file is root's) and that write
;;;; returns only after the wake. Meanwhile the kernel has frozen every process,
;;;; this one too: from the Lisp's side a suspend is a system call that took an
;;;; hour. The answer says how long the machine slept.
;;;;
;;;; THE ORDER. A suspend is REQUESTED (the lid closed, the sleep key, the battery,
;;;; the idle timer, (suspend-machine) at the REPL) and DONE one turn of the loop
;;;; later, so the lock (lock.lisp) is already drawn when the machine sleeps: on wake
;;;; the panel shows the lock, never the desk for an instant. The :POWER service
;;;; does it — :TIMEOUT 0 while a request waits, :RUN on the turn after the one that
;;;; asked, whose repair sent the lock to the screen.
;;;;
;;;; BEFORE: the desk saved (desk.lisp), the disk synced (lol-rootd syncs too).
;;;; AFTER: the whole canvas sent again (efifb's memory may not have survived), the
;;;; panel's brightness put back, every DHCP lease renewed at once (the network may
;;;; be another one now; Wi-Fi reassociates by itself — wpa_supplicant sees the link
;;;; come back), the clock checked against the network.
;;;;
;;;; THE LID AND THE BUTTONS are evdevs fb-browser.lisp opens (:switch, :button;
;;;; file:../../doc/input.org::#lid-power-buttons) and arrive here as POWER-EVENT: the
;;;; lid closing does what :LID-ACTION says (:suspend, the default; :lock; :nothing),
;;;; the sleep key suspends, the power key opens the leave menu (not while locked).
;;;;
;;;; NOT WHILE: the recorder records (a take would get an hour-long hole), or the
;;;; screen is shared into a call. Then the lid closing only locks, and says why.
;;;;
;;;; THE BATTERY (the :POWER service, every +BATTERY-CHECK-SECONDS+): discharging at
;;;; or below :BATTERY-WARN (10 %) says so in the status line, once per step; at
;;;; :BATTERY-SUSPEND (5 %) suspends; at :BATTERY-OFF (3 %) — or at 5 % when suspend
;;;; failed — saves the desk and powers off by the leave menu's own path. On the
;;;; idle side, :SUSPEND-MINUTES (20) without input on battery suspends too.

(defparameter +rootd-sig-suspend+ 44 "preinit.c's ROOTD_SIG_SUSPEND.")
(defparameter *suspend-status-file* "/tmp/lol-suspend.status")
(defparameter +battery-check-seconds+ 30)

(defvar *suspend-request* nil
  "NIL, or (STATE REASON WAKE-SECONDS): STATE :ASKED on the turn of the request,
   :DRAWN once a turn has repaired the screen since — then it happens.")
(defvar *last-suspend* nil "(:at UNIVERSAL-TIME :slept-ms N :reason R) or (:error WHY).")
(defvar *suspend-hooks* '()
  "Functions of one argument, the milliseconds slept, run after every wake.")

(defun suspend-refused-p ()
  "Why the machine must not sleep now, or NIL."
  (cond ((null (rootd-pid)) "no lol-rootd (a diskless boot)")
        ((and (fboundp 'rec-active-p) (funcall 'rec-active-p)) "the recorder is recording")
        ((and (boundp '*web-share*) (symbol-value '*web-share*)) "the screen is being shared")))

(defun request-suspend (reason &key (wake-seconds 0) (lock t))
  "Suspend once the lock is on the screen (see above). REASON is for the log.
   -> a message for the status line."
  (let ((no (suspend-refused-p)))
    (when (and lock (fboundp 'lock-screen)) (funcall 'lock-screen))
    (cond (no (session-log "power: not suspending (~a): ~a" reason no)
              (format nil "Not suspending: ~a" no))
          (t (setf *suspend-request* (list :asked reason wake-seconds))
             (format nil "Suspending (~a) ..." reason)))))

(defun parse-suspend-status (line)
  "\"ok 3600000\" -> (values 3600000 NIL); \"error: why\" -> (values NIL \"why\")."
  (let ((line (string-trim '(#\Space #\Newline) (or line ""))))
    (cond ((and (> (length line) 3) (string= "ok " line :end2 3))
           (values (or (ignore-errors (parse-integer line :start 3 :junk-allowed t)) 0) nil))
          ((and (> (length line) 7) (string= "error: " line :end2 7))
           (values nil (subseq line 7)))
          (t (values nil (format nil "unreadable answer ~s" line))))))

(defun suspend-machine (&key (reason "by hand") (wake-seconds 0))
  "Suspend to idle NOW (no lock — REQUEST-SUSPEND is the polite way). Blocks until the
   machine wakes; -> (values SLEPT-MS NIL) or (values NIL WHY)."
  (let ((no (suspend-refused-p)) (pid (rootd-pid)))
    (when no (return-from suspend-machine (values nil no)))
    (when (fboundp 'save-desk) (ignore-errors (funcall 'save-desk)))
    (session-log "power: suspending (~a)" reason)
    (ignore-errors (delete-file *suspend-status-file*))
    (unless (zerop (%sigqueue pid +rootd-sig-suspend+ wake-seconds))
      (return-from suspend-machine (values nil (sb-int:strerror (sb-alien:get-errno)))))
    ;; frozen in here while the machine sleeps; the wait counts only waking time
    ;; (CLOCK_MONOTONIC stops), so 60 s is a minute of NOT going to sleep
    (let ((line (rootd-await-status *suspend-status-file* 60)))
      (multiple-value-bind (slept why)
          (if line (parse-suspend-status line) (values nil "lol-rootd did not answer"))
        (setf *last-suspend* (if slept
                                 (list :at (get-universal-time) :slept-ms slept :reason reason)
                                 (list :error why)))
        (if slept
            (progn (session-log "power: awake after ~,1f s" (/ slept 1000.0))
                   (after-resume slept))
            (session-log "power: suspend failed: ~a" why))
        (values slept why)))))

(defun after-resume (slept-ms)
  "Everything a wake needs (see the header). Never signals."
  (setf *input-active-at* (get-internal-real-time))
  (ignore-errors (when *fb-canvas* (present-frame *fb-canvas*)))
  (ignore-errors (when (and (boundp '*brightness*) (symbol-value '*brightness*)
                            (not (and *saver* (saver-blanked *saver*))))
                   (backlight-request (symbol-value '*brightness*))))
  ;; every lease due now: netd renews it on its next wake (dhcp.lisp)
  (ignore-errors
    (dolist (l *leases*)
      (setf (lease-t1 l) (max 0 (- (get-universal-time) (lease-obtained l))))))
  (ignore-errors
    (sb-thread:make-thread (lambda () (ignore-errors (sync-clock))) :name "sntp after wake"))
  (dolist (h *suspend-hooks*)
    (handler-case (funcall h slept-ms)
      (serious-condition (c) (session-log "power: ~(~a~) after wake: ~a" h c)))))

;;; ---- the lid and the buttons ----------------------------------------------------------

(defun power-event (ev)
  "EV from fb-browser.lisp's evdev reader: :LID-CLOSED :LID-OPEN :POWER-KEY
   :SLEEP-KEY. -> a message for the status line, or NIL."
  (session-log "power: ~(~a~)" ev)
  (case ev
    (:lid-closed
     (case (setting :lid-action :suspend)
       (:nothing nil)
       (:lock (and (fboundp 'lock-screen) (funcall 'lock-screen)))
       (t (request-suspend "lid closed"))))
    (:lid-open nil)                     ; the wake itself; the lock is up already
    (:sleep-key (request-suspend "sleep key"))
    ;; the power button opens the leave menu (shut down, restart, suspend), as a
    ;; desktop asks before it goes — not while locked: the menu would wait unseen
    ;; under the lock
    (:power-key
     (unless (and (fboundp 'screen-locked-p) (funcall 'screen-locked-p))
       (when (eq :quit (leave-menu)) (setf *world-quit* t)))
     nil)))

;;; ---- the battery ---------------------------------------------------------------------------

(defvar *battery-next-check* 0 "Internal real time of the next battery look.")
(defvar *battery-warned-at* nil "The percent last warned at, so a warning is said once.")
(defvar *battery-acted* nil "Suspend / power-off already asked for at this level.")

(defun battery-action (b)
  "What the battery plist B calls for: NIL, :WARN, :SUSPEND or :OFF."
  (let ((pct (getf b :percent)))
    (when (and pct (eq (getf b :status) :discharging) (not (getf b :ac)))
      (cond ((<= pct (setting :battery-off 3)) :off)
            ((<= pct (setting :battery-suspend 5)) :suspend)
            ((<= pct (setting :battery-warn 10)) :warn)))))

(defun power-off-cleanly ()
  "Save the desk and power off by the leave menu's path (fb-browser.lisp ends the
   loop, then does :SAVE-POWER-OFF), so the console is handed back properly."
  (session-log "power: battery empty — saving and powering off")
  (setf *leave-action* :save-power-off
        *world-quit* t))

(defun check-battery ()
  (let* ((b (battery-status :fresh t))
         (act (battery-action b))
         (pct (getf b :percent)))
    (case act
      ((nil) (setf *battery-warned-at* nil *battery-acted* nil))
      (:warn
       (unless (eql *battery-warned-at* pct)
         (setf *battery-warned-at* pct
               *browser-status* (format nil "Battery low: ~d% — plug in the charger" pct))
         (session-log "power: battery ~d%" pct)))
      (:suspend
       (unless *battery-acted*
         (setf *battery-acted* :suspend
               *browser-status* (format nil "Battery ~d%: suspending" pct))
         (request-suspend (format nil "battery ~d%" pct))))
      (:off
       (unless (eq *battery-acted* :off)
         (setf *battery-acted* :off)
         (power-off-cleanly))))))

;;; ---- the :POWER service ------------------------------------------------------------------

(defun power-timeout ()
  (cond
    (*suspend-request* 0)
    (t (let* ((now (get-internal-real-time))
              (battery (max 0 (round (* 1000 (- *battery-next-check* now))
                                     internal-time-units-per-second)))
              (idle (let ((m (setting :suspend-minutes 20)))
                      (and (realp m) (plusp m) (battery-status)
                           (not (getf (battery-status) :ac))
                           (max 0 (- (round (* m 60000))
                                     (round (* 1000 (- now *input-active-at*))
                                            internal-time-units-per-second)))))))
         (if idle (min battery (max idle 1000)) battery)))))

(defun power-run (canvas dirty)
  (declare (ignore canvas dirty))
  (let ((now (get-internal-real-time)))
    (when (>= now *battery-next-check*)
      (setf *battery-next-check* (+ now (* +battery-check-seconds+ internal-time-units-per-second)))
      (check-battery))
    ;; idle on battery
    (let ((m (setting :suspend-minutes 20)) (b (battery-status)))
      (when (and (realp m) (plusp m) b (not (getf b :ac)) (null *suspend-request*)
                 (>= (- now *input-active-at*) (* m 60 internal-time-units-per-second))
                 (not (suspend-refused-p)))
        (request-suspend "idle on battery")))
    ;; a request: wait one turn (its repair puts the lock on the screen), then sleep
    (when *suspend-request*
      (destructuring-bind (state reason wake) *suspend-request*
        (if (eq state :asked)
            (setf (first *suspend-request*) :drawn)
            (progn
              (setf *suspend-request* nil)
              (multiple-value-bind (slept why) (suspend-machine :reason reason :wake-seconds wake)
                (declare (ignore slept))
                (when why
                  (setf *browser-status* (format nil "Suspend failed: ~a" why))
                  ;; a battery that could not suspend must still not run flat
                  (when (eq *battery-acted* :suspend) (power-off-cleanly)))))))))
  nil)

(fb-register-service :power :timeout 'power-timeout :run 'power-run)
