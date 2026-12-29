;;;; backlight.lisp — the panel's brightness, and the keys that change it
;;;;
;;;; On the laptop the screen's light is a PWM signal from the GPU's display engine:
;;;; the fraction of each period it is on is the brightness. Debian's i915 driver
;;;; owns that register; here the screen is the firmware's framebuffer (efifb) and
;;;; no driver does, so lol-rootd writes it for us — the register lives in the GPU's
;;;; PCI BAR, which only root may map (preinit.c, "ROOTD_SIG_BACKLIGHT").
;;;;
;;;; The request is one queued signal whose payload is the brightness in PERMILLE
;;;; (-1: just tell me), and the answer one line in /tmp/lol-backlight.status:
;;;;   ok PERMILLE DUTY FREQ CONTROLLER     or     error: why
;;;;
;;;; The keys: the XPS 13's F6 / F7 (brightness down / up) reach us as
;;;; KEY_BRIGHTNESSDOWN / UP from Dell's WMI hotkey driver (tag #34), read by
;;;; fb-browser.lisp like the volume keys; BRIGHTNESS-KEY acts on them. The level is
;;;; kept in ~/.lol/settings as :BRIGHTNESS and put back at boot.
;;;; file:../../doc/kernel-config.org::#brightness-keys-new-tag

(defconstant +rootd-sig-backlight+ 43 "preinit.c's ROOTD_SIG_BACKLIGHT.")
(defparameter *backlight-status-file* "/tmp/lol-backlight.status")
(defvar *brightness* nil "The last level lol-rootd reported, in permille, or NIL.")

(defun parse-backlight-status (line)
  "\"ok 450 43200 96000 0\" -> (values 450 NIL); \"error: why\" -> (values NIL \"why\")."
  (let ((line (string-trim '(#\Space #\Newline) (or line ""))))
    (cond ((and (> (length line) 3) (string= "ok " line :end2 3))
           (let ((n (ignore-errors (parse-integer line :start 3 :junk-allowed t))))
             (if n (values n nil) (values nil (format nil "unreadable answer ~s" line)))))
          ((and (> (length line) 7) (string= "error: " line :end2 7))
           (values nil (subseq line 7)))
          (t (values nil (format nil "unreadable answer ~s" line))))))

(defun backlight-request (permille)
  "Ask lol-rootd to set the brightness to PERMILLE (or, with -1, only to report it).
   Returns (values PERMILLE NIL) — the level now — or (values NIL REASON)."
  (let ((pid (rootd-pid)))
    (if (null pid)
        (values nil "no lol-rootd to ask (a diskless boot runs without one)")
        (progn
          (ignore-errors (delete-file *backlight-status-file*))
          (if (/= 0 (%sigqueue pid +rootd-sig-backlight+ permille))
              (values nil (sb-int:strerror (sb-alien:get-errno)))
              ;; lol-rootd acts on its next wake-up, which the signal itself causes
              (loop repeat 100
                    do (let ((line (ignore-errors
                                    (with-open-file (in *backlight-status-file*
                                                        :if-does-not-exist nil)
                                      (and in (read-line in nil nil))))))
                         (when line
                           (multiple-value-bind (level why) (parse-backlight-status line)
                             (when level (setf *brightness* level))
                             (return (values level why)))))
                       (sleep 0.02)
                    finally (return (values nil "lol-rootd did not answer (an image older than tag #34's lol-rootd?)"))))))))

(defun brightness ()
  "The panel's brightness in percent (rounded), or (values NIL REASON)."
  (multiple-value-bind (level why) (backlight-request -1)
    (if level (round level 10) (values nil why))))

(defun set-brightness (percent &key (save t))
  "Set the panel's brightness to PERCENT (1..100; lol-rootd keeps 1 % as the floor,
   because 0 turns the light off). Returns the new level in percent, or (values NIL
   REASON). Saved as :BRIGHTNESS unless SAVE is NIL."
  (multiple-value-bind (level why)
      (backlight-request (max 10 (min 1000 (round (* percent 10)))))
    (cond ((null level) (values nil why))
          (t (when (and save (fboundp 'save-setting))
               (funcall 'save-setting :brightness (round level 10)))
             (round level 10)))))

(defun brightness-step (percent direction)
  "The next level from PERCENT going DIRECTION (+1 / -1): 5 % steps, 1 % steps
   below 10 %, where a panel's light changes most for the eye."
  (let ((step (if (or (< percent 10) (and (= percent 10) (minusp direction))) 1 5)))
    (max 1 (min 100 (if (plusp direction)
                        (* step (1+ (floor percent step)))
                        (* step (1- (ceiling percent step))))))))

(defun brightness-key (key)
  "KEY is :BRIGHTNESS-UP or :BRIGHTNESS-DOWN (fb-browser.lisp reads them from the
   evdev). Returns the message for the status line, e.g. \"Brightness 45%\"."
  (multiple-value-bind (now why)
      (if *brightness* (round *brightness* 10) (brightness))
    (if (null now)
        (format nil "Brightness: ~a" why)
        (multiple-value-bind (new why)
            (set-brightness (brightness-step now (if (eq key :brightness-up) 1 -1)))
          (if new (format nil "Brightness ~d%" new) (format nil "Brightness: ~a" why))))))

(defun restore-brightness ()
  "At boot: put back the saved :BRIGHTNESS, if there is one; otherwise only learn
   the level the firmware left. Logs either way. Called by the supervisor."
  (when (rootd-pid)
    (let ((saved (and (fboundp 'setting) (funcall 'setting :brightness nil))))
      (multiple-value-bind (level why)
          (if (and (integerp saved) (<= 1 saved 100))
              (set-brightness saved :save nil)
              (brightness))
        (when (fboundp 'session-log)
          (if level
              (funcall 'session-log "backlight: ~d%~:[~; (restored)~]" level (integerp saved))
              (funcall 'session-log "backlight: unavailable: ~a" why)))
        level))))
