;;;; damage-log.lisp — the screen as a log of what changed: written while recording,
;;;; replayed into frames afterwards.
;;;;
;;;; file:../../doc/screencast.org::#damage-log, the recorder's second mode. A live recording encodes as it
;;;; goes (about one thread at 1920x1200); a LOGGED one writes down only the rects each
;;;; repair redrew, plus where the pointer was, and encodes after the stop. Typing
;;;; repaints a line; an idle screen repaints nothing; so the log is small and costs
;;;; almost nothing while you talk. This file is only the FORMAT — writing records and
;;;; reading them back into a canvas — so a host test can prove the round trip pixel
;;;; for pixel (tests/host/damage-log-test.lisp); recorder.lisp does the threads and ffmpeg.
;;;;
;;;; A .dmg file, all numbers little-endian:
;;;;
;;;;   "LOLDMG2\n"                     magic, and the format's version
;;;;   (:w 1920 :h 1200)\n             a READable plist: the screen's size
;;;;   records, each starting with a kind byte and the time in µs since the log began:
;;;;     1  u64 t  u16 n  n x (u16 x y w h  u32 len  len bytes)    rects: zlib-compressed
;;;;                                                               pixels, row by row,
;;;;                                                               each pixel 4 bytes
;;;;                                                               (B G R x, the canvas's)
;;;;     2  u64 t  u16 x  u16 y  u8 hidden                       the pointer
;;;;
;;;; Version 1 ("LOLDMG1") stamped the time as a u32, which holds only 71.6 minutes
;;;; of microseconds: a longer segment's times wrapped back to zero without a word,
;;;; and its replay jumped back to the start. Version 2 writes a u64; the reader
;;;; still takes a version 1 log (DMG-OPEN says which, DMG-NEXT reads the width).
;;;;
;;;; A replay never stops for one bad rect: a rect whose bytes do not inflate to
;;;; exactly its w x h pixels, or that does not fit the screen, is skipped and
;;;; counted (DMG-APPLY, DMG-REPLAY's third value), so a damaged log loses a patch of
;;;; picture rather than the whole encoding.
;;;;
;;;; All original code, under this project's MIT licence.

(in-package :cl-user)

(defparameter +dmg-magic+ "LOLDMG2")
(defparameter +dmg-magics+ '(("LOLDMG1" . 1) ("LOLDMG2" . 2))
  "Every magic the reader knows -> its version. Version 1 stamps times as a u32.")

(defun dmg-u8 (s v) (write-byte (ldb (byte 8 0) v) s))
(defun dmg-u16 (s v) (dmg-u8 s v) (dmg-u8 s (ash v -8)))
(defun dmg-u32 (s v) (dmg-u16 s (ldb (byte 16 0) v)) (dmg-u16 s (ash v -16)))
(defun dmg-u64 (s v) (dmg-u32 s (ldb (byte 32 0) v)) (dmg-u32 s (ash v -32)))

(defun dmg-write-header (s w h)
  "Begin a log on S, an (unsigned-byte 8) output stream, for a W x H screen."
  (loop for c across (format nil "~a~%~s~%" +dmg-magic+ (list :w w :h h))
        do (write-byte (char-code c) s)))

(defun pixels-octets (pixels)
  "A (unsigned-byte 32) pixel vector's bytes, as the machine stores them."
  (let* ((n (* 4 (length pixels)))
         (o (make-array n :element-type '(unsigned-byte 8))))
    (sb-sys:with-pinned-objects (pixels o)
      (sb-kernel:system-area-ub8-copy (sb-sys:vector-sap pixels) 0 (sb-sys:vector-sap o) 0 n))
    o))

(defun canvas-rect-pixels (canvas x y w h)
  "The pixels of the rect X,Y,W,H of CANVAS, row by row, as a fresh vector."
  (let* ((cw (lol.canvas:canvas-w canvas))
         (src (lol.canvas:canvas-pixels canvas))
         (out (make-array (* w h) :element-type '(unsigned-byte 32))))
    (dotimes (row h out)
      (replace out src :start1 (* row w) :end1 (* (1+ row) w) :start2 (+ x (* (+ y row) cw))))))

(defun clip-rect (canvas x y w h)
  "X Y W H cut to CANVAS, or NIL when nothing of it is on it."
  (let* ((x0 (max 0 x)) (y0 (max 0 y))
         (x1 (min (lol.canvas:canvas-w canvas) (+ x w))) (y1 (min (lol.canvas:canvas-h canvas) (+ y h))))
    (and (> x1 x0) (> y1 y0) (list x0 y0 (- x1 x0) (- y1 y0)))))

(defun dmg-write-rects (s us rects)
  "A rects record: RECTS is a list of (x y w h pixels), PIXELS a vector from
   CANVAS-RECT-PIXELS. Compresses here — call it on a thread, not the screen's."
  (dmg-u8 s 1) (dmg-u64 s us) (dmg-u16 s (length rects))
  (dolist (r rects)
    (destructuring-bind (x y w h pixels) r
      (let ((z (lol.deflate:zlib-compress (pixels-octets pixels))))
        (dmg-u16 s x) (dmg-u16 s y) (dmg-u16 s w) (dmg-u16 s h)
        (dmg-u32 s (length z))
        (write-sequence z s)))))

(defun dmg-write-pointer (s us x y hidden)
  (dmg-u8 s 2) (dmg-u64 s us)
  (dmg-u16 s (max 0 x)) (dmg-u16 s (max 0 y)) (dmg-u8 s (if hidden 1 0)))

;;; ---- reading back ---------------------------------------------------------------

(defun dmg-r8 (s) (read-byte s nil nil))
(defun dmg-r16 (s) (let ((a (dmg-r8 s)) (b (dmg-r8 s))) (and b (logior a (ash b 8)))))
(defun dmg-r32 (s) (let ((a (dmg-r16 s)) (b (dmg-r16 s))) (and b (logior a (ash b 16)))))
(defun dmg-r64 (s) (let ((a (dmg-r32 s)) (b (dmg-r32 s))) (and b (logior a (ash b 32)))))

(defun dmg-read-line (s)
  (map 'string #'code-char (loop for b = (read-byte s) until (= b 10) collect b)))

(defun dmg-open (s)
  "Read a log's header from S. -> (values W H VERSION), or an error for a file that
   is not one. VERSION goes to DMG-NEXT: it says how wide the times are."
  (let ((version (cdr (assoc (dmg-read-line s) +dmg-magics+ :test #'string=))))
    (unless version (error "not a damage log (no ~a)" +dmg-magic+))
    (let ((plist (let ((*read-eval* nil)) (read-from-string (dmg-read-line s)))))
      (values (getf plist :w) (getf plist :h) version))))

(defun dmg-next (s &optional (version 2))
  "The next record: (:rects us ((x y w h octets)...)), (:pointer us x y hidden), or NIL
   at the end (a torn last record — the recording cut by a crash — is the end too).
   VERSION is DMG-OPEN's third value: a version 1 log's times are u32s."
  (let ((kind (dmg-r8 s))
        (read-time (if (= version 1) #'dmg-r32 #'dmg-r64)))
    (handler-case
        (case kind
          ((nil) nil)
          (1 (let ((us (funcall read-time s)) (n (dmg-r16 s)))
               (list :rects us
                     (loop repeat n
                           collect (let* ((x (dmg-r16 s)) (y (dmg-r16 s)) (w (dmg-r16 s)) (h (dmg-r16 s))
                                          (len (dmg-r32 s))
                                          (z (make-array len :element-type '(unsigned-byte 8))))
                                     (unless (= len (read-sequence z s)) (error "torn"))
                                     (list x y w h z))))))
          (2 (list :pointer (funcall read-time s) (dmg-r16 s) (dmg-r16 s) (= 1 (dmg-r8 s))))
          (t (error "unknown record kind ~a" kind)))
      (error () nil))))

(defun dmg-apply (canvas record)
  "Paint a :RECTS record's pixels into CANVAS. -> how many of its rects were skipped:
   one that does not fit CANVAS, or whose bytes do not inflate (a damaged log), or
   inflate to anything but its w x h pixels. Never signals for a bad rect."
  (loop for r in (third record)
        count (destructuring-bind (x y w h z) r
                (let ((o (and (<= (+ x w) (lol.canvas:canvas-w canvas))
                              (<= (+ y h) (lol.canvas:canvas-h canvas))
                              (handler-case (lol.inflate:zlib-decompress z :size-hint (* 4 w h)
                                                                    :max-output (* 4 w h))
                                (error () nil)))))
                  (cond ((and o (= (length o) (* 4 w h))) (dmg-paint canvas x y w h o) nil)
                        (t t))))))

(defun dmg-paint (canvas x y w h o)
  "Copy O, W x H pixels of 4 bytes each (B G R x), into CANVAS at X,Y."
  (let ((dst (lol.canvas:canvas-pixels canvas))
        (cw (lol.canvas:canvas-w canvas)))
    (dotimes (row h)
      (let ((base (+ x (* (+ y row) cw))) (ob (* 4 row w)))
        (dotimes (col w)
          (let ((i (+ ob (* 4 col))))
            (setf (aref dst (+ base col))
                  (logior (aref o i) (ash (aref o (+ i 1)) 8)
                          (ash (aref o (+ i 2)) 16) (ash (aref o (+ i 3)) 24)))))))))

(defun dmg-replay (s fps frames fn &key (draw-pointer (lambda (canvas x y) (declare (ignore canvas x y)))))
  "Turn the log on S into FRAMES frames at FPS: call FN with a canvas holding frame k,
   for k from 0. A frame at time k/FPS shows every record up to that time. The pointer,
   when shown, is drawn by DRAW-POINTER (canvas x y) on a COPY — the log's canvas stays
   the screen without it. -> (values W H SKIPPED), SKIPPED the bad rects DMG-APPLY left
   out."
  (multiple-value-bind (w h version) (dmg-open s)
    (let ((screen (lol.canvas:make-canvas w h))
          (frame (lol.canvas:make-canvas w h))
          (pointer nil)
          (skipped 0)
          (next (dmg-next s version)))
      (dotimes (k frames)
        (let ((due (round (* k 1000000) fps)))
          (loop while (and next (<= (second next) due))
                do (ecase (first next)
                     (:rects (incf skipped (dmg-apply screen next)))
                     (:pointer (setf pointer (unless (fifth next) (list (third next) (fourth next))))))
                   (setf next (dmg-next s version))))
        (replace (lol.canvas:canvas-pixels frame) (lol.canvas:canvas-pixels screen))
        (when pointer (funcall draw-pointer frame (first pointer) (second pointer)))
        (funcall fn frame))
      (values w h skipped))))
