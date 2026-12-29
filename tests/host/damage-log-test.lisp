;;;; damage-log-test.lisp — host test for src/video/damage-log.lisp.
;;;;
;;;;     sbcl --script tests/host/damage-log-test.lisp
;;;;
;;;; A scripted "screen": a canvas changed in rects at known times, each change logged
;;;; the way the recorder logs a repair, and the pointer moved. Replaying the log must
;;;; give, at every frame time, exactly the screen as it was then — pixel for pixel —
;;;; with the pointer drawn on the frame and never into the log's own screen. Also: a
;;;; torn last record (a crash mid-write) ends the replay cleanly, and a file that is not
;;;; a log is refused. Then what version 2 of the format fixed: a time past 2^32 µs
;;;; (71.6 minutes, where version 1's u32 wrapped) replays at its own time; a damaged
;;;; rect and one off the screen are skipped and counted, the good one beside them
;;;; painted; and a version 1 log still reads.
;;;; All original code, under this project's MIT licence.

(let ((here (make-pathname :directory (pathname-directory *load-truename*))))
  (dolist (f '("../../src/graphics/ttf.lisp" "../../src/graphics/canvas.lisp" "../../src/formats/deflate.lisp" "../../src/formats/inflate.lisp" "../../src/video/damage-log.lisp"))
    (load (merge-pathnames f here))))

(defvar *fails* 0)
(defun check (name ok)
  (format t "~&  ~60a ~:[FAIL~;PASS~]~%" name ok)
  (unless ok (incf *fails*)))

(defparameter *w* 64) (defparameter *h* 48)
(defparameter *file* (format nil "/tmp/lol-dmg-test-~d.dmg" (sb-unix:unix-getpid)))

;;; the script: at each time (µs), fill a rect with a colour; snapshots kept per time
(defparameter *changes*
  '((0       0  0 64 48 #x101010)       ; the first record is the whole screen
    (100000  4  4 10 10 #xff0000)
    (250000 20  8 30  5 #x00ff00)
    (400000  0 40 64  8 #x0000ff)
    (900000 10 10 20 20 #x808080)))
(defparameter *pointer* '((150000 5 5 nil) (600000 30 30 nil) (800000 0 0 t)))

(defun paint (canvas x y w h colour)
  (lol.canvas:fill-rect canvas x y w h colour))

(defun screen-at (us)
  "The scripted screen as it is at time US (the oracle)."
  (let ((c (lol.canvas:make-canvas *w* *h*)))
    (loop for (tm x y w h col) in *changes* when (<= tm us) do (paint c x y w h col))
    c))

(defun dot (canvas x y) (lol.canvas:fill-rect canvas x y 2 2 #xffffff))

(format t "~&== write a log ==~%")
(let ((live (lol.canvas:make-canvas *w* *h*))
      (events (sort (append (mapcar (lambda (c) (cons (first c) (cons :rect (rest c)))) *changes*)
                            (mapcar (lambda (p) (cons (first p) (cons :pointer (rest p)))) *pointer*))
                    #'< :key #'car)))
  (with-open-file (s *file* :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
    (dmg-write-header s *w* *h*)
    (dolist (e events)
      (destructuring-bind (us kind . args) e
        (ecase kind
          (:rect (destructuring-bind (x y w h col) args
                   (paint live x y w h col)
                   ;; what the recorder does with a repair's rect: cut it from the canvas
                   (destructuring-bind (cx cy cw ch) (clip-rect live x y w h)
                     (dmg-write-rects s us (list (list cx cy cw ch (canvas-rect-pixels live cx cy cw ch)))))))
          (:pointer (destructuring-bind (x y hidden) args (dmg-write-pointer s us x y hidden))))))))
(check "the log was written" (probe-file *file*))

(format t "~&== replay it at 10 fps ==~%")
(let ((frames '()))
  (with-open-file (s *file* :element-type '(unsigned-byte 8))
    (dmg-replay s 10 12 (lambda (c) (push (copy-seq (lol.canvas:canvas-pixels c)) frames))
                :draw-pointer #'dot))
  (setf frames (nreverse frames))
  (check "12 frames" (= 12 (length frames)))
  (loop for k from 0 below 12
        for us = (* k 100000)
        for want = (let ((c (screen-at us)))
                     (let ((p (loop with cur = nil for (tm x y hidden) in *pointer*
                                    when (<= tm us) do (setf cur (unless hidden (list x y))) finally (return cur))))
                       (when p (dot c (first p) (second p))))
                     (lol.canvas:canvas-pixels c))
        do (check (format nil "frame ~2d (t = ~,1f s) is the screen then, pointer and all" k (/ us 1e6))
                  (equalp want (nth k frames)))))

(format t "~&== a torn tail, and a file that is no log ==~%")
(let ((size (with-open-file (s *file*) (file-length s))))
  (with-open-file (in *file* :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (- size 7) :element-type '(unsigned-byte 8))))
      (read-sequence bytes in)
      (with-open-file (out *file* :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
        (write-sequence bytes out)))))
(check "a log cut short replays without an error"
       (handler-case (with-open-file (s *file* :element-type '(unsigned-byte 8))
                       (dmg-replay s 10 12 (lambda (c) c)) t)
         (error (e) (format t "~&  (the error: ~a)~%" e) nil)))
(with-open-file (s *file* :direction :output :if-exists :supersede) (write-line "hello" s))
(check "a file that is not a log is refused"
       (handler-case (with-open-file (s *file* :element-type '(unsigned-byte 8)) (dmg-open s) nil)
         (error () t)))

(defun solid-rect (x y w h colour)
  "A (x y w h pixels) for DMG-WRITE-RECTS: W x H of COLOUR."
  (list x y w h (make-array (* w h) :element-type '(unsigned-byte 32) :initial-element colour)))

(defun pixel (canvas x y) (aref (lol.canvas:canvas-pixels canvas) (+ x (* y (lol.canvas:canvas-w canvas)))))

(format t "~&== a segment longer than 71.6 minutes ==~%")
(defparameter *late* (+ (expt 2 32) 500000))   ; 4295.467 s: past what a u32 of µs holds
(with-open-file (s *file* :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
  (dmg-write-header s *w* *h*)
  (dmg-write-rects s 0 (list (solid-rect 0 0 *w* *h* #x101010)))
  (dmg-write-rects s *late* (list (solid-rect 0 0 8 8 #xff0000))))
(let ((seen '()))
  (with-open-file (s *file* :element-type '(unsigned-byte 8))
    (dmg-replay s 1 4297 (lambda (c) (push (pixel c 1 1) seen))))
  (setf seen (coerce (nreverse seen) 'vector))
  (check "the late rect is not there at 1 s (a u32 would wrap it to 0.5 s)" (= #x101010 (aref seen 1)))
  (check "nor at 4295 s, just before its time" (= #x101010 (aref seen 4295)))
  (check "it is there at 4296 s, its own time" (= #xff0000 (aref seen 4296))))

(format t "~&== damaged rects are skipped, not fatal ==~%")
(with-open-file (s *file* :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
  (dmg-write-header s *w* *h*)
  ;; written by hand: one rect whose bytes are no zlib stream, one off the screen's
  ;; edge, one good — in one record, the way a repair logs several rects
  (dmg-u8 s 1) (dmg-u64 s 0) (dmg-u16 s 3)
  (let ((junk (make-array 40 :element-type '(unsigned-byte 8) :initial-element 7)))
    (dmg-u16 s 0) (dmg-u16 s 0) (dmg-u16 s 4) (dmg-u16 s 4) (dmg-u32 s (length junk)) (write-sequence junk s))
  (flet ((good (x y w h colour)
           (let ((z (lol.deflate:zlib-compress (pixels-octets (fifth (solid-rect x y w h colour))))))
             (dmg-u16 s x) (dmg-u16 s y) (dmg-u16 s w) (dmg-u16 s h) (dmg-u32 s (length z)) (write-sequence z s))))
    (good 60 0 10 4 #x00ff00)          ; runs past the right edge (64)
    (good 10 10 4 4 #x0000ff)))
(let ((last nil) (skipped nil))
  (check "the replay does not signal"
         (handler-case (with-open-file (s *file* :element-type '(unsigned-byte 8))
                         (setf skipped (nth-value 2 (dmg-replay s 10 1 (lambda (c) (setf last (copy-seq (lol.canvas:canvas-pixels c))))))) t)
           (error (e) (format t "~&  (the error: ~a)~%" e) nil)))
  (check "two rects counted as skipped" (eql 2 skipped))
  (check "the good rect beside them is painted" (and last (= #x0000ff (aref last (+ 11 (* 11 *w*)))))))

(format t "~&== a version 1 log still reads ==~%")
(with-open-file (s *file* :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
  (loop for c across (format nil "LOLDMG1~%~s~%" (list :w *w* :h *h*)) do (write-byte (char-code c) s))
  (let ((z (lol.deflate:zlib-compress (pixels-octets (fifth (solid-rect 0 0 *w* *h* #x123456))))))
    (dmg-u8 s 1) (dmg-u32 s 0) (dmg-u16 s 1)             ; version 1: the time is a u32
    (dmg-u16 s 0) (dmg-u16 s 0) (dmg-u16 s *w*) (dmg-u16 s *h*) (dmg-u32 s (length z)) (write-sequence z s))
  (dmg-u8 s 2) (dmg-u32 s 0) (dmg-u16 s 3) (dmg-u16 s 4) (dmg-u8 s 0))
(let ((px nil))
  (with-open-file (s *file* :element-type '(unsigned-byte 8))
    (check "its header gives version 1" (= 1 (nth-value 2 (dmg-open s)))))
  (with-open-file (s *file* :element-type '(unsigned-byte 8))
    (dmg-replay s 10 1 (lambda (c) (setf px (pixel c 20 20))) :draw-pointer #'dot))
  (check "its rect replays" (eql #x123456 px)))
(delete-file *file*)

(format t "~&~:[ALL PASS~;~:*~d FAILED~]~%" (and (plusp *fails*) *fails*))
(sb-ext:exit :code (if (zerop *fails*) 0 1))
