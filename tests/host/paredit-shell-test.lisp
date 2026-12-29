;;;; paredit-shell-test.lisp — host test: paredit in the real shell's editor.
;;;;
;;;;     sbcl --script tests/host/paredit-shell-test.lisp     ; exits 0 if every check passes
;;;;
;;;; tests/host/paredit-test.lisp proves the commands on strings; this drives them through
;;;; the keys a person presses (render-frame's REPLAY-KEYS, the world's event
;;;; routing) in a Workspace: ( and ) and " and Backspace, C-k into the clipboard,
;;;; slurp / barf on C-arrows, M-( M-s M-r, C-q, a region that would unbalance, undo
;;;; taking a paredit edit back whole, a conversation-free :plain text left alone,
;;;; and C-c ( turning it all off and on. doc/paredit.org.
;;;;
;;;; Loads tools/render-frame.lisp as a library for the real stack and its key parser.

(defvar cl-user::*render-frame-library* t)
(load (merge-pathnames "../../tools/render-frame.lisp" (make-pathname :directory (pathname-directory *load-truename*))))

(in-package :cl-user)

(defvar *fails* 0)
(defvar *checks* 0)
(defun check (name got want)
  (incf *checks*)
  (let ((ok (equal got want)))
    (format t "~&  ~60a ~:[FAIL~;PASS~]~%" name ok)
    (unless ok (incf *fails*) (format t "      want ~s~%      got  ~s~%" want got))))

;; never touch the real ~/.lol/settings: render-frame does not load settings.lisp,
;; and this makes sure a later one cannot be reached either
(when (fboundp 'save-setting) (setf (symbol-function 'save-setting) (lambda (k v) (declare (ignore k v)) t)))
(setf *paredit* t)

(set-browser-font (open-browser-font (list "/usr/share/fonts/truetype/dejavu/DejaVuSansMono.ttf")
                                     (merge-pathnames "initramfs/cozette.lolf" *root-dir*)))
(defparameter *canvas* (lol.canvas:make-canvas 1280 720))
(open-environment (parse-subject "workspace"))
(setf *world* (make-desk 1280 720))
(defparameter *tv* (pane-tv (current-pane)))

(defun caret-text ()
  "The buffer with a | at the caret."
  (multiple-value-bind (text p) (tv-text-and-point *tv*)
    (concatenate 'string (subseq text 0 p) "|" (subseq text p))))

(defun run (before keys)
  "Put BEFORE (a | marks the caret) in the Workspace, replay KEYS, and return the
   buffer with its caret."
  (let* ((p (position #\| before)) (text (remove #\| before)))
    (lol.textview:tv-set-text *tv* text)
    (multiple-value-bind (l c) (index-pos (lol.textview:tv-lines *tv*) p)
      (lol.textview:tv-move-point *tv* l c))
    (setf *browser-status* nil *last-edit* nil)
    (replay-keys keys *canvas* 1280 720)
    (caret-text)))

(format t "~&typing~%")
(check "( makes a pair" (run "|" "( d e f u n") "(defun|)")
(check ") leaves the list" (run "(a (b|) c)" ")") "(a (b)| c)")
(check "\" makes a pair" (run "(f |)" "\" h i") "(f \"hi|\")")
(check "Backspace steps into a list" (run "(a b)|" "bs") "(a b|)")
(check "Backspace deletes an empty pair" (run "(a (|))" "bs") "(a |)")
(check "C-d steps into a list" (run "|(a)" "C-d") "(|a)")
(check "a ( in a comment is a (" (run "; |" "(") "; (|")
(check "a ( in a string is a (" (run "\"|\"" "(") "\"(|\"")
(check "C-q ) types a lone )" (run "a|" "C-q )") "a)|")

(format t "~&killing~%")
(check "C-k stops at the list's )" (run "(a |b c) d" "C-k") "(a |) d")
(check "... and the kill is in the clipboard" (lol.clipboard:clip-current) "b c")
(check "C-y gives it back" (run "(a |) d" "C-y") "(a b c|) d")
(check "C-k at the end of a comment keeps the next line's )" (run (format nil "(f ; c|~%  x)") "C-k") (format nil "(f ; c|~%  x)"))
(check "C-k with a selection showing still stops at the )" (progn (run "(a |b c) d" "C-space right") (replay-keys "C-k" *canvas* 1280 720) (caret-text)) "(a b|) d")

(check "M-d kills the word, not the paren" (run "|(foo bar)" "M-d") "(| bar)")
(check "M-d M-d: the second kill appends" (progn (run "|(foo bar)" "M-d M-d") (lol.clipboard:clip-current)) "foo bar")
(check "M-DEL kills back, not the paren" (run "(quux)|" "M-bs") "(|)")

(format t "~&structure~%")
(check "C-right slurps" (run "(a |b) c" "C-right") "(a |b c)")
(check "C-left barfs" (run "(a |b c)" "C-left") "(a |b) c")
(check "a slurp re-indents what came in" (run (format nil "(when x|)~%(foo~%bar)") "C-right")
       (format nil "(when x|~%  (foo~%   bar))"))
(check "C-M-left slurps backward" (run "a (|b)" "C-M-left") "(a |b)")
(check "C-M-right barfs backward" (run "(a |b)" "C-M-right") "a (|b)")
(check "M-( wraps" (run "(f |x y)" "M-(") "(f (|x) y)")
(check "M-s splices" (run "(a (b |c))" "M-s") "(a b |c)")
(check "M-r raises" (run "(a (b |c))" "M-r") "(a |c)")
(check "C-M-f goes over a form" (run "|(a b) c" "C-M-f") "(a b)| c")
(check "C-M-u goes up" (run "(a (b |c))" "C-M-u") "(a |(b c))")

(format t "~&regions~%")
(flet ((select (from to)
         (multiple-value-bind (l0 c0) (index-pos (lol.textview:tv-lines *tv*) from)
           (multiple-value-bind (l1 c1) (index-pos (lol.textview:tv-lines *tv*) to)
             (lol.textview:tv-select-span *tv* l0 c0 l1 c1)))))
  (lol.textview:tv-set-text *tv* "(a b) c")
  (select 0 3)                                   ; "(a " — half a list
  (setf *browser-status* nil)
  (replay-keys "bs" *canvas* 1280 720)
  (check "an unbalanced region is not deleted" (lol.textview:tv-text *tv*) "(a b) c")
  (check "... and the status line says why" (and *browser-status* (search "not balanced" *browser-status*) t) t)
  (select 0 5)                                   ; "(a b)" — a whole list
  (replay-keys "bs" *canvas* 1280 720)
  (check "a balanced region is" (lol.textview:tv-text *tv*) " c")
  (lol.textview:tv-set-text *tv* "x y")
  (select 2 3)
  (replay-keys "(" *canvas* 1280 720)
  (check "( wraps the region" (caret-text) "x (|y)"))

(format t "~&undo~%")
(check "C-_ takes a slurp back whole" (run "(a |b) c" "C-right C-_") "(a |b) c")

(format t "~&off and on~%")
(run "|" "C-c (")
(check "C-c ( turns it off" *paredit* nil)
(check "off: ( is a (" (run "|" "(") "(|")
(check "off: Backspace deletes a (" (run "((|a)" "bs") "(|a)")
(run "|" "C-c (")
(check "C-c ( turns it on again" *paredit* t)
(check "on again: ( makes a pair" (run "|" "(") "(|)")

(format t "~&~d checks, ~d failed~%" *checks* *fails*)
(sb-ext:exit :code (if (zerop *fails*) 0 1))
