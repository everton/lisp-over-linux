;;;; paredit-test.lisp — host test for lol.paredit (src/editor/paredit.lisp).
;;;;
;;;;     sbcl --script tests/host/paredit-test.lisp        ; exits 0 if all pass
;;;;
;;;; Each case is written as text with a | where the caret is, before and after, the
;;;; way paredit's own documentation shows its commands. The expected answers are
;;;; Emacs paredit's, except where doc/paredit.org says we differ.

(load (merge-pathnames "../../src/editor/paredit.lisp" (or *load-truename* *default-pathname-defaults*)))

(defpackage :lol.paredit-test (:use :cl))
(in-package :lol.paredit-test)

(defvar *fails* 0)
(defvar *count* 0)
(defvar *caret* #\| "Marks the caret in a case; ^ where the text itself holds a |.")

(defun parse (s)
  "\"(a |b)\" -> (values \"(a b)\" 3); the caret is *CARET*."
  (let ((p (position *caret* s)))
    (values (remove *caret* s) p)))

(defun show (text p) (concatenate 'string (subseq text 0 p) (string *caret*) (subseq text p)))

(defun outcome (fn before &rest args)
  "What FN does to BEFORE, as a string: the new text with its caret, \"move\" too,
   (:kill \"killed\" \"rest|\"), (:refuse) or NIL."
  (multiple-value-bind (text p) (parse before)
    (multiple-value-bind (kind a b) (apply fn text p args)
      (ecase kind
        ((nil) nil)
        (:edit (show a b))
        (:move (show text a))
        (:kill (list :kill (subseq text a b) (show (concatenate 'string (subseq text 0 a) (subseq text b)) a)))
        (:refuse '(:refuse))))))

(defmacro check (name fn before expected &rest args)
  `(let ((got (outcome ,fn ,before ,@args)))
     (incf *count*)
     (unless (equal got ,expected)
       (incf *fails*)
       (format t "FAIL ~a: ~s~%   expected ~s~%   got      ~s~%" ,name ,before ,expected got))))

(use-package :lol.paredit)
(shadowing-import 'lol.paredit:reindent)

;;; ( and )
(check "open: a pair" #'open-round "(a |)" "(a (|))")
(check "open: spaced after an atom" #'open-round "(foo|)" "(foo (|))")
(check "open: spaced before an atom" #'open-round "(|foo)" "((|) foo)")
(check "open: after a quote, no space" #'open-round "'|" "'(|)")
(check "open: in a string, literal" #'open-round "\"a|b\"" nil)
(check "open: in a comment, literal" #'open-round "; a|" nil)
(check "open: after #\\, literal" #'open-round "#\\|" nil)
(check "open: a region wraps" #'open-round "a |b c" "a (|b) c" '(2 . 3))
(check "close: out of the list" #'close-round "(a |b) c" "(a b)| c")
(check "close: whitespace before ) goes" #'close-round "(a b |   )" "(a b)|")
(check "close: from inside a nested list" #'close-round "(a (b |c) d)" "(a (b c)| d)")
(check "close: at the top level, refused" #'close-round "a |b" '(:refuse))
(check "close: in a string, literal" #'close-round "(\"a|\")" nil)
(check "close: a comment's newline stays" #'close-round (format nil "(a ; c~%  |)") (format nil "(a ; c~%  )|"))
;;; "
(check "quote: a pair" #'doublequote "(a |)" "(a \"|\")")
(check "quote: in a string, escaped" #'doublequote "\"a|b\"" "\"a\\\"|b\"")
(check "quote: before the closing quote, past it" #'doublequote "\"ab|\"" "\"ab\"|")
(check "quote: a region, escaped inside" #'doublequote "x |say \"hi\" y" "x \"|say \\\"hi\\\"\" y" '(2 . 10))
;;; Backspace
(check "DEL: into a list from after its )" #'backward-delete "(a b)|" "(a b|)")
(check "DEL: out of a list over its (" #'backward-delete "((|a) b)" "(|(a) b)")
(check "DEL: an empty pair goes" #'backward-delete "(a (|))" "(a |)")
(check "DEL: an ordinary character" #'backward-delete "(ab|)" nil)
(check "DEL: into a string" #'backward-delete "\"ab\"|" "\"ab|\"")
(check "DEL: an empty string goes" #'backward-delete "(a \"|\")" "(a |)")
(check "DEL: out of a string" #'backward-delete "\"|ab\"" "|\"ab\"")
(check "DEL: a lone quote is a character" #'backward-delete "a \"|b" nil)
(check "C-d: a lone quote is a character" #'forward-delete "a |\"b" nil)
(check "DEL: an escape whole" #'backward-delete "\"a\\\"|b\"" "\"a|b\"")
(check "DEL: in a comment, plain" #'backward-delete "; (|" nil)
(check "DEL: #\\( plain" #'backward-delete "(a #\\(|)" nil)
;;; C-d
(check "C-d: into a list" #'forward-delete "|(a) b" "(|a) b")
(check "C-d: an empty pair goes" #'forward-delete "(a |())" "(a |)")
(check "C-d: inside an empty pair" #'forward-delete "(a (|))" "(a |)")
(check "C-d: a ) that closes a list" #'forward-delete "(a b|)" '(:refuse))
(check "C-d: into a string" #'forward-delete "|\"ab\"" "\"|ab\"")
(check "C-d: an ordinary character" #'forward-delete "(|ab)" nil)
;;; C-k
(check "C-k: to the list's end" #'kill "(a |b c) d" '(:kill "b c" "(a |) d"))
(check "C-k: to the end of the line" #'kill (format nil "(a |b~% c)") (list :kill "b" (format nil "(a |~% c)")))
(check "C-k: a form running on goes whole" #'kill (format nil "(a |(b~% c) d)~%e")
       (list :kill (format nil "(b~% c) d") (format nil "(a |)~%e")))
(check "C-k: in a string" #'kill "(a \"x|yz\" b)" '(:kill "yz" "(a \"x|\" b)"))
(check "C-k: at the end of a line, plain" #'kill (format nil "(a|~%b)") nil)
(check "C-k: before ), nothing" #'kill "(a b|)" '(:refuse))
(check "C-k: a comment goes with the line" #'kill "(a |b ; c" '(:kill "b ; c" "(a |"))
(check "C-k: the end of a comment would swallow a )" #'kill (format nil "(defun f ()  ; c|~%  (bar))") '(:refuse))
(check "C-k: ... a balanced next line may join it" #'kill (format nil "; c|~%(bar)") nil)
(check "C-k: inside a comment, the plain C-k" #'kill "; a|b" nil)
;;; wrap, splice, raise
(check "M-(: wrap the next form" #'wrap-round "(foo |bar baz)" "(foo (|bar) baz)")
(check "M-(: wrap a list" #'wrap-round "(a |(b c))" "(a (|(b c)))")
(check "M-(: wrap a quoted form whole" #'wrap-round "(a |'(b c))" "(a (|'(b c)))")
(check "M-(: from inside an atom" #'wrap-round "(a fo|o b)" "(a (|foo) b)")
(check "M-s: splice" #'splice "(a (b |c) d)" "(a b |c d)")
(check "M-s: at the top level" #'splice "a |b" '(:refuse))
(check "M-r: raise" #'raise "(a (b |c) d)" "(a |c d)")
(check "M-r: raise a list" #'raise "(if x |(foo y) z)" "|(foo y)")
;;; slurp and barf
(check "C-): slurp forward" #'forward-slurp "(a |b) c d" "(a |b c) d")
(check "C-): slurp a list" #'forward-slurp "((a |b) (c d))" "((a |b (c d)))")
(check "C-): nothing to slurp" #'forward-slurp "((a |b))" '(:refuse))
(check "C-): an outer list slurps instead" #'forward-slurp "(a ((b|)) c)" "(a ((b|) c))")
(check "C-(: an outer list slurps instead" #'backward-slurp "(a ((b|)) c)" "((a (b|)) c)")
(check "C-}: barf forward" #'forward-barf "(a |b c)" "(a |b) c")
(check "C-}: barf one element, refused" #'forward-barf "(|a)" '(:refuse))
(check "C-}: barf, caret in the barfed form" #'forward-barf "(a b |c)" "(a b) |c")
(check "C-(: slurp backward" #'backward-slurp "a (|b c)" "(a |b c)")
(check "C-(: the quote travels" #'backward-slurp "a '(|b c)" "'(a |b c)")
(check "C-{: barf backward" #'backward-barf "(a b |c)" "a (b |c)")
(check "C-{: caret before the second" #'backward-barf "(a |b c)" "a (|b c)")
(check "C-{: one element, refused" #'backward-barf "(|a)" '(:refuse))
;;; split and join
(check "M-S: split a list" #'split "(a b| c)" "(a b)| (c)")
(check "M-S: split a string" #'split "\"ab|cd\"" "\"ab\"| \"cd\"")
(check "M-J: join lists" #'join "(a b)| (c d)" "(a b| c d)")
(check "M-J: join strings" #'join "\"ab\" |\"cd\"" "\"ab|cd\"")
(check "M-J: nothing to join" #'join "a |b" '(:refuse))
;;; motion
(check "C-M-f: over a list" #'forward "|(a b) c" "(a b)| c")
(check "C-M-f: over an atom" #'forward "(|foo bar)" "(foo| bar)")
(check "C-M-f: out at the end" #'forward "(a b|) c" "(a b)| c")
(check "C-M-f: a string" #'forward "|\"a (b\" c" "\"a (b\"| c")
(check "C-M-b: back over a list" #'backward "x (a b) |c" "x |(a b) c")
(check "C-M-b: with its quote" #'backward "x '(a b)|" "x |'(a b)")
(check "C-M-b: out at the start" #'backward "(|a b)" "|(a b)")
(check "C-M-b: #'f whole" #'backward "(mapcar #'car|)" "(mapcar |#'car)")
(check "C-M-u: up" #'up "(a (b |c))" "(a |(b c))")
(check "C-M-d: down" #'down "|a (b c)" "a (|b c)")
;;; things that only look like parens
(check "a #\\) is not a paren" #'close-round "(a #\\) |b) c" "(a #\\) b)| c")
(check "a \")\" is not a paren" #'close-round "(a \")\" |b) c" "(a \")\" b)| c")
(check "a ; ) is not a paren" #'close-round (format nil "(a ; )~% |b) c") (format nil "(a ; )~% b)| c"))
(let ((*caret* #\^))
  (check "#| ) |# is not a paren" #'close-round "(a #| ) |# ^b) c" "(a #| ) |# b)^ c")
  (check "|a)b| is one symbol" #'close-round "(|a)b| ^c) d" "(|a)b| c)^ d"))
(check "foo\\) is one symbol" #'close-round "(a foo\\) |b) c" "(a foo\\) b)| c")

;;; paredit.el's own examples, from its command table (paredit 2024-11), verbatim
(check "paredit.el (" #'open-round "(a b |c d)" "(a b (|) c d)")
(check "paredit.el ( in a string" #'open-round "(foo \"bar |baz\" quux)" nil)
(check "paredit.el )" #'close-round "(a b |c   )" "(a b c)|")
(check "paredit.el \"" #'doublequote "(frob grovel |full lexical)" "(frob grovel \"|\" full lexical)")
(check "paredit.el \" again" #'doublequote "(frob grovel \"|\" full lexical)" "(frob grovel \"\"| full lexical)")
(check "paredit.el \" in a string" #'doublequote "(foo \"bar |baz\" quux)" "(foo \"bar \\\"|baz\" quux)")
(check "paredit.el \" in a comment" #'doublequote "(frob grovel)   ; full |lexical" nil)
(check "paredit.el DEL into a string" #'backward-delete "(\"zot\"| quux)" "(\"zot|\" quux)")
(check "paredit.el DEL an empty pair" #'backward-delete "(foo (|) bar)" "(foo | bar)")
(check "paredit.el DEL into a list" #'backward-delete "(foo bar)|" "(foo bar|)")
(check "paredit.el C-d into a string" #'forward-delete "(quux |\"zot\")" "(quux \"|zot\")")
(check "paredit.el C-d into a list" #'forward-delete "|(foo bar)" "(|foo bar)")
(check "paredit.el C-k a comment" #'kill "(foo bar)|     ; Useless comment!"
       '(:kill "     ; Useless comment!" "(foo bar)|"))
(check "paredit.el C-k to the )" #'kill "(|foo bar)     ; Useful comment!"
       '(:kill "foo bar" "(|)     ; Useful comment!"))
(check "paredit.el C-k a line" #'kill "|(foo bar)     ; Useless line!"
       '(:kill "(foo bar)     ; Useless line!" "|"))
(check "paredit.el C-k in a string" #'kill (format nil "(foo \"|bar baz\"~%     quux)")
       (list :kill "bar baz" (format nil "(foo \"|\"~%     quux)")))
(check "paredit.el C-M-f" #'forward "(foo |(bar baz) quux)" "(foo (bar baz)| quux)")
(check "paredit.el C-M-f up" #'forward "(foo (bar)|)" "(foo (bar))|")
(check "paredit.el C-M-b" #'backward "(foo (bar baz)| quux)" "(foo |(bar baz) quux)")
(check "paredit.el C-M-b up" #'backward "(|(foo) bar)" "|((foo) bar)")
(check "paredit.el M-(" #'wrap-round "(foo |bar baz)" "(foo (|bar) baz)")
(check "paredit.el M-s" #'splice "(foo (bar| baz) quux)" "(foo bar| baz quux)")
(check "paredit.el M-r" #'raise "(dynamic-wind in (lambda () |body) out)" "(dynamic-wind in |body out)")
(check "paredit.el M-r again" #'raise "(dynamic-wind in |body out)" "|body")
(check "paredit.el C-)" #'forward-slurp "(foo (bar |baz) quux zot)" "(foo (bar |baz quux) zot)")
(check "paredit.el C-) outward" #'forward-slurp "(a b ((c| d)) e f)" "(a b ((c| d) e) f)")
(check "paredit.el C-}" #'forward-barf "(foo (bar |baz quux) zot)" "(foo (bar |baz) quux zot)")
(check "paredit.el C-(" #'backward-slurp "(foo bar (baz| quux) zot)" "(foo (bar baz| quux) zot)")
(check "paredit.el C-( outward" #'backward-slurp "(a b ((c| d)) e f)" "(a (b (c| d)) e f)")
(check "paredit.el C-{" #'backward-barf "(foo (bar baz |quux) zot)" "(foo bar (baz |quux) zot)")
(check "paredit.el M-S" #'split "(hello| world)" "(hello)| (world)")
(check "paredit.el M-S a string" #'split "\"Hello, |world!\"" "\"Hello, \"| \"world!\"")
(check "paredit.el M-J" #'join "(hello)| (world)" "(hello| world)")
(check "paredit.el M-J strings" #'join "\"Hello, \"| \"world!\"" "\"Hello, |world!\"")

;;; M-d / M-DEL — paredit.el's own examples, step by step
(check "paredit.el M-d 1" #'forward-kill-word "|(foo bar)    ; baz" '(:kill "foo" "(| bar)    ; baz"))
(check "paredit.el M-d 2" #'forward-kill-word "(| bar)    ; baz" '(:kill " bar" "(|)    ; baz"))
(check "paredit.el M-d 3" #'forward-kill-word "(|)    ; baz" '(:kill " baz" "()    ;|"))
(check "paredit.el M-d 4" #'forward-kill-word (format nil ";;;| Frobnicate~%(defun frobnicate ...)")
       (list :kill " Frobnicate" (format nil ";;;|~%(defun frobnicate ...)")))
(check "paredit.el M-d 5" #'forward-kill-word (format nil ";;;|~%(defun frobnicate ...)")
       (list :kill "defun" (format nil ";;;~%(| frobnicate ...)")))
(check "paredit.el M-DEL 1" #'backward-kill-word (format nil "(foo bar)    ; baz~%(quux)|")
       (list :kill "quux" (format nil "(foo bar)    ; baz~%(|)")))
(check "paredit.el M-DEL 2" #'backward-kill-word (format nil "(foo bar)    ; baz~%(|)")
       (list :kill "baz" (format nil "(foo bar)    ; |~%()")))
(check "paredit.el M-DEL 3" #'backward-kill-word (format nil "(foo bar)    ; |~%()")
       (list :kill "bar" (format nil "(foo |)    ; ~%()")))
(check "paredit.el M-DEL 4" #'backward-kill-word (format nil "(foo |)    ; ~%()")
       (list :kill "foo " (format nil "(|)    ; ~%()")))
(check "M-d into a string" #'forward-kill-word "(f |\"ab cd\")" '(:kill "ab" "(f \"| cd\")"))
(check "M-d a whole token" #'forward-kill-word "(|foo-bar x)" '(:kill "foo-bar" "(| x)"))
(check "M-d at the end, nothing" #'forward-kill-word "(a)|" '(:refuse))
(check "M-DEL out of a string" #'backward-kill-word "(f \"ab\"|)" '(:kill "ab" "(f \"|\")"))

;;; indentation — the expected answers are Emacs 30.2's, lisp-mode with
;;; common-lisp-indent-function (cl-indent.el), indent-region over the whole text
(defun indented (s)
  (multiple-value-bind (text p) (reindent s 0 0 (length s)) (declare (ignore p)) text))
(defmacro check-indent (before after)
  `(let ((got (indented ,before)))
     (incf *count*)
     (unless (string= got ,after)
       (incf *fails*)
       (format t "FAIL indent ~s~%   expected ~s~%   got      ~s~%" ,before ,after got))))
(macrolet ((cases (&rest pairs)
             `(progn ,@(loop for (a b) on pairs by #'cddr
                             collect `(check-indent (format nil ,a) (format nil ,b))))))
  (cases
   "(foo a~%b~%c)"                   "(foo a~%     b~%     c)"
   "(foo~%a b)"                      "(foo~% a b)"
   "(defun f (x)~%body~%more)"       "(defun f (x)~%  body~%  more)"
   "(defun f~%(x)~%body)"            "(defun f~%    (x)~%  body)"
   "(let ((a 1)~%(b 2))~%body)"      "(let ((a 1)~%      (b 2))~%  body)"
   "(if a~%b~%c)"                    "(if a~%    b~%    c)"
   "(cond (a b)~%(c d))"             "(cond (a b)~%      (c d))"
   "(when x~%y)"                     "(when x~%  y)"
   "'(a b~%c)"                       "'(a b~%  c)"
   "(flet ((f (x)~%body))~%main)"    "(flet ((f (x)~%         body))~%  main)"
   "(case x~%(:a 1~%2)~%(t 3))"      "(case x~%  (:a 1~%      2)~%  (t 3))"
   "(multiple-value-bind (a b)~%(foo)~%body)" "(multiple-value-bind (a b)~%    (foo)~%  body)"
   "(defvar *x*~%1~%\"doc\")"        "(defvar *x*~%  1~%  \"doc\")"
   "(defmethod m :around ((x t))~%body)" "(defmethod m :around ((x t))~%  body)"
   "(loop for i below 3~%do (print i))" "(loop for i below 3~%      do (print i))"
   "(with-open-file (s p)~%body)"    "(with-open-file (s p)~%  body)"
   "(lambda (x)~%body)"              "(lambda (x)~%  body)"
   "((lambda (x) x)~%1)"             "((lambda (x) x)~% 1)"
   "(progn~%a~%b)"                   "(progn~%  a~%  b)"
   "(handler-case (foo)~%(error (c) c))" "(handler-case (foo)~%  (error (c) c))"
   "(defclass c ()~%((a :initarg :a)))" "(defclass c ()~%  ((a :initarg :a)))"
   "(destructuring-bind (a b)~%list~%body)" "(destructuring-bind (a b)~%    list~%  body)"
   "(labels ((f (x)~%(g x)))~%(f 1))" "(labels ((f (x)~%           (g x)))~%  (f 1))"
   "(dolist (x l)~%body)"            "(dolist (x l)~%  body)"
   "(funcall~%f~%x)"                 "(funcall~% f~% x)"))

;;; slurp and barf re-indent what they moved
(check "C-) re-indents the slurped form" #'forward-slurp (format nil "(when x|)~%(foo~%bar)")
       (format nil "(when x|~%  (foo~%   bar))"))
(check "C-} re-indents the barfed form" #'forward-barf (format nil "(when |x~%  (foo~%   bar))")
       (format nil "(when |x)~%(foo~% bar)"))
(check "C-( re-indents the list" #'backward-slurp (format nil "foo~%(|a~%b)")
       (format nil "(foo~% |a~% b)"))
(check "C-{ re-indents what went out" #'backward-barf (format nil "(when x~%  |y)")
       (format nil "when (x~%      |y)"))
(check "the caret rides its line's new indentation" #'forward-slurp (format nil "(f a|)~%(g~%b)")
       (format nil "(f a|~%   (g~%    b))"))

;;; regions
(let ((cases '(("(a b) c" 0 5 t) ("(a b) c" 0 3 nil) ("(a \"x) y\" b)" 3 10 t)
               ("(a \"x) y\" b)" 4 6 t) ("(a \"x) y\" b)" 2 6 nil) ("a ) b" 0 4 nil))))
  (loop for (text s e want) in cases
        do (incf *count*)
           (unless (eq want (region-balanced-p text s e))
             (incf *fails*)
             (format t "FAIL region-balanced-p ~s [~d,~d) expected ~s~%" text s e want))))

(format t "~d paredit checks, ~d failed~%" *count* *fails*)
(sb-ext:exit :code (if (zerop *fails*) 0 1))
