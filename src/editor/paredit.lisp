;;;; paredit.lisp — structural editing of Lisp, the paredit way: lol.paredit.
;;;;
;;;; Paredit (Taylor Campbell's Emacs mode) keeps a Lisp buffer BALANCED while you
;;;; type: ( inserts () with the caret between them, ) steps out of the list instead
;;;; of adding a paren, Backspace on a paren steps over it (or deletes an empty pair),
;;;; C-k kills up to the end of the list rather than through it — and on top of that
;;;; there are verbs that move parens rather than text: slurp, barf, wrap, splice,
;;;; raise, split, join. doc/paredit.org has the key table and what was left out.
;;;;
;;;; This file is the PURE half, like src/editor/clipboard.lisp: no text view, no shell, no
;;;; canvas. Every command takes the buffer as ONE string and the caret as an index
;;;; into it, and answers what to do as values:
;;;;
;;;;   (values :edit NEW-TEXT NEW-POINT)   replace the buffer, caret here
;;;;   (values :move NEW-POINT)            only the caret moves
;;;;   (values :kill START END)            kill [START, END) into the clipboard
;;;;   (values :refuse MESSAGE)            nothing changes; say why in the status line
;;;;   NIL                                 not paredit's business: the plain editor
;;;;                                       does what it always did (a ( in a comment)
;;;;
;;;; The shell (src/browser/shell.lisp, "Paredit") turns the lines vector into the string and
;;;; back, keeps undo, and routes keys. Host tests: tests/host/paredit-test.lisp (the
;;;; commands) and tests/host/paredit-shell-test.lisp (real keys through the shell).
;;;;
;;;; What a slurp or a barf moved is re-indented (REINDENT, "indentation" below) by a
;;;; small indenter with the rules of Emacs's cl-indent.el, checked against Emacs.
;;;;
;;;; THE SCAN. Everything here needs to know, for a character, whether it is code, or
;;;; inside a string, a comment or a character literal — a ( in "a (string" or in #\(
;;;; is not a paren. CLASSIFY reads the whole buffer once, the way an editor's syntax
;;;; table does (never with the Lisp reader, so text that does not READ — a package
;;;; that does not exist, half a form — is no obstacle), and gives every character a
;;;; class. A buffer of 300 KB costs about a millisecond; a definition, nothing.

(defpackage :lol.paredit
  (:use :cl)
  (:export #:classify #:in-string-p #:in-comment-p
           #:open-round #:close-round #:doublequote
           #:backward-delete #:forward-delete #:kill
           #:wrap-round #:splice #:raise #:split #:join
           #:forward-slurp #:forward-barf #:backward-slurp #:backward-barf
           #:forward-kill-word #:backward-kill-word #:reindent #:line-indent
           #:forward #:backward #:up #:down
           #:region-balanced-p))

(in-package :lol.paredit)

;;; ---- classes ---------------------------------------------------------------

(defconstant +code+ 0)            ; code: atoms, whitespace, parens that count
(defconstant +str+ 1)             ; a string's body
(defconstant +str-open+ 2)        ; the " that opens a string
(defconstant +comment+ 3)         ; ; to the end of its line, #| ... | of a block comment
(defconstant +char-lit+ 4)        ; #\x, #\Space, #\( — the whole token; also |sym bol|
(defconstant +escaped+ 5)         ; the character a \ escapes (in a string or a symbol)
(defconstant +escape+ 6)          ; that \ itself
(defconstant +str-close+ 8)       ; the " that closes a string
(defconstant +comment-end+ 9)     ; the final # of |#: after it, code again

(defun whitespace-p (c) (member c '(#\Space #\Tab #\Newline #\Return #\Page)))

(defun delimiter-p (c)
  "Ends an atom: whitespace, a paren, a quote, a comment, the reader's prefixes."
  (or (whitespace-p c) (member c '(#\( #\) #\" #\; #\' #\` #\,))))

(defun classify (text)
  "A byte per character of TEXT saying what it is (the constants above)."
  (let* ((n (length text))
         (cls (make-array n :element-type '(unsigned-byte 8) :initial-element +code+))
         (i 0))
    (flet ((ch (k) (and (< k n) (char text k))))
      (loop while (< i n)
            do (let ((c (char text i)))
                 (cond
                   ((char= c #\;)
                    (let ((e (or (position #\Newline text :start i) n)))
                      (fill cls +comment+ :start i :end e) (setf i e)))
                   ((and (char= c #\#) (eql (ch (1+ i)) #\|))
                    (let* ((j (search "|#" text :start2 (+ i 2)))
                           (e (if j (+ j 2) n)))
                      (fill cls +comment+ :start i :end e)
                      (when j (setf (aref cls (1- e)) +comment-end+))
                      (setf i e)))
                   ((char= c #\")
                    (setf (aref cls i) +str-open+)
                    (incf i)
                    (loop while (< i n)
                          do (let ((d (char text i)))
                               (cond ((char= d #\\)
                                      (setf (aref cls i) +escape+)
                                      (when (< (1+ i) n) (setf (aref cls (1+ i)) +escaped+))
                                      (incf i 2))
                                     ((char= d #\") (setf (aref cls i) +str-close+) (incf i) (return))
                                     (t (setf (aref cls i) +str+) (incf i))))))
                   ((and (char= c #\#) (eql (ch (1+ i)) #\\))
                    ;; at least one character after the backslash, then up to a delimiter
                    (let ((j (min n (+ i 3))))
                      (loop while (and (< j n) (not (delimiter-p (char text j)))) do (incf j))
                      (fill cls +char-lit+ :start i :end j) (setf i j)))
                   ((char= c #\|)
                    (let* ((j (position #\| text :start (1+ i)))
                           (e (if j (1+ j) n)))
                      (fill cls +char-lit+ :start i :end e) (setf i e)))
                   ((char= c #\\)                ; an escape in a symbol: foo\(bar —
                    ;; literal text, like #\( (the escape classes are a string's)
                    (fill cls +char-lit+ :start i :end (min n (+ i 2)))
                    (incf i 2))
                   (t (incf i))))))
    cls))

(defun code-char-p (text cls i c)
  "Is position I the character C, as code (not in a string, comment or literal)?"
  (and (< -1 i (length text)) (char= (char text i) c) (= (aref cls i) +code+)))

(defun in-string-p (cls p)
  "Is the caret at P inside a string (between its quotes)?"
  (and (> p 0) (member (aref cls (1- p)) (list +str+ +str-open+ +escaped+ +escape+)) t))

(defun in-comment-p (cls p)
  (and (> p 0) (= (aref cls (1- p)) +comment+)))

(defun after-backslash-p (text cls p)
  "Is the character before P a backslash that escapes what comes next? Then a typed
   ( or \" is that character, literally — #\\( and \\\" are how you write them."
  (and (> p 0) (char= (char text (1- p)) #\\)
       (member (aref cls (1- p)) (list +escape+ +char-lit+))))

(defun literal-context-p (text cls p)
  "In a string, a comment, or right after a backslash: paredit leaves typing alone."
  (or (in-string-p cls p) (in-comment-p cls p) (after-backslash-p text cls p)
      ;; inside a #\ token or a |symbol|
      (and (> p 0) (< p (length text))
           (= (aref cls (1- p)) +char-lit+) (= (aref cls p) +char-lit+))))

;;; ---- lists and s-expressions --------------------------------------------------

(defun string-start (cls p)
  "The index of the \" that opens the string the caret at P is in."
  (loop for i downfrom (1- p) to 0
        when (= (aref cls i) +str-open+) return i))

(defun code-position (cls p)
  "P itself, or — inside a string — the string's opening quote, so the list
   questions below are asked from code."
  (if (in-string-p cls p) (string-start cls p) p))

(defun enclosing-open (text cls p)
  "The index of the ( of the innermost list around the caret at P, or NIL."
  (let ((depth 0))
    (loop for i downfrom (1- (code-position cls p)) to 0
          do (cond ((code-char-p text cls i #\)) (incf depth))
                   ((code-char-p text cls i #\()
                    (if (zerop depth) (return i) (decf depth)))))))

(defun matching-close (text cls open)
  "The index of the ) that closes the ( at OPEN, or NIL (unbalanced)."
  (let ((depth 0))
    (loop for i from (1+ open) below (length text)
          do (cond ((code-char-p text cls i #\() (incf depth))
                   ((code-char-p text cls i #\))
                    (if (zerop depth) (return i) (decf depth)))))))

(defun matching-open (text cls close)
  "The index of the ( the ) at CLOSE closes, or NIL."
  (let ((depth 0))
    (loop for i downfrom (1- close) to 0
          do (cond ((code-char-p text cls i #\)) (incf depth))
                   ((code-char-p text cls i #\()
                    (if (zerop depth) (return i) (decf depth)))))))

(defun enclosing-list (text cls p)
  "(values OPEN CLOSE) of the innermost list around P, or NIL."
  (let ((o (enclosing-open text cls p)))
    (when o
      (let ((c (matching-close text cls o)))
        (and c (values o c))))))

(defun skip-forward (text cls i)
  "From I, past whitespace and comments: the index where the next thing starts."
  (let ((n (length text)))
    (loop while (and (< i n)
                     (or (and (= (aref cls i) +code+) (whitespace-p (char text i)))
                         (member (aref cls i) (list +comment+ +comment-end+))))
          do (incf i))
    i))

(defun skip-backward (text cls i)
  "From I back past whitespace and comments: the index where the previous thing ends."
  (loop while (and (> i 0)
                   (or (and (= (aref cls (1- i)) +code+) (whitespace-p (char text (1- i))))
                       (member (aref cls (1- i)) (list +comment+ +comment-end+))))
        do (decf i))
  i)

(defun prefix-length (text cls i)
  "How many characters of reader prefix start at I: ' ` , ,@ #' #. and the # of #(."
  (let ((n (length text)))
    (flet ((at (k c) (and (< k n) (= (aref cls k) +code+) (char= (char text k) c))))
      (cond ((or (at i #\') (at i #\`)) 1)
            ((and (at i #\,) (at (1+ i) #\@)) 2)
            ((at i #\,) 1)
            ((and (at i #\#) (or (at (1+ i) #\') (at (1+ i) #\.))) 2)
            ((and (at i #\#) (at (1+ i) #\()) 1)
            (t 0)))))

(defun atom-end (text cls i)
  (let ((n (length text)))
    (loop while (and (< i n)
                     (let ((k (aref cls i)))
                       (or (member k (list +char-lit+ +escape+ +escaped+))
                           (and (= k +code+) (not (delimiter-p (char text i)))))))
          do (incf i))
    i))

(defun atom-start (text cls i)
  (loop while (and (> i 0)
                   (let ((k (aref cls (1- i))))
                     (or (member k (list +char-lit+ +escape+ +escaped+))
                         (and (= k +code+) (not (delimiter-p (char text (1- i))))))))
        do (decf i))
  i)

(defun forward-sexp-end (text cls i)
  "The end of the s-expression that starts at or after I (past whitespace and
   comments), or NIL when a ) or the end of the buffer comes first, or it is unbalanced."
  (let ((n (length text)) (i (skip-forward text cls i)))
    (loop for k = (prefix-length text cls i) while (plusp k)
          do (setf i (skip-forward text cls (+ i k))))
    (when (< i n)
      (let ((c (char text i)) (k (aref cls i)))
        (cond
          ((= k +str-open+)
           (let ((e (position +str-close+ cls :start i)))
             (and e (1+ e))))
          ((member k (list +char-lit+ +escape+ +escaped+))
           (atom-end text cls i))
          ((char= c #\() (let ((e (matching-close text cls i))) (and e (1+ e))))
          ((char= c #\)) nil)
          (t (atom-end text cls i)))))))

(defun with-prefix (text cls s)
  "S moved back over the reader prefixes written before it: 'x, #'f, `(a ,@b)."
  (loop
    (cond ((and (>= s 2) (= (prefix-length text cls (- s 2)) 2)) (decf s 2))
          ((and (>= s 1) (= (prefix-length text cls (- s 1)) 1)
                ;; #( counts its # as prefix only before a paren
                (or (char/= (char text (1- s)) #\#) (char= (char text s) #\()))
           (decf s 1))
          (t (return s)))))

(defun backward-sexp-start (text cls i)
  "The start of the s-expression that ends at or before I, prefixes included, or NIL
   when a ( or the start of the buffer comes first."
  (let ((i (skip-backward text cls i)))
    (when (> i 0)
      (let ((c (char text (1- i))) (k (aref cls (1- i))))
        (with-prefix
         text cls
         (cond
           ((= k +str-close+) (or (position +str-open+ cls :end (1- i) :from-end t)
                                  (return-from backward-sexp-start nil)))
           ((member k (list +char-lit+ +escape+ +escaped+)) (atom-start text cls i))
           ((char= c #\)) (or (matching-open text cls (1- i))
                              (return-from backward-sexp-start nil)))
           ((char= c #\() (return-from backward-sexp-start nil))
           ((member k (list +str+ +str-open+)) (return-from backward-sexp-start nil))
           (t (atom-start text cls i))))))))

(defun sexp-at (text cls p)
  "(values START END) of the s-expression at the caret: the one it is in the middle
   of (an atom), or else the next one. NIL when there is none."
  (let* ((s (if (and (> p 0) (< p (length text))
                     (= (aref cls (1- p)) +code+) (= (aref cls p) +code+)
                     (not (delimiter-p (char text (1- p)))) (not (delimiter-p (char text p))))
                (atom-start text cls p)
                p))
         (e (forward-sexp-end text cls s)))
    (when e
      (values (backward-sexp-start text cls e) e))))

;;; ---- editing helpers ---------------------------------------------------------

(defun splice-text (text start end new)
  "TEXT with [START, END) replaced by NEW."
  (concatenate 'string (subseq text 0 start) new (subseq text end)))

(defun space-before-p (text p)
  "Does a ( or \" inserted at P need a space before it? After an atom or a closing
   paren, yes — foo| ( gives foo (|), as Emacs's paredit."
  (and (> p 0)
       (let ((c (char text (1- p))))
         (not (or (whitespace-p c) (member c '(#\( #\' #\` #\, #\@ #\#)))))))

(defun space-after-p (text p)
  (and (< p (length text))
       (let ((c (char text p)))
         (not (or (whitespace-p c) (char= c #\)))))))

(defun insert-pair (text p open close)
  "OPEN CLOSE inserted at P, spaced like paredit, the caret between them."
  (let ((before (if (space-before-p text p) " " ""))
        (after (if (space-after-p text p) " " "")))
    (values :edit
            (splice-text text p p (concatenate 'string before open close after))
            (+ p (length before) (length open)))))

;;; ---- regions -----------------------------------------------------------------

(defun region-balanced-p (text start end)
  "Would deleting [START, END) keep TEXT as balanced as it was? Both ends in code and
   the region's parens balanced (never closing one it did not open) — then any string
   in it is whole, since an end inside a string would not be in code — or both ends
   in the same string, with no quote of it in between."
  (let ((cls (classify text)) (depth 0))
    (cond
      ((and (in-string-p cls start) (in-string-p cls end))
       (eql (string-start cls start) (string-start cls end)))
      ((or (in-string-p cls start) (in-string-p cls end)) nil)
      (t (loop for i from start below end
               do (cond ((code-char-p text cls i #\() (incf depth))
                        ((code-char-p text cls i #\))
                         (when (minusp (decf depth)) (return nil))))
               finally (return (zerop depth)))))))

;;; ---- the commands ----------------------------------------------------------------
;;; Each takes TEXT and P (and REGION, the selection as (START . END), where it means
;;; something) and answers as the header says.

(defun wrap-span (text s e)
  (values :edit (concatenate 'string (subseq text 0 s) "(" (subseq text s e) ")" (subseq text e))
          (1+ s)))

(defun skip-ws-back (text cls i)
  (loop while (and (> i 0) (= (aref cls (1- i)) +code+) (whitespace-p (char text (1- i))))
        do (decf i))
  i)

(defun open-round (text p &optional region)
  "( : a pair with the caret inside; with a region, the region wrapped."
  (let ((cls (classify text)))
    (cond
      ((literal-context-p text cls p) nil)
      (region (wrap-span text (car region) (cdr region)))
      (t (insert-pair text p "(" ")")))))

(defun close-round (text p)
  ") : out of the list, past its ). Whitespace just before the ) goes (but not a
   comment's newline)."
  (let ((cls (classify text)))
    (if (literal-context-p text cls p)
        nil
        (multiple-value-bind (o c) (enclosing-list text cls p)
          (declare (ignore o))
          (if (null c)
              (values :refuse "paredit: no list to close here (C-q ) inserts one)")
              (let ((ws (skip-ws-back text cls c)))
                (cond ((= ws c) (values :move (1+ c)))
                      ;; a comment ends the line before the ): its newline must stay
                      ((and (> ws 0) (= (aref cls (1- ws)) +comment+)) (values :move (1+ c)))
                      (t (values :edit (splice-text text ws c "") (1+ ws))))))))))

(defun doublequote (text p &optional region)
  "\" : a pair of quotes with the caret inside; in a string, \\\" — or, before the
   string's closing quote, past it."
  (let ((cls (classify text)))
    (cond
      ((or (in-comment-p cls p) (after-backslash-p text cls p)) nil)
      ((in-string-p cls p)
       (if (and (< p (length text)) (= (aref cls p) +str-close+))
           (values :move (1+ p))
           (values :edit (splice-text text p p "\\\"") (+ p 2))))
      ((literal-context-p text cls p) nil)
      (region
       (let* ((s (car region)) (e (cdr region))
              (inner (with-output-to-string (o)
                       (loop for c across (subseq text s e)
                             do (when (member c '(#\" #\\)) (write-char #\\ o))
                                (write-char c o)))))
         (values :edit (concatenate 'string (subseq text 0 s) "\"" inner "\"" (subseq text e))
                 (1+ s))))
      (t (insert-pair text p "\"" "\"")))))

(defun backward-delete (text p)
  "Backspace. Over a ) or a string's closing quote: into it. Over a ( or an opening
   quote: out of it, or the pair deleted when it is empty. An escape goes whole."
  (when (zerop p) (return-from backward-delete nil))
  (let* ((cls (classify text)) (n (length text))
         (k (aref cls (1- p))) (c (char text (1- p))))
    (cond
      ;; a quote that opens no finished string is just a character: it goes
      ((and (= k +str-open+) (not (find +str-close+ cls :start p))) nil)
      ((= k +str-open+)
       (if (and (< p n) (= (aref cls p) +str-close+))
           (values :edit (splice-text text (1- p) (1+ p) "") (1- p))
           (values :move (1- p))))
      ((= k +str-close+) (values :move (1- p)))
      ((and (= k +escaped+) (>= p 2)) (values :edit (splice-text text (- p 2) p "") (- p 2)))
      ((and (= k +escape+) (< p n)) (values :edit (splice-text text (1- p) (1+ p) "") (1- p)))
      ((/= k +code+) nil)
      ((char= c #\)) (values :move (1- p)))
      ((char= c #\()
       (if (code-char-p text cls p #\))
           (values :edit (splice-text text (1- p) (1+ p) "") (1- p))
           (values :move (1- p))))
      (t nil))))

(defun forward-delete (text p)
  "C-d / Delete, the mirror of BACKWARD-DELETE."
  (let ((n (length text)))
    (when (>= p n) (return-from forward-delete nil))
    (let* ((cls (classify text)) (k (aref cls p)) (c (char text p)))
      (cond
        ((and (= k +str-open+) (not (find +str-close+ cls :start p))) nil)
        ((= k +str-open+)
         (if (and (< (1+ p) n) (= (aref cls (1+ p)) +str-close+))
             (values :edit (splice-text text p (+ p 2) "") p)
             (values :move (1+ p))))
        ((= k +str-close+)
         (if (and (> p 0) (= (aref cls (1- p)) +str-open+))
             (values :edit (splice-text text (1- p) (1+ p) "") (1- p))
             (values :move (1+ p))))
        ((and (= k +escape+) (< (1+ p) n)) (values :edit (splice-text text p (+ p 2) "") p))
        ((and (= k +escaped+) (> p 0)) (values :edit (splice-text text (1- p) (1+ p) "") (1- p)))
        ((/= k +code+) nil)
        ((char= c #\()
         (if (code-char-p text cls (1+ p) #\))
             (values :edit (splice-text text p (+ p 2) "") p)
             (values :move (1+ p))))
        ((char= c #\))
         (if (code-char-p text cls (1- p) #\()
             (values :edit (splice-text text (1- p) (1+ p) "") (1- p))
             (values :refuse "paredit: that ) closes a list (C-c ( turns paredit off)")))        (t nil)))))

(defun kill (text p)
  "C-k: kill to the end of the line, but never past the ) of the list the caret is
   in, and a form that starts on this line goes whole, however many lines it runs
   on (then the kill carries on to the end of the line it ends on). In a string, to
   the end of the line or of the string. In a comment, and at the end of a line, the
   plain C-k — except where its newline ends a comment and the next line would join
   the comment with a paren it needs."
  (let* ((cls (classify text)) (n (length text))
         (eol (lambda (i) (or (position #\Newline text :start i) n))))
    (cond
      ;; in a comment, the plain C-k: to the end of the line ...
      ((and (in-comment-p cls p) (< p n) (char/= (char text p) #\Newline)) nil)
      ;; ... but at its end, killing the newline pulls the next line INTO the comment:
      ;; allowed only when that line is balanced on its own, so no paren is lost
      ((and (in-comment-p cls p) (< p n))
       (if (region-balanced-p text (1+ p) (funcall eol (1+ p)))
           nil
           (values :refuse "paredit: that would comment out the next line's parens")))
      ((or (>= p n) (char= (char text p) #\Newline)) nil)
      ((in-string-p cls p)
       (let ((e (min (funcall eol p) (or (position +str-close+ cls :start p) n))))
         (if (= e p) (values :refuse "") (values :kill p e))))
      (t
       (let ((j p))
         (loop
           (let ((s (loop for i from j below n
                          while (and (= (aref cls i) +code+)
                                     (member (char text i) '(#\Space #\Tab)))
                          finally (return i))))
             (cond
               ((or (>= s n) (char= (char text s) #\Newline)) (setf j s) (return))
               ((member (aref cls s) (list +comment+)) (setf j (funcall eol s)) (return))
               ((code-char-p text cls s #\)) (setf j s) (return))
               (t (let ((e (forward-sexp-end text cls s)))
                    (if e (setf j e) (progn (setf j (funcall eol s)) (return))))))))
         (if (= j p) (values :refuse "") (values :kill p j)))))))

(defun wrap-round (text p &optional region)
  "M-( : the s-expression after the caret wrapped in a new list, the caret just
   inside it — (foo |bar baz) gives (foo (|bar) baz). With a region, the region."
  (let ((cls (classify text)))
    (cond
      ((literal-context-p text cls p) nil)
      (region (wrap-span text (car region) (cdr region)))
      (t (multiple-value-bind (s e) (sexp-at text cls p)
           (if s (wrap-span text s e) (insert-pair text p "(" ")")))))))

(defun splice (text p)
  "M-s : the list around the caret dissolved into its parent — (a (b |c) d) gives
   (a b |c d)."
  (let ((cls (classify text)))
    (multiple-value-bind (o c) (enclosing-list text cls p)
      (if (null o)
          (values :refuse "paredit: not in a list")
          (values :edit (concatenate 'string (subseq text 0 o) (subseq text (1+ o) c) (subseq text (1+ c)))
                  (if (> p o) (1- (min p c)) p))))))

(defun raise (text p)
  "M-r : the s-expression at the caret replaces the list around it — (a (b |c) d)
   gives (a |c d)."
  (let ((cls (classify text)))
    (multiple-value-bind (s e) (sexp-at text cls p)
      (multiple-value-bind (o c) (enclosing-list text cls p)
        (cond ((null o) (values :refuse "paredit: not in a list"))
              ((or (null s) (> e c)) (values :refuse "paredit: nothing to raise"))
              (t (let ((o (with-prefix text cls o)))
                   (values :edit (concatenate 'string (subseq text 0 o) (subseq text s e) (subseq text (1+ c)))
                           o))))))))

;;; ---- indentation ---------------------------------------------------------------
;;; Paredit re-indents what a slurp or a barf moved (Emacs's INDENT-REGION over it).
;;; This is a small Common Lisp indenter with the rules of Emacs's
;;; COMMON-LISP-INDENT-FUNCTION (cl-indent.el), the style SLIME uses and this
;;; repository is written in; the host test compares it with Emacs's own answers.
;;;
;;;   - a line outside every list goes to column 0;
;;;   - in a list whose first element is not a symbol — let's bindings, a slot list,
;;;     a quoted list — under that first element;
;;;   - in a form whose operator has DISTINGUISHED arguments (defun has 2: the name
;;;     and the lambda list; when, let, dolist have 1): a distinguished argument on a
;;;     line of its own 4 columns in from the (, the body 2;
;;;   - in any other call: under the first argument when it is on the operator's
;;;     line, else under the operator.

(defparameter *distinguished*
  (let ((h (make-hash-table :test 'equal)))
    (dolist (e '((0 "progn" "locally" "ignore-errors" "without-interrupts")
                 (1 "lambda" "let" "let*" "flet" "labels" "macrolet" "symbol-macrolet"
                    "when" "unless" "dolist" "dotimes" "block" "catch" "unwind-protect"
                    "handler-case" "handler-bind" "restart-case" "restart-bind"
                    "case" "ecase" "ccase" "typecase" "etypecase" "ctypecase"
                    "prog1" "multiple-value-prog1" "eval-when" "defvar" "defparameter"
                    "defconstant" "defstruct" "defpackage" "print-unreadable-object")
                 (2 "destructuring-bind" "multiple-value-bind" "do" "do*" "progv" "prog2")))
      (dolist (name (rest e)) (setf (gethash name h) (first e))))
    h)
  "Operator name -> how many distinguished arguments it has. Names starting with
   with- or do- have 1, the rest of def... and define-... 2; defmethod counts its
   qualifiers.")

(defun bol (text i)
  "The index where the line holding I starts."
  (let ((nl (position #\Newline text :end (min i (length text)) :from-end t)))
    (if nl (1+ nl) 0)))

(defun column (text i) (- i (bol text i)))

(defun operator-name (text cls e0)
  "The operator at E0 lower-cased, its package prefix dropped — or NIL when what is
   there is not a symbol (a list, a string, a number, a quoted form)."
  (let ((c (char text e0)))
    (unless (or (/= (aref cls e0) +code+) (delimiter-p c) (char= c #\#) (digit-char-p c))
      (let* ((tok (string-downcase (subseq text e0 (atom-end text cls e0))))
             (colon (position #\: tok :from-end t)))
        (if colon (subseq tok (1+ colon)) tok)))))

(defun distinguished (text cls name e0 o)
  "How many distinguished arguments NAME's form (its ( at O) has, or NIL for a call."
  (cond
    ((string= name "defmethod")
     ;; the name, any qualifiers, then the specialised lambda list
     (let ((i (forward-sexp-end text cls e0)) (k 0))
       (loop (let ((s (skip-forward text cls i)))
               (when (or (>= s (length text)) (code-char-p text cls s #\))) (return (1+ k)))
               (incf k)
               (when (code-char-p text cls s #\() (return k))
               (setf i (or (forward-sexp-end text cls s) (return k)))))))
    ((gethash name *distinguished*))
    ((or (eql 0 (search "with-" name)) (eql 0 (search "do-" name))) 1)
    ((or (eql 0 (search "def" name)) (eql 0 (search "define-" name))) 2)
    ;; a definition in flet / labels / macrolet: (name lambda-list . body), as defun's
    ((let* ((bindings (enclosing-open text cls o))
            (form (and bindings (enclosing-open text cls bindings)))
            (e (and form (skip-forward text cls (1+ form))))
            (op (and e (< e bindings) (operator-name text cls e))))
       (and (member op '("flet" "labels" "macrolet") :test #'equal)
            (= bindings (skip-forward text cls (or (forward-sexp-end text cls e) bindings)))
            1)))))

(defun line-indent (text cls fs)
  "The column the line whose first non-blank character is at FS should start at."
  (let ((o (enclosing-open text cls fs)))
    (if (null o)
        0
        (let ((e0 (skip-forward text cls (1+ o))))
          (if (>= e0 fs)
              (1+ (column text o))
              (let ((name (and (not (and (> o 0) (code-char-p text cls (1- o) #\')))
                               (operator-name text cls e0))))
                (if (null name)
                    (column text e0)                     ; data: under the first element
                    (let ((d (distinguished text cls name e0 o)))
                      (if d
                          ;; which argument starts this line?
                          (let ((k 0) (i (forward-sexp-end text cls e0)))
                            (loop (let ((s (and i (skip-forward text cls i))))
                                    (when (or (null s) (>= s fs)) (return))
                                    (incf k)
                                    (setf i (forward-sexp-end text cls s))))
                            (+ (column text o) (if (< k d) 4 2)))
                          (let* ((e0-end (forward-sexp-end text cls e0))
                                 (e1 (and e0-end (skip-forward text cls e0-end))))
                            (if (and e1 (< e1 fs) (not (find #\Newline text :start e0 :end e1)))
                                (column text e1)          ; under the first argument
                                (column text e0))))))))))))

(defun splice-classes (cls start end n)
  "CLS with [START, END) replaced by N code characters (indentation is code)."
  (let ((new (make-array (+ (length cls) (- n (- end start))) :element-type '(unsigned-byte 8)
                                                               :initial-element +code+)))
    (replace new cls :end2 start)
    (replace new cls :start1 (+ start n) :start2 end)
    new))

(defun reindent (text p from to)
  "TEXT with every line from the one holding FROM through the one holding TO
   re-indented, and the caret P carried along: (values TEXT P). Blank lines, lines
   that start inside a string or a block comment, and ;;; headings are left alone —
   indent-region's manners."
  (let ((cls (classify text)) (ls (bol text from)))
    (loop while (and (<= ls to) (<= ls (length text)))
          do (let* ((le (or (position #\Newline text :start ls) (length text)))
                    (fs (or (position-if-not (lambda (c) (member c '(#\Space #\Tab))) text
                                             :start ls :end le)
                            le)))
               (unless (or (= fs le)
                           (in-string-p cls ls)
                           (and (> ls 0) (member (aref cls (1- ls)) (list +comment+)))
                           (and (<= (+ fs 3) le) (string= ";;;" text :start2 fs :end2 (+ fs 3))))
                 (let* ((want (line-indent text cls fs))
                        (old (- fs ls))
                        (delta (- want old)))
                   (unless (zerop delta)
                     (setf text (splice-text text ls fs (make-string want :initial-element #\Space))
                           cls (splice-classes cls ls fs want))
                     (cond ((>= p fs) (incf p delta))
                           ((> p ls) (setf p (+ ls (min (- p ls) want)))))
                     (incf to delta) (incf le delta))))
               (setf ls (1+ le))))
    (values text p)))

(defun edit-reindented (text p from to)
  "An :EDIT answer for TEXT, P, with the lines FROM..TO re-indented first."
  (multiple-value-bind (text p) (reindent text p from to)
    (values :edit text p)))

;;; ---- slurp and barf --------------------------------------------------------------

(defun forward-slurp (text p)
  "C-<right> / C-) : the s-expression after the list's ) pulled inside it —
   (a |b) c gives (a |b c). A list with nothing after it hands the question to the
   list around it, as paredit does: (a ((b|)) c) gives (a ((b|) c)). What came in is
   re-indented."
  (let ((cls (classify text)) (at p))
    (loop
      (multiple-value-bind (o c) (enclosing-list text cls at)
        (when (null c)
          (return (values :refuse (if (= at p) "paredit: not in a list" "paredit: nothing to slurp"))))
        (let ((e (forward-sexp-end text cls (1+ c))))
          (when e
            (return (edit-reindented (concatenate 'string (subseq text 0 c) (subseq text (1+ c) e) ")"
                                                  (subseq text e))
                                     (if (> p c) (1- p) p)
                                     c (1- e))))
          (setf at o))))))

(defun forward-barf (text p)
  "C-<left> / C-} : the list's last s-expression pushed out past its ) —
   (a |b c) gives (a |b) c. A list of one element is left alone. What went out is
   re-indented."
  (let ((cls (classify text)))
    (multiple-value-bind (o c) (enclosing-list text cls p)
      (let* ((s (and c (backward-sexp-start text cls c)))
             (prev (and s (> s o) (backward-sexp-start text cls s))))
        (cond ((null c) (values :refuse "paredit: not in a list"))
              ((or (null prev) (< prev (1+ o))) (values :refuse "paredit: nothing to barf"))
              (t (let ((pe (skip-ws-back text cls s)))
                   ;; ) goes in at PE (one character more before C), the old ) at C goes
                   (edit-reindented (concatenate 'string (subseq text 0 pe) ")" (subseq text pe c)
                                                 (subseq text (1+ c)))
                                    (cond ((<= p pe) p) ((<= p c) (1+ p)) (t p))
                                    pe c))))))))

(defun backward-slurp (text p)
  "C-M-<left> / C-( : the s-expression before the list pulled inside it, the list's
   prefix travelling with its ( — a '(|b c) gives '(a |b c). Nothing before it: the
   list around it is asked, as for FORWARD-SLURP. The whole list is re-indented."
  (let ((cls (classify text)) (at p))
    (loop
      (let* ((o (enclosing-open text cls at))
             (o* (and o (with-prefix text cls o)))
             (s (and o (backward-sexp-start text cls o*))))
        (cond ((null o)
               (return (values :refuse (if (= at p) "paredit: not in a list" "paredit: nothing to slurp"))))
              (s (return (edit-reindented (concatenate 'string (subseq text 0 s) (subseq text o* (1+ o))
                                                       (subseq text s o*) (subseq text (1+ o)))
                                          p s (or (matching-close text cls o) (length text)))))
              (t (setf at o)))))))

(defun backward-barf (text p)
  "C-M-<right> / C-{ : the list's first s-expression pushed out before its ( —
   (a b |c) gives a (b |c). A list of one element is left alone. What went out and
   the list are re-indented."
  (let ((cls (classify text)))
    (multiple-value-bind (o c) (enclosing-list text cls p)
      (let* ((e1 (and o (forward-sexp-end text cls (1+ o))))
             (s2 (and e1 (<= e1 c) (skip-forward text cls e1))))
        (cond ((null o) (values :refuse "paredit: not in a list"))
              ((or (null s2) (>= s2 c)) (values :refuse "paredit: nothing to barf"))
              (t (edit-reindented (concatenate 'string (subseq text 0 o) (subseq text (1+ o) s2) "("
                                               (subseq text s2))
                                  ;; text before S2 slid left one place; from S2 on, nothing moved
                                  (if (and (> p o) (< p s2)) (1- p) p)
                                  o c)))))))

;;; ---- killing words ---------------------------------------------------------------
;;; Emacs's plain M-d skips whatever is not a word and kills it with the word, so on
;;; |(foo bar) it takes "(foo". Paredit's walks to the word first and starts the kill
;;; afresh each time it crosses into or out of a list, a string or a comment, so the
;;; kill holds only what lies between the last such crossing and the end of the word.
;;; A "word" here is the editor's: a whole Lisp token (foo-bar, *x*, pkg:name), as
;;; M-f / M-b move by; Emacs's stops at the - of foo-bar.

(defun word-char-p (text cls i)
  (let ((k (aref cls i)))
    (or (member k (list +char-lit+ +escape+ +escaped+))
        (and (member k (list +code+ +str+ +comment+))
             (not (delimiter-p (char text i)))))))

(defun kill-state (text cls i)
  "What the caret at I is in or next to, for the kill-word walk: :comment, :string,
   :delimiter (a paren is the character after it) or :other."
  (cond ((in-comment-p cls i) :comment)
        ((in-string-p cls i) :string)
        ((or (code-char-p text cls i #\() (code-char-p text cls i #\))) :delimiter)
        (t :other)))

(defun kill-state-before (text cls i)
  "KILL-STATE looking at the character BEFORE I (backward walks)."
  (cond ((and (> i 0) (member (aref cls (1- i)) (list +comment+))) :comment)
        ((and (> i 0) (member (aref cls (1- i)) (list +str+ +escape+ +escaped+))) :string)
        ((or (code-char-p text cls (1- i) #\() (code-char-p text cls (1- i) #\))) :delimiter)
        (t :other)))

(defun forward-kill-word (text p)
  "M-d : kill the next word, stepping over the parens and quotes on the way —
   |(foo bar) gives (| bar), then (|), then () ;| before a comment."
  (let* ((cls (classify text)) (n (length text)) (start p) (i p))
    (loop while (and (< i n) (whitespace-p (char text i)) (not (word-char-p text cls i)))
          do (incf i))
    (let ((state (kill-state text cls i)))
      (loop while (and (< i n) (not (word-char-p text cls i)))
            do (incf i)
               (let ((new (kill-state text cls i)))
                 (unless (eq new state)
                   ;; into a comment: its semicolons are not part of the kill
                   (when (and (eq new :comment) (char= (char text (1- i)) #\;))
                     (loop while (and (< i n) (char= (char text i) #\;)) do (incf i)))
                   (setf state (kill-state text cls i) start i)))))
    (let ((e start))
      (loop while (and (< e n) (not (word-char-p text cls e))) do (incf e))
      (loop while (and (< e n) (word-char-p text cls e)) do (incf e))
      (if (= e p) (values :refuse "") (values :kill start e)))))

(defun backward-kill-word (text p)
  "M-DEL : kill the word before the caret, stepping back over the parens and quotes
   after it — (quux)| gives (|), and a comment's word is taken from inside it."
  (let* ((cls (classify text)) (end p) (i p))
    (loop while (and (> i 0) (whitespace-p (char text (1- i))) (not (word-char-p text cls (1- i))))
          do (decf i))
    (let ((state (kill-state-before text cls i)))
      (loop while (and (> i 0) (not (word-char-p text cls (1- i))))
            do (decf i)
               (let ((new (kill-state-before text cls i)))
                 (unless (eq new state)
                   (setf state new end i)))))
    (let ((s end))
      (loop while (and (> s 0) (not (word-char-p text cls (1- s)))) do (decf s))
      (loop while (and (> s 0) (word-char-p text cls (1- s))) do (decf s))
      (if (= s p) (values :refuse "") (values :kill s end)))))

(defun split (text p)
  "M-S : the list (or the string) split in two at the caret — (a b| c) gives
   (a b)| (c), \"ab|cd\" gives \"ab\"| \"cd\"."
  (let ((cls (classify text)))
    (if (in-string-p cls p)
        (values :edit (splice-text text p p "\" \"") (1+ p))
        (multiple-value-bind (o c) (enclosing-list text cls p)
          (declare (ignore c))
          (if (null o)
              (values :refuse "paredit: not in a list")
              (let ((s (skip-ws-back text cls p))
                    (e (loop for i from p below (length text)
                             while (and (= (aref cls i) +code+) (whitespace-p (char text i)))
                             finally (return i))))
                (values :edit (splice-text text s e ") (") (1+ s))))))))

(defun join (text p)
  "M-J : the two lists (or strings) either side of the caret made one —
   (a b)| (c d) gives (a b| c d)."
  (let* ((cls (classify text))
         (pe (skip-backward text cls p))
         (ns (skip-forward text cls p))
         (before (and (> pe 0) (char text (1- pe))))
         (after (and (< ns (length text)) (char text ns))))
    (cond
      ((and (eql before #\)) (eql after #\()
            (= (aref cls (1- pe)) +code+) (= (aref cls ns) +code+))
       (let ((gap (subseq text pe ns)))
         (values :edit (concatenate 'string (subseq text 0 (1- pe))
                                    (if (string= gap "") " " gap)
                                    (subseq text (1+ ns)))
                 (1- pe))))
      ((and (> pe 0) (< ns (length text))
            (= (aref cls (1- pe)) +str-close+) (= (aref cls ns) +str-open+))
       (values :edit (concatenate 'string (subseq text 0 (1- pe)) (subseq text (1+ ns)))
               (1- pe)))
      (t (values :refuse "paredit: nothing to join here")))))

;;; ---- motion ------------------------------------------------------------------

(defun forward (text p)
  "C-M-f : past the next s-expression, or out of the list when none is left."
  (let* ((cls (classify text)) (p0 (code-position cls p)))
    (if (in-string-p cls p)
        (values :move (1+ (or (position +str-close+ cls :start p) (1- (length text)))))
        (let ((e (forward-sexp-end text cls p0)))
          (cond (e (values :move e))
                (t (let ((i (skip-forward text cls p0)))
                     (if (code-char-p text cls i #\))
                         (values :move (1+ i))
                         (values :refuse "paredit: at the end")))))))))

(defun backward (text p)
  "C-M-b : back to the start of the previous s-expression, or out of the list."
  (let ((cls (classify text)))
    (if (in-string-p cls p)
        (values :move (string-start cls p))
        (let ((s (backward-sexp-start text cls p)))
          (cond (s (values :move s))
                (t (let ((i (skip-backward text cls p)))
                     (if (code-char-p text cls (1- i) #\()
                         (values :move (with-prefix text cls (1- i)))
                         (values :refuse "paredit: at the start")))))))))

(defun up (text p)
  "C-M-u : back up to the ( of the list around the caret."
  (let* ((cls (classify text)) (o (enclosing-open text cls p)))
    (if o (values :move (with-prefix text cls o)) (values :refuse "paredit: at the top level"))))

(defun down (text p)
  "C-M-d : down into the next list."
  (let ((cls (classify text)))
    (loop for i from (code-position cls p) below (length text)
          do (cond ((code-char-p text cls i #\() (return (values :move (1+ i))))
                   ((code-char-p text cls i #\)) (return (values :refuse "paredit: no list ahead"))))
          finally (return (values :refuse "paredit: no list ahead")))))

