;;;; textview.lisp — an editable text view: caret, selection, syntax, scrolling.
;;;;
;;;; This is the piece file:../../doc/code-browser.org::#risks-honestly flags as the hardest, because a
;;;; character grid gives you all of it for free and pixels give you none of it.
;;;; So it is worth being precise about what is actually hard here:
;;;;
;;;;   - Hit-testing (pixel -> line,column) is EASY while the font is monospaced:
;;;;     col = round((px - x0) / cell-width). With a proportional font it becomes
;;;;     a per-glyph width scan, which is more code but not more thinking. The
;;;;     structure below is already written that way (see COL-AT-X / X-OF-COL) so
;;;;     swapping in proportional metrics touches two functions, not the editor.
;;;;   - Selection is a pair of (line . col) positions that must be NORMALISED
;;;;     before use — the anchor can be after the point. Almost every selection
;;;;     bug is a missing normalisation.
;;;;   - Scrolling is a first visible line + "keep the caret on screen".
;;;;
;;;; The buffer is a vector of line strings, rebuilt on edit. Real editors use a
;;;; gap buffer or a rope; at the scale of a definition, or a doc of a few thousand
;;;; lines, this is clearer and plenty fast — the same call the line editor already
;;;; makes. And because no edit ever writes into a lines vector, the buffer is
;;;; PERSISTENT, which makes Emacs-style undo nearly free ("Undo, the Emacs way").
;;;;
;;;; What grew on top, each in its own section below: Emacs keys and the mark (C-SPC,
;;;; C-x C-x, rectangle mode); hidden LINES (folding, for Org) and hidden COLUMNS
;;;; (concealed text: Org links drawn as their descriptions, *CONCEALERS*);
;;;; incremental search (C-s / C-r, checked against Emacs's isearch); the Lisp lexer
;;;; and *SYNTAXES*, where other files register colourers (:org, :diff); and the
;;;; view row by row (TV-FRAME-KEY, TV-ROW-KEYS), so the morph that holds a view
;;;; damages only the rows that changed (file:../../doc/morphic.org::#text-view-damages-rows).
;;;; The clipboard verbs and Paredit are wired in by src/browser/shell.lisp, not here.

(defpackage :lol.textview
  (:use :cl :lol.canvas)
  (:export #:textview #:make-textview #:tv-draw #:tv-key #:tv-click #:tv-drag
           #:tv-wheel
           #:tv-text #:tv-set-text #:tv-lines #:tv-point-line #:tv-point-col
           #:tv-geometry #:tv-focus #:tv-line-height #:tv-hit-p #:tv-syntax #:tv-tint
           #:*syntaxes*
           ;; for the clipboard (shell.lisp): the region, and replacing the buffer
           #:tv-region #:tv-replace #:tv-select-all #:tv-move-point
           #:tv-rect-mode #:tv-mark-active #:tv-pos-at #:tv-select-span
           ;; undo (shell.lisp drives it: C-_ / C-/ / C-x u)
           #:tv-undo-checkpoint #:tv-undo-note #:tv-undo #:tv-undo-count
           ;; what the view shows, row by row: the damage a change needs (src/browser/morphic.lisp)
           #:tv-frame-key #:tv-row-keys #:tv-row-rect #:tv-prefix-same-p
           ;; incremental search, C-s / C-r (shell.lisp routes the keys; below)
           #:tv-isearch #:tv-isearch-start #:tv-isearch-key #:tv-isearch-yank
           #:tv-isearch-exit #:tv-isearch-prompt #:tv-isearch-spans #:*isearch-last*
           #:tv-mark #:tv-exchange-point-and-mark #:*word-delimiters*
           ;; hidden lines: folding (Org; see "Hidden lines" below)
           #:tv-hidden #:tv-show-line #:tv-reveal #:tv-folded-after-p #:hidden-line-p
           #:line-row #:row-line
           ;; hidden columns: concealed text (Org's descriptive links; below)
           #:*concealers* #:tv-conceal #:tv-char-at))

(in-package :lol.textview)

(defstruct (textview (:conc-name tv-))
  (lines (vector ""))          ; simple-vector of strings, one per line
  (point-line 0) (point-col 0)
  (anchor-line 0) (anchor-col 0)   ; selection anchor; = point means no selection
  (mark-active nil)                ; Emacs C-SPC: motion extends the region until cleared
  (rect-mode nil)                  ; Emacs C-x SPC: the region is a RECTANGLE (a column
                                   ; block between anchor and point), drawn as one
  (scroll 0)                       ; first visible line
  (hscroll 0)                      ; first visible COLUMN — a long line at a large font
                                   ; size runs past the pane; the view follows the caret
  (x 0) (y 0) (w 0) (h 0)          ; the rectangle we own, in pixels
  (pad 8)
  font
  (focus nil)
  (syntax :lisp)                   ; :lisp colours with LEX-LINE; :plain draws every line
                                   ; in the text colour (a README is not Lisp, and lexing
                                   ; it as Lisp lights every apostrophe and semicolon);
                                   ; a function (line-index line) -> runs supplies the
                                   ; colours itself (a run pane's ANSI SGR)
  (tint nil)                       ; NIL, or a function (line) -> a colour or NIL: a line
                                   ; it names is drawn WHOLE in that colour, over the
                                   ; syntax — how a conversation's error block reads as
                                   ; one (src/agent/agent-ui.lisp). Decided per line from
                                   ; the text alone, so it survives any edit.
  ;; undo — see "Undo, the Emacs way" below
  (undo-list '())                  ; states before each change, newest first
  (undo-pending nil)               ; during a run of undos: the states still to visit
  (undo-run nil)                   ; T while the last command was an undo
  (undo-inserts 0)                 ; self-inserts folded into the newest record
  ;; search — see "Incremental search" below
  (isearch nil)                    ; an ISEARCH while C-s / C-r is running, else NIL
  (mark nil)                       ; Emacs's mark when no region shows: (LINE . COL),
                                   ; where a search began or C-SPC was last set — what
                                   ; C-x C-x goes back to. Not moved by edits (Emacs's
                                   ; is a marker); clamped when used.
  ;; folding — see "Hidden lines" below (file:../../doc/org.org::#folding-change-text-view)
  (fold-bits nil)                  ; NIL, or a simple-bit-vector: 1 = the line is hidden
  (fold-lines nil)                 ; the LINES vector FOLD-BITS were made for
  (rows-cache nil)                 ; (LINES BITS . ROWS): the visible lines, in order
  (reveal nil)                     ; NIL, or a function (TV LINE) -> new bits showing
                                   ; LINE (Org reveals the lineage and the entry);
                                   ; without one, only that line's bit is cleared
  ;; concealed text — see "Hidden columns" below (file:../../doc/org.org::#descriptive-links)
  (conceal t))                     ; NIL shows every character (Org's link display
                                   ; toggled to literal); T lets the syntax's concealer hide

(defun tv-line-height (tv) (+ (font-ch (tv-font tv)) 3))
(defun tv-cw (tv) (font-cw (tv-font tv)))
(defun visible-lines (tv) (max 1 (floor (- (tv-h tv) (* 2 (tv-pad tv)))
                                        (tv-line-height tv))))

;;; ---- hidden lines: folding ---------------------------------------------------------
;;; A view can hide lines (Org's folds, file:../../doc/org.org::#folding-change-text-view). Which ones is a bit per line,
;;; NIL when none — every view that does not fold — and then everything below is the
;;; identity: screen row R shows line SCROLL + R, as it always did. With bits, rows go
;;; through ROWS, the visible lines in order, and TV-SCROLL counts ROWS, not lines.
;;;
;;; The text view never learns WHICH command edited it: every edit installs a new line
;;; vector and keeps the untouched line strings EQ (REPLACE-LINE, INSERT-NEWLINE —
;;; TV-PREFIX-SAME-P relies on the same fact). So the bits follow the text lazily: when
;;; the vector is not the one they were made for, they are SPLICED — the EQ prefix and
;;; suffix keep their bits, a line in between keeps the bit of the identical string it
;;; was (a subtree moved by M-<down> stays folded), and a new line shows.

(defun splice-fold-bits (old new bits)
  "BITS (over the line vector OLD) carried over to the line vector NEW."
  (let* ((m (length old)) (n (length new))
         (p (or (mismatch old new :test #'eq) (min m n)))
         (s (loop for k from 0
                  while (and (< (+ p k) (min m n))
                             (eq (aref old (- m k 1)) (aref new (- n k 1))))
                  finally (return k)))
         (out (make-array n :element-type 'bit :initial-element 0))
         (moved (make-hash-table :test 'eq)))
    (replace out bits :end1 p)
    (replace out bits :start1 (- n s) :start2 (- m s))
    (loop for i from p below (- m s) when (= 1 (sbit bits i)) do (setf (gethash (aref old i) moved) t))
    (loop for i from p below (- n s) when (gethash (aref new i) moved) do (setf (sbit out i) 1))
    (and (find 1 out) out)))

(defun tv-hidden (tv)
  "The hidden-line bits for TV's CURRENT lines, or NIL when nothing is hidden."
  (let ((bits (tv-fold-bits tv)))
    (cond ((null bits) nil)
          ((eq (tv-fold-lines tv) (tv-lines tv)) bits)
          (t (let ((spliced (splice-fold-bits (tv-fold-lines tv) (tv-lines tv) bits)))
               (setf (tv-fold-lines tv) (tv-lines tv)
                     (tv-fold-bits tv) spliced))))))

(defun (setf tv-hidden) (bits tv)
  (setf (tv-fold-bits tv) (and bits (find 1 bits) bits)
        (tv-fold-lines tv) (tv-lines tv))
  (clamp-point tv)
  (ensure-visible tv)
  bits)

(defun hidden-line-p (tv line)
  (let ((bits (tv-hidden tv)))
    (and bits (< -1 line (length bits)) (= 1 (sbit bits line)))))

(defun tv-rows (tv)
  "The visible line indices in order, or NIL when nothing is hidden."
  (let ((bits (tv-hidden tv)))
    (when bits
      (let ((c (tv-rows-cache tv)))
        (if (and c (eq (first c) (tv-lines tv)) (eq (second c) bits))
            (cddr c)
            (let ((rows (coerce (loop for i below (length (tv-lines tv))
                                      when (or (>= i (length bits)) (zerop (sbit bits i))) collect i)
                                'simple-vector)))
              (setf (tv-rows-cache tv) (list* (tv-lines tv) bits rows))
              rows))))))

(defun row-count (tv)
  (let ((rows (tv-rows tv))) (if rows (length rows) (length (tv-lines tv)))))

(defun row-line (tv row)
  "The line screen row ROW (counted from the top of the buffer, not of the view) shows."
  (let ((rows (tv-rows tv)))
    (if rows
        (aref rows (max 0 (min row (1- (length rows)))))
        (max 0 (min row (1- (length (tv-lines tv))))))))

(defun line-row (tv line)
  "The row LINE is drawn on; a hidden line counts as the visible line above it."
  (let ((rows (tv-rows tv)))
    (if rows
        (let ((r (position line rows :test #'>= :from-end t))) (or r 0))
        line)))

(defun next-visible-line (tv line)
  "The first visible line after LINE, or NIL."
  (loop for i from (1+ line) below (length (tv-lines tv))
        unless (hidden-line-p tv i) return i))

(defun prev-visible-line (tv line)
  (loop for i from (1- line) downto 0
        unless (hidden-line-p tv i) return i))

(defun tv-show-line (tv line)
  "Make LINE visible — a search's match, a link's target, a goto — the view's REVEAL
   function deciding how much around it shows."
  (when (hidden-line-p tv line)
    (setf (tv-hidden tv)
          (if (tv-reveal tv)
              (funcall (tv-reveal tv) tv line)
              (let ((b (copy-seq (tv-hidden tv)))) (setf (sbit b line) 0) b)))))

(defun tv-folded-after-p (tv line)
  "Does a fold start right after LINE? Then the line ends with Org's ellipsis."
  (and (< (1+ line) (length (tv-lines tv))) (hidden-line-p tv (1+ line))
       (not (hidden-line-p tv line))))

;;; ---- hidden columns: concealed text ---------------------------------------------
;;; A view can also hide COLUMNS of a line: Org draws [[target][description]] as just
;;; "description", the brackets and the target not drawn (Emacs's org-link-descriptive,
;;; file:../../doc/org.org::#descriptive-links). The buffer is untouched — every edit, search,
;;; save and column below works on the real text; only the drawing and the pointer's
;;; columns go through the map. So a line has two kinds of column: BUFFER columns (the
;;; string's indices, what point counts) and DISPLAY columns (cells on screen, what
;;; HSCROLL and the pixels count). DISPLAY-COL maps one way, GAP-COL and CHAR-COL back.
;;;
;;; What is hidden comes from the view's syntax: *CONCEALERS* maps a syntax keyword to
;;; a function (LINES LINE-INDEX LINE) -> the line's OBJECTS, each (START END . HIDES):
;;; the object spans [START, END) and HIDES are (S E AFTER-P) ranges inside it, in order.
;;; The object the caret is in is drawn WHOLE while the view has the focus — the
;;; org-appear way: moving onto a link opens it for editing, moving off closes it, and
;;; no edit ever happens inside text you cannot see (Emacs instead edits the invisible
;;; text, the usual source of broken links there). AFTER-P says where a pointer gap that
;;; lands on the range goes: T past it (the "]]" closing a link: a click just after the
;;; description stays outside the link), NIL before it.

(defvar *concealers* (make-hash-table :test 'eq)
  "Syntax keyword -> function of (LINES LINE-INDEX LINE) -> objects. See above.")

(defun line-hides (tv li line)
  "The ranges (S E AFTER-P) of line LI (its text LINE) not drawn, in order, or NIL."
  (let ((f (and (tv-conceal tv) (keywordp (tv-syntax tv))
                (gethash (tv-syntax tv) *concealers*))))
    (when f
      (let ((at (and (tv-focus tv) (= li (tv-point-line tv)) (tv-point-col tv))))
        (loop for (a b . hides) in (funcall f (tv-lines tv) li line)
              unless (and at (<= a at) (< at b))   ; the caret's object: whole
                append hides)))))

(defun display-col (hides col)
  "Buffer column COL as a display column, given the line's HIDES."
  (let ((d col))
    (loop for (s e) in hides while (< s col) do (decf d (- (min e col) s)))
    d))

(defun gap-col (hides d)
  "The buffer column of the gap at display column D: where a click there puts point."
  (let ((c d))
    (loop for (s e after) in hides
          do (cond ((< s c) (incf c (- e s)))
                   ((and (= s c) after) (setf c e))))
    c))

(defun char-col (hides d)
  "The buffer column of the character drawn in display cell D."
  (let ((c d))
    (loop for (s e) in hides when (<= s c) do (incf c (- e s)))
    c))

(defun visible-pieces (s e hides)
  "[S, E) less HIDES, as (S . E) pieces."
  (let ((out '()))
    (loop for (hs he) in hides
          while (< hs e)
          do (when (> he s)
               (when (< s hs) (push (cons s hs) out))
               (setf s (max s he))))
    (when (< s e) (push (cons s e) out))
    (nreverse out)))

(defun tv-char-at (tv px py)
  "The (values LINE COL) of the character drawn under pixel PX,PY, or NIL past the end
   of the line's text — what a click ON something (a link) is about, where TV-POS-AT is
   the gap a caret would go to."
  (let* ((l (line-at-y tv py)) (line (line-at tv l))
         (rel (- px (tv-x tv) (tv-pad tv) (tv-gutter-w tv))))
    (when (>= rel 0)
      (let ((c (char-col (line-hides tv l line) (+ (tv-hscroll tv) (floor rel (tv-cw tv))))))
        (when (< c (length line)) (values l c))))))

(defun tv-geometry (tv x y w h)
  (setf (tv-x tv) x (tv-y tv) y (tv-w tv) w (tv-h tv) h))

(defun tv-text (tv)
  (with-output-to-string (s)
    (loop for i from 0 below (length (tv-lines tv))
          do (when (plusp i) (terpri s))
             (write-string (aref (tv-lines tv) i) s))))

(defun tv-set-text (tv text)
  (let ((lines '()) (start 0))
    (loop for nl = (position #\Newline text :start start)
          do (push (subseq text start nl) lines)
             (if nl (setf start (1+ nl)) (return)))
    (setf (tv-lines tv) (coerce (nreverse lines) 'simple-vector)
          (tv-point-line tv) 0 (tv-point-col tv) 0
          (tv-anchor-line tv) 0 (tv-anchor-col tv) 0
          (tv-scroll tv) 0 (tv-hscroll tv) 0)))

(defun line-at (tv i) (aref (tv-lines tv) (min i (1- (length (tv-lines tv))))))

;;; ---- selection -----------------------------------------------------------

(defun selection-p (tv)
  (not (and (= (tv-point-line tv) (tv-anchor-line tv))
            (= (tv-point-col tv) (tv-anchor-col tv)))))

(defun selection-range (tv)
  "(values l0 c0 l1 c1) with (l0,c0) <= (l1,c1). NORMALISED — the anchor may well
   be after the point, and forgetting that is the classic selection bug."
  (let ((pl (tv-point-line tv)) (pc (tv-point-col tv))
        (al (tv-anchor-line tv)) (ac (tv-anchor-col tv)))
    (if (or (< al pl) (and (= al pl) (<= ac pc)))
        (values al ac pl pc)
        (values pl pc al ac))))

(defun collapse (tv)
  "Drop any selection AND leave Emacs mark mode — a collapsed caret has no region,
   so a fresh click or an edit ends 'mark active' the way it ends the selection."
  (setf (tv-anchor-line tv) (tv-point-line tv)
        (tv-anchor-col tv)  (tv-point-col tv)
        (tv-mark-active tv) nil
        (tv-rect-mode tv) nil))

;;; The clipboard (src/editor/clipboard.lisp, wired in shell.lisp) works on the buffer as a
;;; vector of lines and two positions, and hands back a NEW vector. These four are
;;; the whole interface it needs: read the region, put a buffer back, select all,
;;; and place point.

(defun tv-region (tv)
  "(values ANCHOR-LINE ANCHOR-COL POINT-LINE POINT-COL) when there is a selection,
   else NIL. Not normalised — a rectangle needs the corners as they are."
  (when (selection-p tv)
    (values (tv-anchor-line tv) (tv-anchor-col tv) (tv-point-line tv) (tv-point-col tv))))

(defun tv-replace (tv lines line col)
  "Install LINES (a fresh simple-vector) as the buffer, point at LINE/COL, no
   selection, and the caret scrolled into view."
  (setf (tv-lines tv) (if (zerop (length lines)) (vector "") lines)
        (tv-point-line tv) line (tv-point-col tv) col)
  (clamp-point tv)
  (collapse tv)
  (ensure-visible tv))

(defun tv-select-all (tv)
  "C-x h: anchor at the start, point at the end."
  (let ((last (1- (length (tv-lines tv)))))
    (setf (tv-anchor-line tv) 0 (tv-anchor-col tv) 0
          (tv-point-line tv) last (tv-point-col tv) (length (line-at tv last)))))

(defun tv-select-span (tv l0 c0 l1 c1)
  "Select from L0/C0 (the anchor) to L1/C1 (point): a double click's word, a
   triple click's line."
  (setf (tv-anchor-line tv) l0 (tv-anchor-col tv) c0
        (tv-point-line tv) l1 (tv-point-col tv) c1
        (tv-mark-active tv) nil (tv-rect-mode tv) nil))

;;; ---- Undo, the Emacs way -------------------------------------------------
;;; The buffer is PERSISTENT: no edit ever writes into a lines vector — every one
;;; (insert-char, backspace, the clipboard's region-delete, a rectangle kill, the
;;; Workspace weaving a printed value in) builds a NEW vector and installs it. So the
;;; state before an edit is simply the old vector, kept: an undo record costs one
;;; cons and three numbers, however big the buffer, and "did that key change the
;;; text?" is an EQ test. Nothing is diffed and nothing is copied.
;;;
;;; The protocol is Emacs's, and it is the one thing about Emacs undo worth copying
;;; exactly, because it means undo can never lose anything:
;;;
;;;   - every change pushes the state it replaced onto UNDO-LIST;
;;;   - C-_ walks back through that list, one record per press — and each step is
;;;     ITSELF a change, so it pushes the state it leaves onto the same list;
;;;   - any other command ends the run. Undoing now walks back over the undos first,
;;;     which is how Emacs redoes: there is no separate redo stack to fall off.
;;;
;;; Typing amalgamates as in Emacs: up to 20 consecutive self-inserted characters
;;; are one record, so C-_ takes back a word or so, not a letter.

(defparameter +undo-amalgamate+ 20 "Self-inserts folded into one undo record (Emacs's 20).")
(defparameter +undo-limit+ 1000 "Records kept per buffer; the oldest fall off.")

(defun tv-undo-checkpoint (tv)
  "The state to give back if the next command changes TV: (LINES LINE COL)."
  (list (tv-lines tv) (tv-point-line tv) (tv-point-col tv)))

(defun tv-undo-note (tv before &key insert)
  "A command other than undo just ran on TV; BEFORE is its checkpoint. Record the
   change if there was one — INSERT says it was a self-inserted character, which
   joins the previous record while the run is short — and end any run of undos."
  (setf (tv-undo-run tv) nil (tv-undo-pending tv) nil)
  (cond
    ((eq (first before) (tv-lines tv)) (setf (tv-undo-inserts tv) 0))  ; no change
    ((and insert (< 0 (tv-undo-inserts tv) +undo-amalgamate+))
     (incf (tv-undo-inserts tv)))                       ; folded into the last record
    (t (push before (tv-undo-list tv))
       (setf (tv-undo-inserts tv) (if insert 1 0))
       (let ((tail (nthcdr (1- +undo-limit+) (tv-undo-list tv))))
         (when tail (setf (cdr tail) nil))))))

(defun tv-undo (tv)
  "C-_: take back one more change. Returns T, or NIL when there is nothing further
   to undo (Emacs: \"No further undo information\")."
  (unless (tv-undo-run tv)                              ; a new run starts from the top
    (setf (tv-undo-run tv) t (tv-undo-pending tv) (tv-undo-list tv)))
  (let ((state (pop (tv-undo-pending tv))))
    (when state
      ;; the undo is a change too: what it replaces goes on the list, so a later run
      ;; can undo this undo (the redo). PENDING was taken before, so this run does
      ;; not walk back into its own steps.
      (push (tv-undo-checkpoint tv) (tv-undo-list tv))
      (setf (tv-undo-inserts tv) 0)
      (destructuring-bind (lines line col) state
        (setf (tv-lines tv) lines)
        (setf (tv-point-line tv) line (tv-point-col tv) col)
        (clamp-point tv)
        (collapse tv)
        (ensure-visible tv))
      t)))

(defun tv-undo-count (tv)
  "How many changes TV can still take back in this run (or from the top)."
  (length (if (tv-undo-run tv) (tv-undo-pending tv) (tv-undo-list tv))))

(defun tv-move-point (tv line col)
  "Put point (and no selection) at LINE/COL, clamped — a fold hiding LINE opens."
  (tv-show-line tv (max 0 (min line (1- (length (tv-lines tv))))))
  (setf (tv-point-line tv) line (tv-point-col tv) col)
  (clamp-point tv)
  (collapse tv)
  (ensure-visible tv))

(defun tv-pos-at (tv px py)
  "The (values LINE COL) under pixel PX,PY — what a click there would pick."
  (let ((l (line-at-y tv py)))
    (values l (col-at-x tv l px))))

(defun delete-selection (tv)
  (when (selection-p tv)
    (multiple-value-bind (l0 c0 l1 c1) (selection-range tv)
      (let* ((lines (tv-lines tv))
             (head (subseq (aref lines l0) 0 c0))
             (tail (subseq (aref lines l1) (min c1 (length (aref lines l1)))))
             (new  (concatenate 'simple-vector
                                (subseq lines 0 l0)
                                (vector (concatenate 'string head tail))
                                (subseq lines (1+ l1)))))
        (setf (tv-lines tv) new
              (tv-point-line tv) l0 (tv-point-col tv) c0)
        (collapse tv)))))

;;; ---- editing -------------------------------------------------------------

(defun replace-line (tv i string)
  (let ((new (copy-seq (tv-lines tv))))
    (setf (aref new i) string (tv-lines tv) new)))

(defun insert-char (tv ch)
  (delete-selection tv)
  (let* ((l (tv-point-line tv)) (c (tv-point-col tv)) (s (line-at tv l)))
    (replace-line tv l (concatenate 'string (subseq s 0 c) (string ch) (subseq s c)))
    (incf (tv-point-col tv))
    (collapse tv)))

(defun insert-newline (tv)
  (delete-selection tv)
  (let* ((l (tv-point-line tv)) (c (tv-point-col tv)) (s (line-at tv l))
         ;; auto-indent: carry the current line's leading whitespace. Cheap, and
         ;; it is most of what makes typing Lisp bearable.
         (indent (or (position-if-not (lambda (x) (member x '(#\Space #\Tab))) s)
                     (length s)))
         (pad (make-string (min indent c) :initial-element #\Space))
         (lines (tv-lines tv)))
    (setf (tv-lines tv)
          (concatenate 'simple-vector
                       (subseq lines 0 l)
                       (vector (subseq s 0 c)
                               (concatenate 'string pad (subseq s c)))
                       (subseq lines (1+ l))))
    (setf (tv-point-line tv) (1+ l)
          (tv-point-col tv) (length pad))
    (collapse tv)))

(defun backspace (tv)
  (if (selection-p tv)
      (delete-selection tv)
      (let ((l (tv-point-line tv)) (c (tv-point-col tv)))
        (cond
          ((> c 0)
           (let ((s (line-at tv l)))
             (replace-line tv l (concatenate 'string (subseq s 0 (1- c)) (subseq s c)))
             (decf (tv-point-col tv))))
          ((> l 0)                            ; join with the previous line
           (let* ((prev (line-at tv (1- l))) (cur (line-at tv l))
                  (lines (tv-lines tv)))
             (setf (tv-lines tv)
                   (concatenate 'simple-vector
                                (subseq lines 0 (1- l))
                                (vector (concatenate 'string prev cur))
                                (subseq lines (1+ l)))
                   (tv-point-line tv) (1- l)
                   (tv-point-col tv) (length prev))))))
      )
  (collapse tv))

(defun delete-forward (tv)
  (if (selection-p tv)
      (delete-selection tv)
      (let* ((l (tv-point-line tv)) (c (tv-point-col tv)) (s (line-at tv l)))
        (cond
          ((< c (length s))
           (replace-line tv l (concatenate 'string (subseq s 0 c) (subseq s (1+ c)))))
          ((< l (1- (length (tv-lines tv))))
           (let ((lines (tv-lines tv)))
             (setf (tv-lines tv)
                   (concatenate 'simple-vector
                                (subseq lines 0 l)
                                (vector (concatenate 'string s (aref lines (1+ l))))
                                (subseq lines (+ l 2))))))))))

(defun kill-to-eol (tv)
  (let* ((l (tv-point-line tv)) (c (tv-point-col tv)) (s (line-at tv l)))
    (if (< c (length s))
        (replace-line tv l (subseq s 0 c))
        (delete-forward tv)))
  (collapse tv))

;;; ---- movement ------------------------------------------------------------

(defun clamp-point (tv)
  (setf (tv-point-line tv)
        (max 0 (min (tv-point-line tv) (1- (length (tv-lines tv))))))
  ;; never inside a fold: up to the visible line it hangs from (Emacs moves point out
  ;; of invisible text the same way — onto the folded headline)
  (when (hidden-line-p tv (tv-point-line tv))
    (let ((l (or (prev-visible-line tv (tv-point-line tv))
                 (next-visible-line tv (tv-point-line tv)) 0)))
      (setf (tv-point-line tv) l (tv-point-col tv) (length (line-at tv l)))))
  (setf (tv-point-col tv)
        (max 0 (min (tv-point-col tv) (length (line-at tv (tv-point-line tv)))))))

(defun ensure-visible (tv)
  "Scroll so the caret's row is on screen. TV-SCROLL counts rows (= lines unless
   something is folded)."
  (when (tv-fold-bits tv) (clamp-point tv))    ; never leave the caret inside a fold
  (let ((n (visible-lines tv)) (r (line-row tv (tv-point-line tv))))
    (cond ((< r (tv-scroll tv))
           (setf (tv-scroll tv) r))
          ((>= r (+ (tv-scroll tv) n))
           (setf (tv-scroll tv) (- r n -1))))
    (setf (tv-scroll tv) (max 0 (tv-scroll tv)))))

(defun move (tv where extend)
  (case where
    (:left  (if (> (tv-point-col tv) 0)
                (decf (tv-point-col tv))
                (let ((l (prev-visible-line tv (tv-point-line tv))))
                  (when l
                    (setf (tv-point-line tv) l
                          (tv-point-col tv) (length (line-at tv l)))))))
    (:right (if (< (tv-point-col tv) (length (line-at tv (tv-point-line tv))))
                (incf (tv-point-col tv))
                (let ((l (next-visible-line tv (tv-point-line tv))))
                  (when l (setf (tv-point-line tv) l (tv-point-col tv) 0)))))
    ;; up and down step over a fold: by ROW, which is the line itself when nothing is
    ;; hidden. With no row left to go to they go to the buffer's edge instead, as
    ;; Emacs's C-p / C-n do: Up on the first row to its start, Down on the last row
    ;; to its end — so Shift-Down there still selects the rest of the last line.
    (:up    (let ((r (1- (line-row tv (tv-point-line tv)))))
              (if (>= r 0)
                  (setf (tv-point-line tv) (row-line tv r))
                  (setf (tv-point-col tv) 0))))
    (:down  (let ((r (1+ (line-row tv (tv-point-line tv)))))
              (if (< r (row-count tv))
                  (setf (tv-point-line tv) (row-line tv r))
                  (setf (tv-point-col tv) (length (line-at tv (tv-point-line tv)))))))
    (:home  (setf (tv-point-col tv) 0))
    (:end   (setf (tv-point-col tv) (length (line-at tv (tv-point-line tv))))))
  (clamp-point tv)
  (unless extend (collapse tv))
  (ensure-visible tv))

(defvar *word-delimiters* '(#\Space #\Tab #\( #\) #\' #\" #\` #\, #\;)
  "The characters that end a word for WORD-BOUNDARY-P. Lisp's by default; the shell's
   minibuffer binds a wider set, so a word in a URL or a path stops at / . - and the
   like, as M-Backspace in a browser's address bar does.")

(defun word-boundary-p (ch)
  "Delimiter between words for C-arrow / M-f / M-b motion — the same split the click
   uses, so a 'word' is a whole Lisp token (=foo-bar=, =*x*=, =pkg:name=)."
  (member ch *word-delimiters*))

(defun move-word (tv dir extend)
  "Move point one word in DIR (:left / :right): skip any delimiters, then skip the
   token. At a line edge, step across it (like a single char move) so the motion
   never wedges. EXTEND keeps the anchor (grows the selection)."
  (let ((l (tv-point-line tv)) (c (tv-point-col tv)))
    (ecase dir
      (:right
       (let ((s (line-at tv l)))
         (if (>= c (length s))
             (let ((next (next-visible-line tv l))) (when next (setf l next c 0)))
             (progn
               (loop while (and (< c (length s)) (word-boundary-p (char s c))) do (incf c))
               (loop while (and (< c (length s)) (not (word-boundary-p (char s c)))) do (incf c))))))
      (:left
       (if (<= c 0)
           (let ((prev (prev-visible-line tv l))) (when prev (setf l prev c (length (line-at tv l)))))
           (let ((s (line-at tv l)))
             (loop while (and (> c 0) (word-boundary-p (char s (1- c)))) do (decf c))
             (loop while (and (> c 0) (not (word-boundary-p (char s (1- c))))) do (decf c))))))
    (setf (tv-point-line tv) l (tv-point-col tv) c))
  (clamp-point tv)
  (unless extend (collapse tv))
  (ensure-visible tv))

(defun set-mark (tv)
  "Emacs C-SPC: toggle the mark. Off->on drops an anchor at point and arms mark mode
   (subsequent motion extends). On->off clears the region (collapse also disarms)."
  (if (tv-mark-active tv)
      (collapse tv)
      (setf (tv-anchor-line tv) (tv-point-line tv)
            (tv-anchor-col tv)  (tv-point-col tv)
            (tv-mark-active tv) t
            (tv-mark tv) (cons (tv-point-line tv) (tv-point-col tv)))))

(defun tv-exchange-point-and-mark (tv)
  "Emacs C-x C-x: put point where the mark is and the mark where point was, with the
   region between them shown. With a region up, its two ends swap; without one, the
   saved mark (a search's start, the last C-SPC) is used. -> NIL when there is no mark
   at all (Emacs: \"No mark set in this buffer\")."
  (cond
    ((selection-p tv)
     (rotatef (tv-point-line tv) (tv-anchor-line tv))
     (rotatef (tv-point-col tv) (tv-anchor-col tv))
     (ensure-visible tv)
     t)
    ((tv-mark tv)
     (destructuring-bind (ml . mc) (tv-mark tv)
       (setf (tv-mark tv) (cons (tv-point-line tv) (tv-point-col tv))
             (tv-anchor-line tv) (tv-point-line tv) (tv-anchor-col tv) (tv-point-col tv)
             (tv-point-line tv) ml (tv-point-col tv) mc)
       (clamp-point tv)
       (setf (tv-mark-active tv) t)          ; Emacs activates the region it swaps to
       (ensure-visible tv)
       t))
    (t nil)))

(defun move-page (tv dir extend)
  "Move point one screenful (visible-lines) in DIR (:up / :down) — PageUp/PageDown.
   The column is preserved where the target line allows (clamp-point trims it); a
   page past either end of the buffer lands on its edge (start / end of line), and
   ensure-visible scrolls the view to follow. EXTEND keeps the anchor (grows the
   selection), exactly as the arrows do."
  (let* ((n (visible-lines tv)) (r (line-row tv (tv-point-line tv)))
         (to (if (eq dir :up) (- r n) (+ r n))))
    (setf (tv-point-line tv) (row-line tv (min (1- (row-count tv)) (max 0 to))))
    ;; past either end of the buffer: its edge, as MOVE's Up / Down do there
    (cond ((< to 0) (setf (tv-point-col tv) 0))
          ((>= to (row-count tv))
           (setf (tv-point-col tv) (length (line-at tv (tv-point-line tv)))))))
  (clamp-point tv)
  (unless extend (collapse tv))
  (ensure-visible tv))

(defun tv-wheel (tv lines)
  "Scroll the viewport by LINES (positive = down, toward the end) WITHOUT moving
   point — the mouse wheel. The first visible line is clamped to
   [0, last-scrollable]; a buffer shorter than the view never scrolls."
  (let* ((total (row-count tv))
         (max-first (max 0 (- total (visible-lines tv)))))
    (setf (tv-scroll tv) (max 0 (min max-first (+ (tv-scroll tv) lines))))))

;;; ---- hit testing: pixels -> (line, col) ----------------------------------
;;; Monospaced today. These two functions are the ONLY place that assumes it —
;;; proportional metrics replace their bodies and nothing else changes.

(defun tv-gutter-w (tv)
  "Width in pixels of the line-number gutter to the LEFT of the text: three digits,
   a cell of air and 16 px (40 at 6x15 — it was the constant *GUTTER-W* until the
   font became resizable; file:../../doc/fonts.org::#font-object-glyph-cache). It is part of
   a glyph's on-screen X, so both x-of-col and col-at-x count it — otherwise a click
   lands one gutter-width (≈7 columns) to the right of the pointer (tv-draw used to
   add it only on the draw side, so hit-testing disagreed with what you saw)."
  (+ (* 4 (tv-cw tv)) 16))

(defun x-of-col (tv col &optional line)
  "The on-screen X of column COL — gutter included, and the horizontal scroll taken
   off, so it is exactly what tv-draw renders at and exactly what col-at-x inverts.
   COL is a DISPLAY column; given LINE (an index), a buffer column of that line, so
   concealed text before it is not counted (\"Hidden columns\")."
  (let ((d (if line (display-col (line-hides tv line (line-at tv line)) col) col)))
    (+ (tv-x tv) (tv-pad tv) (tv-gutter-w tv) (* (- d (tv-hscroll tv)) (tv-cw tv)))))

(defun tv-text-cols (tv)
  "How many columns of text fit between the gutter and the scrollbar."
  (max 1 (floor (- (tv-w tv) (tv-pad tv) (tv-gutter-w tv) 8) (tv-cw tv))))

(defun follow-caret-horizontally (tv)
  "Scroll sideways so the caret's column is on screen, with a few columns of context —
   what Emacs does for a line longer than the window when truncating. Lines that fit
   need none of this, so HSCROLL stays 0 for them; it matters once the font is large
   (file:../../doc/fonts.org::#font-object-glyph-cache)."
  (let* ((li (tv-point-line tv))
         (col (display-col (line-hides tv li (line-at tv li)) (tv-point-col tv)))
         (n (tv-text-cols tv)) (hs (tv-hscroll tv)))
    (cond ((< col hs) (setf (tv-hscroll tv) (max 0 (- col 8))))
          ((>= col (+ hs n -1)) (setf (tv-hscroll tv) (max 0 (+ (- col n) 9)))))))

(defun col-at-x (tv line px)
  (let* ((rel (- px (tv-x tv) (tv-pad tv) (tv-gutter-w tv)))
         (s (line-at tv line))
         (col (gap-col (line-hides tv line s)                  ; display -> buffer
                       (max 0 (+ (tv-hscroll tv) (round rel (tv-cw tv)))))))   ; ROUND, not
    (max 0 (min col (length s)))))         ; floor: clicking the right half of a glyph
                                           ; should put the caret after it

(defun line-at-y (tv py)
  (let ((row (floor (- py (tv-y tv) (tv-pad tv)) (tv-line-height tv))))
    (row-line tv (max 0 (min (+ (tv-scroll tv) row) (1- (row-count tv)))))))

(defun tv-hit-p (tv px py)
  "True when PX,PY lands inside the view's own rectangle. Callers gate clicks on
   this so the chrome above (tab strip) and below (status bar) don't move the
   caret — the view is the authority on its own bounds, not the caller."
  (and (<= (tv-x tv) px (+ (tv-x tv) (tv-w tv)))
       (<= (tv-y tv) py (+ (tv-y tv) (tv-h tv)))))

(defun tv-click (tv px py)
  (when (tv-isearch tv) (tv-isearch-exit tv))   ; a click ends a search, as in Emacs
  (let* ((l (line-at-y tv py)) (c (col-at-x tv l px)))
    (setf (tv-point-line tv) l (tv-point-col tv) c)
    (collapse tv)                     ; a fresh click starts a new selection
    (ensure-visible tv)))

(defun tv-drag (tv px py)
  "Extend the selection to the pointer — the anchor stays where the click began."
  (let* ((l (line-at-y tv py)) (c (col-at-x tv l px)))
    (setf (tv-point-line tv) l (tv-point-col tv) c)
    (ensure-visible tv)))

;;; ---- Incremental search: C-s / C-r, the Emacs way ---------------------------
;;; Emacs's isearch is not a prompt you fill in and then send: every key you type moves
;;; point to the next match AT ONCE, and the search is a mode the buffer is in until a
;;; key that is not a search key ends it. That shapes the code. The state lives HERE,
;;; on the view (TV-ISEARCH), not in the shell's minibuffer: the minibuffer takes every
;;; key and answers through Enter, while isearch must let any other key end the search
;;; and then still DO what that key does (C-a: stop searching and go to the line's
;;; start). So TV-ISEARCH-KEY answers what became of the key — :SEARCH (taken),
;;; :DONE (Enter: taken, search over), :CANCEL (C-g: back where it began) or :EXIT
;;; (search over, the key NOT taken: the caller handles it as if no search had run).
;;;
;;; The semantics are isearch.el's, and were checked key for key against Emacs 30 -Q
;;; in batch (`execute-kbd-macro' on a temp buffer; the cases are tests/host/isearch-test.lisp):
;;;
;;;   - a typed character extends the string and searches again from the START of the
;;;     current match (forward), so "fo" then "o" stays on the same word; backward, the
;;;     match at point is kept while it still matches and ends before the origin;
;;;   - C-s / C-r again: the next match. A repeat that finds nothing says "Failing"; the
;;;     NEXT one wraps round the buffer ("Wrapped", and "Overwrapped" once past where it
;;;     began). C-r after C-s first only turns round: point goes to the other end of the
;;;     same match (isearch-repeat-on-direction-change is nil by default);
;;;   - C-s on an empty string searches for the last string again (*ISEARCH-LAST*);
;;;   - DEL undoes the last STEP, not the last character: after a C-s it goes back to
;;;     the previous match. Every step pushes a state (Emacs's isearch-cmds); DEL pops;
;;;   - C-g while the string matches: cancel, point back at the origin. While it fails:
;;;     strip the steps that failed and keep searching;
;;;   - Enter or any other key ends it with point at the match, and the mark is left at
;;;     the origin ("Mark saved where search started"), so C-x C-x goes back;
;;;   - lower-case strings ignore case, a string with a capital is exact (search-upper-
;;;     case); text yanked in by C-w / C-y is lower-cased first unless the string
;;;     already has a capital (its 'not-yanks value);
;;;   - a space matches any run of spaces and tabs (isearch-lax-whitespace).
;;;
;;; Where we differ, and why: matches never cross a line (the buffer is a vector of
;;; lines and a search string has no newline — Emacs's C-j / C-q C-j are not bound);
;;; C-w yanks a Lisp TOKEN (the word our M-f moves by), where Emacs's word stops at a
;;; hyphen; there is no M-c / M-r / M-e (case toggle, regexp, edit the string), no
;;; search ring beyond the last string, and Enter on an empty string just ends (Emacs
;;; starts a non-incremental search).
;;;
;;; Positions are conses (LINE . COL). The current match lies between point and
;;; IS-OTHER, Emacs's isearch-other-end: point at its end forward, at its start backward.

(defvar *isearch-last* nil
  "The last string a search ended with (not a cancelled one): C-s C-s looks for it
   again. Emacs keeps a ring of them; one is the part of it anyone uses.")

(defstruct (isearch (:conc-name is-))
  (string "")
  (forward t)
  origin                 ; (LINE . COL) where the search began — C-g goes back there
  (success t)            ; NIL while the string has no match: "Failing"
  (wrapped nil)          ; T once a repeat has gone round the end of the buffer
  other                  ; (LINE . COL): the end of the current match away from point
  message                ; "No previous search string", or NIL
  (states '()))          ; every step's state, newest first (the current one on top)

(defun pos< (a b) (or (< (car a) (car b)) (and (= (car a) (car b)) (< (cdr a) (cdr b)))))
(defun tv-point-pos (tv) (cons (tv-point-line tv) (tv-point-col tv)))

(defun isearch-fold-p (string)
  "Ignore case? Emacs's search-upper-case: yes, unless STRING has a capital."
  (notany #'upper-case-p string))

(defun blank-char-p (c) (member c '(#\Space #\Tab)))

(defun isearch-match-at (pattern line i limit fold)
  "Does PATTERN match LINE at column I without passing column LIMIT? -> its end, or
   NIL. A space in PATTERN matches a run of one or more spaces/tabs; the longest run
   is tried first and shorter ones after, which is how a regexp's [ \\t]+ backtracks."
  (let ((plen (length pattern)))
    (labels ((m (p j)
               (cond ((= p plen) j)
                     ((char= (char pattern p) #\Space)
                      (let ((k j))
                        (loop while (and (< k limit) (blank-char-p (char line k))) do (incf k))
                        (loop for e from k above j thereis (m (1+ p) e))))
                     ((and (< j limit)
                           (if fold
                               (char-equal (char pattern p) (char line j))
                               (char= (char pattern p) (char line j))))
                      (m (1+ p) (1+ j)))
                     (t nil))))
      (m 0 i))))

(defun isearch-find (tv string forward from)
  "The next match of STRING in TV from position FROM: forward, the first one starting
   at or after FROM; backward, the last one ending at or before it. -> (values START
   END) as positions, or NIL."
  (let* ((lines (tv-lines tv)) (n (length lines)) (fold (isearch-fold-p string)))
    (if forward
        (loop for l from (max 0 (car from)) below n
              for line = (aref lines l)
              do (loop for c from (if (= l (car from)) (min (cdr from) (length line)) 0)
                         to (length line)
                       for e = (isearch-match-at string line c (length line) fold)
                       when e do (return-from isearch-find (values (cons l c) (cons l e)))))
        (loop for l from (min (car from) (1- n)) downto 0
              for line = (aref lines l)
              for limit = (if (= l (car from)) (min (cdr from) (length line)) (length line))
              do (loop for c from limit downto 0
                       for e = (isearch-match-at string line c limit fold)
                       when e do (return-from isearch-find (values (cons l c) (cons l e))))))
    nil))

(defun isearch-line-matches (string line)
  "Every match of STRING in LINE, left to right and not overlapping: ((START . END) …)
   — what Emacs's lazy highlighting paints."
  (let ((fold (isearch-fold-p string)) (out '()) (c 0) (n (length line)))
    (loop while (<= c n)
          do (let ((e (isearch-match-at string line c n fold)))
               (if e
                   (progn (push (cons c e) out) (setf c (max e (1+ c))))
                   (incf c))))
    (nreverse out)))

(defun isearch-goto (tv pos)
  "Put point at POS during a search: the region follows point unless C-SPC set the mark
   (then the search grows the region, as in Emacs), and the match is scrolled into view
   — sideways too, which a read-only pane with no caret would otherwise never do. A
   match inside a fold opens it, as Emacs's isearch does (search-invisible = open)."
  (tv-show-line tv (car pos))
  (setf (tv-point-line tv) (car pos) (tv-point-col tv) (cdr pos))
  (clamp-point tv)
  (unless (tv-mark-active tv) (collapse tv))
  (ensure-visible tv)
  (follow-caret-horizontally tv))

(defun isearch-push (tv is)
  (push (list (is-string is) (is-forward is) (is-success is) (is-wrapped is) (is-other is)
              (is-message is) (tv-point-pos tv))
        (is-states is)))

(defun isearch-restore (tv is state)
  (destructuring-bind (string forward success wrapped other message pos) state
    (setf (is-string is) string (is-forward is) forward (is-success is) success
          (is-wrapped is) wrapped (is-other is) other (is-message is) message)
    (isearch-goto tv pos)))

(defun tv-isearch-start (tv forward)
  "C-s (FORWARD true) or C-r: start searching TV from point."
  (unless (tv-mark-active tv) (collapse tv))
  (let ((is (make-isearch :forward forward :origin (tv-point-pos tv))))
    (setf (tv-isearch tv) is)
    (isearch-push tv is)
    is))

(defun isearch-search (tv is)
  "Look for the string from point in the search's direction. Found: point to the far
   end of the match. Not found: 'Failing', and point back where the last step left it."
  (multiple-value-bind (start end) (isearch-find tv (is-string is) (is-forward is) (tv-point-pos tv))
    (if start
        (progn (setf (is-success is) t
                     (is-other is) (if (is-forward is) start end))
               (isearch-goto tv (if (is-forward is) end start)))
        (progn (setf (is-success is) nil)
               (isearch-goto tv (seventh (first (is-states is))))))))

(defun isearch-add (tv is s &key yank)
  "Add S to the search string (a typed character, or text C-w / C-y yanked in) and
   search again — from the current match, so a longer string can stay where it is."
  (when (and yank (isearch-fold-p (is-string is))) (setf s (string-downcase s)))
  (setf (is-string is) (concatenate 'string (is-string is) s)
        (is-message is) nil)
  ;; a failing string stays failing however long it gets: no search
  (when (is-success is)
    (let* ((string (is-string is)) (pt (tv-point-pos tv))
           (line (line-at tv (car pt)))
           (origin (is-origin is))
           (here (and (not (is-forward is))
                      (isearch-match-at string line (cdr pt) (length line)
                                        (isearch-fold-p string)))))
      (if (and here (not (pos< origin (cons (car pt) here))))
          ;; backward: the longer string still matches at point, ending before the
          ;; origin — stay
          (setf (is-other is) (cons (car pt) here))
          (progn
            (when (is-other is)
              (isearch-goto tv (if (is-forward is)
                                   (is-other is)
                                   (let ((after (cons (car (is-other is)) (1+ (cdr (is-other is))))))
                                     (if (pos< origin after) origin after)))))
            (isearch-search tv is)))))
  (isearch-push tv is))

(defun isearch-repeat (tv is forward)
  "C-s (FORWARD) or C-r during a search."
  (if (eq forward (is-forward is))
      (cond ((string= (is-string is) "")
             (if *isearch-last*
                 (setf (is-string is) *isearch-last*)
                 (setf (is-message is) "No previous search string")))
            ((not (is-success is))
             ;; the repeat after a failure goes round the end of the buffer
             (setf (is-wrapped is) t)
             (isearch-goto tv (if forward
                                  (cons 0 0)
                                  (let ((l (1- (length (tv-lines tv)))))
                                    (cons l (length (line-at tv l))))))))
      ;; the other direction: turn round on the same match first
      (setf (is-forward is) forward (is-success is) t))
  (if (string= (is-string is) "")
      (setf (is-success is) t)
      (isearch-search tv is))
  (isearch-push tv is))

(defun isearch-delete (tv is)
  "DEL: back one step — a character typed, or a C-s that moved to the next match."
  (when (rest (is-states is))
    (pop (is-states is))
    (isearch-restore tv is (first (is-states is)))))

(defun tv-isearch-exit (tv &key cancel)
  "End TV's search. Point stays at the match, the string is remembered for C-s C-s,
   and the mark is left where the search began (unless a region was being grown) ->
   T when that mark was set: Emacs then says \"Mark saved where search started\".
   CANCEL (C-g) instead puts point back at the origin and remembers nothing."
  (let ((is (tv-isearch tv)))
    (when is
      (setf (tv-isearch tv) nil)
      (if cancel
          (progn (isearch-goto tv (is-origin is)) nil)
          (progn
            (when (plusp (length (is-string is))) (setf *isearch-last* (is-string is)))
            (unless (or (tv-mark-active tv) (equal (is-origin is) (tv-point-pos tv)))
              (setf (tv-mark tv) (is-origin is))
              t))))))

(defun isearch-abort (tv is)
  "C-g: cancel a search that matches; strip the failing steps off one that does not."
  (if (and (is-success is) (null (is-message is)))
      (progn (tv-isearch-exit tv :cancel t) :cancel)
      (progn
        (loop while (and (rest (is-states is))
                         (destructuring-bind (s f success w o message p) (first (is-states is))
                           (declare (ignore s f w o p))
                           (or (not success) message)))
              do (pop (is-states is)))
        (isearch-restore tv is (first (is-states is)))
        :search)))

(defun isearch-word-at (tv is)
  "What C-w yanks: from the match's end (point forward, the other end backward) to the
   end of the next token on that line — the word M-f would move over."
  (let* ((from (if (and (not (is-forward is)) (is-other is)) (is-other is) (tv-point-pos tv)))
         (line (line-at tv (car from)))
         (c (min (cdr from) (length line))) (e c))
    (loop while (and (< e (length line)) (word-boundary-p (char line e))) do (incf e))
    (loop while (and (< e (length line)) (not (word-boundary-p (char line e)))) do (incf e))
    (subseq line c e)))

(defun tv-isearch-yank (tv text)
  "C-y / Shift-Insert during a search: add TEXT's first line to the string."
  (let ((is (tv-isearch tv)))
    (when (and is text)
      (let ((s (subseq text 0 (position #\Newline text))))
        (when (plusp (length s)) (isearch-add tv is s :yank t))))))

(defun tv-isearch-key (tv key state)
  "A key while TV is searching -> (values WHAT MARK-SET): WHAT is :SEARCH (the key was
   a search key), :DONE (Enter: search over), :CANCEL (C-g: back at the origin) or
   :EXIT (search over, KEY not taken — the caller must now handle it as usual).
   MARK-SET is TV-ISEARCH-EXIT's answer when the search ended."
  (let ((is (tv-isearch tv))
        (ctrl (lol.canvas:ctrl-p state)) (meta (lol.canvas:meta-p state))
        (super (lol.canvas:super-p state)))
    (cond
      ((null is) :exit)
      (super (values :exit (tv-isearch-exit tv)))
      ((and ctrl (member key '(#\s #\S))) (isearch-repeat tv is t) :search)
      ((and ctrl (member key '(#\r #\R))) (isearch-repeat tv is nil) :search)
      ((and ctrl (member key '(#\g #\G))) (isearch-abort tv is))
      ((and ctrl (member key '(#\w #\W)))
       (let ((w (isearch-word-at tv is)))
         (when (plusp (length w)) (isearch-add tv is w :yank t)))
       :search)
      ((and (eq key :backspace) (not ctrl) (not meta)) (isearch-delete tv is) :search)
      ((member key '(:return #\Return #\Newline)) (values :done (tv-isearch-exit tv)))
      ((and (characterp key) (graphic-char-p key) (not ctrl) (not meta))
       (isearch-add tv is (string key))
       :search)
      (t (values :exit (tv-isearch-exit tv))))))

(defun isearch-overwrapped-p (tv is)
  (and (is-wrapped is)
       (if (is-forward is)
           (pos< (is-origin is) (tv-point-pos tv))
           (pos< (tv-point-pos tv) (is-origin is)))))

(defun tv-isearch-prompt (tv)
  "What the echo area shows during TV's search -> (values PROMPT STRING FAILING-FROM
   MESSAGE), or NIL: PROMPT is Emacs's (\"Failing wrapped I-search backward: \"),
   FAILING-FROM the index in STRING where the part that matches nothing begins (NIL
   when it all matches), MESSAGE a complaint such as \"No previous search string\"."
  (let ((is (tv-isearch tv)))
    (when is
      (let* ((p (concatenate 'string
                             (if (is-success is) "" "failing ")
                             (cond ((not (is-wrapped is)) "")
                                   ((isearch-overwrapped-p tv is) "overwrapped ")
                                   (t "wrapped "))
                             "I-search" (if (is-forward is) "" " backward") ": "))
             (ok (find-if #'third (is-states is)))         ; the newest step that matched
             (good (and ok (first ok))))
        (values (concatenate 'string (string-upcase (subseq p 0 1)) (subseq p 1))
                (is-string is)
                (and (not (is-success is)) good
                     (< (length good) (length (is-string is)))
                     (string= good (is-string is) :end2 (length good))
                     (length good))
                (is-message is))))))

(defun tv-isearch-spans (tv li line)
  "What a search lights on line LI (its text LINE): ((START END CURRENT-P) …), or NIL.
   The current match is the one point stands at; the others are every match on the
   line, shown only while the string matches (Emacs's lazy highlight)."
  (let ((is (tv-isearch tv)))
    (when (and is (plusp (length (is-string is))))
      (let* ((pt (tv-point-pos tv)) (other (is-other is))
             (cur (and other (= (car other) li) (= (car pt) li)
                       (let ((a (min (cdr pt) (cdr other))) (b (max (cdr pt) (cdr other))))
                         (and (< a b) (cons (min a (length line)) (min b (length line))))))))
        (append
         (when cur (list (list (car cur) (cdr cur) t)))
         (when (is-success is)
           (loop for (s . e) in (isearch-line-matches (is-string is) line)
                 unless (and cur (= s (car cur)) (= e (cdr cur)))
                   collect (list s e nil))))))))

;;; ---- the lexer -----------------------------------------------------------
;;; One left-to-right pass producing coloured runs. Same shape as colorize-lisp
;;; in line-editor.lisp, but it returns RUNS instead of writing escape codes —
;;; which is precisely the refactor the plan calls for (the model must not know
;;; how it is rendered). Paren depth is carried ACROSS lines, so the rainbow is
;;; correct in a multi-line definition.

(defparameter *c-text*    !#D6D3C8)
(defparameter *c-string*  !#A8D078)
(defparameter *c-comment* !#6B727D)   ; the UI's own dim grey — a comment is prose
                                      ; ABOUT the code, so it should recede to the
                                      ; same level as a detail column, not compete
                                      ; with the code in a green of its own
(defparameter *c-keyword* !#C792EA)   ; :keywords AND special forms / macros — purple
(defparameter *c-number*  !#FF9F43)
(defparameter *c-operator* !#7FDBCA)  ; a form's head symbol (a call) — function teal
(defparameter *c-defname*  !#A8FF78)  ; the name a def-form introduces — green

(defparameter *cl-special*
  (let ((h (make-hash-table :test 'equal)))
    (dolist (s '("defun" "defmacro" "defvar" "defparameter" "defconstant" "defmethod"
                 "defgeneric" "defclass" "defstruct" "deftype" "defsetf" "define-condition"
                 "define-symbol-macro" "defpackage" "in-package" "declaim" "proclaim" "declare"
                 "lambda" "function" "quote" "let" "let*" "flet" "labels" "macrolet"
                 "symbol-macrolet" "multiple-value-bind" "destructuring-bind" "multiple-value-call"
                 "with-open-file" "with-output-to-string" "with-input-from-string" "with-slots"
                 "with-accessors" "handler-case" "handler-bind" "restart-case" "restart-bind"
                 "unwind-protect" "ignore-errors" "if" "when" "unless" "cond" "case" "ecase"
                 "typecase" "etypecase" "ccase" "and" "or" "not" "progn" "prog1" "prog2"
                 "block" "return" "return-from" "tagbody" "go" "catch" "throw" "eval-when"
                 "the" "locally" "loop" "dolist" "dotimes" "do" "do*" "setf" "setq" "psetf"
                 "push" "pushnew" "pop" "incf" "decf" "values"))
      (setf (gethash s h) t))
    h))

(defparameter *cl-defform*
  (let ((h (make-hash-table :test 'equal)))
    (dolist (s '("defun" "defmacro" "defvar" "defparameter" "defconstant" "defmethod"
                 "defgeneric" "defclass" "defstruct" "deftype" "define-condition" "defpackage"))
      (setf (gethash s h) t))
    h))
(defparameter *paren-cycle*
  (vector !#FFCB6B !#C792EA
          !#7FDBCA !#A8FF78))

(defun delimiterp (c)
  (member c '(#\Space #\Tab #\( #\) #\' #\" #\; #\` #\,)))

(defun lex-line (line depth &optional in-string)
  "Return (values runs new-depth new-in-string), runs = list of (start end . color). A
   one-pass Lisp colouriser: comments, strings, rainbow parens, :keywords, numbers —
   and, so code reads by shape not just as a wall of white text, the HEAD symbol of
   every form: a special form or macro (defun, setf, loop…) in purple, any other call
   head in teal, and the name a def-form introduces in green. HEAD is true when the
   next token sits in operator position (just inside an open paren); DEF carries a
   def-form's head to its name token. IN-STRING carries an unterminated string across
   line boundaries (multi-line docstrings) so their continuation lines stay green
   instead of being re-lexed as code — the caller threads it like DEPTH."
  (let ((runs '()) (n (length line)) (i 0) (head nil) (def nil))
    (flet ((emit (s e c) (when (< s e) (push (list* s e c) runs)))
           (scan-string (from)          ; advance past a string body; return (values end closed)
             (let ((j from))
               (loop while (< j n) do
                 (cond ((and (char= (char line j) #\\) (< (1+ j) n)) (incf j 2))
                       ((char= (char line j) #\") (return-from scan-string (values (1+ j) t)))
                       (t (incf j))))
               (values j nil))))
      ;; a string opened on an earlier line runs on until its closing quote
      (when in-string
        (multiple-value-bind (end closed) (scan-string 0)
          (emit 0 end *c-string*) (setf i end in-string (not closed))))
      (loop while (< i n) do
        (let ((c (char line i)))
          (cond
            ((char= c #\;)                              ; comment to end of line
             (emit i n *c-comment*) (setf i n))
            ((char= c #\")                              ; string (may run past end of line)
             (multiple-value-bind (end closed) (scan-string (1+ i))
               (emit i end *c-string*) (setf i end head nil def nil in-string (not closed))))
            ((char= c #\()
             (emit i (1+ i) (aref *paren-cycle* (mod depth 4)))
             (incf depth) (incf i) (setf head t))       ; next token is the operator
            ((char= c #\))
             (setf depth (max 0 (1- depth)))
             (emit i (1+ i) (aref *paren-cycle* (mod depth 4)))
             (incf i) (setf head nil def nil))
            ((and (char= c #\:) (or (zerop i) (delimiterp (char line (1- i)))))
             (let ((j (1+ i)))
               (loop while (and (< j n) (not (delimiterp (char line j)))) do (incf j))
               (emit i j *c-keyword*) (setf i j head nil def nil)))
            ((and (digit-char-p c) (or (zerop i) (delimiterp (char line (1- i)))))
             (let ((j i))
               (loop while (and (< j n) (not (delimiterp (char line j)))) do (incf j))
               (emit i j *c-number*) (setf i j head nil def nil)))
            ((delimiterp c)                             ; a lone space / ' / ` / , — no glyph run
             (when (member c '(#\' #\` #\,)) (emit i (1+ i) *c-text*))
             (incf i))                                  ; keep HEAD/DEF across it
            (t                                          ; an identifier token
             (let* ((j i))
               (loop while (and (< j n) (not (delimiterp (char line j)))) do (incf j))
               (let ((tok (string-downcase (subseq line i j))))
                 (emit i j (cond (def *c-defname*)                    ; the name being defined
                                 ((gethash tok *cl-special*) *c-keyword*) ; special form / macro
                                 (head *c-operator*)                 ; some other call head
                                 (t *c-text*)))
                 (setf def (and head (gethash tok *cl-defform*)))    ; def-form: next token is its name
                 (setf head nil i j))))))))
    (values (nreverse runs) depth in-string)))

;;; ---- drawing -------------------------------------------------------------

(defparameter *bg*      !#1B1E24)
(defparameter *gutter*  !#3A414B)     ; line numbers: cooler and darker than before
                                      ; (#4A524D was a warm green-grey that read as
                                      ; content). Furniture should sit UNDER the text.
(defparameter *sel*     !#2F4F6A)
(defparameter *caret*   !#7FDBCA)
(defparameter *cur-ln*  !#21252C)
(defparameter *scroll*  !#39404A)
(defparameter *isearch-cur*   !#7A5418)  ; the match a search stands on: a dim amber,
                                         ; under the text (Emacs's isearch face)
(defparameter *isearch-other* !#3A4130)  ; the other matches in view (lazy-highlight):
                                         ; quieter, so the current one still leads

;;; Colourers from elsewhere. A view's SYNTAX is :lisp (LEX-LINE, here), :plain, a
;;; function of (line-index line) -> runs (a run pane's ANSI colours, which only the
;;; program's output knows), or a KEYWORD registered in *SYNTAXES*: a function of
;;; (lines line-index line) -> runs, for a language whose colour depends on OTHER lines
;;; — in Org, whether a line is inside a #+begin_src block (src/editor/org-mode.lisp). The
;;; keyword stays the view's syntax, so it prints, compares and saves like :lisp.
;;; Runs are (start end . colour), as LEX-LINE returns them.

(defvar *syntaxes* (make-hash-table :test 'eq)
  "Keyword -> function of (LINES LINE-INDEX LINE) -> runs. See above.")

(defun syntax-colourer (tv)
  "The function that colours TV's lines when it is not the Lisp lexer, or NIL."
  (let ((s (tv-syntax tv)))
    (cond ((functionp s) s)
          ((and (keywordp s) (not (eq s :lisp))) (gethash s *syntaxes*)))))

(defun syntax-runs (tv li line)
  (let ((s (tv-syntax tv)))
    (if (functionp s)
        (funcall s li line)
        (funcall (gethash s *syntaxes*) (tv-lines tv) li line))))

(defun lex-through (tv from to depth instr)
  "The Lisp lexer's state entering line TO, given DEPTH / INSTR entering line FROM.
   -> (values DEPTH INSTR TO)."
  (loop for i from from below to
        do (multiple-value-bind (r d s) (lex-line (aref (tv-lines tv) i) depth instr)
             (declare (ignore r)) (setf depth d instr s)))
  (values depth instr to))

(defun tv-draw (canvas tv)
  "Paint TV into its rect on CANVAS. -> (values DEPTH IN-STRING): the lexer's state at
   the first visible line — what TV-ROW-KEYS needs to say, without lexing the lines
   above the view again, what each row now shows."
  (let* ((font (tv-font tv))
         (lh (tv-line-height tv))
         (x0 (tv-x tv)) (y0 (tv-y tv)) (w (tv-w tv)) (h (tv-h tv))
         (pad (tv-pad tv))
         (first (tv-scroll tv))
         ;; the visible columns are [HS, MAXCOL): text past them is CLIPPED, not drawn
         ;; over the pane's frame, and the caret's column is kept inside them. With the
         ;; old 6-px font a line rarely reached the edge; at a large size most do
         ;; (file:../../doc/fonts.org::#font-object-glyph-cache).
         (hs (progn (when (tv-focus tv) (follow-caret-horizontally tv)) (tv-hscroll tv)))
         (maxcol (+ hs (tv-text-cols tv)))
         (last  (min (row-count tv) (+ first (visible-lines tv))))
         (depth 0) (instr nil) (start-depth 0) (start-instr nil) (lexed 0))
    (fill-rect canvas x0 y0 w h *bg*)
    ;; paren depth AND open-string state must be correct at the first VISIBLE line, so
    ;; lex the hidden prefix for them only. (A real editor caches this per line.)
    (when (eq (tv-syntax tv) :lisp)
      (multiple-value-setq (depth instr lexed) (lex-through tv 0 (row-line tv first) 0 nil)))
    (setf start-depth depth start-instr instr)

    (multiple-value-bind (sl0 sc0 sl1 sc1) (selection-range tv)
      (loop for r from first below last
            for li = (row-line tv r)
            for row from 0
            for ly = (+ y0 pad (* row lh))
            do (when (and (eq (tv-syntax tv) :lisp) (< lexed li))  ; folded lines skipped
                 (multiple-value-setq (depth instr lexed) (lex-through tv lexed li depth instr)))
               (setf lexed (1+ li))
               (let* ((line (aref (tv-lines tv) li))
                      (hides (line-hides tv li line)))   ; concealed columns
                 ;; current-line highlight
                 (when (and (= li (tv-point-line tv)) (not (selection-p tv)))
                   (fill-rect canvas (+ x0 1) (- ly 2) (- w 2) lh *cur-ln*))
                 ;; selection band for this line
                 (when (and (selection-p tv) (<= sl0 li) (<= li sl1))
                   (let* ((ba (if (tv-rect-mode tv)        ; a rectangle: the same
                                 (min (tv-anchor-col tv) (tv-point-col tv))   ; columns
                                 (if (= li sl0) sc0 0)))  ; on every line
                          (bb (if (tv-rect-mode tv)
                                 (max (tv-anchor-col tv) (tv-point-col tv))
                                 (if (= li sl1) sc1 (length line))))
                          (a (display-col hides ba))
                          (b (display-col hides bb))
                          (xa (x-of-col tv (max a hs)))
                          (xb (x-of-col tv (min (max b hs) maxcol))))
                     ;; a selected newline shows as a sliver past end-of-line
                     (fill-rect canvas xa (- ly 2)
                                (max 4 (- xb xa)) lh *sel*)))
                 ;; a search's matches, under the text (see "Incremental search")
                 (loop for (bs be cur) in (tv-isearch-spans tv li line)
                       for s = (display-col hides bs) for e = (display-col hides be)
                       when (and (< s maxcol) (> e hs))
                         do (let ((xa (x-of-col tv (max s hs)))
                                  (xb (x-of-col tv (min e maxcol))))
                              (fill-rect canvas xa (- ly 2) (- xb xa) lh
                                         (if cur *isearch-cur* *isearch-other*))))
                 ;; gutter line number
                 (draw-string canvas font (format nil "~3d" (1+ li))
                              (+ x0 pad) ly *gutter*)
                 ;; the text, run by coloured run
                 (multiple-value-bind (runs new-depth new-instr)
                     (cond ((and (tv-tint tv) (funcall (tv-tint tv) line))
                            ;; a tinted line: one run, and the lexer's state carried
                            ;; through it unchanged (a tinted line is a comment)
                            (values (list (list* 0 (length line) (funcall (tv-tint tv) line)))
                                    depth instr))
                           ((eq (tv-syntax tv) :lisp) (lex-line line depth instr))
                           ;; a FUNCTION of (line-index line) -> runs: colour that
                           ;; comes from elsewhere — a run pane's ANSI colours
                           ;; (src/terminal/runs.lisp), which no lexer could recover
                           ((syntax-colourer tv)
                            (values (syntax-runs tv li line) 0 nil))
                           (t (values (list (list* 0 (length line) *c-text*)) 0 nil)))
                   (setf depth new-depth instr new-instr)
                   (dolist (r runs)
                     (destructuring-bind (rs re . color) r
                       ;; each piece of the run that is not concealed, at its display
                       ;; columns (with no HIDES, the one piece [RS, RE) at RS)
                       (loop for (ps . pe) in (if hides (visible-pieces rs re hides)
                                                  (list (cons rs re)))
                             for s = (display-col hides ps)
                             for e = (+ s (- pe ps))
                             when (and (< s maxcol) (> e hs))
                               do (draw-string canvas font
                                               (subseq line (+ ps (- (max s hs) s))
                                                       (+ ps (- (min e maxcol) s)))
                                               (x-of-col tv (max s hs)) ly color)))))
                 ;; a fold starts below this line: Org's ellipsis after its text
                 (let ((n (display-col hides (length line))))
                   (when (and (tv-folded-after-p tv li) (< (1+ n) maxcol))
                     (draw-string canvas font " ..." (x-of-col tv (max hs n)) ly
                                  *c-comment*)))
                 ;; the caret
                 (when (and (tv-focus tv) (= li (tv-point-line tv)))
                   (fill-rect canvas
                              (x-of-col tv (display-col hides (tv-point-col tv))) (- ly 2)
                              2 lh *caret*)))))

    ;; scrollbar — only when there is something to scroll
    (let ((total (row-count tv)) (vis (visible-lines tv)))
      (when (> total vis)
        (let* ((track-h (- h 4))
               (thumb-h (max 20 (floor (* track-h vis) total)))
               (thumb-y (+ y0 2 (floor (* track-h first) total))))
          (fill-rect canvas (+ x0 w -6) thumb-y 4 thumb-h *scroll*))))
    (values start-depth start-instr)))

;;; ---- what the view shows, row by row ---------------------------------------
;;; A text view on screen is a morph (src/browser/morphic.lisp, TEXT-BODY), and a morph that
;;; changes says which rect of the screen is now wrong. For a text view that rect is
;;; usually a line or two: typing changes the line it is on, moving the caret the two
;;; lines it left and entered. So the view describes its picture in two parts, by the
;;; same rules TV-DRAW paints by:
;;;
;;;   the FRAME   everything whose change repaints the whole view — its rect, the font,
;;;               where it is scrolled to, the scrollbar's thumb, the caret's focus;
;;;   the ROWS    per screen row, what that row shows — its line number, its text, the
;;;               lexer's state entering it (an open paren or string on one line changes
;;;               the colours of the lines below), the current-line band, the selection
;;;               band, the caret, a search's matches on it.
;;;
;;; The morph keeps both as they were when drawn; when they differ now it damages the
;;; whole view (the frame) or just the rows that differ. Rows are TV-LINE-HEIGHT bands
;;; starting 2 px above each line's text (where the selection and the caret begin), so
;;; repairing one row repaints exactly that band.

(defun scroll-thumb (tv)
  "The scrollbar's thumb (Y H), or NIL when there is nothing to scroll."
  (let ((total (row-count tv)) (vis (visible-lines tv)))
    (when (> total vis)
      (let* ((track-h (- (tv-h tv) 4)))
        (list (+ (tv-y tv) 2 (floor (* track-h (tv-scroll tv)) total))
              (max 20 (floor (* track-h vis) total)))))))

(defun tv-frame-key (tv)
  "What, changed, repaints all of TV (see above). Follows the caret sideways first, as
   TV-DRAW does, so a key that pushes the caret past the right edge is a frame change."
  (when (tv-focus tv) (follow-caret-horizontally tv))
  (list (tv-x tv) (tv-y tv) (tv-w tv) (tv-h tv) (tv-pad tv)
        (tv-font tv) (font-cw (tv-font tv)) (font-ch (tv-font tv))
        (tv-scroll tv) (tv-hscroll tv) (and (tv-focus tv) t)
        (tv-syntax tv) (tv-tint tv) (tv-conceal tv) (scroll-thumb tv)))

(defun tv-row-keys (tv depth instr)
  "What each visible row of TV shows, as a vector of lists (one per screen row), given
   the lexer's state DEPTH / INSTR entering the first visible line (TV-DRAW returned
   it). Two rows that are EQUAL paint the same pixels."
  (let* ((first (tv-scroll tv))
         (last (min (row-count tv) (+ first (visible-lines tv))))
         (sel (selection-p tv))
         (out (make-array (max 0 (- last first))))
         (lexed (row-line tv first)))
    (multiple-value-bind (sl0 sc0 sl1 sc1) (selection-range tv)
      (loop for r from first below last
            for li = (row-line tv r)
            for row from 0
            do (when (and (eq (tv-syntax tv) :lisp) (< lexed li))  ; folded lines skipped
                 (multiple-value-setq (depth instr lexed) (lex-through tv lexed li depth instr)))
               (setf lexed (1+ li))
               (let* ((line (aref (tv-lines tv) li))
                      (tint (and (tv-tint tv) (funcall (tv-tint tv) line)))
                      (band (and sel (<= sl0 li) (<= li sl1)
                                 (if (tv-rect-mode tv)
                                     (list (min (tv-anchor-col tv) (tv-point-col tv))
                                           (max (tv-anchor-col tv) (tv-point-col tv)))
                                     (list (if (= li sl0) sc0 0)
                                           (if (= li sl1) sc1 (length line))))))
                      (runs (and (not tint) (syntax-colourer tv)
                                 (syntax-runs tv li line))))
                 (setf (aref out row)
                       (list li line depth instr tint runs band
                             (and (= li (tv-point-line tv)) (not sel))                ; the band
                             (and (tv-focus tv) (= li (tv-point-line tv)) (tv-point-col tv))
                             (tv-isearch-spans tv li line)                           ; a search's matches
                             (tv-folded-after-p tv li)                               ; the ellipsis
                             (line-hides tv li line)))                               ; concealed text
                 ;; the lexer's state entering the next line, as TV-DRAW carries it
                 (when (and (not tint) (eq (tv-syntax tv) :lisp))
                   (multiple-value-bind (r d s) (lex-line line depth instr)
                     (declare (ignore r)) (setf depth d instr s))))))
    out))

(defun tv-row-rect (tv row)
  "The band screen row ROW of TV paints, (x y w h) — inside TV's rect."
  (let* ((lh (tv-line-height tv))
         (y (+ (tv-y tv) (tv-pad tv) (* row lh) -2))
         (y0 (max y (tv-y tv)))
         (y1 (min (+ y lh) (+ (tv-y tv) (tv-h tv)))))
    (list (tv-x tv) y0 (tv-w tv) (max 0 (- y1 y0)))))

(defun tv-prefix-same-p (old new upto)
  "Do the line vectors OLD and NEW hold the same lines (EQ) before index UPTO? Then
   the lexer enters line UPTO in the same state in both, with no need to lex them."
  (and (>= (length old) upto) (>= (length new) upto)
       (loop for i below upto always (eq (aref old i) (aref new i)))))

;;; ---- key handling --------------------------------------------------------

(defun tv-key (tv key state)
  "KEY is a character or a keyword (see lol.x11:decode-key). Returns :accept when
   the user asks to compile the buffer, else NIL."
  (let* ((shift (lol.canvas:shift-p state))
         (ctrl  (lol.canvas:ctrl-p state))
         (meta  (lol.canvas:meta-p state))
         ;; motion extends the region when Shift is held OR the Emacs mark is active
         (ext   (or shift (tv-mark-active tv))))
    (cond
      ;; ---- Ctrl + a named key: word motion on the arrows (buffer ends on Home/End).
      ;;      M-<left> / M-<right> too, as M-b / M-f (Emacs binds them so); the console
      ;;      sends them since fb-browser's UNBIND-CONSOLE-ALT-ARROWS. An Org pane takes
      ;;      them first, for promote / demote (org-key). ----
      ((and (or ctrl meta) (eq key :left))  (move-word tv :left ext)  nil)
      ((and (or ctrl meta) (eq key :right)) (move-word tv :right ext) nil)
      ((and ctrl (eq key :home))  (setf (tv-point-line tv) 0 (tv-point-col tv) 0)
                                  (unless ext (collapse tv)) (ensure-visible tv) nil)
      ((and ctrl (eq key :end))   (setf (tv-point-line tv) (1- (length (tv-lines tv))))
                                  (setf (tv-point-col tv) (length (line-at tv (tv-point-line tv))))
                                  (unless ext (collapse tv)) (ensure-visible tv) nil)
      ;; ---- C-< / C-> and M-< / M->: the start / end of the buffer (Emacs's
      ;;      beginning-of-buffer / end-of-buffer). On the bare console C-< and C-> send
      ;;      no byte; fb-browser's NOTE-MODIFIER-KEY reports them from evdev. < and >
      ;;      are SHIFTED keys, so Shift is not 'extend' here: only an active mark is. ----
      ((and (or ctrl meta) (member key '(#\< #\,)))
       (setf (tv-point-line tv) 0 (tv-point-col tv) 0)
       (unless (tv-mark-active tv) (collapse tv)) (ensure-visible tv) nil)
      ((and (or ctrl meta) (member key '(#\> #\.)))
       (setf (tv-point-line tv) (1- (length (tv-lines tv))))
       (setf (tv-point-col tv) (length (line-at tv (tv-point-line tv))))
       (unless (tv-mark-active tv) (collapse tv)) (ensure-visible tv) nil)
      ;; ---- Ctrl chords (letters) ----
      ((and ctrl (characterp key))
       (case (char-downcase key)
         (#\Space (set-mark tv))                 ; C-SPC set / clear the mark
         (#\a (move tv :home ext))
         (#\e (move tv :end ext))
         (#\b (move tv :left ext))
         (#\f (move tv :right ext))
         (#\p (move tv :up ext))
         (#\n (move tv :down ext))
         (#\k (kill-to-eol tv))
         (#\d (delete-forward tv))
         (t nil))
       nil)
      ((and ctrl (eq key :return)) :accept)     ; Ctrl-Enter = Accept
      ;; ---- Meta chords: M-f / M-b word motion (Emacs) ----
      ((and meta (characterp key))
       (case (char-downcase key)
         (#\f (move-word tv :right ext))
         (#\b (move-word tv :left ext))
         (t nil))
       nil)
      ;; ---- named keys (Shift or an active mark extends the selection) ----
      ((eq key :left)      (move tv :left ext)  nil)
      ((eq key :right)     (move tv :right ext) nil)
      ((eq key :up)        (move tv :up ext)    nil)
      ((eq key :down)      (move tv :down ext)  nil)
      ((eq key :home)      (move tv :home ext)  nil)
      ((eq key :end)       (move tv :end ext)   nil)
      ((eq key :page-up)   (move-page tv :up ext)   nil)
      ((eq key :page-down) (move-page tv :down ext) nil)
      ((eq key :backspace) (backspace tv) (ensure-visible tv) nil)
      ((eq key :delete)    (delete-forward tv) nil)
      ((eq key :return)    (insert-newline tv) (ensure-visible tv) nil)
      ((eq key :tab)       (dotimes (i 2) (insert-char tv #\Space)) nil)
      ;; ---- ordinary text ----
      ((and (characterp key) (graphic-char-p key))
       (insert-char tv key) (ensure-visible tv) nil)
      (t nil))))
