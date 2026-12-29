;;;; present.lisp — the drill-down PRESENT protocol (file:../../doc/code-browser.org::#drill-down-protocol-present, file:../../doc/code-browser.org::#content-talks-back).
;;;;
;;;; This is the browser's SPINE, built headless first (like registry.lisp and
;;;; model.lisp): one generic function turns any subject into a VIEW of items, and
;;;; a second turns it into the COMMANDs it affords. Both are PURE — subject in,
;;;; data out, no side effects — so they are fully REPL-testable without pixels
;;;; ((show-view subject) prints one). The shell (src/browser/shell.lisp, the one stateful
;;;; layer) renders the views into panes and interprets the affordances.
;;;;
;;;; Besides the protocol, this file holds the code-level subjects: definitions and
;;;; their xrefs, packages, classes, the module index (the browser's default root),
;;;; generic functions (dispatch matrix, method onion), conditions, the function
;;;; view (a closure's captures as fields), instances / retention / disassembly,
;;;; SUBJ-OBJECT (a value as an object: the halo's Inspect), the inspector fallback
;;;; for any other value, the Workspace and its primer, the change set, and the
;;;; Spotter's candidates and ranking. Other modules add their own subjects with
;;;; PRESENT methods of their own.
;;;;
;;;;   (present SUBJECT)      -> a VIEW  (title, kind, items[, text])
;;;;   (commands-for SUBJECT) -> list of COMMAND
;;;;
;;;; An ITEM that carries a SUBJECT is a drill: selecting it opens (present that).
;;;; Content never opens anything itself — it only DECLARES (a target, a
;;;; disposition, an action, commands); the shell disposes. See
;;;; file:../../doc/code-browser.org::#content-talks-back. Loaded via load-recording after model.lisp.

;;; ---- the data the shell renders -----------------------------------------

(defstruct item
  "One selectable line in a view."
  label                  ; primary text
  detail                 ; secondary/dim text, or NIL
  kind                   ; a Lisp-concept keyword (:function :class :macro …) — the
                         ; shell tints the row by it (concept-color); NIL = plain text
  group                  ; a section label (a string), or NIL. Consecutive items sharing
                         ; a GROUP are one visual block; the shell rules between blocks
                         ; and heads each one. Declarative like everything else here —
                         ; content says "these belong together", the shell decides how
                         ; that looks. Views that need no sections simply leave it NIL.
  edit                   ; a function of ONE argument that writes a new value into the
                         ; place this row shows, or NIL when the row is not settable.
                         ; Content declares HOW to write; it never asks the user for
                         ; anything and never performs the write itself — the shell
                         ; owns the gesture and the prompt (file:../../doc/code-browser.org::#content-talks-back: "content that talks
                         ; back": content DECLARES, the shell disposes).
  subject                ; what drilling opens — (present subject) — or NIL
  (disposition :in-place); :in-place | :new-trail | :beside | :replace (a HINT)
  action)                ; a thunk to run instead of drilling, or NIL

(defstruct view
  "What (present subject) returns — a description, never pixels."
  title
  (kind :list)           ; :list :source :reference :class :generic :inspector :matrix :stage
  (items '())            ; list of ITEM
  text                   ; body text for :source / :reference views
  data                   ; structured payload for a non-text render (a :matrix grid)
  (sel 0)                ; the row a list view opens focused on (default: the first)
  (syntax :lisp)         ; how a text body is coloured: :lisp (the source lexer) or
                         ; :plain (one colour). A file manager shows text that is not
                         ; Lisp, and a README lexed as Lisp lights every apostrophe.
  tint                   ; NIL or (line) -> colour/NIL: lines drawn whole in a colour
                         ; over the syntax (a conversation's error block, agent-ui.lisp)
  package                ; NIL, or the NAME of the package an editable view's text is
                         ; read, evaluated and printed in (the stage's Workspace reads
                         ; in LOL.STAGE); NIL is *PACKAGE*, which is CL-USER
  subject)               ; back-reference to the presented subject

(defstruct command
  "A type-level affordance. One command surfaces in whatever the shell offers —
   menu, halo, palette, key — per its SURFACES. Declarative: DO is data."
  label
  target                 ; a subject to open, or NIL
  (disposition :new-trail)
  action                 ; a thunk, or NIL
  (surfaces '(:menu))    ; any of :menu :halo :palette :key
  key)                   ; accelerator string, or NIL

;;; Subject wrappers for things that are not first-class CL objects: a named
;;; definition (source), and an xref query (senders/referrers). Presenting a raw
;;; symbol inspects its cells; presenting a SUBJ-DEFN shows its source — the two
;;; readings a symbol has, disambiguated by which subject you hand to PRESENT.
(defstruct (subj-defn (:constructor subj-defn (name &optional kind))) name kind)
(defstruct (subj-xref (:constructor subj-xref (relation name))) relation name)
;; The two generic-function views (file:../../doc/code-browser.org::#classes-vs-generic-functions): coverage (the dispatch matrix) and
;; combination (the effective-method onion for one argument tuple). Both render as
;; text — no grid widget yet — so they ride the existing :reference text pane.
(defstruct (subj-matrix (:constructor subj-matrix (name))) name)
(defstruct (subj-onion  (:constructor subj-onion  (name tuple))) name tuple)
;; One method of a generic function — carries enough (name + qualifiers + specializer
;; tuple) to find its own captured source, so a GF's method list drills to the exact
;; defmethod for each specialised case, not to the combination.
(defstruct (subj-method (:constructor subj-method (name qualifiers specializers)))
  name qualifiers specializers)
;; The Workspace (file:../../doc/code-browser.org::#workspace-scratch-buffer-editor): a scratch buffer whose verbs eval — Do it / Print it /
;; Inspect it — rather than Accept a whole definition. A :workspace view is an
;; editable text pane the shell drives; the shell owns the eval, staying pure here.
(defvar *stage-subject-fn* nil
  "Set by src/browser/stage.lisp (file:../../doc/code-browser.org::#stage-dispatch-happening-done): (funcall it GF-NAME) -> a stage subject, or NIL.

   present.lisp loads before stage.lisp and must not mention it, but the
   generic-function view is where a stage has to be offered from — so the dependency
   is inverted into this one hook rather than reordering the build for a demo.")

(defstruct (subj-workspace (:constructor subj-workspace ())))
;; The change set (file:../../doc/code-browser.org::#phase-6-live-system): the definitions Accepted (edited live) this session — a
;; browsable list, Smalltalk's Changes. Data comes from CHANGED-DEFINITIONS.
(defstruct (subj-change-set (:constructor subj-change-set ())))
;; The module index: OUR FILES ARE OUR CATEGORIES (model.lisp's CATEGORIZE :file).
;; A package view is one flat list of every definition in the image; that is the
;; wrong granularity for finding your way around, because it throws away the one
;; grouping the source already has — which module a definition came from.
;; SUBJ-MODULES is the index (one row per file); SUBJ-MODULE is one file's
;; definitions. Provenance comes from DEFN-FILE, captured by LOAD-RECORDING.
(defstruct (subj-modules (:constructor subj-modules ())))
(defstruct (subj-module  (:constructor subj-module (category))) category)
;; A condition type's STATIC face (file:../../doc/code-browser.org::#condition-system, file:../../doc/code-browser.org::#phase-4a-lisp-native-views). The LIVE face is the debugger —
;; a real stack with real restarts. This is what the browser can say when nothing
;; is signalling, and it deliberately mirrors Senders/Implementors: anatomy (the
;; class DAG, slots, the report string), Signallers, Handlers, and the restarts
;; standing around the signalling sites. Presenting the CLASS shows the DAG;
;; presenting a SUBJ-CONDITION shows the control flow — the same "two readings,
;; disambiguated by which subject you hand to PRESENT" trick as symbol vs subj-defn.
(defstruct (subj-condition (:constructor subj-condition (name))) name)
;; The inspector POWERS (doc/inspector-history.org). Each is a QUESTION about an
;; object rather than a part of it, so each gets its own subject — the same
;; "two readings, disambiguated by which subject you hand to PRESENT" trick used
;; above for symbol vs subj-defn. SUBJ-INSTANCES: every live instance of a class
;; (Smalltalk's allInstances). SUBJ-RETENTION: the GC's answer to "why is this
;; still alive". SUBJ-DISASSEMBLY: the machine code under a function.
(defstruct (subj-instances   (:constructor subj-instances   (class-name))) class-name)
(defstruct (subj-retention   (:constructor subj-retention   (object)))     object)
(defstruct (subj-disassembly (:constructor subj-disassembly (function)))   function)
;; SUBJ-OBJECT: "this value AS AN OBJECT" — its fields, whatever PRESENT would
;; otherwise show. Every SUBJ-* above is the browser's handle on a view, and PRESENT
;; on it shows that view: presenting SUBJ-WORKSPACE opens the Workspace. Usually that
;; is the point; but when you point at something and ask to INSPECT it, you mean the
;; instance — its slots, settable in place — not the screen it stands for. Wrapping
;; the value in SUBJ-OBJECT is the third use of the "which subject you hand to
;; PRESENT" trick, and it is what the halo's Inspect opens (src/browser/shell.lisp).
(defstruct (subj-object (:constructor subj-object (value))) value)

(defun subject-value (subject)
  "The object a pane's SUBJECT is about: the wrapped value of a SUBJ-OBJECT, else the
   subject itself. Evaluate-in-context and Apply act on THIS, never on the wrapper."
  (if (subj-object-p subject) (subj-object-value subject) subject))

;;; ---- a name with its package --------------------------------------------
;;; Every view of a definition shows its NAME, and a name read without its package
;;; is ambiguous: `ship' could be anyone's. These print it as the reader would have
;;; to be told it from CL-USER — the package the Workspace starts in — so a name of
;;; ours reads `lol.examples::ship', while `car' and CL-USER's own stay bare.

(defun qualified-name (name)
  "NAME (a symbol, or a (SETF symbol) list) printed for a title, lower case, with its
   package prefix unless CL-USER would read it without one: `lol.examples::ship',
   `lol.stage:subj-stage' (external: one colon), `mapcar'."
  (let ((*package* (find-package :cl-user)) (*print-pretty* nil))
    (string-downcase (prin1-to-string name))))

(defun name-package-tag (name)
  "The package NAME lives in, lower case, for a Spotter detail — or NIL when CL-USER
   sees NAME without a prefix (its own symbols, CL's), as QUALIFIED-NAME would."
  (let* ((sym (if (consp name) (second name) name))
         (pkg (and (symbolp sym) (symbol-package sym))))
    (when (and pkg (not (eq (find-symbol (symbol-name sym) :cl-user) sym)))
      (string-downcase (package-name pkg)))))

(defun inspect-subject (x)
  "The subject that inspects X field by field. X itself when PRESENT would already
   do that (no more specific method than the T fallback); SUBJ-OBJECT around it when
   X has a view of its own that would hide its fields — a browser handle, a pane, a
   text view. Functions, classes, packages and symbols keep their own views: those
   ARE their inspectors, and richer than a slot list."
  (if (or (typep x '(or function class package symbol number character string))
          (equal (sb-mop:method-specializers
                  (first (compute-applicable-methods #'present (list x))))
                 (list (find-class t))))
      x
      (subj-object x)))

(defun object-title (x)
  "A short name for X as an object: `a PANE', `a LOL.TEXTVIEW:TEXTVIEW', or its
   bounded printout for anything that prints small. A structure's default printout
   is every slot, recursively — a title must not be a screenful."
  (if (typep x '(or structure-object standard-object condition))
      (format nil "a ~s" (type-of x))
      (let ((*print-length* 6) (*print-level* 2) (*print-lines* 1))
        (let ((s (prin1-to-string x)))
          (if (> (length s) 80) (concatenate 'string (subseq s 0 79) "…") s)))))

(defun module-index ()
  "Alist of (CATEGORY . COUNT) over every recorded definition, keyed by the module
   it was loaded from (CATEGORY-OF … :file), alphabetical so the list reads the
   same every time. A definition with no recorded file is skipped rather than
   bucketed under NIL — that only happens for things we did not load-record.
   Defined up here because the Spotter (below) offers every module as a
   destination, and it is nicer than a forward reference."
  (let ((counts (make-hash-table :test 'eql)) (out '()))
    (maphash (lambda (name defns)
               (declare (ignore name))
               (dolist (d defns)
                 (let ((c (ignore-errors (category-of d :file))))
                   (when c (incf (gethash c counts 0))))))
             *registry*)
    (maphash (lambda (c n) (push (cons c n) out)) counts)
    (sort out #'string-lessp :key (lambda (e) (princ-to-string (car e))))))

;;; ---- the Spotter: fuzzy-find anything, open it in a trail (file:../../doc/code-browser.org::#spotter) -----------
;;; Pure data + ranking; the shell owns the overlay and the open-in-new-trail. A
;;; candidate is a plist (:label :detail :subject) — the same shape a list item
;;; carries, so opening one is just (present (getf c :subject)).

(defun subsequence-match-p (query label)
  "True when every character of QUERY appears in LABEL in order (case-insensitive) —
   the fuzzy-finder rule. An empty QUERY matches anything."
  (let ((qi 0) (ql (length query)))
    (when (zerop ql) (return-from subsequence-match-p t))
    (loop for ch across label do
      (when (char-equal ch (char query qi))
        (incf qi)
        (when (= qi ql) (return-from subsequence-match-p t))))
    nil))

(defun word-boundary-char-p (label i)
  "True when position I in LABEL begins a word — index 0, or just past a delimiter.
   (=make-TextView=, =lol.CANVAS=: the capitals here are word starts.)"
  (or (= i 0)
      (member (char label (1- i)) '(#\- #\: #\/ #\. #\Space #\_ #\*))))

(defun word-boundary-match-p (query label)
  "A subsequence match whose FIRST character lands on a word boundary — a stronger
   fuzzy hit than a mid-word one (e.g. =tv= -> make-TextView). Case-insensitive."
  (when (zerop (length query)) (return-from word-boundary-match-p t))
  (loop for i from 0 below (length label)
        when (and (char-equal (char label i) (char query 0))
                  (word-boundary-char-p label i)
                  (subsequence-match-p (subseq query 1) (subseq label (1+ i))))
          do (return-from word-boundary-match-p t))
  nil)

(defun spotter-score (query label)
  "A rank key for LABEL vs QUERY, lower = better, or NIL when there is no match:
   0 exact, 1 prefix, 2 word-boundary subsequence, 3 plain subsequence."
  (let ((q (string-downcase query)) (l (string-downcase label)))
    (cond
      ((string= q l) 0)
      ((and (<= (length q) (length l)) (string= q (subseq l 0 (length q)))) 1)
      ((word-boundary-match-p query label) 2)
      ((subsequence-match-p query label) 3)
      (t nil))))

(defun spotter-candidates ()
  "A fresh list of everything the Spotter can jump to — each a plist
   (:label STRING :detail STRING :group STRING :subject SUBJECT): the named surfaces
   (Workspace, change set), every package, and every recorded definition (deduped by
   name, its newest kind as the detail), and the CL / SB-EXT builtins
   (BUILTIN-SPOTTER-CANDIDATES). Every row is guarded, since this feeds a live
   finder in PID 1 and one malformed entry must not break the list.

   GROUP is the design mock-up's banding (media/browser-views-design.html, \"The environment — one tiled screen\"):
   \"definitions\", \"packages & files\", \"surfaces\" — nine matches spread over three
   kinds of thing read very differently from nine matches in a heap."
  (let ((out '()))
    (ignore-errors
      (push (list :label "workspace"  :detail "surface" :group "surfaces"
                  :subject (subj-workspace))  out)
      (push (list :label "change set" :detail "surface" :group "surfaces"
                  :subject (subj-change-set)) out)
      (push (list :label "modules"    :detail "surface" :group "surfaces"
                  :subject (subj-modules))    out))
    ;; each module by name, so typing "net" finds net.lisp itself and not only the
    ;; definitions inside it — the index is a destination, not just a waypoint.
    (dolist (e (ignore-errors (module-index)))
      (ignore-errors
        (push (list :label (string-downcase (symbol-name (car e)))
                    :detail (format nil "module · ~d definition~:p" (cdr e))
                    :group "packages & files"
                    :subject (subj-module (car e)))
              out)))
    (dolist (p (ignore-errors (list-all-packages)))
      (ignore-errors
        (push (list :label (string-downcase (package-name p))
                    :detail "package" :group "packages & files" :subject p)
              out)))
    (ignore-errors
      (maphash (lambda (name defns)
                 (ignore-errors
                   (let* ((kind (and defns (defn-kind (car defns))))
                          ;; a live generic function jumps to its GF VIEW (matrix +
                          ;; methods), not to a source blob of all its methods.
                          (gf   (and (ignore-errors (fboundp name))
                                     (typep (fdefinition name) 'generic-function))))
                     ;; skip a defpackage's :package defn — the package OBJECT is
                     ;; already a candidate (above), so this would just duplicate it.
                     (unless (eq kind :package)
                       (push (list :label (string-downcase (princ-to-string name))
                                   :detail (format nil "~a~@[ · ~a~]"
                                                   (cond (gf "generic function")
                                                         (kind (string-downcase (symbol-name kind)))
                                                         (t "definition"))
                                                   (name-package-tag name))
                                   :group "definitions"
                                   :subject (if gf (fdefinition name) (subj-defn name)))
                             out)))))
               *registry*))
    (dolist (c (builtin-spotter-candidates)) (push c out))
    (dolist (c (spotter-extra-candidates)) (push c out))
    (nreverse out)))

(defparameter +spotter-builtin-packages+ '("COMMON-LISP" "SB-EXT")
  "Packages whose EXTERNAL symbols the Spotter lists as builtins. Until 2026-10-20 it
   listed only the registry, so `mapcar' could be reached by M-. but not found by name
   (it showed up only while it sat in the recents, which an empty query alone shows).")

(defun builtin-spotter-candidates ()
  "One candidate per meaningful external symbol of +SPOTTER-BUILTIN-PACKAGES+ — a
   special operator, macro, function, constant, variable or class; the first that
   applies, in that order, so `list' is the function and not the class. A name the
   registry has (one you redefined and Accepted) is skipped: the definitions band
   already offers it as YOUR code. The subject is what the registry rows would open:
   a generic's GF view, a class's class view, else a SUBJ-DEFN, which presents a
   builtin as its reference view (and SBCL's source, when the tree is on the disk).
   The package is in the DETAIL, not the label, so typing `gc' ranks sb-ext's `gc'
   as an exact match."
  (let ((out '()))
    (dolist (pname +spotter-builtin-packages+)
      (let ((pkg (find-package pname))
            (tag (string-downcase pname)))
        (when (string= tag "common-lisp") (setf tag "cl"))
        (when pkg
          (do-external-symbols (s pkg)
            (ignore-errors
              (unless (nth-value 1 (gethash s *registry*))
                (let* ((gf (and (fboundp s) (not (macro-function s))
                                (typep (fdefinition s) 'generic-function)))
                       (class (find-class s nil))
                       (kind (cond ((special-operator-p s) "special operator")
                                   ((macro-function s)     "macro")
                                   (gf                      "generic function")
                                   ((fboundp s)            "function")
                                   ((and (boundp s) (constantp s)) "constant")
                                   ((boundp s)             "variable")
                                   ((and class (subtypep class 'condition)) "condition")
                                   (class                  "class"))))
                  (when kind
                    (push (list :label (string-downcase (symbol-name s))
                                :detail (format nil "~a · ~a" kind tag)
                                :group "builtins"
                                :subject (cond (gf (fdefinition s))
                                               ((member kind '("condition" "class")
                                                        :test #'string=)
                                                class)
                                               (t (subj-defn s))))
                          out)))))))))
    out))

;; Other modules add candidates without present.lisp naming them: each entry is a
;; function of no arguments returning a list of candidate plists. The file manager
;; (src/files/file-views.lisp) adds its "files" / "home" surfaces this way — it loads
;; after this file, so a direct call would be a forward reference.
(defvar *spotter-sources* '()
  "Functions returning extra Spotter candidates (plists, the shape above).")

(defun spotter-extra-candidates ()
  "Every candidate the *SPOTTER-SOURCES* offer, each source guarded on its own."
  (loop for fn in *spotter-sources*
        append (ignore-errors (copy-list (funcall fn)))))

(defvar *spotter-recents* '()
  "The subjects most recently opened, newest first, as Spotter candidate plists. The
   design mock-up (\"The environment — one tiled screen\") says the thing you were just reading is always one click away
   \"as a tab, a breadcrumb crumb, or in the Spotter's recents\" — this is that third
   answer. Filled by the shell as it opens panes; capped, because a finder's job is to
   be short.")

(defparameter +recents-kept+ 8)

(defun note-recent (subject label &optional detail kind)
  "Record that SUBJECT was just opened, for the Spotter's recents. Deduped by LABEL —
   revisiting something should move it up the list, not add a second copy. KIND is the
   Lisp concept it is (:class, :function, …) so the row can be tinted like every other
   row; \"recent\" is a provenance, not a kind, and says nothing about what the thing is."
  (ignore-errors
    (setf *spotter-recents*
          (cons (list :label (string-downcase (princ-to-string label))
                      :detail (or detail "recent") :group "recent"
                      :kind kind :subject subject)
                (remove (string-downcase (princ-to-string label)) *spotter-recents*
                        :key (lambda (c) (getf c :label)) :test #'string=)))
    (when (> (length *spotter-recents*) +recents-kept+)
      (setf *spotter-recents* (subseq *spotter-recents* 0 +recents-kept+)))))

(defun spotter-filter (query candidates &optional (limit 200))
  "The CANDIDATES matching QUERY, best-first, capped at LIMIT. Match is a
   case-insensitive subsequence; rank is exact > prefix > word-boundary > plain, ties
   broken by shorter label then alphabetically. An empty QUERY returns all, sorted
   alphabetically (also capped)."
  (if (zerop (length query))
      ;; A fresh Spotter opens on your RECENTS, then everything else alphabetically.
      ;; With no query there is nothing to rank by, and "where was I" is the only
      ;; question an empty finder can usefully answer.
      (let* ((recent-labels (mapcar (lambda (c) (getf c :label)) *spotter-recents*))
             (rest (sort (remove-if (lambda (c) (member (getf c :label) recent-labels
                                                        :test #'string=))
                                    (copy-list candidates))
                         #'string-lessp :key (lambda (c) (getf c :label))))
             (sorted (append *spotter-recents* rest)))
        (if (> (length sorted) limit) (subseq sorted 0 limit) sorted))
      (let ((scored '()))
        (dolist (c candidates)
          (let ((s (spotter-score query (getf c :label))))
            (when s (push (cons s c) scored))))
        (let* ((ranked (sort scored
                             (lambda (a b)
                               (let ((sa (car a)) (sb (car b))
                                     (la (getf (cdr a) :label)) (lb (getf (cdr b) :label)))
                                 (cond ((/= sa sb) (< sa sb))
                                       ((/= (length la) (length lb)) (< (length la) (length lb)))
                                       (t (string-lessp la lb)))))))
               (result (mapcar #'cdr ranked)))
          (if (> (length result) limit) (subseq result 0 limit) result)))))

;;; ---- the two generic functions ------------------------------------------

(defgeneric present (subject)
  (:documentation "A VIEW of SUBJECT. Pure — no side effects. Drillable items
    carry the subject to (present ...) next. The (T) method is the inspector, so
    nothing is ever a dead end."))

(defgeneric commands-for (subject)
  (:documentation "The COMMANDs SUBJECT affords, by type. Pure."))

(defgeneric present-preview (subject)
  (:documentation "The VIEW of SUBJECT for the nav split's right-hand column — the
    look you get by MOVING the selection, as against PRESENT, the view you get by
    DRILLING in (doc/code-browser.org: preview = side, drill = vertical). The two are
    the same for almost everything, so the default is PRESENT itself. A subject whose
    full view is expensive or editable says otherwise: a file previews as its first
    lines, read-only, and opens as the whole file in an editor.")
  (:method (subject) (present subject)))

;;; ---- packages and modules: lists of definitions --------------------------

(defun exported-name-p (name d)
  "True when NAME is exported by the package DEFN D was read in — that package's API.
   Not merely \"external somewhere\": a method on PRINT-OBJECT names a symbol CL
   exports, and a DEFPACKAGE's keyword name is external in KEYWORD; neither is part
   of what the file's own package offers."
  (let ((home (and (symbolp name) (find-package (defn-package d)))))
    (and home (eq (symbol-package name) home)
         (eq (nth-value 1 (find-symbol (symbol-name name) home)) :external))))

(defun definition-items (keep-p &key group-of mark-exported)
  "Items for every recorded definition KEEP-P accepts — it is called with
   (NAME DEFN) and returns true to include that record. A generic function
   collapses to ONE row that drills into its own view (matrix + methods), so its
   methods do not clutter the list; everything else gets a row per DEFN record.
   Shared by the package view and the module view so the two look, sort and tint
   identically — the only difference between them is this predicate. GROUP-OF, when
   given, is called with NAME and returns the row's section (the package view's
   \"exported\" / \"internal\"). MARK-EXPORTED appends \" · exported\" to the detail of
   a row whose name the package it was read in exports — the module view's way of showing the API,
   since its rows are grouped by file, not by visibility. Every probe is guarded: this
   runs in PID 1, and one malformed entry must not break a list."
  (let ((items '()) (seen-gfs '()))
    (maphash
     (lambda (name defns)
       (dolist (d defns)
         (when (ignore-errors (funcall keep-p name d))
           (let ((group (and group-of (ignore-errors (funcall group-of name))))
                 (mark  (and mark-exported (ignore-errors (exported-name-p name d))
                             " · exported")))
             (if (and (ignore-errors (fboundp name))
                      (ignore-errors (typep (fdefinition name) 'generic-function)))
                 (unless (member name seen-gfs :test #'equal)
                   (push name seen-gfs)
                   (push (make-item :label (string-downcase (princ-to-string name))
                                    :detail (format nil "generic function~@[~a~]" mark)
                                    :kind :generic-function
                                    :group group :subject (fdefinition name))
                         items))
                 (push (make-item :label  (string-downcase (princ-to-string name))
                                  :detail (format nil "~(~a~)~@[~a~]" (defn-kind d) mark)
                                  :kind (defn-kind d) :group group
                                  :subject (subj-defn name (defn-kind d)))
                       items))))))
     *registry*)
    (sort items #'string< :key #'item-label)))

;;; A package is an INTERFACE as much as a bag of names: what it exports is the part
;;; other code may lean on, what it keeps internal is its own business, and the
;;; DEFPACKAGE form is where that line is drawn. A flat alphabetical list (what this
;;; view was until 2026-10-20) hid all three, so you could not tell the API from the
;;; helpers without reading the defpackage elsewhere. Now the view reads top-down
;;; like the package itself: the definition, what it builds on, then the exported
;;; names, then the internal ones — each a section the shell heads and rules off.

(defun package-definition-name (p)
  "The registry key of P's recorded DEFPACKAGE, or NIL (an SBCL package, or one made
   by MAKE-PACKAGE). Matched by NAME because the key is whatever symbol the form
   spelled — #:lol.json, :lol.examples — never one interned in P, and an uninterned
   one is only EQ to itself, so GETHASH on a fresh symbol would miss."
  (block found
    (maphash (lambda (name defns)
               (when (and (symbolp name)
                          (string= (symbol-name name) (package-name p))
                          (find :package defns :key #'defn-kind))
                 (return-from found name)))
             *registry*)))

(defun symbol-meaning (s)
  "(values KIND DETAIL) for an exported symbol with no recorded definition — a
   builtin, or a name exported for its slot, keyword or accessor. The first meaning
   wins: a row per symbol is enough to see the API; drilling shows all of it."
  (cond ((special-operator-p s)  (values :macro "special operator"))
        ((macro-function s)      (values :macro "macro"))
        ((and (fboundp s) (typep (fdefinition s) 'generic-function))
         (values :generic-function "generic function"))
        ((fboundp s)             (values :function "function"))
        ((find-class s nil)      (values :class "class"))
        ((member s lambda-list-keywords) (values nil "lambda-list keyword"))
        ((constantp s)           (values :constant "constant"))
        ((boundp s)              (values :variable "variable"))
        (t                       (values nil "symbol — nothing bound"))))

(defun package-header-items (p)
  "The package's own rows: its DEFPACKAGE (the source, when recorded), and the
   packages it uses, each drilling to that package."
  (let* ((key  (ignore-errors (package-definition-name p)))
         (nicks (package-nicknames p))
         (defn (if key
                   (make-item :label (format nil "defpackage ~(~a~)" (package-name p))
                              :detail (format nil "its definition~@[ · nicknames ~(~{~a~^, ~}~)~]"
                                              nicks)
                              :kind :package :group "package"
                              :subject (subj-defn key :package))
                   (make-item :label (format nil "~(~a~)" (package-name p))
                              :detail (format nil "no defpackage recorded — built into SBCL~@[ · nicknames ~(~{~a~^, ~}~)~]"
                                              nicks)
                              :kind :package :group "package"
                              :subject (subj-object p)))))
    (cons defn
          (mapcar (lambda (u) (make-item :label (format nil "uses ~(~a~)" (package-name u))
                                         :detail "its exports visible here"
                                         :kind :package :group "package" :subject u))
                  (package-use-list p)))))

(defun package-users-items (p)
  "The packages that use P, last in its view: COMMON-LISP is used by every package
   in the image, and forty rows above its API would bury it."
  (let ((users (sort (mapcar #'package-name (package-used-by-list p)) #'string<)))
    (mapcar (lambda (n) (make-item :label (string-downcase n) :detail "sees the exports"
                                   :kind :package
                                   :group (format nil "used by · ~d" (length users))
                                   :subject (find-package n)))
            users)))

(defmethod present ((p package))
  (flet ((exported-p (s)
           (eq (nth-value 1 (find-symbol (symbol-name s) p)) :external)))
    (let* ((recorded (definition-items
                         ;; home here, or homed elsewhere and re-exported from here
                         (lambda (name d)
                           (declare (ignore d))
                           (and (symbolp name)
                                (or (eq (symbol-package name) p) (exported-p name))))
                         :group-of (lambda (name)
                                     (if (exported-p name) "exported" "internal"))))
           (named (make-hash-table :test #'equal))
           (unrecorded '()))
      (dolist (i recorded) (setf (gethash (item-label i) named) t))
      ;; The exported list must be COMPLETE, or it does not answer "what is the API":
      ;; a builtin, an accessor, a name exported for a keyword argument has no record.
      ;; Internal symbols are not completed the same way — SBCL's packages hold
      ;; thousands, and an unrecorded internal is nothing you would browse.
      (do-external-symbols (s p)
        (let ((label (string-downcase (symbol-name s))))
          (unless (gethash label named)
            (multiple-value-bind (kind detail) (symbol-meaning s)
              (push (make-item
                     :label label
                     :detail (if (eq (symbol-package s) p)
                                 detail
                                 (format nil "~a · from ~(~a~)" detail
                                         (package-name (symbol-package s))))
                     :kind kind :group "exported"
                     :subject (if (eq kind :generic-function) (fdefinition s)
                                  (if kind (subj-defn s) s)))
                    unrecorded)))))
      (let* ((rows (sort (append recorded unrecorded) #'string< :key #'item-label))
             (exported (remove "exported" rows :key #'item-group :test-not #'string=))
             (internal (remove "internal" rows :key #'item-group :test-not #'string=)))
        ;; the section head carries the count, so the split reads at a glance
        (flet ((head (items name)
                 (let ((g (format nil "~a · ~d" name (length items))))
                   ;; an empty section still says so: "exports nothing" is an answer
                   (if items
                       (dolist (i items items) (setf (item-group i) g))
                       (list (make-item :label (format nil "(nothing ~a)" name)
                                        :group g))))))
          (make-view :title (format nil "package ~a" (package-name p))
                     :kind :list :subject p
                     :items (append (package-header-items p)
                                    (head exported "exported")
                                    (head internal "internal")
                                    (package-users-items p))))))))

;;; ---- modules: the browser's table of contents ----------------------------
;;; A flat package list answers "what exists"; it does not answer "where does
;;; this live". The registry already knows — LOAD-RECORDING stamps each DEFN
;;; with the file it came from — so grouping by module costs nothing but a
;;; predicate, and gives back the structure build.sh's LISP_SOURCES describes.

(defmethod present ((s subj-modules))
  "The module index — one row per source file, drilling into its definitions."
  (let ((mods (module-index)))
    (make-view
     :title "modules — every definition, by the file it came from"
     :kind :list :subject s
     :items (if mods
                (mapcar (lambda (e)
                          (destructuring-bind (cat . n) e
                            (make-item :label (string-downcase (symbol-name cat))
                                       :detail (format nil "~d definition~:p" n)
                                       :kind :package   ; a container, tinted like one
                                       :subject (subj-module cat))))
                        mods)
                (list (make-item :label "(no recorded modules)"
                                 :detail "nothing was loaded with load-recording"))))))

(defmethod present ((m subj-module))
  (let ((cat (subj-module-category m)))
    (make-view :title (format nil "module ~(~a~).lisp" cat)
               :kind :list :subject m
               :items (definition-items
                          (lambda (name d)
                            (declare (ignore name))
                            (eql (ignore-errors (category-of d :file)) cat))
                          :mark-exported t))))

;;; ---- a definition: its source (or reference, for a builtin) --------------

(defmethod present ((d subj-defn))
  (let ((src (source-of (subj-defn-name d) (subj-defn-kind d))))
    (multiple-value-bind (struct role)
        (and (null src) (null (subj-defn-kind d)) (structure-defining (subj-defn-name d)))
      (cond
        (src
         (make-view :title (format nil "~(~a~) ~a"
                                   (or (subj-defn-kind d) "definition")
                                   (qualified-name (subj-defn-name d)))
                    :kind :source :subject d
                    :text (if (listp src) (format nil "~{~a~^~%~%~}" src) src)))
        ;; a function our own DEFSTRUCT made (VIEW-KIND, MAKE-VIEW…): its definition
        ;; IS the defstruct, so show that — editable, Accept recompiles the struct
        ((and struct (source-of struct :struct))
         (present (subj-defn struct :struct)))
        (t
         (make-view :title (qualified-name (subj-defn-name d))
                    :kind :reference :subject d
                    :text (with-output-to-string (*standard-output*)
                            (when struct
                              (format t "~&; ~(~a~) is ~:[the accessor of slot~;the~] ~(~a~) of structure ~(~a~)~%"
                                      (subj-defn-name d) (keywordp role) role struct))
                            (show-reference (subj-defn-name d)))))))))

(defmethod commands-for ((d subj-defn))
  (let ((name (subj-defn-name d)))
    (remove nil
      (list
       ;; M-, not M-. — M-. is jump-to-definition (SLIME's meaning, and what the
       ;; shell actually binds). This command advertised M-. for Senders while the
       ;; shell used it for the jump, so the one key the status line named was the
       ;; one key that did something else.
       (when (fboundp name)
         (make-command :label "Senders" :key "M-," :surfaces '(:menu :key :halo)
                       :target (subj-xref :senders name)))
       (when (fboundp name)
         (make-command :label "Disassemble" :surfaces '(:menu)
                       :action (lambda () (disassemble name))))
       (make-command :label "Inspect" :key "C-c C-i" :surfaces '(:menu :halo)
                     :target name)))))                ; the symbol -> its cells

;;; ---- xref results: a list you can drill back into definitions ------------

(defmethod present ((x subj-xref))
  (let ((names (ecase (subj-xref-relation x)
                 (:senders   (senders   (subj-xref-name x)))
                 (:referrers (referrers (subj-xref-name x))))))
    (make-view :title (format nil "~(~a~) of ~(~a~)" (subj-xref-relation x) (subj-xref-name x))
               :kind :list :subject x
               :items (mapcar (lambda (n)
                                (make-item :label (string-downcase (princ-to-string n))
                                           :subject (subj-defn n)))
                              names))))

;;; ---- classes: the DAG + slots -------------------------------------------

(defmethod present ((c class))
  (let ((i (class-info (class-name c))))
    (make-view
     :title (format nil "~(~a~) ~a" (getf i :kind) (qualified-name (getf i :name)))
     :kind :class :subject c
     ;; labels stay within the font's coverage (file:../../doc/code-browser.org::#must-write-ourselves): the detail distinguishes
     ;; super- from sub-class, so no >255 arrow glyphs in the text.
     :items (append
             ;; the package its name lives in — the answer to "whose class is this?"
             (let ((pkg (symbol-package (class-name c))))
               (when pkg
                 (list (make-item :label (string-downcase (package-name pkg))
                                  :detail "the package its name is in"
                                  :group "package" :subject pkg))))
             ;; A condition IS a class, so it lands here — but the interesting half
             ;; of a condition is not its shape, it is who signals and who handles
             ;; it, and that is a different subject (file:../../doc/code-browser.org::#condition-system). Offer the door.
             (when (condition-class-p (class-name c))
               (list (make-item :label "signallers, handlers & restarts"
                                :detail "the condition's control flow"
                                :kind :condition :group "control flow"
                                :disposition :new-trail
                                :subject (subj-condition (class-name c)))))
             ;; allInstances. CLOS has no operator for this — the MOP knows everything
             ;; about a class except who its instances are, because nothing registers
             ;; them. A heap walk is the only way to ask, so the door lives here.
             (list (make-item :label "live instances"
                              :detail "every instance of this class in the heap"
                              :kind :class :group "control flow"
                              :disposition :new-trail
                              :subject (subj-instances (class-name c))))
             (mapcar (lambda (s) (make-item :label (string-downcase (princ-to-string s))
                                            :detail "superclass" :kind :class :group "superclasses"
                                            :subject (find-class s)))
                     (getf i :supers))
             (mapcar (lambda (s) (make-item :label (string-downcase (princ-to-string s))
                                            :detail "subclass" :kind :subclass :group "subclasses"
                                            :subject (find-class s)))
                     (getf i :subs))
             (mapcar (lambda (sl) (make-item :label (format nil "slot ~(~a~)" (getf sl :name))
                                             :detail (and (getf sl :readers) "has readers")
                                             :kind :slot :group "slots"))
                     (getf i :direct-slots))))))

;;; ---- conditions: the static face of the debugger (file:../../doc/code-browser.org::#condition-system, phase 4a) ----------
;;; The generic-function views answer "where do methods live" and "what actually
;;; runs". The condition view answers the two questions CODE CANNOT SHOW, because
;;; the condition system is control flow and control flow is invisible in a class:
;;; who SIGNALS this, and who HANDLES it. They are the exact analogues of Senders
;;; and Implementors, and model.lisp computes both by walking the registry's
;;; captured source. Everything here is a thin renderer over CONDITION-INFO.

(defun condition-group-items (entries group kind detail-fn)
  "ENTRIES (plists from CONDITION-SIGNALLERS / CONDITION-HANDLERS) as items in
   GROUP, each drilling to the definition it names."
  (mapcar (lambda (e)
            (make-item :label (format nil "~(~a~)~@[ ~a~]"
                                      (princ-to-string (getf e :name))
                                      ;; a method's specializer label, so two methods
                                      ;; of one generic function are told apart
                                      (getf e :label))
                       :detail (funcall detail-fn e)
                       :kind kind :group group
                       :subject (subj-defn (getf e :name) (getf e :kind))))
          entries))

(defmethod present ((s subj-condition))
  (let* ((type (subj-condition-name s))
         (i (condition-info type)))
    (if (null i)
        (make-view :title (format nil "~(~a~) ~c not a condition class"
                                  type (code-char #x2014))
                   :kind :list :subject s)
        (make-view
         ;; NOT "condition <name>" — that is exactly what (present (c class)) titles
         ;; ITS view, since CLASS-KIND reports a condition class as :condition. Two
         ;; different views of the same type with the same header is a way to get lost
         ;; one drill in. The " — " gloss also shortens cleanly for the tab strip.
         :title (format nil "~(~a~) ~c signallers, handlers & restarts"
                        (getf i :name) (code-char #x2014))
         :kind :list :subject s
         :items
         (append
          ;; --- anatomy: it IS a class, so say so and offer the class view ------
          (list (make-item :label (string-downcase (princ-to-string (getf i :name)))
                           :detail (or (getf i :report) "the condition class + its DAG")
                           :kind :condition :group "anatomy"
                           :subject (find-class (getf i :name) nil)))
          (mapcar (lambda (n)
                    (make-item :label (string-downcase (princ-to-string n))
                               :detail "supertype" :kind :condition :group "anatomy"
                               :subject (find-class n nil)))
                  (getf i :supers))
          (mapcar (lambda (n)
                    (make-item :label (string-downcase (princ-to-string n))
                               :detail "subtype" :kind :condition :group "anatomy"
                               :subject (find-class n nil)))
                  (getf i :subs))
          (mapcar (lambda (sl)
                    (make-item :label (format nil "slot ~(~a~)" (getf sl :name))
                               :detail (let ((r (getf sl :readers)))
                                         (and r (format nil "reader ~(~a~)" (first r))))
                               :kind :slot :group "anatomy"))
                  (getf i :direct-slots))
          ;; --- signallers: the analogue of Senders -----------------------------
          (or (condition-group-items
               (getf i :signallers) "signallers" :function
               (lambda (e) (format nil "signals ~(~a~)" (getf e :type))))
              (list (make-item :label "(nobody in this image signals it)"
                               :group "signallers")))
          ;; --- handlers: the analogue of Implementors --------------------------
          (or (condition-group-items
               (getf i :handlers) "handlers" :function
               (lambda (e) (format nil "handles ~(~a~)" (getf e :type))))
              (list (make-item :label "(nobody in this image handles it)"
                               :group "handlers")))
          ;; --- restarts: what a signaller stands inside ------------------------
          (or (mapcar (lambda (e)
                        (make-item :label (string-downcase (princ-to-string (getf e :name)))
                                   :detail (format nil "in ~(~a~)" (getf e :in))
                                   :kind :restart :group "restarts"
                                   :subject (subj-defn (getf e :in))))
                      (getf i :restarts))
              (list (make-item :label "(no restart-case around a signalling site)"
                               :group "restarts")))
          ;; --- and the honest footnote ----------------------------------------
          (list (make-item
                 :label "static approximation — the live debugger is the authority"
                 :detail "lexical scan of recorded source; SBCL's own source is not shipped"
                 :group "note")))))))

(defmethod commands-for ((s subj-condition))
  (let ((type (subj-condition-name s)))
    (remove nil
      (list (make-command :label "Class view" :surfaces '(:menu :halo)
                          :target (find-class type nil))
            (make-command :label "Signal it" :surfaces '(:menu)
                          :action (lambda () (signal type)))))))

;;; ---- generic functions: methods, coverage, combination ------------------

(defun specializer-text (spec)
  "SPECIALIZER-LABEL (registry.lisp) in the browser's lowercase — for DISPLAY, where
   the matching labels are upper. Binding *PRINT-CASE* rather than STRING-DOWNCASEing
   the result is the difference between lowering a symbol's name and lowering the
   contents of a string the method dispatches on."
  (let ((*print-case* :downcase)) (specializer-label spec)))

(defun qualifier-text (qual)
  "QUALIFIER-LABEL in the browser's lowercase — see SPECIALIZER-TEXT."
  (let ((*print-case* :downcase)) (qualifier-label qual)))

(defun specializer-tuple-text (specs)
  "A specializer tuple as \"(missile ship)\" / \"((eql :hull-breach) t t t)\"."
  (format nil "(~{~a~^ ~})" (mapcar #'specializer-text specs)))

(defun method-tuple-label (m)
  "A method as its qualifiers + specializer tuple, e.g. \":around (button surface)\"."
  (format nil "~@[~{~a ~}~]~a"
          (mapcar #'qualifier-text (getf m :qualifiers))
          (specializer-tuple-text (getf m :specializers))))

(defun format-matrix (m)
  "Render dispatch-matrix data (model.lisp) as a monospace grid / degraded list."
  (with-output-to-string (s)
    (ecase (getf m :mode)
      (:matrix
       (let* ((rows (getf m :rows)) (cols (getf m :cols)) (cells (getf m :cells))
              (rowlab (mapcar #'specializer-text rows))
              (collab (mapcar #'specializer-text cols))
              (rw (reduce #'max rowlab :key #'length :initial-value 6))
              (cw (max 3 (reduce #'max collab :key #'length :initial-value 3))))
         (format s "dispatch matrix — ~(~a~)~%arg ~d (rows) x arg ~d (cols)~%~%"
                 (getf m :name) (getf m :row-pos) (getf m :col-pos))
         (format s "~va | ~{~va~^ ~}~%" rw "" (mapcan (lambda (c) (list cw c)) collab))
         (format s "~a-+-~a~%" (make-string rw :initial-element #\-)
                 (make-string (+ (* cw (length cols)) (max 0 (1- (length cols))))
                              :initial-element #\-))
         (loop for rl in rowlab for rowcells in cells do
           (format s "~va | ~{~va~^ ~}~%" rw rl
                   (mapcan (lambda (cell)
                             (list cw (if cell (princ-to-string (length cell)) ".")))
                           rowcells)))
         (format s "~%counts are primary methods; . is a gap (no method for that~%")
         (format s "tuple). :around / :before / :after show in the effective method.~%")))
      (:list
       (format s "~(~a~) dispatches on one argument — the ordered method list:~%~%"
               (getf m :name))
       (dolist (mi (getf m :methods)) (format s "  ~a~%" (method-tuple-label mi))))
      (:multi
       (format s "~(~a~) dispatches on ~d arguments — full specializer tuples:~%~%"
               (getf m :name) (length (getf m :active)))
       (dolist (mi (getf m :methods)) (format s "  ~a~%" (method-tuple-label mi)))))))

(defun format-onion (o)
  "Render an effective-method-onion (model.lisp) as text; indentation is the call
   stack — :around wraps the core, which runs :before, the primary call-next-method
   chain, then :after."
  (with-output-to-string (s)
    (format s "effective method — ~(~a~) (~{~(~a~)~^ ~})~%" (getf o :name) (getf o :on))
    (format s "~a~%~%"
            (if (getf o :definitive-p)
                "classes fully decide this call."
                "an eql method might also apply — classes alone can't decide."))
    (flet ((emit (indent list &optional arrows)
             (loop for m in list for i from 0 do
               (format s "~a~a~a~%" (make-string indent :initial-element #\Space)
                       (if (and arrows (plusp i)) "-> " "") (method-tuple-label m)))))
      (let ((around (getf o :around)) (before (getf o :before))
            (primary (getf o :primary)) (after (getf o :after)))
        (if around
            (progn (format s ":around   outermost first, wraps everything~%")
                   (emit 6 around)
                   (format s "  |  call-next-method reaches the core~%"))
            (format s ":around   (none)~%"))
        (format s "core~%")
        (format s "  :before   most-specific first, all run~%")
        (if before (emit 6 before) (format s "      (none)~%"))
        (format s "  primary   the call-next-method chain (inward)~%")
        (if primary (emit 6 primary t) (format s "      (NO applicable primary method)~%"))
        (format s "  :after    least-specific first, all run~%")
        (if after (emit 6 after) (format s "      (none)~%"))))))

(defmethod present ((s subj-matrix))
  (let ((m (dispatch-matrix (subj-matrix-name s))))
    ;; A true 2-axis grid becomes a CLICKABLE :matrix view — the shell renders the
    ;; cells and a click drills the effective-method onion for that (row,col) class
    ;; pair. A degraded (0/1/3+ axis) matrix has no grid to click, so it stays text.
    (if (eq (getf m :mode) :matrix)
        (make-view :title (format nil "matrix ~(~a~)" (subj-matrix-name s))
                   :kind :matrix :subject s :data m
                   :text (format-matrix m))          ; text kept as the fallback body
        (make-view :title (format nil "matrix ~(~a~)" (subj-matrix-name s))
                   :kind :reference :subject s
                   :text (format-matrix m)))))

(defun onion-phase (m)
  "Which phase of the combination M belongs to: \"around\" / \"before\" / \"primary\"
   / \"after\". Used as the row's GROUP, so the onion renders as four ruled bands in
   execution order — the waterfall the view is trying to show."
  (case (first (getf m :qualifiers))
    (:around "around")
    (:before "before")
    (:after  "after")
    (t       "primary")))

(defun onion-role (m &optional invoked)
  "A one-line note on WHEN M runs. INVOKED marks the ONE primary the call actually
   enters — the others in the chain run only if it calls CALL-NEXT-METHOD, which is a
   choice, not a certainty. Saying so is the difference between a list of candidates
   and a picture of what happens."
  (case (first (getf m :qualifiers))
    (:around "wraps the call")
    (:before "runs first")
    (:after  "runs last")
    (t (if invoked
           "THE call — the most specific primary"
           "next in the chain, only if call-next-method"))))

(defmethod present ((s subj-onion))
  "The effective method for one argument tuple, as a BROWSABLE LIST in execution order
   (:around → :before → primary → :after). Each row drills to that method's own source
   (subj-method — editable when it is ours), and the nav split previews it on the right,
   so the combination and each participant's code are visible together."
  (let* ((o    (apply #'effective-method-onion (subj-onion-name s) (subj-onion-tuple s)))
         (name (getf o :name))
         (items '()))
    (flet ((add (m &optional invoked)
             (push (make-item :label (method-tuple-label m)
                              :detail (onion-role m invoked)
                              :kind :method
                              :group (onion-phase m)
                              :subject (subj-method name (getf m :qualifiers)
                                                    (getf m :specializers)))
                   items)))
      (dolist (m (getf o :around))  (add m))
      (dolist (m (getf o :before))  (add m))
      ;; the primaries come most-specific-first, so the FIRST one is the method the
      ;; call actually enters; the rest are reachable only through call-next-method
      (loop for m in (getf o :primary) for first = t then nil do (add m first))
      (dolist (m (getf o :after))   (add m))
      ;; The RETURN leg. An :around method is the only layer that runs TWICE — once on
      ;; the way in and once on the way out, around its own call-next-method — and a
      ;; list that shows it once cannot say so. The design mock-up ("Generic functions & methods") draws the same
      ;; closing row. Outermost-last on the way out, so the order really is a loop.
      (dolist (m (reverse (getf o :around)))
        (push (make-item :label (method-tuple-label m)
                         :detail "resumes here, after everything inside it returned"
                         :kind :method
                         :group "unwind"
                         :subject (subj-method name (getf m :qualifiers)
                                               (getf m :specializers)))
              items)))
    (make-view
     :title (format nil "effective ~(~a~) ~a~@[ ~c ~d combine~]"
                    name (specializer-tuple-text (subj-onion-tuple s)) (code-char #xB7)
                    (let ((n (+ (length (getf o :around)) (length (getf o :before))
                                (length (getf o :primary)) (length (getf o :after)))))
                      (and (plusp n) n)))
     :kind :list :subject s
     ;; open focused on the PRIMARY (what actually runs) — it sits after the :around and
     ;; :before layers, so its row index is however many of those there are.
     :sel (+ (length (getf o :around)) (length (getf o :before)))
     :items (or (nreverse items)
                (list (make-item :label "(no applicable primary method)"
                                 :detail (if (getf o :definitive-p) "classes decide"
                                             "an eql method might still apply")))))))

(defmethod present ((m subj-method))
  "One method of a generic function, as its OWN source — the exact defmethod for this
   specialised case. When we captured that source it is an EDITABLE :source pane (like
   any other definition — C-c C-c Accept recompiles just this method); when we did not
   (a builtin or inherited method) it falls back to the read-only effective method for
   its tuple, so a method row is never a dead end."
  (let* ((name  (subj-method-name m))
         (specs (subj-method-specializers m))
         (quals (subj-method-qualifiers m))
         (src   (method-source name quals specs))
         (title (format nil "method ~(~a~) ~@[~a ~]~a"
                        name (and quals (qualifier-text (first quals)))
                        (specializer-tuple-text specs))))
    (if src
        (make-view :title title :kind :source :subject m :text src)
        (make-view :title title :kind :reference :subject m
                   :text (or (ignore-errors
                              (format-onion (apply #'effective-method-onion name specs)))
                             (format nil "~a~%~%(no captured source for this method)" title))))))

(defun accept-target (subject)
  "The (values NAME KIND LABEL) that ACCEPT needs to file a pane's edited source back
   into the registry — for a subj-defn or a subj-method. The edited form is still
   authoritative (accept-source re-derives these from it); these are the fallbacks and,
   for a method, the specializer LABEL that keeps Accept on the right method."
  (typecase subject
    (subj-method (values (subj-method-name subject) :method
                         (method-source-label (subj-method-qualifiers subject)
                                              (subj-method-specializers subject))))
    (subj-defn   (values (subj-defn-name subject) (subj-defn-kind subject) nil))
    (t           (values nil nil nil))))

(defmethod present ((gf generic-function))
  (let* ((name (sb-mop:generic-function-name gf))
         (methods (methods-of name)))
    (make-view
     :title (format nil "generic-function ~a" (qualified-name name))
     :kind :generic :subject gf
     ;; the dispatch matrix (coverage) on top; then each method — drilling one opens
     ;; that method's OWN source (the defmethod for its specialised case).
     :items (list*
             (make-item :label "dispatch matrix"
                        :detail (format nil "~d method~:p" (length methods))
                        :disposition :new-trail
                        :subject (subj-matrix name))
             (append
              ;; a GF with a stage (file:../../doc/code-browser.org::#stage-dispatch-happening-done) offers it right under the matrix: the matrix
              ;; says which pairs HAVE a rule, the stage shows the rules running.
              (let ((stage (and *stage-subject-fn* (funcall *stage-subject-fn* name))))
                (when stage
                  (list (make-item :label "stage"
                                   :detail "the instances, moving — dispatch made visible"
                                   :disposition :new-trail
                                   :subject stage))))
              (list (make-item :label "definition source"
                               :detail "the defgeneric form"
                               :subject (subj-defn name :generic)))
              (mapcar (lambda (m)
                        (make-item
                         :label (method-tuple-label m)
                         :detail (if (getf m :source) "specialised method" "method (no source)")
                         :kind :method
                         :subject (subj-method name (getf m :qualifiers) (getf m :specializers))))
                      methods))))))

;;; ---- the Workspace: a scratch buffer with the editor's hands (file:../../doc/code-browser.org::#workspace-scratch-buffer-editor) --------

(defmethod present ((s subj-workspace))
  (make-view
   :title "workspace" :kind :workspace :subject s
   :text ";; Workspace -- a Lisp scratch buffer. Put point after a form, then a verb.
;; SuperL-Space finds anything (the Spotter); SuperL-? lists every key.
;; New here? SuperL-Space, then tour: this system's own code, stop by stop.

;; C-x C-e  Do it: the value shows in the status line.
(+ 1 2)

;; C-c C-c  define it, live (it joins the change set); then
;; C-c C-p  Print it: the result is woven into the buffer, under the form.
(defun greet (who) (list :hello who))
(greet \"lisp\")

;; C-c C-d  Debug it: STEER signals inside a RESTART-CASE -- pick a way out.
(lol.examples:launch)

;; C-c C-i  Inspect it on a subject opens its view: COLLIDE's stage, dispatch
;; happening. Space pauses; s a m t spawn; w opens a Workspace beside it.
(lol.stage:subj-stage 'lol.examples:collide)

;; C-c C-i  Inspect it: a SECOND PROCESS sends a view, not pixels -- its pid
;; is not the supervisor's. The live one keeps changing with no key pressed.
(subj-worker :self)
(subj-live :ticker)

;; C-c C-i  a closure: its captures are FIELDS; START is INCF-d, so settable. Then its COMPILE-d twin.
(lol.examples:make-counter 10 2)
(funcall (compile nil '(lambda (start step) (lambda (&optional (n 1)) (incf start (* step n))))) 10 2)
"))

(defmethod present ((s subj-change-set))
  "The change set: every definition Accepted this session — EDITED or newly DEFINED —
   each drilling to its (now current) source. Empty until you Accept something."
  (let ((changes (changed-definitions)))
    (make-view
     :title "change set — definitions accepted this session"
     :kind :list :subject s
     :items (if changes
                (mapcar (lambda (entry)
                          (destructuring-bind (name n born) entry
                            (make-item :label (string-downcase (princ-to-string name))
                                       ;; a definition can be both: written from scratch
                                       ;; this session and then edited again.
                                       :detail (cond ((and born (plusp n))
                                                      (format nil "new this session · ~d revision~:p" n))
                                                     (born "new this session")
                                                     (t (format nil "~d prior version~:p" n)))
                                       :kind (when born :method)
                                       :subject (subj-defn name))))
                        changes)
                (list (make-item
                       :label "(nothing accepted yet)"
                       :detail "C-c C-c Accepts — an edit in a source pane, or a new definition in the Workspace"))))))

(defun one-line (value)
  "VALUE printed short and on ONE line, for a view's detail column. Newlines become
   spaces because the console font draws an out-of-range character as a box, and a
   captured source form is full of them — a row that reads `(LAMBDA (&KEY X)[]' is
   worse than one that reads across. Truncation elsewhere in the browser uses `..',
   ASCII, for the same reason: the kernel VT font covers 255 glyphs and no more."
  (let ((*print-length* 6) (*print-level* 3))
    (substitute #\Space #\Newline (format nil "~s" value))))

;;; ---- functions: a closure is a record, and its captures are its fields ----
;;; Without this a function is a dead end — two inert rows reading #<FUNCTION FOO>
;;; and FUNCTION. That is the wrong answer in a Lisp: a closure is a record whose
;;; fields are the variables it closed over, and half of those are writable (the
;;; ones something assigns to live in a VALUE-CELL; see model.lisp's
;;; CLOSURE-CAPTURES). Drilling a capture opens its value; C-c C-c on one edits the
;;; state of a live abstraction, which is the Lisp Machine's locative move applied
;;; to the object type most tooling shows nothing for at all.
;;;
;;; GENERIC-FUNCTION has its own, more specific method above, so it keeps the
;;; dispatch-matrix view and never lands here.

(defmethod present ((f function))
  (let* ((places (inspect-places f))
         (src-name (function-source-name f))
         ;; the capture rows are exactly those whose label is a string ("capture N");
         ;; the identity rows (:name, :lambda-list …) are keyword-labelled
         (captures (remove-if-not (lambda (p) (stringp (getf p :label))) places))
         (fields   (remove-if     (lambda (p) (stringp (getf p :label))) places)))
    (make-view
     :title (format nil "function ~(~a~)"
                    (let ((*print-length* 4) (*print-level* 2))
                      (princ-to-string
                       (abbreviate-fun-name
                        (or (ignore-errors (sb-kernel:%fun-name f)) f)))))
     :kind :inspector :subject f
     :items
     (append
      (mapcar (lambda (p)
                (make-item :label (format nil "~s" (getf p :label))
                           ;; :NAME is abbreviated for DISPLAY only — drilling the row
                           ;; still opens the true name, path and all.
                           :detail (one-line (if (eq (getf p :label) :name)
                                                 (abbreviate-fun-name (getf p :value))
                                                 (getf p :value)))
                           :group "identity"
                           :edit (getf p :set)
                           :subject (getf p :value)))
              fields)
      ;; One row per closed-over variable. The DETAIL says whether it is a place,
      ;; because "you may edit this one but not that one" is not guessable from the
      ;; value — it depends on whether the ORIGINAL CODE ever assigned to it.
      (mapcar (lambda (p)
                (make-item :label (getf p :label)
                           :detail (format nil "~a~a" (one-line (getf p :value))
                                           (if (getf p :set) "   (settable)" ""))
                           :kind :slot
                           :group (if captures "captures (closed-over variables)" nil)
                           :edit (getf p :set)
                           :subject (getf p :value)))
              captures)
      ;; The doors out. SOURCE is the one that stops the drill dead-ending: an
      ;; anonymous closure records its birthplace as (LAMBDA (…) :IN MAKE-COUNTER),
      ;; so FUNCTION-SOURCE-NAME recovers the enclosing DEFUN and the registry has
      ;; its text — which means M-. and C-c C-c work on a closure you found by
      ;; drilling, not just on a name you typed.
      (when src-name
        (list (make-item :label "source" :detail (format nil "the definition of ~(~a~)" src-name)
                         :kind :function :group "doors" :disposition :new-trail
                         :subject (subj-defn src-name))
              (make-item :label "senders" :detail (format nil "who calls ~(~a~)" src-name)
                         :kind :function :group "doors" :disposition :new-trail
                         :subject (subj-xref :senders src-name))))
      (list (make-item :label "disassembly" :detail "the machine code under it"
                       :group "doors" :disposition :new-trail
                       :subject (subj-disassembly f))
            (make-item :label "why is this alive?" :detail "the path from a GC root"
                       :group "doors" :disposition :new-trail
                       :subject (subj-retention f)))))))

(defmethod commands-for ((f function))
  (list (make-command :label "Apply it..." :key "C-c C-a" :surfaces '(:menu :halo :key)
                      :target f)
        (make-command :label "Evaluate in context..." :key "C-c C-e"
                      :surfaces '(:menu :palette :key) :target f)
        (make-command :label "Why is this alive?" :surfaces '(:menu)
                      :target (subj-retention f))))

;;; ---- the inspector's powers: instances, retention, disassembly -----------

(defmethod present ((s subj-instances))
  "Every live instance of a class — Smalltalk's allInstances, which CLOS cannot do
   without a heap walk because instances are not registered anywhere."
  (let* ((name (subj-instances-class-name s))
         (found (all-instances name)))
    (make-view
     :title (format nil "instances of ~(~a~)" name)
     :kind :list :subject s
     :items (if found
                (mapcar (lambda (o)
                          (make-item :label (let ((*print-length* 4) (*print-level* 2))
                                              (format nil "~s" o))
                                     :detail "a live instance"
                                     :kind :class
                                     :subject o))
                        found)
                (list (make-item :label "(no live instances)"
                                 :detail "nothing of this class is reachable in dynamic space"))))))

(defmethod present ((s subj-retention))
  "The chain from a GC root down to the object — the modern inspector's best power,
   and the one SBCL does better than a Lisp Machine did. Every hop is itself drillable,
   so 'why is this alive' lands you in the structure that is keeping it alive."
  (let* ((obj (subj-retention-object s))
         (hops (retention-path obj)))
    (make-view
     :title (let ((*print-length* 3) (*print-level* 2))
              (format nil "why is ~s alive?" obj))
     :kind :list :subject s
     :items (if hops
                (loop for hop in hops
                      for i from 0
                      collect (make-item
                               :label (getf hop :label)
                               :detail (if (getf hop :index)
                                           (format nil "hop ~d — holds it in slot ~a"
                                                   i (getf hop :index))
                                           (format nil "hop ~d — a root" i))
                               :group "from the root down"
                               :subject (getf hop :object)))
                (list (make-item :label "(no path found)"
                                 :detail "unreachable, or the search was interrupted"))))))

(defmethod present ((s subj-disassembly))
  "The machine code under a function — Genera's 'show me the representation', which is
   didactic here above all: an inspector that cannot show you the instructions cannot
   explain a bug that lives in them. Rides the existing :reference text pane."
  (let ((f (subj-disassembly-function s)))
    (make-view
     :title (format nil "disassembly of ~(~a~)"
                    (let ((*print-length* 4) (*print-level* 2))
                      (princ-to-string
                       (abbreviate-fun-name
                        (or (ignore-errors (sb-kernel:%fun-name f)) f)))))
     :kind :reference :subject s
     :text (or (ignore-errors
                 (with-output-to-string (out)
                   (let ((*standard-output* out)) (disassemble f))))
               "(disassembly unavailable)"))))

;;; ---- the T fallback: the inspector. NOTHING is a dead end ----------------

(defun inspector-view (x &key (subject x) raw)
  "The field-by-field view of X. Each row drills into its VALUE — and, where the field
   is a real place, carries the setter that writes a new one back (INSPECT-PLACES). So
   the inspector is a view of LOCATIONS, not just of contents, which is what lets the
   shell offer to change one. RAW (the SUBJ-OBJECT reading) keeps drilling AS OBJECTS:
   once you asked for the instance, a field holding a pane opens that pane's fields,
   not the screen the pane draws."
  (make-view :title (format nil "~:[~;inspect ~]~a" raw (object-title x))
             :kind :inspector :subject subject
             :items (mapcar (lambda (p)
                              (make-item :label  (format nil "~s" (getf p :label))
                                         :detail (let ((*print-length* 6) (*print-level* 3))
                                                   (format nil "~s" (getf p :value)))
                                         :edit (getf p :set)
                                         :subject (if raw   ; drill the value
                                                      (inspect-subject (getf p :value))
                                                      (getf p :value))))
                            (inspect-places x))))

(defmethod present ((x t))
  "The inspector, and the reason nothing is ever a dead end."
  (inspector-view x))

(defmethod present ((s subj-object))
  (inspector-view (subj-object-value s) :subject s :raw t))

(defmethod commands-for ((x t))
  "What ANY object affords. `Evaluate in context' is the important one: it is the
   Smalltalk inspector's code pane, and it turns this fixed list into an open one —
   anything we did not build a command for, you can type. See model.lisp's
   EVAL-IN-CONTEXT and doc/inspector-history.org."
  (list (make-command :label "Inspect" :key "C-c C-i" :surfaces '(:menu :halo)
                      :target (inspect-subject x))
        (make-command :label "Evaluate in context..." :key "C-c C-e"
                      :surfaces '(:menu :palette :key) :target x)
        (make-command :label "Why is this alive?" :surfaces '(:menu :palette)
                      :target (subj-retention x) :disposition :new-trail)))

(defmethod commands-for ((s subj-object))
  "The instance's commands, plus the way back to what it normally shows."
  (let ((x (subj-object-value s)))
    (list (make-command :label "Open its view" :surfaces '(:menu :palette)
                        :target x :disposition :in-place)
          (make-command :label "Evaluate in context..." :key "C-c C-e"
                        :surfaces '(:menu :palette :key) :target s)
          (make-command :label "Why is this alive?" :surfaces '(:menu :palette)
                        :target (subj-retention x) :disposition :new-trail))))

;;; ---- REPL demo: render a view (and its commands) as text -----------------

(defun show-view (subject)
  "Print (present subject) — the headless proof that the protocol works: a title,
   the drillable items, and the commands the subject affords."
  (let ((v (present subject)) (cmds (commands-for subject)))
    (format t "~&== ~a   [~(~a~)]~%" (view-title v) (view-kind v))
    (when (view-text v)
      (let ((tx (view-text v)))
        (format t "~a~@[…~]~%" (subseq tx 0 (min 240 (length tx))) (> (length tx) 240))))
    (dolist (it (view-items v))
      (format t "   • ~a~@[  ~a~]~@[   → ~a~]~%"
              (item-label it) (item-detail it)
              (and (item-subject it)
                   (if (eq (item-disposition it) :in-place) "drill"
                       (format nil "open ~(~a~)" (item-disposition it))))))
    (when cmds
      (format t "   commands: ~{~a~^  ~}~%"
              (mapcar (lambda (c) (format nil "[~a~@[ ~a~] →~(~a~)]"
                                          (command-label c) (command-key c)
                                          (command-disposition c)))
                      cmds)))
    (finish-output)
    v))
