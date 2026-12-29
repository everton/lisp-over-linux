;;;; git-test.lisp — host test for src/files/git.lisp against the real shell drawn
;;;; headless and the build host's git, on a scratch repository.
;;;;
;;;;   sbcl --script tests/host/git-test.lisp

(defvar cl-user::*render-frame-library* t)
(load (merge-pathnames "../../tools/render-frame.lisp" (make-pathname :directory (pathname-directory *load-truename*))))

(in-package :cl-user)

(defvar *fails* 0)
(defvar *checks* 0)
(defun check (name ok)
  (incf *checks*)
  (format t "~&  ~70a ~:[FAIL~;PASS~]~%" name ok)
  (unless ok (incf *fails*)))

(let ((*load-verbose* nil))
  (handler-bind ((warning #'muffle-warning))
    (load (merge-pathnames "src/graphics/fb.lisp" *root-dir*))
    (load (merge-pathnames "src/browser/fb-browser.lisp" *root-dir*))
    (load (merge-pathnames "src/files/git.lisp" *root-dir*))))

(format t "~&== reading git's porcelain ==~%")
(let* ((z (string (code-char 0)))
       (st (parse-git-status
            (concatenate 'string
                         "# branch.oid 0123" z "# branch.head main" z "# branch.upstream origin/main" z
                         "# branch.ab +2 -1" z
                         "1 M. N... 100644 100644 100644 aaa bbb staged.lisp" z
                         "1 .M N... 100644 100644 100644 aaa aaa dir/with space.lisp" z
                         "2 R. N... 100644 100644 100644 aaa aaa R100 new.lisp" z "old.lisp" z
                         "u UU N... 100644 100644 100644 100644 a b c both.lisp" z
                         "? untracked.txt" z))))
  (check "the branch, upstream, ahead/behind"
         (and (equal (getf st :branch) "main") (equal (getf st :upstream) "origin/main")
              (eql (getf st :ahead) 2) (eql (getf st :behind) 1)))
  (let ((e (getf st :entries)))
    (check "five entries" (= 5 (length e)))
    (check "a staged change" (equal (getf (first e) :xy) "M."))
    (check "a path with a space" (equal (getf (second e) :path) "dir/with space.lisp"))
    (check "a rename keeps its old path" (and (equal (getf (third e) :path) "new.lisp")
                                              (equal (getf (third e) :orig) "old.lisp")))
    (check "an unmerged file" (and (getf (fourth e) :unmerged) (equal (getf (fourth e) :path) "both.lisp")))
    (check "an untracked one" (equal (getf (fifth e) :xy) "??"))))
(let ((log (parse-git-log (format nil "abc~ca~cAda~c2 days ago~cfirst~c~%def~cd~cAda~cnow~csecond~c"
                                  (code-char 0) (code-char 0) (code-char 0) (code-char 0) (code-char #x1e)
                                  (code-char 0) (code-char 0) (code-char 0) (code-char 0) (code-char #x1e)))))
  (check "the log: two commits, fields in place"
         (and (= 2 (length log)) (equal (getf (second log) :subject) "second")
              (equal (getf (first log) :when) "2 days ago"))))

(format t "~&== a real repository ==~%")
(defvar *repo* (format nil "/tmp/lol-git-test-~d/" (sb-unix:unix-getpid)))
(ensure-directories-exist *repo*)
(defun sh (cmd) (zerop (sb-ext:process-exit-code
                        (sb-ext:run-program "/bin/sh" (list "-c" cmd) :directory *repo* :output nil :error nil))))
(sh "git init -q -b main && git config user.name Tester && git config user.email t@example.invalid")
(sh "printf '(defun a () 1)\\n' > a.lisp && git add a.lisp && git commit -q -m 'first: a'")
(sh "printf '(defun a () 2)\\n' > a.lisp && printf 'new\\n' > b.txt")

(set-browser-font
 (open-browser-font (list "/usr/share/fonts/truetype/dejavu/DejaVuSansMono.ttf")
                    (merge-pathnames "initramfs/cozette.lolf" *root-dir*)))
(check "the work tree's top" (equal (git-work-tree (concatenate 'string *repo* "")) *repo*))
(defun groups (v) (mapcar (lambda (i) (cons (item-group i) (item-label i))) (view-items v)))
(let ((v (present (subj-git-repo *repo*))))
  (check "the title names the branch" (search "main" (view-title v)))
  (check "a.lisp changed, not staged" (member '("changed, not staged" . "a.lisp") (groups v) :test #'equal))
  (check "b.txt untracked" (member '("untracked" . "b.txt") (groups v) :test #'equal))
  (check "the first commit listed" (find-if (lambda (g) (and (equal (car g) "recent commits")
                                                             (search "first: a" (cdr g))))
                                            (groups v))))
(let ((d (present (subj-git-diff *repo* "a.lisp" nil))))
  (check "its diff, coloured as a diff" (and (eq (view-syntax d) :diff) (search "+(defun a () 2)" (view-text d))))
  (check "added green, removed red, hunk in the accent"
         (and (eql (cddr (first (diff-runs nil 0 "+x"))) (concept-color :method))
              (eql (cddr (first (diff-runs nil 0 "-x"))) (concept-color :condition))
              (eql (cddr (first (diff-runs nil 0 "@@ -1 +1 @@"))) *ui-accent*)
              (eql (cddr (first (diff-runs nil 0 "--- a/a.lisp"))) lol.textview::*c-comment*))))
(open-environment (subj-git-repo *repo*))
(setf *world* (make-desk 1280 720))
(let ((pane (current-pane)))
  (flet ((select (group label)
           (let ((i (position-if (lambda (it) (and (equal (item-group it) group) (equal (item-label it) label)))
                                 (view-items (pane-view pane)))))
             (when i (setf (pane-sel pane) i))
             i))
         (k (key) (subject-key (pane-subject pane) pane key 0)))
    (check "s on a changed file stages it"
           (and (select "changed, not staged" "a.lisp") (k #\s)
                (member '("staged (s/u)" . "a.lisp") (groups (pane-view pane)) :test #'equal)))
    (check "s on an untracked file adds it"
           (and (select "untracked" "b.txt") (k #\s)
                (member '("staged (s/u)" . "b.txt") (groups (pane-view pane)) :test #'equal)))
    (check "u unstages" (and (select "staged (s/u)" "b.txt") (k #\u)
                             (member '("untracked" . "b.txt") (groups (pane-view pane)) :test #'equal)))
    (check "the staged diff" (search "+(defun a () 2)" (view-text (present (subj-git-diff *repo* "a.lisp" t)))))
    ;; c asks for the message in the minibuffer; answer it as Enter would
    (k #\c)
    (check "c asks for a message" (and *minibuffer* t))
    (let ((done (mb-on-done *minibuffer*))) (setf *minibuffer* nil) (funcall done "second: a returns 2"))
    (check "the commit is made" (search "second: a returns 2" (git-ok *repo* "log" "-1" "--format=%s")))
    (check "and the view shows it" (find-if (lambda (g) (search "second: a returns 2" (cdr g)))
                                            (groups (pane-view pane))))
    (check "the status line says so" (search "second" *browser-status*))))
(let* ((hash (string-trim '(#\Newline) (git-ok *repo* "rev-parse" "HEAD")))
       (v (present (subj-git-commit *repo* hash "second"))))
  (check "a commit: git show, as a diff" (and (eq (view-syntax v) :diff) (search "-(defun a () 1)" (view-text v)))))
(check "not a repository: said, not raised"
       (stringp (progn (open-git-repo "/") *browser-status*)))

(sb-ext:delete-directory *repo* :recursive t)
(format t "~&~d checks, ~d failed~%" *checks* *fails*)
(sb-ext:exit :code (if (zerop *fails*) 0 1))
