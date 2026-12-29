;;;; git.lisp — a git repository as a subject: status, diffs, history, commit
;;;;
;;;; The environment edits its own checkout (Accept, then file-out writes the change
;;;; into the .lisp file — file-out.lisp), and the next step used to be "boot Debian,
;;;; or open a terminal: git diff, git commit". This is that step inside the browser.
;;;; Every git command is the host's git in the container, its output read in git's
;;;; machine formats — --porcelain=v2 -z for the status, NUL/RS-separated fields for
;;;; the log — never the colourful text meant for a person (containers.lisp's
;;;; HOST-PROGRAM-OUTPUT: no pty, so no colour, no pager).
;;;;
;;;;   (open-git-repo)        the checkout the image was built from (*BUILD-ROOT*)
;;;;   (open-git-repo DIR)    any working tree; SuperL-Space "git" opens the checkout's
;;;;
;;;; The repository's view lists what is staged, what is changed and not staged, the
;;;; untracked files, and the last commits; a file drills to its diff, a commit to
;;;; `git show`. Keys: s stage the selected file, u unstage it, c commit (the message
;;;; from the minibuffer), P push and F pull (git pull --ff-only) in a run pane, where
;;;; a password or a host key would be asked, g refresh. A diff is coloured by the
;;;; :diff syntax below.  file:../../doc/git.org

(defstruct (subj-git-repo (:constructor subj-git-repo (dir))) dir)
(defstruct (subj-git-diff (:constructor subj-git-diff (dir path staged))) dir path staged)
(defstruct (subj-git-commit (:constructor subj-git-commit (dir hash summary))) dir hash summary)

(defun git (dir &rest args)
  "Run git ARGS in the working tree DIR: (values STDOUT EXIT-CODE STDERR)."
  (host-program-output (list* "git" "-C" dir "-c" "color.ui=false" "-c" "core.quotepath=false" args)))

(defun git-ok (dir &rest args)
  "GIT, signalling an ERROR with git's own message when it fails; -> STDOUT."
  (multiple-value-bind (out code err) (apply #'git dir args)
    (unless (eql code 0)
      (error "git ~{~a~^ ~}: ~a" args (if (plusp (length err)) err (format nil "exit ~a" code))))
    out))

(defun split-on-char (char string)
  (loop with start = 0
        for i = (position char string :start start)
        collect (subseq string start i)
        while i do (setf start (1+ i))))

;;; ---- the status, read from --porcelain=v2 -z --------------------------------------------

(defun parse-git-status (text)
  "git status --porcelain=v2 --branch -z as a plist:
     (:branch \"main\" :upstream \"origin/main\" :ahead 1 :behind 0
      :entries ((:xy \"M.\" :path \"a.lisp\" :orig NIL) (:xy \"??\" :path \"new\") …))
   XY is git's two letters, the index's then the work tree's; \".\" is unchanged and
   \"??\" untracked. A rename (type 2) carries the old path as :ORIG."
  (let ((fields (split-on-char (code-char 0) text))
        (out (list :entries '())))
    (loop while fields
          do (let ((f (pop fields)))
               (cond
                 ((zerop (length f)))
                 ((and (> (length f) 14) (string= "# branch.head " f :end2 14))
                  (setf (getf out :branch) (subseq f 14)))
                 ((and (> (length f) 18) (string= "# branch.upstream " f :end2 18))
                  (setf (getf out :upstream) (subseq f 18)))
                 ((and (> (length f) 12) (string= "# branch.ab " f :end2 12))
                  (let ((parts (split-on-char #\Space (subseq f 12))))
                    (setf (getf out :ahead) (ignore-errors (parse-integer (first parts) :start 1))
                          (getf out :behind) (ignore-errors (parse-integer (second parts) :start 1)))))
                 ((char= (char f 0) #\#))
                 ((char= (char f 0) #\?)
                  (push (list :xy "??" :path (subseq f 2)) (getf out :entries)))
                 ((member (char f 0) '(#\1 #\2 #\u))
                  ;; "1 XY sub mH mI mW hH hI path"  (8 fields before the path)
                  ;; "2 XY sub mH mI mW hH hI Xscore path" + NUL + origPath
                  ;; "u XY sub m1 m2 m3 mW h1 h2 h3 path"
                  (let* ((skip (case (char f 0) (#\1 8) (#\2 9) (#\u 10)))
                         (at (let ((i 0)) (dotimes (k skip i) (setf i (1+ (position #\Space f :start i))))))
                         (entry (list :xy (subseq f 2 4) :path (subseq f at)
                                      :unmerged (char= (char f 0) #\u))))
                    (when (char= (char f 0) #\2) (setf (getf entry :orig) (pop fields)))
                    (push entry (getf out :entries)))))))
    (setf (getf out :entries) (nreverse (getf out :entries)))
    out))

(defun xy-word (c)
  (case c (#\M "modified") (#\A "added") (#\D "deleted") (#\R "renamed") (#\C "copied")
          (#\T "type changed") (#\U "unmerged") (t (string c))))

(defun parse-git-log (text)
  "git log --format=%H%x00%h%x00%an%x00%ar%x00%s%x1e as (:hash :short :author :when :subject) plists."
  (loop for rec in (split-on-char (code-char #x1e) text)
        for r = (string-left-trim '(#\Newline) rec)
        for f = (split-on-char (code-char 0) r)
        when (>= (length f) 5)
          collect (list :hash (first f) :short (second f) :author (third f)
                        :when (fourth f) :subject (fifth f))))

;;; ---- the views ---------------------------------------------------------------------------

(defun git-dir-label (dir) (if (fboundp 'abbreviate-home) (funcall 'abbreviate-home dir) dir))

(defmethod present ((s subj-git-repo))
  (let ((dir (subj-git-repo-dir s)))
    (handler-case
        (let* ((st (parse-git-status (git-ok dir "status" "--porcelain=v2" "--branch" "-z")))
               (log (parse-git-log (git dir "log" "-n" "30" "--format=%H%x00%h%x00%an%x00%ar%x00%s%x1e")))
               (entries (getf st :entries)))
          (make-view
           :title (format nil "git ~a — ~a~@[ ↔ ~a~]~@[ · ahead ~d~]~@[ · behind ~d~]"
                          (git-dir-label dir) (or (getf st :branch) "?") (getf st :upstream)
                          (let ((a (getf st :ahead))) (and a (plusp a) a))
                          (let ((b (getf st :behind))) (and b (plusp b) b)))
           :kind :list :subject s
           :items
           (append
            (loop for e in entries
                  for x = (char (getf e :xy) 0)
                  unless (member x '(#\. #\?))
                    collect (make-item :label (getf e :path) :group "staged (s/u)"
                                       :detail (format nil "~a~@[ from ~a~]" (xy-word x) (getf e :orig))
                                       :kind :function :subject (subj-git-diff dir (getf e :path) t)))
            (loop for e in entries
                  for y = (char (getf e :xy) 1)
                  unless (member y '(#\. #\?))
                    collect (make-item :label (getf e :path) :group "changed, not staged"
                                       :detail (if (getf e :unmerged) "unmerged" (xy-word y))
                                       :kind (if (getf e :unmerged) :condition :macro)
                                       :subject (subj-git-diff dir (getf e :path) nil)))
            (loop for e in entries
                  when (string= (getf e :xy) "??")
                    collect (make-item :label (getf e :path) :group "untracked"
                                       :detail "s adds it" :kind :variable
                                       :subject (subj-file (concatenate 'string dir (getf e :path)))))
            (when (null entries)
              (list (make-item :label "nothing to commit, the work tree is clean" :group "status")))
            (loop for c in log
                  collect (make-item :label (format nil "~a ~a" (getf c :short) (getf c :subject))
                                     :group "recent commits"
                                     :detail (format nil "~a, ~a" (getf c :author) (getf c :when))
                                     :kind :class
                                     :subject (subj-git-commit dir (getf c :hash) (getf c :subject))))
            (list (make-item :label "Commit..." :group "do" :kind :restart
                             :detail "c - what is staged, with a message"
                             :action (lambda () (git-commit-prompt dir)))
                  (make-item :label "Push" :group "do" :kind :restart
                             :detail "P - git push, in a run pane"
                             :action (lambda () (git-in-run-pane dir "git push")))
                  (make-item :label "Pull (fast-forward only)" :group "do" :kind :restart
                             :detail "F - git pull --ff-only, in a run pane"
                             :action (lambda () (git-in-run-pane dir "git pull --ff-only")))))))
      (error (e)
        (make-view :title (format nil "git ~a" (git-dir-label dir)) :kind :list :subject s
                   :items (list (make-item :label (format nil "(~a)" e) :kind :condition)))))))

(defmethod present ((s subj-git-diff))
  (let ((dir (subj-git-diff-dir s)) (path (subj-git-diff-path s)) (staged (subj-git-diff-staged s)))
    (multiple-value-bind (out code err)
        (apply #'git dir (append '("diff") (when staged '("--cached")) (list "--" path)))
      (make-view :title (format nil "diff ~a~:[~; (staged)~]" path staged)
                 :kind :reference :subject s :syntax :diff
                 :text (cond ((not (eql code 0)) (format nil ";; git diff: ~a~%" err))
                             ((zerop (length out)) (format nil ";; no differences~%"))
                             (t out))))))

(defmethod present ((s subj-git-commit))
  (multiple-value-bind (out code err)
      (git (subj-git-commit-dir s) "show" "--stat" "--patch" "--format=commit %H%nAuthor: %an <%ae>%nDate:   %ad%n%n%w(0,4,4)%B" (subj-git-commit-hash s))
    (make-view :title (format nil "commit ~a ~a" (subseq (subj-git-commit-hash s) 0 (min 7 (length (subj-git-commit-hash s))))
                              (subj-git-commit-summary s))
               :kind :reference :subject s :syntax :diff
               :text (if (eql code 0) out (format nil ";; git show: ~a~%" err)))))

;;; ---- doing things -----------------------------------------------------------------------

(defun refresh-git-panes (dir)
  (dolist (trail *trails*)
    (dolist (p trail)
      (let ((sub (pane-subject p)))
        (when (and (subj-git-repo-p sub) (string= (subj-git-repo-dir sub) dir))
          (setf (pane-view p) (present sub))
          (when (fboundp 'damage-pane) (funcall 'damage-pane p)))))))

(defun git-say (dir fmt &rest args)
  (setf *browser-status* (apply #'format nil fmt args))
  (refresh-git-panes dir))

(defun git-stage (dir path)
  (multiple-value-bind (out code err) (git dir "add" "--" path)
    (declare (ignore out))
    (git-say dir (if (eql code 0) "staged ~a" "git add ~a: ~a") path err)))

(defun git-unstage (dir path)
  (multiple-value-bind (out code err) (git dir "restore" "--staged" "--" path)
    (declare (ignore out))
    (git-say dir (if (eql code 0) "unstaged ~a" "git restore --staged ~a: ~a") path err)))

(defun git-commit-prompt (dir)
  (minibuffer-read "Commit message: "
                   (lambda (text)
                     (let ((msg (string-trim " " text)))
                       (if (zerop (length msg))
                           (git-say dir "not committed: an empty message")
                           (multiple-value-bind (out code err) (git dir "commit" "-m" msg)
                             (git-say dir "~a" (if (eql code 0)
                                                   (string-trim '(#\Newline) (first (split-on-char #\Newline out)))
                                                   (format nil "git commit: ~a" (if (plusp (length err)) err out))))))))))

(defun git-in-run-pane (dir command)
  "COMMAND (push, pull) in a run pane: it may take a while, and it may ask."
  (if (and (fboundp 'run-shell-in-container) (probe-file *lol-ct*))
      (funcall 'run-shell-in-container command :cwd dir)
      (setf *browser-status* (format nil "~a: no container here to run it in" command))))

(defun git-selected-path (pane groups)
  (let ((it (selected-item pane)))
    (and it (member (item-group it) groups :test #'string=) (item-label it))))

(defmethod subject-key ((s subj-git-repo) pane key state)
  (declare (ignore state))
  (let ((dir (subj-git-repo-dir s)))
    (case key
      (:return (and (run-selected-action pane) t))
      (#\s (let ((p (git-selected-path pane '("changed, not staged" "untracked"))))
             (if p (git-stage dir p) (setf *browser-status* "s: on a changed or untracked file")))
           t)
      (#\u (let ((p (git-selected-path pane '("staged (s/u)"))))
             (if p (git-unstage dir p) (setf *browser-status* "u: on a staged file")))
           t)
      (#\c (git-commit-prompt dir) t)
      (#\P (git-in-run-pane dir "git push") t)
      (#\F (git-in-run-pane dir "git pull --ff-only") t)
      (#\g (refresh-git-panes dir) (setf *browser-status* "refreshed") t)
      (t nil))))

(defmethod subject-hints ((s subj-git-repo) pane)
  (declare (ignore s pane))
  '(("ret" . "diff / commit") ("s/u" . "stage/unstage") ("c" . "commit")
    ("P/F" . "push/pull") ("g" . "refresh")))

(defun git-work-tree (dir)
  "The top of the work tree DIR is in (with a trailing /), or NIL."
  (multiple-value-bind (out code) (git dir "rev-parse" "--show-toplevel")
    (and (eql code 0) (concatenate 'string (string-trim '(#\Newline) out) "/"))))

(defun open-git-repo (&optional dir)
  "Open the repository DIR is in (default: the checkout the image was built from)."
  (let* ((start (or dir (and (boundp '*build-root*) (symbol-value '*build-root*)) "."))
         (top (git-work-tree start)))
    (if top
        (let ((i (position-if (lambda (trail) (let ((sub (pane-subject (first trail))))
                                                (and (subj-git-repo-p sub) (string= (subj-git-repo-dir sub) top))))
                              *trails*)))
          (if i (activate-trail i) (new-trail (subj-git-repo top))))
        (setf *browser-status* (format nil "~a is not in a git work tree" start)))))

(defun git-spotter-candidates ()
  (list (list :label "git" :detail "surface · the checkout's repository: status, diffs, commit"
              :group "surfaces" :kind :package
              :subject (subj-git-repo (or (and (boundp '*build-root*) (symbol-value '*build-root*)) "./")))))

(pushnew 'git-spotter-candidates *spotter-sources*)

;;; ---- the :diff colourer -----------------------------------------------------------------

(defun diff-runs (lines li line)
  "The colourer for :syntax :diff: added lines green, removed red, hunk heads in the
   accent, file and commit heads dimmed — the colours a method, a condition and a
   comment wear everywhere else."
  (declare (ignore lines li))
  (let ((n (length line)))
    (flet ((whole (c) (list (list* 0 n c)))
           (starts (p) (and (>= n (length p)) (string= p line :end2 (length p)))))
      (cond
        ((zerop n) nil)
        ((or (starts "+++") (starts "---") (starts "diff ") (starts "index ")
             (starts "new file") (starts "deleted file") (starts "similarity") (starts "rename "))
         (whole lol.textview::*c-comment*))
        ((starts "@@") (whole *ui-accent*))
        ((starts "commit ") (whole *ui-amber*))
        ((char= (char line 0) #\+) (whole (concept-color :method)))
        ((char= (char line 0) #\-) (whole (concept-color :condition)))
        (t (whole lol.textview::*c-text*))))))

(setf (gethash :diff lol.textview:*syntaxes*) 'diff-runs)
