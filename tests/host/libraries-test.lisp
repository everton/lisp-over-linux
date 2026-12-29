;;;; libraries-test.lisp — host test for third-party libraries (doc/libraries.org):
;;;; initramfs/quicklisp.lisp in a plain ./sbcl, and the SAVED IMAGE (initramfs/
;;;; lisp-init, run in its "repl" role with a scratch HOME) for what only the image
;;;; does: the baked library, a library's source in the browser, a runtime load kept
;;;; across "boots", the manifest edited for the next build.
;;;;
;;;;   ./build.sh && sbcl --script tests/host/libraries-test.lisp
;;;;
;;;; Needs ./deps.sh quicklisp done. The runtime-load section installs split-sequence
;;;; with the build host's curl (network) and removes it afterwards; without the
;;;; network it is skipped.

(defvar *root* (merge-pathnames "../../" (make-pathname :name nil :type nil :defaults *load-truename*)))
(load (merge-pathnames "initramfs/quicklisp.lisp" *root*))

(defvar *fails* 0)
(defvar *checks* 0)
(defun check (name ok)
  (incf *checks*)
  (format t "~&  ~70a ~:[FAIL~;PASS~]~%" name ok)
  (unless ok (incf *fails*)))

(defvar *scratch* (format nil "/tmp/lol-libraries-test-~d/" (sb-unix:unix-getpid)))
(ensure-directories-exist (merge-pathnames "home/" *scratch*))

(defun image (&rest forms)
  "Run FORMS in the saved image's REPL role, HOME in the scratch dir; -> its output."
  (let ((in (merge-pathnames "in.lisp" *scratch*)))
    (with-open-file (o in :direction :output :if-exists :supersede)
      (dolist (f forms) (write-line f o)))
    (with-output-to-string (s)
      (sb-ext:run-program (namestring (merge-pathnames "initramfs/lisp-init" *root*)) '("repl")
                          :input (namestring in) :output s :error s
                          :environment (list (format nil "HOME=~ahome" *scratch*) "TERM=dumb")))))

(defun sbcl (&rest forms)
  "Run FORMS in a plain ./sbcl with quicklisp.lisp loaded; -> exit code."
  (sb-ext:process-exit-code
   (sb-ext:run-program (namestring (merge-pathnames "sbcl/src/runtime/sbcl" *root*))
                       (append (list "--core" (namestring (merge-pathnames "sbcl/output/sbcl.core" *root*))
                                     "--no-userinit" "--no-sysinit" "--non-interactive"
                                     "--load" (namestring (merge-pathnames "initramfs/quicklisp.lisp" *root*)))
                               (loop for f in forms append (list "--eval" f)))
                       :output nil :error nil
                       :environment (list (format nil "SBCL_HOME=~asbcl/obj/sbcl-home" (namestring *root*))
                                          "PATH=/usr/bin:/bin"))))

(defun sb-posix-mode (f)
  (multiple-value-bind (ok dev ino mode) (sb-unix:unix-stat (namestring f))
    (declare (ignore dev ino))
    (if ok mode 0)))

(format t "~&== quicklisp.lisp ==~%")
(check "http:// becomes https://" (string= (https-url "http://beta.quicklisp.org/x") "https://beta.quicklisp.org/x"))
(check "https:// stays" (string= (https-url "https://a/b") "https://a/b"))
(check "the manifest reads, pinned" (stringp (getf (read-library-manifest) :dist-version)))
(check "alexandria is in it" (member "alexandria" (getf (read-library-manifest) :systems) :test #'string=))
(check "the dist URL names the dist" (search "/dist/quicklisp/2026-01-01/distinfo.txt" (dist-url "2026-01-01")))
(check "the fasl cache is the checkout's" (search "sources/fasl-cache/" (fasl-cache)))
(unless (quicklisp-installed-p)
  (format t "~&  (no Quicklisp: run ./deps.sh quicklisp)~%")
  (sb-ext:exit :code 1))

(format t "~&== the saved image ==~%")
(let ((out (image "(list :pkg (and (find-package :alexandria) t) :fl (alexandria:flatten '(1 (2 (3)))))"
                  "*baked-libraries*")))
  (check "alexandria is baked and works" (search "(:PKG T :FL (1 2 3))" out))
  (check "the image knows it baked it" (search "(\"alexandria\")" out)))
(let ((out (image "(show-reference 'alexandria:flatten)")))
  (check "a library function's source is read from the disk" (search "(defun flatten (tree)" out))
  (check "and labelled a library, not SBCL's" (search "a library, Quicklisp's alexandria" out)))
(let ((out (image "(namestring sb-sys::*sbcl-homedir-pathname*)" "(boot-load-libraries)"
                  "(namestring sb-sys::*sbcl-homedir-pathname*)")))
  (check "boot puts SBCL's home back (contribs a library may require)"
         (search "sbcl/obj/sbcl-home/" out)))

(format t "~&== a library loaded at runtime, kept across boots ==~%")
(if (/= 0 (sbcl "(ensure-quicklisp)" "(ql-dist:ensure-installed (ql-dist:release \"split-sequence\"))"))
    (format t "~&  (skipped: could not install split-sequence — no network?)~%")
    (unwind-protect
         (progn
           (let ((out (image "(quickload \"split-sequence\")"
                             "(split-sequence:split-sequence #\\, \"a,b\")")))
             (check "quickload in the image loads it" (search "split-sequence loaded" out))
             (check "and it works" (search "(\"a\" \"b\")" out)))
           (let ((f (format nil "~ahome/.lol/libraries.lisp" *scratch*)))
             (check "recorded in ~/.lol/libraries.lisp" (probe-file f))
             (check "0600" (= #o600 (logand #o777 (sb-posix-mode f)))))
           (let ((out (image "(progn (boot-load-libraries) (list :again (and (find-package :split-sequence) t)))")))
             (check "the next boot loads it again" (search "(:AGAIN T)" out)))
           ;; the manifest, on a copy of the checkout's: *LOL-CHECKOUT* rebound
           (let ((copy (format nil "~acheckout/" *scratch*)))
             (ensure-directories-exist copy)
             (with-open-file (o (format nil "~alibraries.lisp" copy) :direction :output :if-exists :supersede)
               (with-open-file (i (library-manifest-file))
                 (loop for l = (read-line i nil) while l do (write-line l o))))
             (let ((out (image (format nil "(let ((*lol-checkout* ~s)) (list (add-library-to-build \"split-sequence\") (add-library-to-build \"split-sequence\") (read-library-manifest)))" copy))))
               (check "b adds it to the manifest" (search "added to libraries.lisp" out))
               (check "once" (search "already in libraries.lisp" out))
               (check "the manifest still reads, both systems in it"
                      (search "(\"alexandria\" \"split-sequence\")" out)))
             (with-open-file (i (format nil "~alibraries.lisp" copy))
               (check "its header comments kept" (search ";;;; libraries.lisp" (read-line i))))))
      (sbcl "(ensure-quicklisp)" "(ql-dist:uninstall (ql-dist:release \"split-sequence\"))")
      (dolist (f (directory (merge-pathnames "sources/quicklisp/dists/quicklisp/archives/split-sequence*" *root*)))
        (delete-file f))
      (dolist (d (directory (merge-pathnames "sources/fasl-cache/**/split-sequence*/" *root*)))
        (ignore-errors (sb-ext:delete-directory d :recursive t)))))

(sb-ext:delete-directory *scratch* :recursive t)
(format t "~&~d checks, ~d failed~%" *checks* *fails*)
(sb-ext:exit :code (if (zerop *fails*) 0 1))
