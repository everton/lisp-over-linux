;;;; libraries.lisp — third-party libraries in the RUNNING image: load one, keep it
;;;; across boots, hand it to the next build; and the libraries view
;;;;
;;;; quicklisp.lisp (loaded right after registry.lisp, before every module of ours) is
;;;; the machinery both sides
;;;; share; this file is what only the running image needs:
;;;;
;;;;   (quickload "cl-ppcre")  fetches it if needed (HTTPS, http.lisp), compiles it
;;;;                           into the shared fasl cache, loads it, and records the
;;;;                           name in ~/.lol/libraries.lisp
;;;;   at boot                 every recorded library the build did not bake is loaded
;;;;                           again from the cache — no network, unless it is missing
;;;;                           (then it is skipped and logged, never fetched at boot)
;;;;   the view                SuperL-Space "libraries": baked / loaded since boot /
;;;;                           recorded; l loads one, b adds the selected one to the
;;;;                           checkout's libraries.lisp so the next build bakes it
;;;;
;;;; SBCL's own contribs (sb-posix, sb-md5 …) a library may REQUIRE are fasls in the
;;;; ./sbcl tree; SBCL looks for them under its home, which the running image does not
;;;; have — so the home the build ran with is baked here and put back at boot when the
;;;; disk has it.  file:../../doc/libraries.org

(defvar *build-sbcl-home* (ignore-errors (namestring (sb-int:sbcl-homedir-pathname)))
  "SBCL's home (its contrib/ directory's parent) when the image was built: the
   checkout's ./sbcl/obj/sbcl-home/, under /home, so the same path at runtime.")

(defvar *runtime-libraries* '() "Systems loaded since boot, newest first.")

(defun recorded-libraries-file () (lol-path "libraries.lisp"))

(defun recorded-libraries ()
  "The systems ~/.lol/libraries.lisp lists (a list of strings), or NIL."
  (let ((f (recorded-libraries-file)))
    (and f (ignore-errors
            (with-open-file (in f :if-does-not-exist nil)
              (and in (let ((*read-eval* nil))
                        (remove-if-not #'stringp (read in nil nil)))))))))

(defun record-library (name)
  "Add NAME to ~/.lol/libraries.lisp (0600, written whole). Never signals."
  (let ((f (recorded-libraries-file)))
    (when f
      (ignore-errors
        (let ((names (remove-duplicates (append (recorded-libraries) (list name))
                                        :test #'string-equal :from-end t)))
          (ensure-directories-exist f)
          (with-open-file (o f :direction :output :if-exists :supersede)
            (format o ";; Libraries loaded with (quickload ...) in the running image;~%~
                       ;; loaded again at every boot (src/image/libraries.lisp).~%~s~%"
                    names))
          (sb-posix-chmod f #o600)
          names)))))

(defun sb-posix-chmod (path mode)
  (sb-alien:alien-funcall
   (sb-alien:extern-alien "chmod" (function sb-alien:int sb-alien:c-string sb-alien:unsigned-int))
   (namestring path) mode))

(defun library-loaded-p (name)
  (and (find-package "ASDF")
       (ignore-errors (funcall (find-symbol "COMPONENT-LOADED-P" "ASDF") name))))

(defun quickload (name)
  "Load the library NAME into the running image, fetching it over HTTPS if needed,
   and keep it for the next boots. -> a message."
  (let ((name (string-downcase (string name))))
    (multiple-value-bind (ok why) (ensure-quicklisp)
      (unless ok (return-from quickload (format nil "~a: ~a" name why))))
    (handler-case
        (progn
          (quickload-systems (list name))
          (pushnew name *runtime-libraries* :test #'string-equal)
          (record-library name)
          (session-log "libraries: loaded ~a" name)
          (format nil "~a loaded (and loaded again at every boot)" name))
      (error (e)
        (session-log "libraries: ~a failed: ~a" name e)
        (format nil "~a: ~a" name e)))))

(defun library-installed-p (name)
  "Is NAME's release on the disk (no fetch needed)?"
  (ignore-errors
    (let ((sys (funcall (find-symbol "FIND-SYSTEM" "QL-DIST") name)))
      (and sys (funcall (find-symbol "INSTALLEDP" "QL-DIST") sys)))))

(defun boot-load-libraries ()
  "At boot (the supervisor): SBCL's home back, then every recorded library the build
   did not bake, from the disk only. Logs each; never signals."
  (when (and *build-sbcl-home* (probe-file *build-sbcl-home*))
    (setf sb-sys::*sbcl-homedir-pathname* (pathname *build-sbcl-home*)))
  (let ((todo (remove-if (lambda (n) (member n *baked-libraries* :test #'string-equal))
                         (recorded-libraries))))
    (when todo
      (multiple-value-bind (ok why) (ignore-errors (ensure-quicklisp))
        (if (not ok)
            (session-log "libraries: not loading ~{~a~^, ~}: ~a" todo why)
            (dolist (name todo)
              (cond ((not (library-installed-p name))
                     (session-log "libraries: ~a is not on the disk any more; not fetched at boot" name))
                    (t (handler-case
                           (progn (quickload-systems (list name))
                                  (pushnew name *runtime-libraries* :test #'string-equal)
                                  (session-log "libraries: ~a loaded again" name))
                         (error (e) (session-log "libraries: ~a failed at boot: ~a" name e)))))))))))

;;; ---- handing a library to the next build -----------------------------------------------

(defun add-library-to-build (name)
  "Put NAME in the checkout's libraries.lisp (:SYSTEMS), keeping its header comments;
   the next ./build.sh bakes it. -> a message."
  (let* ((file (library-manifest-file))
         (text (ignore-errors (with-open-file (in file) (let ((s (make-string (file-length in))))
                                                          (subseq s 0 (read-sequence s in))))))
         (start (and text (search "(:dist-version" text)))
         (plist (read-library-manifest)))
    (cond
      ((null start) (format nil "no manifest at ~a" file))
      ((member name (getf plist :systems) :test #'string-equal)
       (format nil "~a is already in libraries.lisp" name))
      (t
       (setf (getf plist :systems) (append (getf plist :systems) (list name)))
       (with-open-file (o file :direction :output :if-exists :supersede)
         (write-string (subseq text 0 start) o)
         (format o "(:dist-version ~s~% :systems ~s)~%" (getf plist :dist-version) (getf plist :systems)))
       (format nil "~a added to libraries.lisp: the next build bakes it" name)))))

;;; ---- the view ------------------------------------------------------------------------------

(defstruct (subj-libraries (:constructor subj-libraries ())))

(defmethod present ((s subj-libraries))
  (let ((recorded (recorded-libraries)))
    (make-view
     :title "libraries - Quicklisp, shared with the build (doc/libraries.org)"
     :kind :list :subject s
     :items
     (append
      (list (make-item :label (if (quicklisp-installed-p) (quicklisp-home) "no Quicklisp")
                       :detail (if (quicklisp-installed-p)
                                   (format nil "dist ~a, fasls in ~a"
                                           (or (getf (read-library-manifest) :dist-version) "?") (fasl-cache))
                                   "./deps.sh quicklisp on the build host installs it")
                       :kind :package :group "quicklisp"))
      (loop for n in *baked-libraries*
            collect (make-item :label n :detail "baked into this image (libraries.lisp)"
                               :kind :package :group "baked"))
      (loop for n in (reverse *runtime-libraries*)
            unless (member n *baked-libraries* :test #'string-equal)
              collect (make-item :label n :detail "loaded in this session; b: bake it in the next build"
                                 :kind :function :group "loaded since boot"))
      (loop for n in recorded
            unless (or (member n *baked-libraries* :test #'string-equal)
                       (member n *runtime-libraries* :test #'string-equal))
              collect (make-item :label n :detail "recorded, not loaded (see session.log)"
                                 :kind :condition :group "recorded"))
      (list (make-item :label "Load a library..." :group "do" :kind :restart
                       :detail "l - (quickload \"name\"): fetched over HTTPS if needed"
                       :action (lambda () (prompt-quickload))))))))

(defun refresh-library-panes ()
  (dolist (trail *trails*)
    (dolist (p trail)
      (when (subj-libraries-p (pane-subject p))
        (setf (pane-view p) (present (pane-subject p)))))))

(defun prompt-quickload ()
  (minibuffer-read "Load the library: "
                   (lambda (text)
                     (let ((name (string-trim " " text)))
                       (when (plusp (length name))
                         (setf *browser-status* (quickload name))
                         (refresh-library-panes))))))

(defmethod subject-key ((s subj-libraries) pane key state)
  (declare (ignore s state))
  (let ((it (selected-item pane)))
    (case key
      (:return (and (run-selected-action pane) t))
      (#\l (prompt-quickload) t)
      (#\b (setf *browser-status*
                 (if (and it (member (item-group it) '("loaded since boot" "recorded") :test #'equal))
                     (add-library-to-build (item-label it))
                     "b: on a library loaded since boot"))
           (refresh-library-panes) t)
      (#\g (refresh-library-panes) (setf *browser-status* "refreshed") t)
      (t nil))))

(defmethod subject-hints ((s subj-libraries) pane)
  (declare (ignore s pane))
  '(("l" . "load a library") ("b" . "bake it in the next build") ("g" . "refresh")))

(defun libraries-spotter-candidates ()
  (list (list :label "libraries" :detail "surface · Quicklisp: baked, loaded, load one"
              :group "surfaces" :kind :package :subject (subj-libraries))))

(pushnew 'libraries-spotter-candidates *spotter-sources*)
