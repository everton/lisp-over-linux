;;;; quicklisp.lisp — third-party libraries: Quicklisp, the same on the build host and
;;;; in the running image
;;;;
;;;; THE ONE TREE. Quicklisp lives in the checkout, gitignored like ./linux and ./sbcl:
;;;;   sources/quicklisp/    the client and its dists (./deps.sh quicklisp installs it)
;;;;   sources/fasl-cache/   every library's compiled files (ASDF's output translations)
;;;; The build host and the running image see the same files — the checkout is under
;;;; /home, which the image shares with Debian — and run the same SBCL (./sbcl, the
;;;; one the image is saved from), so a fasl compiled by either loads in the other.
;;;;
;;;; WHAT THE IMAGE HOLDS is what libraries.lisp (the checkout's root, tracked) names:
;;;; build.sh loads them before our own modules, so they are in the frozen heap and a
;;;; module may use them. In the running image, (quickload "x") loads one more — the
;;;; guest compiles at runtime — and records it in ~/.lol/libraries.lisp, so the next
;;;; boot loads it again from the fasl cache (src/image/libraries.lisp), until a build
;;;; bakes it (add it to libraries.lisp: b in the libraries view, "bake it in the
;;;; next build").
;;;;
;;;; OVER TLS. Quicklisp fetches over plain HTTP; its dist files name http:// URLs,
;;;; and the checksums of the archives arrive the same way. beta.quicklisp.org also
;;;; answers HTTPS, so every fetch is rewritten to https:// and made by something
;;;; that checks certificates: curl on the build host, the image's own HTTP client
;;;; (http.lisp, the host's OpenSSL) in the running image. The installer itself,
;;;; quicklisp.lisp, is checked against Quicklisp's release key by deps.sh.
;;;;
;;;; Only SBCL is used here, and nothing of ours but what is called by name when it
;;;; exists: deps.sh loads this file into a plain ./sbcl to install, and build.sh
;;;; loads it right after registry.lisp, before any module of ours.
;;;; file:../../doc/libraries.org

(defvar *lol-checkout*
  (let ((here (or *load-truename* *default-pathname-defaults*)))
    (merge-pathnames "../../" (make-pathname :name nil :type nil :version nil :defaults here)))
  "The checkout this file was loaded from — at build time, so the path is baked into
   the image; under /home it is the same path in the running image.")

(defun truename-or-self (p) (or (ignore-errors (truename p)) p))

(defun lol-checkout-path (sub)
  (namestring (merge-pathnames sub (truename-or-self *lol-checkout*))))

(defun quicklisp-home () (lol-checkout-path "sources/quicklisp/"))
(defun fasl-cache () (lol-checkout-path "sources/fasl-cache/"))
(defun library-manifest-file () (lol-checkout-path "libraries.lisp"))

(defun read-library-manifest (&optional (file (library-manifest-file)))
  "libraries.lisp as a plist: (:dist-version \"2026-01-01\" :systems (\"alexandria\")).
   Read with *READ-EVAL* off. NIL when there is none."
  (with-open-file (in file :if-does-not-exist nil)
    (when in
      (let ((*read-eval* nil) (*package* (find-package :keyword)))
        (read in nil nil)))))

;;; ---- every fetch over TLS ---------------------------------------------------------

(defun https-url (url)
  "URL with http:// made https:// (Quicklisp's dists name http:// URLs)."
  (if (and (> (length url) 7) (string-equal "http://" url :end2 7))
      (concatenate 'string "https://" (subseq url 7))
      url))

(defun fetch-over-https (url file)
  "Fetch URL (made https://) into FILE. In the running image through http.lisp;
   on the build host through curl. Signals an ERROR on any failure."
  (let ((url (https-url url)))
    (ensure-directories-exist file)
    (cond
      ((fboundp 'http-request)
       (multiple-value-bind (status headers body)
           (funcall 'http-request url :want :octets :timeout 120)
         (declare (ignore headers))
         (unless (and (integerp status) (<= 200 status 299))
           (error "~a: HTTP ~a" url status))
         (with-open-file (o file :direction :output :element-type '(unsigned-byte 8)
                                 :if-exists :supersede)
           (write-sequence body o))))
      (t
       (let ((p (sb-ext:run-program "curl" (list "-sSfL" "--proto" "=https" "-o" (namestring file) url)
                                    :search t :output nil :error *error-output*)))
         (unless (zerop (sb-ext:process-exit-code p))
           (error "curl ~a: exit ~d" url (sb-ext:process-exit-code p))))))
    file))

(defun install-https-fetch ()
  "Route the loaded Quicklisp's fetches — the installer's (QLQS-HTTP) and the
   client's (QL-HTTP) — through FETCH-OVER-HTTPS."
  (let ((qs (and (find-package "QLQS-HTTP") (find-symbol "FETCH" "QLQS-HTTP"))))
    (when (and qs (fboundp qs))
      (setf (fdefinition qs)
            (lambda (url file &rest keys)
              (declare (ignore keys))
              (fetch-over-https (if (stringp url) url (princ-to-string url)) file)))))
  (let ((alist (and (find-package "QL-HTTP") (find-symbol "*FETCH-SCHEME-FUNCTIONS*" "QL-HTTP"))))
    (when (and alist (boundp alist))
      (let ((fn (lambda (url file &rest keys)
                  (declare (ignore keys))
                  (fetch-over-https (if (stringp url) url (princ-to-string url)) file)
                  (values nil (probe-file file)))))
        (setf (symbol-value alist)
              (list* (cons "http" fn) (cons "https" fn)
                     (remove-if (lambda (e) (member (car e) '("http" "https") :test #'string-equal))
                                (symbol-value alist))))))))

;;; ---- ASDF and the client ----------------------------------------------------------

(defun configure-asdf ()
  "Every library compiles into sources/fasl-cache/ — never ~/.cache — so the build
   host and the image share one set of fasls."
  (funcall (find-symbol "INITIALIZE-OUTPUT-TRANSLATIONS" "ASDF")
           `(:output-translations
             (t (,(fasl-cache) :implementation :**/ :*.*.*))
             :ignore-inherited-configuration)))

(defun quicklisp-installed-p () (probe-file (merge-pathnames "setup.lisp" (quicklisp-home))))

(defun ensure-quicklisp ()
  "Quicklisp loaded and configured, from sources/quicklisp/. -> T, or (values NIL WHY)."
  (cond
    ((not (quicklisp-installed-p))
     (values nil (format nil "no Quicklisp in ~a (./deps.sh quicklisp installs it)" (quicklisp-home))))
    (t
     (unless (find-package "ASDF") (require :asdf))
     (unless (find-package "QL") (load (merge-pathnames "setup.lisp" (quicklisp-home))))
     (configure-asdf)
     (install-https-fetch)
     t)))

(defun quickload-systems (systems &key (silent t))
  "Load SYSTEMS (names) through Quicklisp, fetching what is missing. -> SYSTEMS."
  (multiple-value-bind (ok why) (ensure-quicklisp)
    (unless ok (error "~a" why)))
  (funcall (find-symbol "QUICKLOAD" "QL") systems :silent silent)
  systems)

(defun dist-url (version)
  "The distinfo of the quicklisp dist at VERSION (\"2026-01-01\"). (The installer's
   own :DIST-VERSION builds a path without the dist's name, which the server refuses.)"
  (format nil "https://beta.quicklisp.org/dist/quicklisp/~a/distinfo.txt" version))

(defparameter +local-init+
  ";;;; Written by src/image/quicklisp.lisp (deps.sh quicklisp): every fetch over TLS.
;;;; QUICKLISP:SETUP loads local-init/ before it installs the first dist.
(when (fboundp 'cl-user::install-https-fetch)
  (funcall 'cl-user::install-https-fetch))
"
  "local-init/lol-https.lisp: Quicklisp's own hook, run by QUICKLISP:SETUP before
   it installs the first dist — the one moment between the client's HTTP code
   existing and its first fetch.")

(defun install-quicklisp (installer &key dist-version)
  "deps.sh's step: install Quicklisp from INSTALLER (quicklisp.lisp, already checked
   against its signature) into sources/quicklisp/, at DIST-VERSION if given, with
   every fetch over HTTPS. Then load the manifest's systems once, so the build
   needs no network."
  (unless (quicklisp-installed-p)
    (let ((hook (merge-pathnames "local-init/lol-https.lisp" (quicklisp-home))))
      (ensure-directories-exist hook)
      (with-open-file (o hook :direction :output :if-exists :supersede)
        (write-string +local-init+ o)))
    (load installer)
    (install-https-fetch)               ; the installer's own fetches
    (apply (find-symbol "INSTALL" "QUICKLISP-QUICKSTART")
           :path (quicklisp-home)
           (and dist-version (list :dist-url (dist-url dist-version)))))
  (ensure-quicklisp)
  (let ((systems (getf (read-library-manifest) :systems)))
    (when systems (quickload-systems systems :silent nil))
    systems))

(defvar *baked-libraries* '()
  "The systems the build loaded into this image (libraries.lisp's, at build time).")

(defun load-baked-libraries ()
  "build.sh's step, before our modules: load libraries.lisp's systems into the image."
  (let ((systems (getf (read-library-manifest) :systems)))
    (when systems
      (quickload-systems systems)
      (setf *baked-libraries* (copy-list systems)))
    systems))
