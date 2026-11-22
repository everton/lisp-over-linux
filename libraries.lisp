;;;; libraries.lisp — the third-party libraries the build bakes into the image.
;;;;
;;;; Read (never evaluated) by initramfs/quicklisp.lisp. :DIST-VERSION pins the
;;;; Quicklisp dist deps.sh --quicklisp installs; :SYSTEMS are loaded by build.sh
;;;; before the image's own modules, so a module may use them. A library loaded in
;;;; the running image with (quickload "x") is offered here by the libraries view.
;;;; Before adding one, check it against the sb-posix rule: its inline entry points
;;;; must not cost live editing (doc/processes.org, "the sb-posix audit").
;;;; doc/libraries.org

(:dist-version "2026-01-01"
 :systems ("alexandria"))
