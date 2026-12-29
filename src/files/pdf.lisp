;;;; pdf.lisp — a PDF in the file manager: its pages as pictures, its text as text
;;;;
;;;; PDF is a programming language for pages (fonts, vectors, images, compression);
;;;; drawing one is the job of a library the size of this whole environment. The
;;;; host's Debian has one — poppler, behind pdftoppm / pdfinfo / pdftotext
;;;; (poppler-utils) — so, as with video (player.lisp), a page is made by the host's
;;;; program in the container and comes back as a PNG that lol.image decodes:
;;;;
;;;;   pdfinfo FILE                      the page count and the title
;;;;   pdftoppm -png -f P -l P -singlefile -scale-to N FILE OUT
;;;;                                     page P, its long side N pixels
;;;;   pdftotext -layout FILE -          the text, laid out as on the page
;;;;
;;;; A page takes a fraction of a second: too slow for the environment's thread. So,
;;;; as VIDEO-VIEW does, PDF-VIEW answers from a cache keyed by (path mtime page) and
;;;; otherwise says "rendering…" and asks the maker thread for it; the :PDF-PAGES
;;;; service re-presents the panes whose page arrived. Each file remembers its page
;;;; for the session (*PDF-PAGE*). The keys, in a PDF's pane: n / p (or PageDown /
;;;; PageUp; Space too goes on) a page on or back, Home / End the first and last, g go to a page, t the
;;;; whole text in a pane of its own — a text view, so C-s searches it.
;;;; file:../../doc/file-manager.org::#pdf

(defparameter *pdf-page-pixels* 1600 "The long side of a rendered page, in pixels.")

(defvar *pdf-pages* (make-hash-table :test 'equal)
  "(path mtime page) -> (:state :done :w :h :pixels :count N :title T) or (:state :failed :error S).")
(defvar *pdf-page* (make-hash-table :test 'equal) "path -> the page shown (1-based).")
(defvar *pdf-wanted* nil "The newest (path mtime page) asked for.")
(defvar *pdf-ready* '() "Paths whose page became ready, for the service.")
(defvar *pdf-lock* (sb-thread:make-mutex :name "pdf pages"))
(defvar *pdf-cv* (sb-thread:make-waitqueue :name "pdf pages"))
(defvar *pdf-maker* nil)

(defun pdf-info (path)
  "pdfinfo's facts: (:count N :title STRING-or-NIL). Signals when there are none."
  (multiple-value-bind (out code err) (host-program-output (list "pdfinfo" path))
    (unless (eql code 0) (error "pdfinfo: ~a" (if (plusp (length err)) err (format nil "exit ~a" code))))
    (let ((count nil) (title nil))
      (with-input-from-string (in out)
        (loop for line = (read-line in nil) while line
              do (cond ((and (> (length line) 6) (string= "Pages:" line :end2 6))
                        (setf count (parse-integer line :start 6 :junk-allowed t)))
                       ((and (> (length line) 6) (string= "Title:" line :end2 6))
                        (let ((tt (string-trim " " (subseq line 6))))
                          (when (plusp (length tt)) (setf title tt)))))))
      (unless count (error "pdfinfo gave no page count"))
      (list :count count :title title))))

(defun pdf-render-page (path page)
  "Page PAGE of PATH as (values W H PIXELS), through pdftoppm and lol.image."
  (let ((stem (format nil "/tmp/lol-pdf-~d" (sb-unix:unix-getpid))))
    (ignore-errors (delete-file (concatenate 'string stem ".png")))
    (multiple-value-bind (out code err)
        (host-program-output (list "pdftoppm" "-png" "-f" (princ-to-string page) "-l" (princ-to-string page)
                                   "-singlefile" "-scale-to" (princ-to-string *pdf-page-pixels*)
                                   path stem))
      (declare (ignore out))
      (unless (eql code 0) (error "pdftoppm: ~a" (if (plusp (length err)) err (format nil "exit ~a" code)))))
    (let* ((png (concatenate 'string stem ".png"))
           (octets (with-open-file (s png :element-type '(unsigned-byte 8) :if-does-not-exist nil)
                     (and s (let ((b (make-array (file-length s) :element-type '(unsigned-byte 8))))
                              (read-sequence b s) b)))))
      (ignore-errors (delete-file png))
      (unless octets (error "pdftoppm made no picture"))
      (multiple-value-bind (w h pixels) (lol.image:decode-image octets)
        (unless (and (integerp w) pixels) (error "the page did not decode"))
        (values w h pixels)))))

(defun pdf-make (key)
  "The cache entry for KEY = (path mtime page). Never signals."
  (handler-case
      (destructuring-bind (path mtime page) key
        (declare (ignore mtime))
        (let ((info (pdf-info path)))
          (multiple-value-bind (w h pixels)
              (pdf-render-page path (max 1 (min page (getf info :count))))
            (list :state :done :w w :h h :pixels pixels
                  :count (getf info :count) :title (getf info :title)))))
    (error (e) (list :state :failed :error (princ-to-string e)))))

(defun pdf-maker-loop ()
  (loop
    (let ((key (sb-thread:with-mutex (*pdf-lock*)
                 (loop until (and *pdf-wanted* (not (gethash *pdf-wanted* *pdf-pages*)))
                       do (sb-thread:condition-wait *pdf-cv* *pdf-lock*))
                 *pdf-wanted*)))
      (let ((entry (pdf-make key)))
        (sb-thread:with-mutex (*pdf-lock*)
          (setf (gethash key *pdf-pages*) entry)
          (push (first key) *pdf-ready*))))))

(defun want-pdf-page (key)
  (sb-thread:with-mutex (*pdf-lock*)
    (setf *pdf-wanted* key)
    (sb-thread:condition-notify *pdf-cv*))
  (unless (and *pdf-maker* (sb-thread:thread-alive-p *pdf-maker*))
    (setf *pdf-maker* (sb-thread:make-thread #'pdf-maker-loop :name "pdf-pages"))))

(defun pdf-page-of (path) (gethash path *pdf-page* 1))

(defun pdf-view (s path e preview)
  "The view of a PDF: page (PDF-PAGE-OF PATH) as a picture once it is made, else a
   list saying it is being made. A preview is always page 1."
  (let* ((page (if preview 1 (pdf-page-of path)))
         (key (list path (fentry-mtime e) page))
         (entry (sb-thread:with-mutex (*pdf-lock*) (gethash key *pdf-pages*))))
    (cond
      ((and entry (eq (getf entry :state) :done))
       (let ((count (getf entry :count)))
         (when (> page count) (setf (gethash path *pdf-page*) count))
         (make-view :title (file-title "pdf" path e (format nil "page ~d of ~d~@[ · ~a~]"
                                                           (min page count) count (getf entry :title)))
                    :kind :image :subject s
                    :data (list :width (getf entry :w) :height (getf entry :h)
                                :pixels (getf entry :pixels) :format "PDF page" :path path
                                :pdf-page (min page count) :pdf-count count))))
      (t
       (unless entry (want-pdf-page key))
       (make-view :title (file-title "pdf" path e (human-size (fentry-size e))) :kind :list :subject s
                  :items (list (make-item :label (if entry
                                                     (format nil "(no page: ~a)" (getf entry :error))
                                                     (format nil "rendering page ~d… (the host's pdftoppm)" page)))
                               (make-item :label "t: its text" :subject (subj-pdf-text path))
                               (make-item :label "file information" :subject (subj-file-info path))))))))

;;; ---- the keys ------------------------------------------------------------------------

(defun pdf-pane-p (pane)
  (let ((v (and pane (pane-view pane))))
    (and v (getf (view-data v) :pdf-count) t)))

(defun pdf-goto (pane path page)
  "Show page PAGE of PATH in PANE (clamped to the document). -> a message."
  (let* ((count (or (getf (view-data (pane-view pane)) :pdf-count) 1))
         (page (max 1 (min count page))))
    (setf (gethash path *pdf-page*) page)
    (setf (pane-view pane) (present (pane-subject pane)))
    (damage-pane pane)
    (format nil "page ~d of ~d" page count)))

(defun pdf-key (s pane key)
  "A key in a PDF's pane (file-manager.lisp's SUBJECT-KEY asks first). -> T if it was ours."
  (let* ((path (subj-file-path s))
         (page (pdf-page-of path)))
    (flet ((go-to (n) (setf *browser-status* (pdf-goto pane path n)) t))
      (case key
        ((#\n :page-down #\Space) (go-to (1+ page)))
        ((#\p :page-up) (go-to (1- page)))
        (:home (go-to 1))
        (:end (go-to most-positive-fixnum))
        (#\g (minibuffer-read "Go to page: "
                              (lambda (text)
                                (let ((n (ignore-errors (parse-integer (string-trim " " text)))))
                                  (setf *browser-status*
                                        (if n (pdf-goto pane path n) "not a page number")))))
         t)
        (#\t (trail-push (subj-pdf-text path)) t)
        (t nil)))))

;;; ---- the text ------------------------------------------------------------------------

(defstruct (subj-pdf-text (:constructor subj-pdf-text (path))) path)

(defmethod present ((s subj-pdf-text))
  (let ((path (subj-pdf-text-path s)))
    (multiple-value-bind (text code err)
        (host-program-output (list "pdftotext" "-layout" "-enc" "UTF-8" path "-"))
      (make-view :title (format nil "text of ~a~:[ (pdftotext failed)~;~]" (abbreviate-home path) (eql code 0))
                 :kind :reference :subject s :syntax :plain
                 :text (if (eql code 0)
                           ;; pdftotext separates pages with a form feed
                           (substitute #\Newline #\Page text)
                           (format nil ";; pdftotext: ~a~%" err))))))

;;; ---- the service ---------------------------------------------------------------------

(defun pdf-pages-timeout ()
  (if (or *pdf-ready* (and *pdf-wanted* (not (gethash *pdf-wanted* *pdf-pages*)))) 150 -1))

(defun pdf-pages-run (canvas dirty)
  "On the environment's thread: a page arrived — re-present the panes showing that file."
  (declare (ignore canvas dirty))
  (let ((ready (sb-thread:with-mutex (*pdf-lock*) (shiftf *pdf-ready* '()))))
    (when ready
      (flet ((ours-p (subject) (and (subj-file-p subject)
                                    (member (subj-file-path subject) ready :test #'equal))))
        (forget-minibuffer-preview #'ours-p)
        (dolist (trail *trails*)
          (dolist (p trail)
            (when (ours-p (pane-preview-subject p))
              (setf (pane-preview-subject p) nil)
              (damage-pane p))
            (when (ours-p (pane-subject p))
              (let ((v (ignore-errors (present (pane-subject p)))))
                (when v (setf (pane-view p) v) (damage-pane p))))))))
    nil))

(fb-register-service :pdf-pages :timeout 'pdf-pages-timeout :run 'pdf-pages-run)
