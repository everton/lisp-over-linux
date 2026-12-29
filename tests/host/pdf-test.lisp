;;;; pdf-test.lisp — host test for a PDF in the file manager (src/files/pdf.lisp)
;;;; against the real shell drawn headless and the build host's poppler-utils (which
;;;; the image reaches through the container; here, with no lol-ct, directly —
;;;; HOST-PROGRAM-OUTPUT). The PDF is written by hand: two pages, one word each.
;;;;
;;;;   sbcl --script tests/host/pdf-test.lisp

(defvar cl-user::*render-frame-library* t)
(load (merge-pathnames "../../tools/render-frame.lisp" (make-pathname :directory (pathname-directory *load-truename*))))

(in-package :cl-user)

(defvar *fails* 0)
(defvar *checks* 0)
(defun check (name ok)
  (incf *checks*)
  (format t "~&  ~70a ~:[FAIL~;PASS~]~%" name ok)
  (unless ok (incf *fails*)))

(unless (probe-file "/usr/bin/pdftoppm")
  (format t "~&(skipped: no pdftoppm — apt install poppler-utils)~%")
  (sb-ext:exit :code 0))

(let ((*load-verbose* nil))
  (handler-bind ((warning #'muffle-warning))
    (load (merge-pathnames "src/graphics/fb.lisp" *root-dir*))
    (load (merge-pathnames "src/browser/fb-browser.lisp" *root-dir*))
    (load (merge-pathnames "src/files/pdf.lisp" *root-dir*))))

(defun minimal-pdf (pages)
  "A valid PDF with one page per string in PAGES, each showing it in Helvetica."
  (let* ((n (length pages))
         (objs '()))
    ;; 1 catalog, 2 pages, 3 font, then per page: page object, content stream
    (push "<< /Type /Catalog /Pages 2 0 R >>" objs)
    (push (format nil "<< /Type /Pages /Kids [~{~d 0 R~^ ~}] /Count ~d >>"
                  (loop for i below n collect (+ 4 (* 2 i))) n)
          objs)
    (push "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>" objs)
    (loop for text in pages for i from 0
          for stream = (format nil "BT /F1 48 Tf 72 700 Td (~a) Tj ET" text)
          do (push (format nil "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Resources << /Font << /F1 3 0 R >> >> /Contents ~d 0 R >>"
                           (+ 5 (* 2 i)))
                   objs)
             (push (format nil "<< /Length ~d >>~%stream~%~a~%endstream" (length stream) stream) objs))
    (setf objs (nreverse objs))
    ;; one string, grown piece by piece: an object's offset is the length so far
    (let ((doc (format nil "%PDF-1.4~%")) (offsets '()))
      (loop for o in objs for k from 1
            do (push (length doc) offsets)
               (setf doc (concatenate 'string doc (format nil "~d 0 obj~%~a~%endobj~%" k o))))
      (let ((xref (length doc)))
        (concatenate 'string doc
                     (format nil "xref~%0 ~d~%0000000000 65535 f ~%" (1+ (length objs)))
                     (format nil "~{~10,'0d 00000 n ~%~}" (reverse offsets))
                     (format nil "trailer~%<< /Size ~d /Root 1 0 R >>~%startxref~%~d~%%%EOF~%"
                             (1+ (length objs)) xref))))))

(defvar *dir* (format nil "/tmp/lol-pdf-test-~d/" (sb-unix:unix-getpid)))
(defvar *pdf* (concatenate 'string *dir* "two.pdf"))
(ensure-directories-exist *dir*)
(with-open-file (o *pdf* :direction :output :if-exists :supersede :external-format :latin-1)
  (write-string (minimal-pdf '("Lambda" "Genera")) o))

(format t "~&== poppler, through host-program-output ==~%")
(let ((info (pdf-info *pdf*)))
  (check "pdfinfo: 2 pages" (eql 2 (getf info :count))))
(multiple-value-bind (w h pixels) (pdf-render-page *pdf* 2)
  (check (format nil "pdftoppm: page 2 as ~dx~d pixels" w h)
         (and (= (max w h) *pdf-page-pixels*) (< w h) pixels)))
(multiple-value-bind (out code err) (host-program-output (list "pdfinfo" "/nonexistent.pdf"))
  (declare (ignore out))
  (check "a failing program: its exit code and stderr" (and (/= code 0) (search "nonexistent" err))))

(format t "~&== the file manager ==~%")
(set-browser-font
 (open-browser-font (list "/usr/share/fonts/truetype/dejavu/DejaVuSansMono.ttf")
                    (merge-pathnames "initramfs/cozette.lolf" *root-dir*)))
(check "a PDF sniffs as :pdf" (eq :pdf (sniff (read-prefix *pdf* 1024) "two.pdf")))
(defun settle (subject)
  "Present SUBJECT until its page is made (the maker thread), as the service would."
  (loop repeat 300
        for v = (present subject)
        until (eq (view-kind v) :image)
        do (sleep 0.02)
        finally (return v)))
(let ((v (present (subj-file *pdf*))))
  (check "first look: rendering, a list" (eq (view-kind v) :list)))
(let ((v (settle (subj-file *pdf*))))
  (check "then page 1 as a picture" (and (eq (view-kind v) :image) (eql 1 (getf (view-data v) :pdf-page))))
  (check "the title says page 1 of 2" (search "page 1 of 2" (view-title v))))
(open-environment (subj-file *pdf*))
(setf *world* (make-desk 1280 720))
(let ((pane (current-pane)))
  (setf (pane-view pane) (settle (pane-subject pane)))
  (check "its pane is a PDF pane" (pdf-pane-p pane))
  (check "n goes to page 2" (and (subject-key (pane-subject pane) pane #\n 0)
                                  (eql 2 (pdf-page-of *pdf*))))
  (setf (pane-view pane) (settle (pane-subject pane)))
  (check "page 2 shown" (eql 2 (getf (view-data (pane-view pane)) :pdf-page)))
  (subject-key (pane-subject pane) pane #\n 0)
  (check "n on the last page stays" (eql 2 (pdf-page-of *pdf*)))
  (subject-key (pane-subject pane) pane :home 0)
  (check "Home: page 1" (eql 1 (pdf-page-of *pdf*)))
  (check "the hints offer the pages" (assoc "n/p" (subject-hints (pane-subject pane) pane) :test #'equal)))
(let ((v (present (subj-pdf-text *pdf*))))
  (check "t: the text, both pages" (and (search "Lambda" (view-text v)) (search "Genera" (view-text v))))
  (check "as a text view (C-s searches it)" (eq (view-kind v) :reference)))
(let ((bad (concatenate 'string *dir* "bad.pdf")))
  (with-open-file (o bad :direction :output :if-exists :supersede) (write-string "%PDF-1.4 not really" o))
  (let ((v (loop repeat 300 for v = (present (subj-file bad))
                 until (search "no page" (format nil "~{~a~}" (mapcar #'item-label (view-items v))))
                 do (sleep 0.02) finally (return v))))
    (check "a broken PDF says why, it does not raise"
           (search "no page" (format nil "~{~a~}" (mapcar #'item-label (view-items v)))))))

(sb-ext:delete-directory *dir* :recursive t)
(format t "~&~d checks, ~d failed~%" *checks* *fails*)
(sb-ext:exit :code (if (zerop *fails*) 0 1))
