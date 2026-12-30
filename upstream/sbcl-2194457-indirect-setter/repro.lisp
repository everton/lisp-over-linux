;;; (setf sb-di:debug-var-value) on an indirect variable overwrites the saved
;;; parent frame pointer instead of the variable.  Run: sbcl --script repro.lisp
(defun call-it (f) (funcall f))
(defun indirect (x)
  (declare (optimize (debug 2)))
  (let ((acc (* x 10)))
    (flet ((h () (cerror "go on" "boom") (incf acc x)))
      (declare (dynamic-extent #'h))
      (call-it #'h)
      (list acc x))))

(defun find-frame (name)
  (loop for f = (sb-di:top-frame) then (sb-di:frame-down f)
        while f
        when (equal (sb-di:debug-fun-name (sb-di:frame-debug-fun f)) name)
          return f))

(print
 (handler-bind
     ((simple-error
        (lambda (c)
          (let* ((f (find-frame '(flet h :in indirect)))
                 (v (find "ACC" (sb-di::debug-fun-debug-vars (sb-di:frame-debug-fun f))
                          :key (lambda (v) (symbol-name (sb-di:debug-var-symbol v))) :test #'string=)))
            (format t "~&acc reads ~s, validity ~s~%"
                    (sb-di:debug-var-value v f)
                    (sb-di:debug-var-validity v (sb-di:frame-code-location f)))
            (setf (sb-di:debug-var-value v f) 100)
            (format t "after (setf ... 100), acc reads back: ~s~%" (ignore-errors (sb-di:debug-var-value v f)))
            (finish-output)
            (continue c)))))
   (indirect 3)))
;; expected (100 + 3 = 103, x = 3): (103 3)
