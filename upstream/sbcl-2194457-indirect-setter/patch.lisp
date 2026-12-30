(in-package "SB-DI")
(sb-ext:without-package-locks
(defun set-compiled-debug-var-slot (debug-var frame value)
  (let* ((escaped (compiled-frame-escaped frame))
         (sc+offset (if escaped
                        (compiled-debug-var-sc+offset debug-var)
                        (or (compiled-debug-var-save-sc+offset debug-var)
                            (compiled-debug-var-sc+offset debug-var)))))
    (if (compiled-debug-var-indirect-sc+offset debug-var)
        (sub-set-debug-var-slot
         (descriptor-sap (sub-access-debug-var-slot (frame-pointer frame)
                                                    sc+offset escaped))
         (compiled-debug-var-indirect-sc+offset debug-var)
         value escaped)
        (sub-set-debug-var-slot (frame-pointer frame) sc+offset value escaped)))))
(in-package "CL-USER")
