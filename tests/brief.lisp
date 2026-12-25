;;;; An error ends the script with the reason and where it happened, not with pages of frames.
(setf sb-ext:*invoke-debugger-hook*
      (lambda (condition hook)
        (declare (ignore hook))
        (flet ((short (x) (let ((s (remove #\Newline (princ-to-string x)))) (if (> (length s) 700) (concatenate 'string (subseq s 0 700) " ...") s))))
          (let ((*print-length* 6) (*print-level* 3) (*print-pretty* nil))
            (format *error-output* "~&FAILED: ~a~%" (short condition))
            (let ((shown 0))
              (sb-debug:map-backtrace
               (lambda (frame)
                 (let ((name (princ-to-string (sb-di:debug-fun-name (sb-di:frame-debug-fun frame)))))
                   (when (and (< shown 6) (or (search "DEFMECH" name) (search "top level" name))) (incf shown) (format *error-output* "  in ~a~%" name))))))))
        (finish-output *error-output*) (finish-output)
        (sb-ext:exit :code 1 :abort t)))
