;;;; Save pictures of a fight without a window:
;;;;   sbcl --script tools/shots.lisp VIEW [TICK...]
;;;; VIEW is chase or side. PROGRAM and RIVAL can hold the text of the two programs.
(require :asdf)
(asdf:load-asd (truename "defmech.asd"))
(asdf:load-system "defmech/look")
(defun text (name) (uiop:read-file-string (format nil "programs/~a.lisp" name)))
(defun save-ppm (s path &optional (zoom 2))
  (with-open-file (o path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (let ((w (defmech.raster:surface-w s)) (h (defmech.raster:surface-h s)))
      (map nil (lambda (c) (write-byte (char-code c) o)) (format nil "P6~%~d ~d~%255~%" (* zoom w) (* zoom h)))
      (dotimes (y (* zoom h)) (dotimes (x (* zoom w))
        (let ((p (aref (defmech.raster:surface-pixels s) (+ (floor x zoom) (* w (floor y zoom))))))
          (write-byte (ldb (byte 8 16) p) o) (write-byte (ldb (byte 8 8) p) o) (write-byte (ldb (byte 8 0) p) o)))))))
(destructuring-bind (view &rest ticks) (rest sb-ext:*posix-argv*)
  (let* ((fight (defmech.sim:play (defmech.lang:parse (or (uiop:getenv "PROGRAM") (text "first-steps")))
                                  (defmech.lang:parse (or (uiop:getenv "RIVAL") (text "orbit"))) 1))
         (film (defmech.look:make-film* fight)) (s (defmech.raster:make-surface* 338 160)) (view (intern (string-upcase view) :keyword)))
    ;; With no ticks, picture the first of each kind of moment.
    (unless ticks
      (loop for kind in '(:dodge :jump :launch :blast :hit :overheat :cover :intercept)
            for at = (loop for f across (defmech.sim:fight-frames fight)
                           when (find kind (defmech.sim:frame-events f) :key #'defmech.sim:event-kind) return (defmech.sim:frame-tick f))
            when at do (push (princ-to-string (+ at (case kind (:jump 12) (:overheat 30) (:launch 9) (t 3)))) ticks)))
    (format t "The fight has ~d ticks.~%" (defmech.sim:fight-end fight))
    (dolist (tick (mapcar #'parse-integer ticks))
      (defmech.look:draw s film tick :view view)
      (save-ppm s (format nil "build/~(~a~)-~4,'0d.ppm" view tick)))
    (time (dotimes (i 200) (defmech.look:draw s film (* 3 i) :view view)))))
