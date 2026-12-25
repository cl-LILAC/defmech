;;;; Start the game the way a player does, as a window on another desktop, then
;;;; close it. The host is a headless compositor.
(require :asdf)
(load "tests/brief.lisp")
(dolist (entry '(("GLISP_DIR" "glisp.asd") ("GENERIX_DIR" "generix.asd")))
  (asdf:load-asd (truename (merge-pathnames (second entry) (uiop:ensure-directory-pathname (uiop:getenv (first entry)))))))
(asdf:load-system "generix/base")
(in-package :generix.session)
(let ((s (make-desktop-session :width 1440 :height 1000 :headless-p t :nested-p nil)) (proc nil) (seen nil) (closed nil))
  (unwind-protect
       (let ((deadline (+ (get-universal-time) 60)))
         (setf proc (sb-ext:run-program "/usr/bin/env"
                                        (list "-u" "DEFMECH_SMOKE" (format nil "WAYLAND_DISPLAY=~a/~a" (uiop:getenv "XDG_RUNTIME_DIR") (session-display-name s))
                                              (format nil "DEFMECH_DATA=~abuild/nested-save/" (uiop:getcwd)) "./defmech")
                                        :output *standard-output* :error *error-output* :wait nil))
         (loop while (and (sb-ext:process-alive-p proc) (< (get-universal-time) deadline)) do
           (session-step s :timeout-ms 10)
           (let ((top (find :foreign (engine-list-active-surfaces (session-engine s)) :key #'surface-entry-kind)))
             (when top
               (unless seen (setf seen (get-internal-real-time)))
               (when (and (not closed) (> (- (get-internal-real-time) seen) (* 2 internal-time-units-per-second)))
                 (setf closed t)
                 (backend-close-surface (session-backend s) (surface-entry-id top))))))
         (assert closed () "The game window never appeared.")
         (assert (not (sb-ext:process-alive-p proc)) () "The game kept running after its window closed.")
         (assert (zerop (sb-ext:process-exit-code proc)))
         (assert (probe-file "build/nested-save/pilot.lisp"))
         (format t "~&Opened on a desktop, saved and closed.~%"))
    (when (and proc (sb-ext:process-alive-p proc)) (sb-ext:process-kill proc 15))
    (destroy-desktop-session s)))
