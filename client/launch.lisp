(require :asdf)
(when (uiop:getenvp "DEFMECH_SMOKE") (load "tests/brief.lisp"))
;; Stopping the sound player breaks its pipe. A script would die of that.
(sb-sys:enable-interrupt sb-unix:sigpipe :ignore)
(flet ((system (variable file)
         (asdf:load-asd (truename (merge-pathnames file (uiop:ensure-directory-pathname (uiop:getenv variable)))))))
  (system "GLISP_DIR" "glisp.asd")
  (system "GENERIX_DIR" "generix.asd")
  (asdf:load-asd (truename "defmech.asd"))
  (asdf:load-system "defmech/generix"))
(in-package :generix.session)
(let* ((drive (uiop:getenvp "DEFMECH_DRIVE")) (smoke (or drive (equal "yes" (uiop:getenv "DEFMECH_SMOKE"))))
       (generix.front-panel:*front-panel-async-probes-p* nil)
       (s (make-workspace-session :width 1280 :height 862 :headless-p smoke :nested-p (not smoke)
                                  :launch-listener-p nil :launch-inspector-p nil)))
  (unwind-protect
       (let ((window (invoke-command 'defmech.generix:open-defmech nil)))
         (generix.theme:switch-theme :litho-charcoal)
         (if smoke
             (progn
               (load (merge-pathnames "tests/test-helpers.lisp"
                                      (uiop:ensure-directory-pathname (uiop:getenv "GENERIX_DIR"))))
               (load (if drive "tools/drive.lisp" "tests/window.lisp"))
               (uiop:symbol-call :defmech.generix (if drive :drive :smoke) s window))
             ;; Closing the outer window removes the only output, so stop then too.
             (loop while (and (session-running-p s) (native-window-live-p window)
                              (engine-output-ready-p (session-engine s)))
                   do (session-step s :timeout-ms (if (defmech.generix:moving-p s) 8 120)))))
    (destroy-desktop-session s)))
