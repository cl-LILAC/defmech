;;;; Playing the sound of the replay. One thread mixes and feeds one player process,
;;;; only while a replay moves. Stopping the process is what makes silence immediate.
(in-package :defmech.generix)

(defvar *speaker* :auto "The player command, or NIL for none. Tests put their own here.")
(defun speaker ()
  (when (eq *speaker* :auto)
    (setf *speaker* (and (not (uiop:getenvp "DEFMECH_SILENT")) '("pw-play" "--raw" "--rate=24000" "--channels=2" "--format=s16" "--media-role=Game" "-"))))
  *speaker*)
(defstruct band fight since pace process stopped done)
(defvar *band* nil "What is being played now.")
(defun hush ()
  (let ((b (shiftf *band* nil)))
    (when (and b (not (band-done b)))
      (setf (band-stopped b) t)
      (let ((p (band-process b))) (when p (ignore-errors (sb-ext:process-kill p 15)))))))
(defun perform (band film from)
  "Runs in its own thread. Mix FILM from where the replay is now and feed the player until the end."
  (let ((process nil))
    (handler-case
        (unwind-protect
             (progn
               (setf process (sb-ext:run-program (first *speaker*) (rest *speaker*) :search t :wait nil :input :stream :output nil :error nil)
                     (band-process band) process)
               (n:sounds)
               ;; Making the sounds and starting the player took a moment. Catch up with the picture.
               (let* ((late (/ (- (stamp) (band-since band)) internal-time-units-per-second))
                      (mixer (n:make-mixer* film (ceiling (k:time-of film (+ (k:clock-of film from) (* late s:+rate+ (band-pace band))))) (band-pace band))) (in (sb-ext:process-input process)))
                 (loop until (or (band-stopped band) (n:mixer-done-p mixer)) do (write-sequence (n:octets (n:mix mixer) 0.7f0) in))
                 (close in :abort (band-stopped band)))
               (sb-ext:process-wait process))
          (setf (band-done band) t (band-process band) nil)
          (when process
            (when (sb-ext:process-alive-p process) (ignore-errors (sb-ext:process-kill process 15)))
            (sb-ext:process-wait process) (sb-ext:process-close process)))
      ;; No player, or it went away. The game goes on without sound.
      (error () (unless (band-stopped band) (setf *speaker* nil))))))
(defun attend (v)
  "Make what is heard fit what V shows. V is NIL when the game is not in sight. Called all the time, so it does nothing if nothing changed."
  (let* ((band *band*) (b (and v (bench v))) (fight (and b (b:bench-fight b))) (same (and band (eq fight (band-fight band)))))
    (cond ((and v (playing-p v) (speaker) (not (b:bench-quiet b)))
           (unless (and same (eql (since v) (band-since band)))
             (hush)
             (let ((new (make-band :fight fight :since (since v) :pace (pace v))) (film (film-of v)) (from (from v)))
               (setf *band* new)
               (sb-thread:make-thread (lambda () (perform new film from)) :name "DEFMECH sound"))))
          ((null band))
          ;; The last blow is still ringing when the replay stops by itself.
          ((and same (not (b:bench-quiet b)) (= (b:bench-tick b) (s:fight-end fight)) (not (band-stopped band)))
           (when (band-done band) (setf *band* nil)))
          (t (hush)))))
