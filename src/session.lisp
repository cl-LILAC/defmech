;;;; One player at the bench: a program, a rival, the last fight and a place in it.
(defpackage :defmech.session
  (:use :cl) (:local-nicknames (:l :defmech.lang) (:m :defmech.manual) (:s :defmech.sim) (:x :defmech.text))
  (:export :bench :make-bench :open-bench :bench-text :bench-caret :bench-program :bench-problem
           :bench-problem-at :bench-fight :bench-tick :bench-seed :bench-beaten :bench-rival-text
           :bench-score :bench-joined
           :edit :undo :redo :fight :fight-on :new-start :try-many :seek :next-hit :stale-p :start-over
           :now :explain :report :save :read-text :modernise))
(in-package :defmech.session)

(defstruct bench
  (text "" :type string) (caret 0 :type fixnum) (past '()) (future '())
  program problem (problem-at 0)        ; the newest text, or why it cannot run
  rival (rival-text "") fight (tick 0 :type fixnum) (seed 0 :type fixnum)
  joined                                ; tick where a revised program took over
  beaten score directory)

(defun read-text (path)
  (with-open-file (in path :external-format :utf-8)
    (with-output-to-string (out)
      (loop for line = (read-line in nil) while line do (write-line line out)))))
(defun write-text (path text)
  (ensure-directories-exist path)
  (let ((draft (make-pathname :type "new" :defaults path)))
    (with-open-file (out draft :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string text out))
    (rename-file draft path)))
(defun save-file (bench name) (merge-pathnames name (bench-directory bench)))
(defun save (bench)
  (when (bench-directory bench)
    (write-text (save-file bench "pilot.lisp") (bench-text bench))
    (when (bench-beaten bench) (write-text (save-file bench "beaten.txt") "orbit"))))

;; Programs saved before 2026-12-23 used bare readings, like distance. They were kept in
;; program.lisp, which is left as it was.
(defparameter +old-words+
  '(("distance" . "(distance rival)") ("off-aim" . "(off-aim)") ("heat" . "(heat)") ("armor" . "(armor)")
    ("missile" . "(distance missile)") ("rival-heat" . "(heat rival)")))
(defun modernise (text)
  "Rewrite an old program in the present language. Comments stay as they are."
  (with-output-to-string (out)
    (loop with at = 0 while (< at (length text)) do
      (let ((c (char text at)))
        (cond ((char= c #\;) (let ((end (or (position #\Newline text :start at) (length text)))) (write-string text out :start at :end end) (setf at end)))
              ((find c '(#\Space #\Newline #\Tab #\( #\))) (write-char c out) (incf at))
              (t (multiple-value-bind (word from) (m:word-at text at)
                   (write-string (or (cdr (assoc word +old-words+ :test #'string-equal)) word) out)
                   (setf at (+ from (length word))))))))))
(defun saved-text (bench)
  (let ((new (probe-file (save-file bench "pilot.lisp"))) (old (probe-file (save-file bench "program.lisp"))))
    (cond (new (read-text new)) (old (modernise (read-text old))))))

(defun check-text (bench)
  (handler-case (setf (bench-program bench) (l:parse (bench-text bench)) (bench-problem bench) nil)
    (l:pilot-error (e)
      (setf (bench-program bench) nil (bench-problem bench) (l:pilot-error-text e)
            (bench-problem-at bench) (l:pilot-error-start e)))))

(defun open-bench (&key starter rival directory)
  "STARTER and RIVAL are program text. DIRECTORY holds the player's save, or NIL to keep nothing."
  (let* ((bench (make-bench :rival-text rival :rival (l:parse rival) :directory directory))
         (saved (and directory (saved-text bench))))
    (setf (bench-text bench) (or saved starter)
          (bench-beaten bench) (and directory (probe-file (save-file bench "beaten.txt")) t))
    (check-text bench)
    (fight bench)
    bench))

(defun edit (bench text caret)
  (unless (string= text (bench-text bench))
    (push (cons (bench-text bench) (bench-caret bench)) (bench-past bench))
    (setf (bench-future bench) nil (bench-text bench) text (bench-score bench) nil)
    (check-text bench))
  (setf (bench-caret bench) (max 0 (min caret (length text)))))
(defun travel (bench from to)
  (when from
    (setf (bench-text bench) (car (first from)) (bench-caret bench) (cdr (first from))
          (bench-past bench) (first to) (bench-future bench) (second to) (bench-score bench) nil)
    (check-text bench)))
(defun undo (bench)
  (travel bench (bench-past bench)
          (list (rest (bench-past bench))
                (cons (cons (bench-text bench) (bench-caret bench)) (bench-future bench)))))
(defun redo (bench)
  (travel bench (bench-future bench)
          (list (cons (cons (bench-text bench) (bench-caret bench)) (bench-past bench))
                (rest (bench-future bench)))))
(defun start-over (bench text) (edit bench text 0))

(defun finish (bench fight)
  (setf (bench-fight bench) fight)
  ;; A win joined halfway is practice. Unlock the source by winning a whole fight.
  (when (and (eql 0 (s:fight-winner fight)) (null (bench-joined bench))) (setf (bench-beaten bench) t))
  (save bench)
  fight)
(defun fight (bench)
  "Fight from the beginning with the current text."
  (when (bench-program bench)
    (setf (bench-tick bench) 0 (bench-joined bench) nil)
    (finish bench (s:play (bench-program bench) (bench-rival bench) (bench-seed bench)))))
(defun fight-on (bench)
  "Keep what happened up to now and let the current text take over."
  (when (and (bench-program bench) (bench-fight bench))
    (let ((tick (min (bench-tick bench) (1- (s:fight-end (bench-fight bench))))))
      (setf (bench-joined bench) (if (zerop tick) nil tick) (bench-tick bench) tick)
      (finish bench (s:resume (bench-fight bench) tick (bench-program bench))))))
(defun new-start (bench)
  (when (bench-program bench) (incf (bench-seed bench)) (fight bench)))
(defun try-many (bench &optional (count 100))
  "Fight from COUNT other starts and remember (wins losses draws)."
  (when (bench-program bench)
    (setf (bench-score bench)
          (multiple-value-list (s:series (bench-program bench) (bench-rival bench) count :from 1000)))))

(defun now (bench) (s:frame-at (bench-fight bench) (bench-tick bench)))
(defun seek (bench tick)
  (setf (bench-tick bench) (max 0 (min tick (s:fight-end (bench-fight bench))))))
(defun next-hit (bench direction)
  "Go to the next moment the player was hurt or overheated."
  (loop with fight = (bench-fight bench)
        for tick = (+ (bench-tick bench) direction) then (+ tick direction)
        while (<= 0 tick (s:fight-end fight))
        when (some (lambda (e) (and (eql 0 (s:event-who e)) (member (s:event-kind e) '(:hit :blast :overheat))))
                   (s:frame-events (s:frame-at fight tick)))
          return (seek bench tick)))
(defun stale-p (bench)
  "True if the text has changed since the fight on screen."
  (string/= (bench-text bench) (l:program-source (aref (s:fight-programs (bench-fight bench)) 0))))

(defun explain (order)
  "An order as the program wrote it and the test behind it, as two strings."
  (destructuring-bind (&optional test . failed) (first (l:reasons order))
    (values (l:node-text (l:shown-node order))
            (cond ((null test) nil)
                  ((eq :constant (l:node-kind test)) "nothing above applied")
                  (failed (format nil "not ~a" (l:node-text test)))
                  (t (l:node-text test))))))

(defun report (fight)
  "What decided the fight, as a list of short sentences about the player."
  (let ((shots 0) (landed 0) (hurt 0) (behind 0) (boiled 0) (stalled 0) (stopped 0) (puzzles 0) (puzzle nil))
    (loop for f across (s:fight-frames fight)
          for orders = (aref (s:frame-orders f) 0)
          do (when (and orders (l:orders-stalled orders)) (incf stalled))
             (when (and orders (l:orders-puzzle orders)) (incf puzzles) (unless puzzle (setf puzzle (l:orders-puzzle orders))))
             (dolist (e (s:frame-events f))
               (case (s:event-kind e)
                 (:intercept (when (eql 0 (s:event-who e)) (incf stopped)))
                 ((:fire :launch) (when (eql 0 (s:event-who e)) (incf shots)))
                 ((:hit :blast) (cond ((eql 1 (s:event-who e)) (incf landed))
                                      (t (incf hurt) (when (s:event-rear e) (incf behind)))))
                 (:overheat (when (eql 0 (s:event-who e)) (incf boiled))))))
    (remove nil
            (list (format nil "~d of your ~d shots hit." landed shots)
                  (format nil "You were hit ~d time~:p~[~:;, ~:*~d from behind~]." hurt behind)
                  (when (plusp stopped) (format nil "You shot down ~d missile~:p." stopped))
                  (when puzzle
                    (format nil "~a ~a. That happened on ~d tick~:p." (l:node-text (car puzzle)) (cdr puzzle) puzzles))
                  (when (plusp boiled) (format nil "You overheated ~d time~:p." boiled))
                  (when (plusp stalled) (format nil "Your program ran out of steps on ~d tick~:p." stalled))))))
