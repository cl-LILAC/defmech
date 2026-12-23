;;;; The pilot language. A program is a sequence of expressions, evaluated from
;;;; the top on every tick. It has no loops, functions or storage, so each form
;;;; has one parent and an order can always be traced to the text that gave it.
(defpackage :defmech.lang
  (:use :cl)
  (:export :parse :pilot-error :pilot-error-text :pilot-error-start
           :program :program-source :program-nodes
           :node :node-kind :node-op :node-start :node-end :node-parent :node-id :node-args
           :run :orders :orders-move :orders-burst :orders-fire :orders-launch
           :orders-steps :orders-stalled :+budget+ :+senses+ :+commands+
           :node-text :node-of-p :reason))
(in-package :defmech.lang)

(defconstant +budget+ 64 "Evaluation steps a mech's computer has per tick.")
(defconstant +largest+ 1000000)
(defconstant +deepest+ 32)

(defparameter +senses+ #(:distance :off-aim :heat :armor :missile :rival-heat)
  "Readings in the order RUN expects them.")
(defparameter +commands+ '(:advance :retreat :circle :dodge :jump :fire :launch))
(defparameter +sided+ '(:circle :dodge))
;; Name, least and most arguments. NIL means any number.
(defparameter +forms+
  '((:do 1 nil) (:if 2 3) (:when 2 nil) (:unless 2 nil) (:cond 1 nil)
    (:and 1 nil) (:or 1 nil) (:not 1 1)
    (:< 2 2) (:> 2 2) (:<= 2 2) (:>= 2 2) (:= 2 2)
    (:+ 1 nil) (:- 1 nil) (:* 1 nil)))

(define-condition pilot-error (error)
  ((text :initarg :text :reader pilot-error-text)
   (start :initarg :start :reader pilot-error-start))
  (:report (lambda (c s) (write-string (pilot-error-text c) s))))
(defun fail (start control &rest args)
  (error 'pilot-error :start start :text (apply #'format nil control args)))

(defstruct node
  (kind :form :type symbol)             ; :number :constant :sense :side :command :form :clause
  op                                    ; keyword, number or sense index
  (args #() :type simple-vector)
  (start 0 :type fixnum) (end 0 :type fixnum)
  (id 0 :type fixnum) parent
  (source "" :type string))              ; the whole program, shared by its nodes
(defmethod print-object ((n node) stream)
  (print-unreadable-object (n stream) (format stream "NODE ~s ~s" (node-kind n) (node-op n))))
(defstruct program (source "" :type string) (nodes #() :type simple-vector) (body #() :type simple-vector))

;;; Text to raw lists. Atoms are (string start end). Lists are (:list items start end).
(defun raw-forms (text)
  (let ((pos 0) (end (length text)))
    (labels ((peek () (and (< pos end) (char text pos)))
             (blank ()
               (loop for c = (peek) while c do
                 (cond ((member c '(#\Space #\Tab #\Newline #\Return)) (incf pos))
                       ((char= c #\;) (setf pos (or (position #\Newline text :start pos) end)))
                       (t (return)))))
             (item (depth)
               (let ((start pos) (c (peek)))
                 (when (> depth +deepest+) (fail start "This is nested too deeply."))
                 (cond ((char= c #\() (incf pos)
                        (let ((items '()))
                          (loop (blank)
                                (let ((c (peek)))
                                  (cond ((null c) (fail start "This parenthesis is never closed."))
                                        ((char= c #\)) (incf pos) (return))
                                        (t (push (item (1+ depth)) items)))))
                          (list :list (nreverse items) start pos)))
                       ((char= c #\)) (fail start "There is an extra closing parenthesis here."))
                       (t (setf pos (or (position-if (lambda (c) (find c '(#\Space #\Tab #\Newline #\Return #\( #\) #\;)))
                                                     text :start pos)
                                        end))
                          (list (subseq text start pos) start pos))))))
      (loop do (blank) while (peek) collect (item 0)))))

(defun known (name set) (find name set :test #'string-equal))
(defun integer-text-p (s)
  (let ((from (if (and (> (length s) 1) (find (char s 0) "+-")) 1 0)))
    (and (< from (length s)) (every (lambda (c) (char<= #\0 c #\9)) (subseq s from)))))

(defun parse (text)
  "Turn TEXT into a PROGRAM or signal PILOT-ERROR."
  (let ((nodes (make-array 32 :adjustable t :fill-pointer 0)) (text (coerce text 'simple-string)))
    (labels
        ((new (kind op start end parent)
           (let ((n (make-node :kind kind :op op :start start :end end :parent parent
                               :id (length nodes) :source text)))
             (vector-push-extend n nodes) n))
         (children (n raws &optional (fn #'expr))
           (setf (node-args n) (map 'simple-vector (lambda (r) (funcall fn r n)) raws))
           n)
         (atom* (raw parent)
           (destructuring-bind (s start end) raw
             (flet ((new (kind op) (new kind op start end parent)))
               (cond ((integer-text-p s)
                      (let ((v (parse-integer s)))
                        (when (> (abs v) +largest+) (fail start "~a is too large." s))
                        (new :number v)))
                     ((string-equal s "t") (new :constant t))
                     ((string-equal s "else") (new :constant t))
                     ((string-equal s "nil") (new :constant nil))
                     ((position s +senses+ :test #'string-equal)
                      (new :sense (position s +senses+ :test #'string-equal)))
                     ((or (known s +commands+) (known s (mapcar #'first +forms+)))
                      (fail start "~a needs parentheses, like (~:*~a)." (string-downcase s)))
                     (t (fail start "This mech does not know the word ~a." s))))))
         (clause (raw parent)
           (unless (and (eq (first raw) :list) (rest (second raw)))
             (fail (if (eq (first raw) :list) (third raw) (second raw))
                   "Each part of cond needs a test and something to do, like ((> heat 80) (retreat))."))
           (children (new :clause :clause (third raw) (fourth raw) parent) (second raw)))
         (side (raw parent)
           (let ((side (and (not (eq (first raw) :list)) (known (first raw) '(:left :right)))))
             (unless side (fail (if (eq (first raw) :list) (third raw) (second raw)) "Choose left or right here."))
             (new :side side (second raw) (third raw) parent)))
         (expr (raw parent)
           (if (not (eq (first raw) :list))
               (atom* raw parent)
               (destructuring-bind (items start end) (rest raw)
                 (unless items (fail start "There is nothing inside these parentheses."))
                 (when (eq (first (first items)) :list)
                   (fail start "A form starts with a word. Use do to give several orders."))
                 (let* ((name (first (first items))) (args (rest items)) (count (length args))
                        (command (known name +commands+))
                        (form (find name +forms+ :key #'first :test #'string-equal)))
                   (cond (command
                          (when (> count (if (member command +sided+) 1 0))
                            (fail start "~a ~:[takes no arguments~;takes left or right~]."
                                  (string-downcase name) (member command +sided+)))
                          (children (new :command command start end parent) args #'side))
                         (form
                          (destructuring-bind (op least most) form
                            (when (or (< count least) (and most (> count most)))
                              (fail start "~a needs ~d~@[ to ~d~]~:[~; or more~] part~:p."
                                    (string-downcase name) least (and most (/= most least) most) (null most)))
                            (children (new :form op start end parent) args
                                      (if (eq op :cond) #'clause #'expr))))
                         ((position name +senses+ :test #'string-equal)
                          (fail start "~a is a reading. Write it without parentheses." (string-downcase name)))
                         (t (fail (second (first items)) "This mech does not know the word ~a." name))))))))
      (let ((raws (raw-forms text)))
        (unless raws (fail 0 "The program is empty, so the mech will stand still."))
        (let ((body (map 'simple-vector (lambda (r) (expr r nil)) raws)))
          (make-program :source text :body body :nodes (coerce nodes 'simple-vector)))))))

;;; Each channel takes one order a tick. A later order replaces an earlier one.
(defstruct orders move burst fire launch (steps 0 :type fixnum) stalled)

(defun run (program senses &optional (budget +budget+))
  "Evaluate PROGRAM against SENSES. Running out of steps keeps the orders given so far."
  (let ((out (make-orders)) (steps 0))
    (declare (type fixnum steps budget) (type simple-vector senses))
    (block thinking
      (labels
          ((clamp (n) (max (- +largest+) (min +largest+ n)))
           (body (args from) (let (v) (loop for i from from below (length args) do (setf v (ev (svref args i)))) v))
           (compare (fn args)
             ;; Nothing is neither near nor far, so (< missile 20) is false in clear air.
             (let ((a (ev (svref args 0))) (b (ev (svref args 1))))
               (and (integerp a) (integerp b) (funcall fn a b))))
           (arith (fn args)
             (let ((acc (ev (svref args 0))))
               (when (and (= 1 (length args)) (eq fn #'-) (integerp acc)) (setf acc (- acc)))
               (loop for i from 1 below (length args)
                     for v = (ev (svref args i))
                     do (setf acc (and (integerp acc) (integerp v) (clamp (funcall fn acc v)))))
               (and (integerp acc) acc)))
           (ev (n)
             (when (>= steps budget)
               (setf (orders-stalled out) n)
               (return-from thinking))
             (incf steps)
             (let ((args (node-args n)))
               (ecase (node-kind n)
                 ((:number :constant) (node-op n))
                 (:sense (svref senses (node-op n)))
                 (:command
                  (case (node-op n)
                    (:fire (setf (orders-fire out) n))
                    (:launch (setf (orders-launch out) n))
                    ((:dodge :jump) (setf (orders-burst out) n))
                    (t (setf (orders-move out) n)))
                  t)
                 (:form
                  (ecase (node-op n)
                    (:do (body args 0))
                    (:if (cond ((ev (svref args 0)) (ev (svref args 1)))
                               ((> (length args) 2) (ev (svref args 2)))))
                    (:when (when (ev (svref args 0)) (body args 1)))
                    (:unless (unless (ev (svref args 0)) (body args 1)))
                    (:cond (loop for c across args
                                 for parts = (node-args c)
                                 when (ev (svref parts 0)) return (body parts 1)))
                    (:and (let ((v t)) (loop for a across args always (setf v (ev a))) v))
                    (:or (loop for a across args thereis (ev a)))
                    (:not (not (ev (svref args 0))))
                    (:< (compare #'< args)) (:> (compare #'> args)) (:= (compare #'= args))
                    (:<= (compare #'<= args)) (:>= (compare #'>= args))
                    (:+ (arith #'+ args)) (:- (arith #'- args)) (:* (arith #'* args))))))))
        (body (program-body program) 0)))
    (setf (orders-steps out) steps)
    out))

(defun node-text (node)
  (subseq (node-source node) (node-start node) (node-end node)))
(defun node-of-p (node program)
  "True if NODE belongs to PROGRAM, so its position means something there."
  (let ((nodes (program-nodes program)))
    (and (< (node-id node) (length nodes)) (eq node (svref nodes (node-id node))))))

(defun reason (node)
  "The nearest test that let NODE run. The second value is true if it had to fail."
  (loop for child = node then parent
        for parent = (node-parent child)
        while parent
        for op = (node-op parent) for args = (node-args parent)
        do (when (and (plusp (length args)) (not (eq child (svref args 0))))
             (case op
               ((:when :clause) (return (values (svref args 0) nil)))
               (:unless (return (values (svref args 0) t)))
               (:if (return (values (svref args 0) (and (> (length args) 2) (eq child (svref args 2))))))))))
