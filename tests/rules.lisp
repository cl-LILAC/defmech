(load "tests/brief.lisp")
(load "tests/load.lisp")
(defpackage :defmech.tests (:use :cl)
  (:local-nicknames (:l :defmech.lang) (:sp :defmech.space) (:s :defmech.sim) (:x :defmech.text) (:b :defmech.session)
                    (:m :defmech.manual) (:p :defmech.parts) (:la :defmech.ladder) (:r :defmech.raster) (:k :defmech.look)))
(in-package :defmech.tests)
(defvar *checks* 0)
(defmacro check (form) `(progn (incf *checks*) (assert ,form)))
;; A quiet moment: the rival 40 m ahead and nothing in the air.
(defun view (&key (gap 40) (heat 0) missile (turned 0))
  (let ((f (s::make-frame :mechs (vector (s::make-mech :x 0 :y 0 :heading turned :heat (* 10 heat)) (s::make-mech :x (* 1000 gap) :heading 2048)))))
    (when missile (push (s::make-shot :kind :mine :owner 1 :x 5000 :y 5000) (s:frame-shots f)) (push (s::make-shot :kind :missile :owner 1 :lock t :x (* 1000 missile) :z 1800 :dx -1050) (s:frame-shots f)))
    (s:things f 0)))
(defun known (text build) (l:parse text (lambda (w) (p:missing w build))))
(defun barred (text build) (handler-case (progn (known text build) nil) (l:pilot-error (e) (l:pilot-error-text e))))
(defun orders (text &rest view) (values (l:run (l:parse text) (apply #'view view))))
(defun value (text &rest view) (l:show (nth-value 1 (l:run (l:parse text) (apply #'view view)))))
(defun toward (order) (let ((at (and order (l:order-toward order)))) (if (sp:thing-p at) (sp:thing-name at) at)))
(defun why (order) (mapcar (lambda (r) (l:node-text (car r))) (l:reasons order)))
(defun calls (order) (mapcar #'l:node-text (l:trace-of order)))
(defun problem (text) (handler-case (progn (l:parse text) nil) (l:pilot-error (e) (l:pilot-error-start e))))
(defun file (name) (b:read-text (format nil "programs/~a.lisp" name)))

(defparameter *old-orbit* "(define (lined-up?) (< (off-aim) 25))
(cond ((> (distance rival) 13) (advance)) (else (circle left)))
(when (and (lined-up?) (< (heat) 70)) (fire right-arm))" "ORBIT as it first was, so that tuning the ladder does not disturb the reference fight.")

;;; Language
(defun cannon-order (o) (svref (l:orders-fire o) 1))
(defun rack-order (o) (svref (l:orders-fire o) 2))
(check (eq :rival (toward (l:orders-move (orders "(advance)")))))
(check (eql 180 (toward (l:orders-move (orders "(advance) (retreat)")))))
(check (eql 90 (toward (l:orders-move (orders "(cond ((< (distance rival) 10) (advance)) (else (circle right)))")))))
(check (null (cannon-order (orders "(if (and (> (heat) 5) (fire right-arm)) (fire left-shoulder))"))))
(check (null (cannon-order (orders "(when (< (distance missile) 20) (fire right-arm))"))))      ; no missile
(check (cannon-order (orders "(when (< (distance missile) 20) (fire right-arm))" :missile 12)))
(check (eq :missile (toward (cannon-order (orders "(when missile (fire right-arm missile))" :missile 12)))))
(check (cannon-order (orders "(unless (or nil (not t)) (fire right-arm))")))
(check (eq :up (toward (l:orders-boost (orders "(jump)")))))
(let ((o (orders "(fire left-shoulder 20) (fire right-arm) (move pillar) (turn back)")))
  (check (equal '(:pillar 180 :rival 20) (mapcar #'toward (l:orders-list o)))))
(let ((o (orders (format nil "(fire right-arm) ~{~a ~}(fire left-shoulder)" (loop repeat 300 collect "(+ 1 1)")))))
  (check (and (cannon-order o) (null (rack-order o)) (l:orders-stalled o) (= l:+budget+ (l:orders-steps o)))))
(loop for (text result . view) in
      '(("(- (* 3 (distance rival)) 100 -5)" "25") ("(+ 1 (distance missile))" "nil") ("(/ 17 5)" "3") ("(/ -17 5)" "-3") ("(/ 1 0)" "nil")
        ("(< 1 2 3)" "true") ("(< 1 3 2)" "nil") ("(= nil nil)" "nil") ("(= rival rival)" "true") ("(- 5)" "-5") ("()" "nil")
        ("(min 3 1 2)" "1") ("(max 3 1 2)" "3") ("(abs -4)" "4") ("(> (* 1000000 1000000 1000000) 5)" "true")
        ;; Scope: inner names win, functions remember where they were made.
        ("(define x 5) (let ((x 1) (y x)) (+ x y))" "6") ("(define x 5) (let* ((x 1) (y x)) (+ x y))" "2")
        ("(define (adder n) (lambda (x) (+ x n))) (let ((n 100)) ((adder 3) 4))" "7")
        ("(define (twice f x) (f (f x))) (twice (lambda (x) (* x x)) 3)" "81")
        ("(define (even? n) (if (= n 0) t (odd? (- n 1)))) (define (odd? n) (if (= n 0) nil (even? (- n 1)))) (even? 7)" "nil")
        ("(define (circle side) 9) (circle left)" "9") ("(let ((distance 4)) (+ distance 1))" "5") ("(let ((f distance)) (f rival))" "40")
        ;; Asking about things
        ("(bearing rival)" "0") ("(bearing rival)" "-90" :turned 1024) ("(bearing rival me)" "0") ("(behind? me rival)" "nil")
        ("(distance (spot rival back 8))" "48") ("(bearing (spot me right 5))" "90") ("(distance (beyond rival me 5))" "45")
        ("(heat)" "30" :heat 30) ("(heat rival)" "0" :heat 30) ("(armor wall)" "nil") ("(height)" "0") ("(speed missile)" "31" :missile 9)
        ("(course missile)" "0" :missile 9) ("(bearing missile me)" "0" :missile 9) ("(ready? right-arm)" "true") ("(distance wall)" "60")
        ("(count pillars)" "4") ("(count missiles)" "0") ("(nearest pillars)" "pillar") ("(clear? rival)" "true")
        ("(clear? (beyond pillar me 4))" "nil") ("(clear? pillar)" "true") ("(= pillar (least distance pillars))" "true")
        ("(bearing (most (lambda (p) (distance p rival)) pillars))" "-140") ("(count (keep clear? pillars))" "4") ("(find (lambda (p) (> (distance p) 900)) pillars)" "nil"))
      do (check (equal result (apply #'value text view))))
;; Confusion does nothing, and is remembered for the report.
(dolist (text '("(move right-arm)" "(move up)" "(distance 5)" "(fire rival)" "(+ rival 1)" "(let ((x 3)) (x))" "(let ((f (lambda (x) x))) (f))" "(least heat rival)"))
  (let ((o (orders text))) (check (l:orders-puzzle o)) (check (null (l:orders-list o)))))
(check (null (l:orders-puzzle (orders "(move missile) (when (< (heat missile) 5) (fire right-arm missile))"))))
;; Nothing can run forever.
(dolist (text '("(define (f) (f)) (f)" "(define (f x) (f (f x))) (f 1)" "(let ((f (lambda (g) (g g)))) (f f))"))
  (check (l:orders-stalled (orders text)))
  ;; The largest computer must not need a deep stack: a desktop thread has about 2 MB.
  (check (l:orders-stalled (l:run (l:parse text) (view) :budget 700))))
(check (problem (format nil "(macro (a x) (+ x x)) ~{~a~}" (append (loop repeat 20 collect "(a ") '("1") (loop repeat 20 collect ")"))))) ; doubling
(loop for (text at) in '(("" 0) ("(fire" 0) ("(fire))" 6) ("(advance) (shoot)" 11) ("(if t)" 0) ("fire" 0) ("(when t advance)" 8) ("(cond (t fire))" 9)
                         ("(circle)" 0) ("(fire right-arm 3 4)" 0) ("(cond (else))" 6) ("((fire))" 0) ("((advance))" 0) ("(rival)" 0)
                         ("(> (heat) 99999999999)" 10) ("#.(quit)" 0) ("(when t (cl:quit))" 9) ("\"x\"" 0)
                         ("(when (> distance 12) (advance))" 9) ("(when t (define x 1))" 8) ("(define x 1) (define x 2)" 21) ("(define if 1)" 8)
                         ("(define x 1 2)" 0) ("(define ())" 0) ("(define () 1)" 8) ("(lambda x x)" 8) ("(lambda (x x) x)" 11) ("(let (x 1) x)" 5) ("(let ((x 1) (x 2)) x)" 13)
                         ("(define (f x) x) (f)" 17) ("(+ (let ((y 1)) y) y)" 19) ("(else)" 0))
      do (check (eql at (problem text))))
(check (problem (make-string 5000 :initial-element #\()))
(check (problem "(zorkmid)")) (check (null (find-symbol "ZORKMID" :keyword)))  ; never interns
;; An order leads back through every call to the tests that let it happen.
(let* ((p (l:parse "(cond ((> (heat) 80) (retreat)) (else (fire right-arm)))")) (o (l:orders-move (l:run p (view :heat 90)))))
  (check (equal '("(retreat)" "(> (heat) 80)") (multiple-value-list (b:explain o))))
  (check (l:node-of-p (l:shown-node o) p))
  (check (not (l:node-of-p (l:shown-node o) (l:parse (l:program-source p))))))
(check (equal '("(fire right-arm)" "not (> (heat) 80)")
              (multiple-value-list (b:explain (cannon-order (orders "(if (> (heat) 80) (retreat) (fire right-arm))"))))))
(let ((o (l:orders-move (orders "(define (go f side) (when (< (heat) 9) (f side))) (when (clear? rival) (go circle left))"))))
  (check (equal '("(f side)" "(go circle left)") (calls o)))
  (check (equal '("(< (heat) 9)" "(clear? rival)") (why o))))

;;; Memory, macros, clock and dice
(defun ticks (text n &rest view)
  "The last value after running TEXT on N ticks in a row, and the last orders."
  (loop with p = (l:parse text) with memory = nil with things = (apply #'view view) with orders with value
        for i below n do (multiple-value-setq (orders value memory) (l:run p things :memory memory :clock i :luck (* 7919 i)))
        finally (return (values (l:show value) orders))))
(check (equal "3" (ticks "(state n 0) (set n (+ n 1)) n" 3)))
(check (equal "5" (ticks "(state n 5) (define m (+ n 0)) (when (> (clock) 0) (set n 9)) m" 1))) (check (equal "9" (ticks "(state n 5) (when (= (clock) 0) (set n 9)) n" 3)))
(check (equal "40" (ticks "(state seen nil) (when (= (clock) 0) (set seen rival)) (distance seen)" 4)))
(check (equal "8" (ticks "(state f nil) (when (= (clock) 0) (let ((k 5)) (set f (lambda (x) (+ x k))))) (f 3)" 3)))  ; a closure survives
(check (equal "29" (ticks "(clock)" 30)))
(loop for i below 200 for n = (parse-integer (nth-value 0 (l:show (nth-value 1 (l:run (l:parse "(roll 6)") (view) :luck (* i 77777)))))) collect n into all
      finally (check (null (set-exclusive-or '(1 2 3 4 5 6) (remove-duplicates all)))))
(check (l:orders-puzzle (orders "(roll 0)"))) (check (null (l:orders-puzzle (orders "(roll nil)"))))
(let ((text "(macro (safely order) (when (< (heat) 70) order)) (when (clear? rival) (safely (fire right-arm)))"))
  (check (cannon-order (orders text))) (check (null (cannon-order (orders text :heat 80))))
  (let ((o (cannon-order (orders text))))  ; back through the macro to where it was used
    (check (equal '("(fire right-arm)" "(safely (fire right-arm))") (calls o))) (check (equal '("(< (heat) 70)" "(clear? rival)") (why o)))))
(check (equal "7" (value "(macro (swap f a b) (f b a)) (swap - 3 10)"))) (check (equal "6" (value "(macro (add a b) (+ a b)) (define (g x) (add x (add x x))) (g 2)")))
(loop for (text at) in '(("(macro (m) (m)) (m)" 11) ("(macro (m x) (+ x (m x))) (m 1)" 18) ("(macro m 1)" 7) ("(macro (m x) x) (m)" 16) ("(macro (m) 1) m" 14)
                         ("(when t (macro (m) 1))" 8) ("(when t (state n 1))" 8) ("(set n 1)" 5) ("(define n 1) (set n 2)" 18) ("(state n 1) (state n 2)" 19)
                         ("(state n 1) (define n 2)" 20) ("(state n 1) (let ((n 2)) (set n 3))" 30) ("(state 5 1)" 7))
      do (check (eql at (problem text))))

;;; Parts
(check (= (length p:+parts+) (length (remove-duplicates p:+parts+ :key #'p:part-id :test #'string=))))
(let ((basic p:+basic+))
  (dolist (part p:+parts+)
    (check (<= 1 (length (p:part-text part)) 110))
    (dolist (w (p:part-words part)) (check (l:word-kind w)))
    (unless (or (eq :chip (p:part-slot part))) (check (= (length p:+slots+) (length (subseq (p:fit basic (p:part-id part)) 0 (length p:+slots+)))))))
  (check (= 50 (p:weight-of basic))) (check (null (p:problem-with basic)))
  (check (= 100 (p:spec-speed (p:spec-of basic)))) (check (equalp '(nil t nil nil) (map 'list (lambda (w) (and w t)) (p:spec-mounts (p:spec-of basic)))))
  (check (p:problem-with (p:fit (p:fit (p:fit basic "skater") "slab") "swarm")))
  (check (< (p:spec-speed (p:spec-of (p:fit basic "slab"))) 90))
  ;; Chips need room, and a smaller computer drops what it cannot hold.
  (let* ((one (p:fit-chip basic "survey")) (two (p:fit-chip (p:fit one "brass") "sorter")))
    (check (equal '("survey") (p:build-chips one))) (check (eq one (p:fit-chip one "sorter"))) (check (equal basic (p:fit-chip one "survey")))
    (check (equal '("survey" "sorter") (p:build-chips two))) (check (equal '("survey") (p:build-chips (p:fit two "tin")))))
  ;; A word needs its part, also inside a library word, but never inside the player's own.
  (check (null (barred "(cond ((> (distance rival) 12) (advance)) (else (circle left))) (when (< (off-aim) 25) (fire right-arm)) (dodge left)" basic)))
  (check (string= "missile needs a radar, like the hound radar." (barred "(when missile (jump))" basic)))
  (check (string= "beyond uses spot, and spot needs the survey chip." (barred "(move (beyond wall rival 3))" basic)))
  (check (string= "the left shoulder is empty. Fit something there in the garage." (barred "(fire left-shoulder)" basic)))
  (check (null (barred "(fire)" basic))) (check (barred "(when (ready? left-arm) (fire))" basic)) (check (null (barred "(fire left-arm)" (p:fit basic "carbine" :left-arm))))
  ;; There is one of each part: fitting it somewhere else moves it.
  (let ((b (p:fit (p:fit basic "carbine" :left-arm) "carbine" :right-arm)))
    (check (string= "carbine" (p:part-id (p:build-part b :right-arm)))) (check (string= "auto" (p:part-id (p:build-part b :left-arm)))))
  (check (barred "(launch)" basic)) (check (null (barred "(define (launch) (fire right-arm)) (launch)" basic)))
  (check (barred "(vent)" basic)) (check (null (barred "(vent)" (p:fit basic "flush"))))
  (check (null (barred "(define spot 3) (+ spot 1)" basic)))
  (check (null (barred "(when missile (jump))" (p:fit basic "hound")))))
;; Damage lands on a place. Aimed at an arm with the scope chip, it takes the arm and what the arm holds.
(defun place-fight (mine theirs ours-text theirs-text &key (seed 1))
  (let ((a (la::build-from mine)) (b (la::build-from theirs)))
    (s:play (known ours-text a) (known theirs-text b) seed :pillars nil :specs (list (p:spec-of a) (p:spec-of b)))))
(defun hits-on (fight who) "How often each place of WHO was hit."
  (let ((n (make-list 6 :initial-element 0)))
    (loop for f across (s:fight-frames fight) do (dolist (e (s:frame-events f)) (when (and (member (s:event-kind e) '(:hit :blast)) (eql who (s:event-who e))) (incf (nth (s:event-place e) n)))))
    n))
(defun lost-at (fight who place) (loop for f across (s:fight-frames fight) for tick from 0 when (find-if (lambda (e) (and (eq :lost (s:event-kind e)) (eql who (s:event-who e)) (eql place (s:event-place e)))) (s:frame-events f)) return tick))
(check (equal '(40 40 40 40 60) (coerce (p:spec-limbs (p:spec-of p:+basic+)) 'list)))
(check (equal '(40 40 40 40 60) (coerce (p:spec-limbs (p:spec-of (la::build-from '("slab")))) 'list))) ; the same under every plate
(check (equal '(100 40) (subseq (coerce (p:spec-limbs (p:spec-of (la::build-from '("auto" "buckler")))) 'list) 0 2)))
(check (equal '(80 80 80 80 120) (coerce (p:spec-limbs (p:spec-of (la::build-from '("cage")))) 'list)))
(check (barred "(fire right-arm (part rival legs))" p:+basic+)) (check (null (barred "(when (< (armor legs) 20) (retreat)) (armor right-arm)" p:+basic+)))
(check (null (barred "(armor left-arm)" p:+basic+))) (check (barred "(ready? left-arm)" p:+basic+))
(let* ((still "(turn rival)") (f (place-fight '("scope") '() "(fire right-arm (part rival right-arm))" still)) (hits (hits-on f 1)) (lost (lost-at f 1 1)))
  ;; Every shell lands on the arm until it is gone, and then on the body.
  (check lost) (check (= 14 (second hits))) (check (zerop (first hits))) (check (plusp (sixth hits)))
  (check (zerop (s:limb (aref (s:frame-mechs (s:frame-at f lost)) 1) 1)))
  (check (= 40 (s:limb (aref (s:frame-mechs (s:frame-at f (s:fight-end f))) 1) 0))))
(let* ((f (place-fight '("scope") '() "(fire right-arm (part rival right-arm))" "(fire right-arm)")) (lost (lost-at f 1 1)))
  ;; A weapon that is shot off does not fire again.
  (check lost)
  (check (loop for tick from 0 to (s:fight-end f) never (and (> tick lost) (find-if (lambda (e) (and (eq :fire (s:event-kind e)) (eql 1 (s:event-who e)))) (s:frame-events (s:frame-at f tick)))))))
(let ((f (place-fight '("lens") '() "(fire right-arm)" "(turn rival)")))
  ;; Straight at a mech that faces you, with a radar that reads exactly, it is the body.
  (check (equal '(0 0 0 0 0) (subseq (hits-on f 1) 0 5))) (check (eql 0 (s:fight-winner f))))
(let ((f (place-fight '() '("auto" "buckler") "(fire right-arm)" "(turn rival)")))
  ;; A shield takes what comes from the front until it breaks.
  (check (= 34 (first (hits-on f 1)))) (check (lost-at f 1 0)) (check (plusp (sixth (hits-on f 1)))))
(let* ((f (place-fight '("mines") '() "(advance) (when (< (distance rival) 8) (fire left-shoulder))" "(advance)")) (hits (hits-on f 1)))
  ;; Mines take the legs first, and on wrecked legs a mech crawls and cannot jump.
  (check (plusp (fifth hits))) (check (zerop (first hits))))
(let ((f (s::first-frame 1)))
  (setf (aref (s:mech-limbs (aref (s:frame-mechs f) 0)) 4) 0)
  (let ((things (s:things f 0)))
    (check (null (sp:thing-ready (svref things (position "legs" l:+things+ :test #'string=))))) (check (null (sp:thing-ready (svref things (position "boosters" l:+things+ :test #'string=)))))
    (check (eql 0 (nth-value 1 (l:run (l:parse "(armor legs)") things)))) (check (eql 30 (nth-value 1 (l:run (l:parse "(armor right-arm)") things))))
    (check (null (nth-value 1 (l:run (l:parse "(part me legs)") things)))) (check (eql 30 (nth-value 1 (l:run (l:parse "(armor (part rival left-shoulder))") things))))
    (check (eql 100 (nth-value 1 (l:run (l:parse "(armor (part rival body))") things))))))
;; When time runs out, lost limbs count as hurt.
(check (= 0 (s:hurt (aref (s:frame-mechs (s::first-frame 1)) 0))))

;; Energy: one pool that the generator fills, slower the more kit hangs on it.
(flet ((spec (&rest ids) (p:spec-of (la::build-from ids))))
  (check (= 10000 (p:spec-energy (spec)))) (check (= 25000 (p:spec-energy (spec "bank")))) (check (= 18000 (p:spec-energy (spec "tank"))))
  (check (= 46 (p:spec-charge (spec)))) (check (< (p:spec-charge (spec "oracle" "obsidian")) (p:spec-charge (spec "oracle")) (p:spec-charge (spec)) (p:spec-charge (spec "dynamo"))))
  (check (plusp (p:spec-charge (spec "bank" "oracle" "obsidian" "flush")))))
(check (equal "100" (value "(energy)"))) (check (equal "100" (value "(energy rival)")))
(let* ((f (place-fight '("rail") '() "(fire right-arm)" "(turn rival)")) (shots (loop for fr across (s:fight-frames f) sum (count-if (lambda (e) (and (eq :fire (s:event-kind e)) (eql 0 (s:event-who e)))) (s:frame-events fr)))))
  ;; A rail takes 30 a shot and a cell makes 14 a second: three quick shots, then one every 2.2 seconds or so.
  (check (< (s:mech-energy (aref (s:frame-mechs (s:frame-at f 2)) 0)) 7100))
  (check (<= shots (floor (s:fight-end f) 55))) (check (> shots 5))
  (check (loop for fr across (s:fight-frames f) always (<= 0 (s:mech-energy (aref (s:frame-mechs fr) 0)) 10000))))
(let ((f (place-fight '("arc") '("rail") "(advance) (fire right-arm)" "(turn rival) (fire right-arm)")))
  ;; Lightning takes the energy of what it hits.
  (check (some (lambda (fr) (< (s:mech-energy (aref (s:frame-mechs fr) 1)) 1500)) (s:fight-frames f))))

;; Radar: a range, a width, and readings that are a little wrong far away.
(flet ((sight (mine theirs ours-text theirs-text tick &key (seed 1))
         (let ((f (place-fight mine theirs ours-text theirs-text :seed seed))) (values (aref (s:frame-seen (s:frame-at f tick)) 0) (aref (s:frame-mechs (s:frame-at f tick)) 1) f))))
  (multiple-value-bind (sight foe) (sight '() '() "(turn rival)" "(turn rival)" 30)
    ;; About 50 metres apart, an eye is off by up to 1.5 metres, and not by nothing.
    (check (s:sight-seen sight)) (check (< 0 (sp:len (- (s:sight-x sight) (s:mech-x foe)) (- (s:sight-y sight) (s:mech-y foe))) 1800)))
  (multiple-value-bind (sight foe) (sight '("lens") '() "(turn rival)" "(turn rival)" 30)
    (check (= (s:sight-x sight) (s:mech-x foe))) (check (= (s:sight-y sight) (s:mech-y foe))))
  (multiple-value-bind (sight foe) (sight '() '("jammer") "(turn rival)" "(turn rival)" 30)
    (declare (ignore foe)) (check (s:sight-seen sight)))
  ;; A jammer makes it worse, on average.
  (flet ((mean (theirs) (loop for tick from 30 below 330 by 6 sum (multiple-value-bind (sight foe) (sight '() theirs "(turn rival)" "(turn rival)" tick) (sp:len (- (s:sight-x sight) (s:mech-x foe)) (- (s:sight-y sight) (s:mech-y foe)))))))
    (check (> (mean '("jammer")) (* 2 (mean '())))))
  ;; Shade plate is not seen from 50 metres, and the radar keeps the place where the fight began.
  (multiple-value-bind (sight foe f) (sight '() '("shade") "(turn rival)" "(move 90)" 90)
    (check (null (s:sight-seen sight))) (check (> (sp:len (- (s:sight-x sight) (s:mech-x foe)) (- (s:sight-y sight) (s:mech-y foe))) 3000))
    (let ((first (aref (s:frame-mechs (s:frame-at f 0)) 1))) (check (< (sp:len (- (s:sight-x sight) (s:mech-x first)) (- (s:sight-y sight) (s:mech-y first))) 200))))
  ;; Looking away loses a far rival, but not a near one.
  (check (null (s:sight-seen (sight '() '() "(turn 180)" "(turn rival)" 90))))
  (check (s:sight-seen (sight '() '() "(turn 180)" "(advance)" 400)))
  ;; A plain radar takes a nearer decoy for the rival. An oracle does not.
  (multiple-value-bind (sight foe f) (sight '() '("decoy") "(turn rival)" "(fire left-shoulder) (retreat)" 120)
    (let ((decoy (find :decoy (s:frame-shots (s:frame-at f 120)) :key #'s:shot-kind)))
      (check decoy) (check (= (s:sight-x sight) (s:shot-x decoy))) (check (> (sp:len (- (s:sight-x sight) (s:mech-x foe)) (- (s:sight-y sight) (s:mech-y foe))) 3000))))
  (multiple-value-bind (sight foe) (sight '("oracle") '("decoy") "(turn rival)" "(fire left-shoulder) (retreat)" 120)
    (check (< (sp:len (- (s:sight-x sight) (s:mech-x foe)) (- (s:sight-y sight) (s:mech-y foe))) 900))))
(check (equal "true" (value "(seen? rival)")))
;; The same start gives the same readings.
(check (equalp (aref (s:frame-seen (s:frame-at (place-fight '() '("jammer") "(advance)" "(circle left)" :seed 7) 200)) 0)
               (aref (s:frame-seen (s:frame-at (place-fight '() '("jammer") "(advance)" "(circle left)" :seed 7) 200)) 0)))

;; Computers: how often they think, how much they keep, a second one, and reflexes.
(flet ((fires (f who) (loop for fr across (s:fight-frames f) sum (count-if (lambda (e) (and (member (s:event-kind e) '(:fire :launch)) (eql who (s:event-who e)))) (s:frame-events fr))))
       (first-of (f kind who) (loop for fr across (s:fight-frames f) when (find-if (lambda (e) (and (eq kind (s:event-kind e)) (eql who (s:event-who e)))) (s:frame-events fr)) return (s:frame-tick fr))))
  (check (= 3 (p:spec-every (p:spec-of p:+basic+)))) (check (= 1 (p:spec-every (p:spec-of (la::build-from '("glass"))))))
  ;; Orders stand between two thoughts: the first mech still fires as fast as its gun allows.
  (check (> (fires (place-fight '() '() "(fire right-arm)" "(turn rival)") 0) 30))
  ;; Room for values.
  (check (barred "(state a 0) (state b 0) (state c 0) (advance)" (la::build-from '("memory"))))
  (check (null (barred "(state a 0) (state b 0) (advance)" (la::build-from '("memory")))))
  (check (null (barred "(state a 0) (state b 0) (state c 0) (advance)" (la::build-from '("memory" "brass")))))
  ;; A second computer needs the part, belongs at the top, and fills in what the first left open.
  (check (barred "(second (fire right-arm))" p:+basic+)) (check (barred "(when (heat) (second (fire right-arm)))" (la::build-from '("page"))))
  (check (barred "(second fire)" (la::build-from '("page"))))
  (let ((f (place-fight '("page") '() "(advance) (second (fire right-arm) (retreat))" "(turn rival)")))
    (check (> (fires f 0) 30))
    (flet ((apart (tick) (let ((m (s:frame-mechs (s:frame-at f tick)))) (sp:len (- (s:mech-x (aref m 0)) (s:mech-x (aref m 1))) (- (s:mech-y (aref m 0)) (s:mech-y (aref m 1)))))))
      (check (< (apart 100) (apart 0)))))
  ;; Its steps are its own: 24 are not enough for much.
  (check (zerop (fires (place-fight '("page") '() "(advance) (second (when (and (< (off-aim) 25) (< (heat) 70) (> (energy) 10) (> (armor) 10) (< (distance rival) 90) (> (armor rival) 0) (< (heat rival) 200) (> (distance wall) 0)) (fire right-arm)))" "(turn rival)") 0)))
  ;; Without the part for it, a block is refused, and the main computer never runs one.
  (check (barred "(on hit (dodge left))" p:+basic+)) (check (barred "(on rain (dodge left))" (la::build-from '("reflex"))))
  ;; A reflex answers in the tick after it happened, between two thoughts.
  (let* ((f (place-fight '("reflex") '("missile") "(turn rival) (on launch (dodge left))" "(fire left-shoulder)")) (launch (first-of f :launch 1)))
    (check launch) (check (plusp (s:mech-dash (aref (s:frame-mechs (s:frame-at f (+ launch 2))) 0))))
    (check (zerop (s:mech-dash (aref (s:frame-mechs (s:frame-at f launch)) 0)))))
  (let* ((f (place-fight '("reflex") '() "(turn rival) (on hit (dodge right))" "(fire right-arm)")) (hit (first-of f :hit 0)))
    (check hit) (check (plusp (s:mech-dash (aref (s:frame-mechs (s:frame-at f (+ hit 2))) 0))))
    ;; The order can be traced to the reflex that gave it.
    (let ((o (aref (s:frame-orders (s:frame-at f (+ hit 1))) 0))) (check (l:orders-boost o)) (check (some (lambda (n) (search "dodge right" (l:node-text n))) (l::trace-of (l:orders-boost o)))))))

;; A mark that is reached gives a maker's part.
(let* ((r (la:find-rival "orbit")) (targets (la:rival-targets r)) (bonus (la:rival-bonus r)))
  (check (= 3 (length bonus)))
  (check (null (la:bonus-for r (mapcar #'1+ targets)))) (check (equal bonus (la:bonus-for r targets)))
  (check (equal (list (second bonus)) (la:bonus-for r (list (1+ (first targets)) (second targets) (+ 5 (third targets))))))
  (let ((b (b:make-bench)))
    (check (not (member (first bonus) (b:bench-owned b) :test #'string=)))
    (setf (b::bench-marks b) (list (cons "orbit" targets)))
    (check (subsetp bonus (b:bench-owned b) :test #'string=))))
;; Makers change a part the same way every time.
(flet ((w (id) (p:spec-mount (p:spec-of (la::build-from (list id))) 1)))
  (check (> (p:weapon-rest (w "kestrel-auto")) (p:weapon-rest (w "auto")))) (check (< (p:part-weight (p:find-part "kestrel-auto")) (p:part-weight (p:find-part "auto"))))
  (check (> (p:weapon-damage (w "brandt-auto")) (p:weapon-damage (w "auto")))) (check (> (p:weapon-heat (w "brandt-auto")) (p:weapon-heat (w "auto"))))
  (check (< (p:weapon-heat (w "lumen-auto")) (p:weapon-heat (w "auto")))) (check (< (p:weapon-energy (w "lumen-rail")) (p:weapon-energy (w "rail"))))
  (check (equal "auto" (p:part-shape (p:find-part "brandt-auto")))) (check (equal "kestrel" (p:part-maker (p:find-part "kestrel-slab")))))
(dolist (part p:+parts+) (check (null (p:problem-with (la::build-from (list (p:part-id part))))))) ; any one part fits the first mech... or says why not

;; What the new parts do in a fight.
(defun parts-fight (mine theirs ours-text theirs-text &key (seed 1) (arena "flat"))
  (s:play (l:parse ours-text) (l:parse theirs-text) seed :pillars (sp:arena-pillars arena)
          :specs (mapcar (lambda (ids) (let ((b p:+basic+)) (dolist (i ids) (setf b (p:fit b i))) (p:spec-of b))) (list mine theirs))))
(defun events (fight kind who) (loop for f across (s:fight-frames fight) sum (count-if (lambda (e) (and (eq kind (s:event-kind e)) (eql who (s:event-who e)))) (s:frame-events f))))
(let ((f (parts-fight '("mines") '() "(advance) (when (< (distance rival) 8) (fire left-shoulder))" "(advance)")))
  (check (plusp (events f :drop 0))) (check (plusp (events f :blast 1))) (check (zerop (events f :blast 0))))
(check (zerop (events (parts-fight '("mines") '() "(fire left-shoulder)" "(turn left)") :blast 1)))   ; nobody walks, nobody is hurt
(check (plusp (events (parts-fight '("mines") '() "(advance) (fire left-shoulder)" "(when mine (fire right-arm mine)) (retreat)") :intercept 1)))
(check (= 4 (length (s:frame-shots (s:frame-at (parts-fight '("swarm") '() "(fire left-shoulder)" "(turn left)") 63)))))
(check (< 5 (events (parts-fight '("scatter") '() "(advance) (when (< (distance rival) 12) (fire right-arm))" "(turn left)") :hit 1)))
(check (zerop (events (parts-fight '() '("turtle") "(advance) (fire right-arm)" "(turn 170)") :hit 0)))
(flet ((rears (plate) (loop for f across (s:fight-frames (parts-fight '() (list plate) "(advance) (fire right-arm)" "(turn 175) (move ahead)")) sum (count-if #'s:event-rear (s:frame-events f)))))
  (check (plusp (rears "steel"))) (check (zerop (rears "turtle"))))
(let ((f (parts-fight '("flush") '() "(fire right-arm) (when (> (heat) 80) (vent))" "()"))) (check (plusp (events f :vent 0))) (check (zerop (events f :overheat 0))))
(check (> (s:mech-armor (aref (s:frame-mechs (s:frame-at (parts-fight '("slab") '() "(fire right-arm)" "()") 0)) 0)) 130))
;; Weapons with a second effect. A torch heats what it burns, a ram shoves it, a pick goes through to the body.
(flet ((foe-at (f tick) (aref (s:frame-mechs (s:frame-at f tick)) 1))
       (close-in (arm) (parts-fight (list arm) '() "(when (> (distance rival) 8) (advance)) (when (< (distance rival) 10) (fire right-arm))" "()")))
  (let ((torch (close-in "torch")) (auto (close-in "auto")))
    (check (plusp (events torch :hit 1)))
    (check (> (loop for tick from 0 below (length (s:fight-frames torch)) maximize (s:mech-heat (foe-at torch tick))) 300))
    (check (zerop (loop for tick from 0 below (length (s:fight-frames auto)) maximize (s:mech-heat (foe-at auto tick))))))
  (flet ((shoved (arm) (let* ((f (parts-fight (list arm) '() "(fire right-arm)" "()")) (start (foe-at f 0)) (end (foe-at f (1- (length (s:fight-frames f))))))
                         (+ (abs (- (s:mech-x end) (s:mech-x start))) (abs (- (s:mech-y end) (s:mech-y start)))))))
    (check (zerop (shoved "auto"))) (check (> (shoved "ram") 1000)))
  ;; A pick loses nothing to an arm: every hit is on the body.
  (flet ((limb-hits (arm) (reduce #'+ (subseq (hits-on (place-fight (list arm) '("cage") "(circle left) (fire right-arm)" "(circle left) (fire right-arm)") 1) 0 5))))
    (check (plusp (limb-hits "auto"))) (check (zerop (limb-hits "pick")))))
;; Plating on a shoulder is armor. A dish sees further. A frost cooler vents more, less often.
(flet ((spec (&rest ids) (p:spec-of (la::build-from ids))))
  (check (> (p:spec-armor (spec "plating")) (p:spec-armor (spec))))
  (check (> (p:spec-range (spec "dish")) (p:spec-range (spec))))
  (check (> (p:spec-vent-rest (spec "frost")) (p:spec-vent-rest (spec "flush")))) (check (> (p:spec-vent (spec "frost")) (p:spec-vent (spec "flush"))))
  (check (> (p:spec-cooling (spec "sink")) (p:spec-cooling (spec "steel")))))
;; A group opens when four of the six before it are beaten.
(let ((yard (mapcar #'la:rival-id (remove 0 la:+rivals+ :key #'la:rival-group :test-not #'=))) (dock (find 1 la:+rivals+ :key #'la:rival-group)) (far (find 2 la:+rivals+ :key #'la:rival-group)))
  (check (= 6 (length yard)))
  (check (not (la:open-p dock (subseq yard 0 3)))) (check (la:open-p dock (subseq yard 0 4))) (check (la:open-p dock (subseq yard 2 6)))
  (check (not (la:open-p far yard))))

;; Memory is part of the replay, and a new program starts with none.
(let* ((text "(state n 0) (set n (+ n 1)) (when (> n 100) (fire right-arm))") (f (parts-fight '("glass") '() text "()")) (ours (aref (s:fight-programs f) 0)))
  ;; A tin computer thinks every third tick, so it counts a third as fast.
  (check (= 300 (loop for x across (s:fight-frames (parts-fight '() '() text "()")) while (null (find :fire (s:frame-events x) :key #'s:event-kind)) maximize (s:frame-tick x))))
  (check (= 100 (loop for x across (s:fight-frames f) while (null (find :fire (s:frame-events x) :key #'s:event-kind)) maximize (s:frame-tick x))))
  (flet ((first-shot (f) (loop for x across (s:fight-frames f) when (find :fire (s:frame-events x) :key #'s:event-kind) return (s:frame-tick x))))
    (check (= 101 (first-shot (s:resume f 50 ours)))) (check (= 151 (first-shot (s:resume f 50 (l:parse text)))))))

;;; Geometry
(dotimes (a 4096)
  (check (<= (abs (sp:turn-between a (sp:angle-to (* 20 (sp:cosine a)) (* 20 (sp:sine a))))) 2)))
(check (= -2048 (sp:turn-between 0 2048)))

;;; Fights
(defun state-hash (fight)
  (let ((h 14695981039346656037))
    (flet ((mix (v) (setf h (ldb (byte 64 0) (* 1099511628211 (logxor h (ldb (byte 64 0) v)))))))
      (loop for f across (s:fight-frames fight) do
        (loop for m across (s:frame-mechs f) do
          (mapc #'mix (list (s:mech-x m) (s:mech-y m) (s:mech-z m) (s:mech-heading m) (s:mech-armor m) (s:mech-heat m))))
        (dolist (x (s:frame-shots f)) (mix (s:shot-x x)) (mix (s:shot-z x))))
      h)))
(let* ((orbit (l:parse *old-orbit*)) (ours (l:parse (file "first-steps")))
       (busy (l:parse "(cond ((> (off-aim) 40) (dodge left)) ((< (distance missile) 15) (jump)) (else ((if (clear? rival) circle dodge) right))) (fire left-shoulder) (fire right-arm)"))
       (fight (s:play ours orbit 0)) (hash (state-hash (s:play busy orbit 7))))
  (check (= (state-hash fight) (state-hash (s:play (l:parse (file "first-steps")) orbit 0))))
  ;; A changed value here means saved replays no longer match. Change it on purpose.
  (format t "~&Reference fight ~16,'0x~%" hash)
  (check (= hash (with-open-file (in "tests/reference.sexp") (read in))))
  ;; Resuming with the same program changes nothing.
  (dolist (tick '(0 1 200 900 99999))
    (check (= (state-hash fight) (state-hash (s:resume fight tick ours)))))
  (let* ((before (state-hash fight)) (changed (s:resume fight 300 busy)))
    (check (= before (state-hash fight)))
    (check (eq (s:frame-at fight 300) (s:frame-at changed 300)))
    (check (/= before (state-hash changed))))
  (loop for f across (s:fight-frames (s:play busy busy 3)) do
    (loop for m across (s:frame-mechs f) do
      (check (and (<= 0 (s:mech-armor m) 100) (<= 0 (s:mech-heat m) 1000) (>= (s:mech-z m) 0)
                  (< (isqrt (+ (expt (s:mech-x m) 2) (expt (s:mech-y m) 2))) 63000)))))
  ;; Every hit leads back to the form that fired it.
  (loop for f across (s:fight-frames fight) do
    (dolist (e (s:frame-events f))
      (when (member (s:event-kind e) '(:hit :blast))
        (check (eq :fire (l:order-op (s:event-cause e)))))))
  ;; Pillars: nobody stands in one, and no shot comes out of one.
  (dolist (f (coerce (s:fight-frames (s:play (l:parse "(move (beyond pillar rival 4)) (fire right-arm) (fire left-shoulder)") busy 5)) 'list))
    (loop for m across (s:frame-mechs f) do
      (dolist (p sp:+pillars+) (check (> (sp:len (- (s:mech-x m) (sp:thing-x p)) (- (s:mech-y m) (sp:thing-y p))) 2600)))))
  ;; Point defence works, but only when it is asked for.
  (flet ((stopped (text) (loop for f across (s:fight-frames (s:play (l:parse text) (l:parse "(fire left-shoulder)") 2))
                               count (find :intercept (s:frame-events f) :key #'s:event-kind))))
    (check (zerop (stopped "(fire right-arm)"))) (check (< 5 (stopped "(when missile (fire right-arm missile))"))))
  ;; Swapping corners must not help either side.
  (multiple-value-bind (w l) (s:series orbit orbit 400) (format t "Mirror match ~d-~d~%" w l) (check (< (abs (- w l)) 70)))
  ;; The lesson: the first program loses, and small edits win.
  (flet ((wins (text) (values (s:series (l:parse text) orbit 100 :from 1000)))
         (swap (old new) (let* ((s (file "first-steps")) (p (search old s)))
                           (assert p) (concatenate 'string (subseq s 0 p) new (subseq s (+ p (length old)))))))
    (let ((starter (wins (swap "(fire)" "(fire right-arm)"))) (turn (wins (swap "left" "right")))
          (missiles (wins (swap "(fire)" "(when (and (< (off-aim) 25) (< (heat) 60)) (fire right-arm) (fire left-shoulder))")))
          (dodge (wins (swap "(fire)" "(when (> (off-aim) 40) (dodge right)) (when (and (< (off-aim) 25) (< (heat) 70)) (fire right-arm))"))))
      (format t "Wins in 100: starter ~d, other way ~d, missiles ~d, dodge ~d~%" starter turn missiles dodge)
      (let ((hide (wins "(move (beyond pillar rival 4)) (when (and (clear? rival) (< (heat) 70)) (fire right-arm) (fire left-shoulder))")))
        (format t "Cover ~d~%" hide) (check (>= hide 60)))
      (check (<= starter 5)) (check (>= turn 65)) (check (>= missiles 90)) (check (>= dodge 60)))))

;;; Text
(check (equal '("a5b" 1) (multiple-value-list (x:nudge "a4b" 1 1))))
(check (equal '("(> heat 100)" 10) (multiple-value-list (x:nudge "(> heat 99)" 10 1))))
(check (string= "0" (x:nudge "3" 1 -5)))
(check (string= (format nil "(when t~%  )") (x:newline "(when t)" 7)))
(check (equal '(0 4) (multiple-value-list (x:partner "(a b); )" 5))))
(check (= 6 (x:move-line (format nil "abcd~%x~%y") 3 1)))
(check (equal '((0 . 1) (2 . 2)) (x:lines (format nil "a~%"))))
(check (equal '((0 . 6) (6 . 11) (12 . 13)) (x:rows (format nil "(a bc (d e)~%f") 8)))
(check (equal '((0 . 4) (4 . 6)) (x:rows "abcdef" 4)))
(let ((rows (x:rows (format nil "(a bc (d e)~%f") 8)))
  (check (equal '(0 1 1 2) (mapcar (lambda (at) (x:row-of rows at)) '(5 6 11 12))))
  (check (= 8 (x:move-line (format nil "(a bc (d e)~%f") 2 1 rows))))

;;; Manual: every word is explained, laid out and shown in an example that works.
(let ((words (append (mapcar #'first l:+vocabulary+) (mapcar #'car (l::program-names l::*library*))))
      (shelved (loop for (nil . words) in m:+shelves+ append words)))
  (dolist (w words) (check (m:lookup w)) (check (= 1 (count w shelved :test #'string=))))
  (check (= (length words) (length shelved)))
  (dolist (e m:+entries+)
    (check (null (l:orders-puzzle (orders (m:entry-example e) :missile 9))))
    (when (m:entry-probe e) (check (value (m:entry-probe e) :missile 9)))
    (when (m:entry-about e) (check (sp:thing-p (nth-value 1 (l:run (l:parse (m:entry-about e)) (view :missile 9))))))
    (check (some (lambda (w) (search w (m:entry-example e))) (m:entry-words e)))))
(check (equal "off-aim" (m:word-at "(> off-aim 3)" 5)))
(check (null (m:word-at "; heat" 4)))
(check (equal '("cool?" "x") (m:own-names "(define (cool?) t) (define x 1)")))
(check (equal '(("cool?" "cooler") 22) (multiple-value-list (m:completions "(define (cool?) t) (x(coo" 25))))
(check (equal '(("distance") 1) (multiple-value-list (m:completions "(dis" 4))))
(check (null (m:completions "(distance" 9)))
(check (equal '("mines") (m:completions "(mine" 5))) (check (null (m:completions "(mine" 5 (lambda (w) (p:missing w p:+basic+)))))

;;; The picture: a pure function of the replay, and nothing it draws lands outside.
(let* ((fight (s:play (l:parse "(jump) (dodge left) (fire right-arm) (fire left-shoulder) (advance)") (l:parse *old-orbit*) 3))
       (film (k:make-film* fight)) (a (r:make-surface* 338 160)) (b (r:make-surface* 338 160)))
  (dolist (view '(:side :chase))
    ;; Between two ticks a mech is between its two places, and a whole tick is the frame itself.
    (loop for tick from 0 below (k:film-last film) by 7
          for one = (aref (s:frame-mechs (k:film-at film tick)) 0) for two = (aref (s:frame-mechs (k:film-at film (1+ tick))) 0)
          for half = (aref (s:frame-mechs (k:film-between film (+ tick 1/2))) 0)
          do (check (<= (min (s:mech-x one) (s:mech-x two)) (s:mech-x half) (max (s:mech-x one) (s:mech-x two))))
             (check (eq (k:film-at film tick) (k:film-between film tick))))
    ;; The last blow is slow. The clock and the film agree in both directions, and time never runs back.
    (loop for clock from 0 to (k:clock-of film (k:film-last film)) by 1/2 for time = (k:time-of film clock) for last = 0 then before for before = time
          do (check (= clock (k:clock-of film time))) (check (>= time last)))
    (check (= (k:clock-of film (k:film-last film)) (loop for tick from 0 below (k:film-last film) sum (k:tick-span film tick))))
    ;; What follows a kill belongs to the film. The fight does not know about it.
    (check (= (k:film-last film) (+ (s:fight-end fight) (if (some (lambda (m) (zerop (s:mech-armor m))) (s:frame-mechs (s:frame-at fight (s:fight-end fight)))) k::+aftermath+ 0))))
    (loop for tick from (s:fight-end fight) to (k:film-last film) by 9/2 do (k:draw a film tick :view view))
    (loop for tick from 0 to (s:fight-end fight) by 23 do (k:draw a film tick :view view :turn (/ tick 90)))
    (k:draw a film (s:fight-end fight) :view view) (k:draw a film 60 :view view) (k:draw b film 60 :view view)
    (check (equalp (r:surface-pixels a) (r:surface-pixels b))))
  ;; Wild corners must stay inside the picture: the inner loop has no bounds checks.
  (let ((*random-state* (sb-ext:seed-random-state 7)) (tiny (r:make-surface* 31 17)))
    (flet ((wild (n) (- (random (* 2 n)) n)))
      (r:set-fog tiny 0 0 0 30000 150000)
      (r:look tiny 0f0 0f0 1000f0 1f0 0f0 1000f0)
      (dotimes (i 4000)
        (r:with-corners (tiny)
          (dotimes (k 4) (r:corner tiny (wild 1f5) (wild 1f5) (wild 1f5) (wild 900f0) (wild 900f0) (wild 900f0) (wild 900f0) (wild 900f0))))
        (r:polygon tiny k::*plain* :mode (elt '(:solid :mix :add) (mod i 3)) :alpha (random 257)))
      (check (every (lambda (p) (= 255 (ash p -24))) (remove 0 (r:surface-pixels tiny)))))))

;;; The ladder. Every rival runs cleanly, nobody wins by standing there, and each has an
;;; answer made only of parts a player can have by then.
(let ((starter (l:parse (file "first-steps"))) (basic (p:spec-of p:+basic+)))
  (check (= 36 (length la:+rivals+)))
  ;; Everything can be won: plain parts by winning, and every maker's make by a mark.
  (check (null (set-exclusive-or (la:owned (mapcar #'la:rival-id la:+rivals+)) (mapcar #'p:part-id (remove-if #'p:part-maker p:+parts+)) :test #'string=)))
  (check (null (set-exclusive-or (loop for r in la:+rivals+ append (la:rival-bonus r)) (mapcar #'p:part-id (remove nil p:+parts+ :key #'p:part-maker)) :test #'string=)))
  (check (= 99 (count-if #'p:part-maker p:+parts+))) (check (= 98 (count-if-not #'p:part-maker p:+parts+)))
  (dolist (r la:+rivals+) ; a make is only given once its plain kind can have been won
    (dolist (id (la:rival-bonus r)) (check (member (p:part-base (p:find-part id)) (append (loop for other in la:+rivals+ when (= (la:rival-group other) (la:rival-group r)) append (la:rival-prizes other)) (la:reachable r)) :test #'string=))))
  (dotimes (g 6) (check (= 6 (count g la:+rivals+ :key #'la:rival-group))))
  (dolist (r la:+rivals+)
    (check (null (p:problem-with (la:rival-build r)))) (check (sp:arena-pillars "yard")) (check (listp (sp:arena-pillars (la:rival-arena r))))
    (let* ((text (b:read-text (format nil "programs/rivals/~a.lisp" (la:rival-id r)))) (theirs (known text (la:rival-build r))) (spec (p:spec-of (la:rival-build r)))
           (pillars (sp:arena-pillars (la:rival-arena r))) (path (format nil "tests/answers/~a.lisp" (la:rival-id r))) (answer (b:read-text path))
           (ids (rest (rest (uiop:split-string (string-trim " " (subseq answer 0 (position #\Newline answer))))))) (build (la::build-from (remove "" ids :test #'string=)))
           (wins (s:series (known answer build) theirs 40 :from 500 :specs (list (p:spec-of build) spec) :pillars pillars)))
      ;; Every mark has a program in tests/marks that reaches it.
      (loop for which in '("words" "weight" "seconds") for target in (la:rival-targets r) for key from 0 do
        (multiple-value-bind (text build) (b::parse-card (b:read-text (format nil "tests/marks/~a-~a.lisp" (la:rival-id r) which)))
          (let ((score (multiple-value-list (s:series (known text build) theirs 40 :from 1000 :specs (list (p:spec-of build) spec) :pillars pillars))))
            (check (null (p:problem-with build))) (check (>= (first score) 26))
            (check (<= (nth key (list (b:word-count text) (p:weight-of build) (round (seventh score) 3.3))) target)))))
      (check (= 3 (length (la:rival-targets r))))
      (check (<= (count #\Newline text) 60)) (check (every (lambda (line) (<= (length line) 71)) (uiop:split-string text :separator '(#\Newline))))
      (check (subsetp build (la:reachable r) :test #'string=)) (check (null (p:problem-with build)))
      (unless (>= wins 24) (format t "The answer to ~a wins only ~d of 40.~%" (la:rival-id r) wins)) (check (>= wins 24))
      (check (<= (s:series starter theirs 20 :from 500 :specs (list basic spec) :pillars pillars) 6))
      (dolist (seed '(1 2)) (loop for f across (s:fight-frames (s:play (known answer build) theirs seed :specs (list (p:spec-of build) spec) :pillars pillars))
                                  for o = (aref (s:frame-orders f) 1) do (when o (check (null (l:orders-puzzle o))) (check (null (l:orders-stalled o)))))))))
(check (la:open-p (la:find-rival "kite") (quote ()))) (check (not (la:open-p (la:find-rival "tandem") (quote ("orbit"))))) (check (not (la:open-p (la:find-rival "tandem") (quote ("orbit" "kite"))))) (check (la:open-p (la:find-rival "tandem") (quote ("orbit" "kite" "moth" "hammer")))) (check (not (la:open-p (la:find-rival "scalpel") (quote ("orbit" "kite" "tandem")))))

;;; One bracket too many is caught while typing. Functions that give functions still work.
(flet ((ok (text) (handler-case (progn (l:parse text) t) (l:pilot-error () nil))))
  (check (not (ok "((cond ((> (heat) 5) (fire right-arm)) (else (move rival))))")))
  (check (not (ok "((when (> (heat) 5) (fire right-arm)))"))) (check (not (ok "((let ((x 1)) (move x)))")))
  (check (not (ok "(define (go) (move rival)) ((go))"))) (check (not (ok "((+ 1 2))")))
  (check (ok "((if (> (heat) 5) advance retreat))")) (check (ok "((lambda (x) (move x)) left)"))
  (check (ok "(define (pick) (if (> (heat) 5) advance retreat)) ((pick))")) (check (ok "((let ((f advance)) f))")))
;;; Missing inputs are explained with an example.
(flet ((said (text) (handler-case (progn (l:parse text) nil) (l:pilot-error (e) (l:pilot-error-text e)))))
  (check (string= "ready? needs 1 input, like (ready? boosters)." (said "(ready?)")))
  (check (search "like (distance rival)." (said "(distance)")))
  (check (search "whole numbers" (said "(when (< (heat) 0.5) (fire right-arm))")))
  (loop for (word . rest) in l:+vocabulary+ for least = (third rest)
        when (and least (plusp least) (not (member word '("macro" "state" "define") :test #'string=))) do (check (search (format nil "(~a " word) (said (format nil "(~a)" word))))))
(dolist (r la:+rivals+) (check (<= 20 (length (la:rival-hint r)) 100)))
;;; Every pellet that can hit is counted as a shot.
(dolist (r la:+rivals+)
  (let ((f (s:play (l:parse "(fire right-arm) (circle right)") (l:parse "(advance) (fire right-arm)") 2 :specs (list (p:spec-of (p:fit p:+basic+ "scatter")) (p:spec-of (la:rival-build r))))))
    (let ((text (first (b:report f)))) (check (<= (parse-integer text :junk-allowed t) (parse-integer text :start (+ 8 (search "of your " text)) :junk-allowed t))))))
;;; Losing to a short gun says how short it is.
(let* ((build (la:rival-build (la:find-rival "hammer")))
       (f (s:play (l:parse "(advance) (when (< (heat) 70) (fire right-arm))") (l:parse "(advance) (fire right-arm)") 5 :specs (list (p:spec-of p:+basic+) (p:spec-of build)))))
  (check (find-if (lambda (line) (search "They only reach 19 m, and yours reach 121." line)) (b:report f))))
;;; A rule that never acted is named, and so is the clock.
(let ((f (s:play (l:parse "(circle right) (define (hop) (boost up)) (when (> (distance rival) 500) (hop) (dodge left)) (when (> (heat) 200) (fire right-arm))") (l:parse "(retreat)") 3)))
  (let ((text (format nil "~{~a~%~}" (b:report f))))
    (check (search "Time ran out after 75 s. You were both hurt as much" text)) (check (search "(boost up) on line 1 and (dodge left) on line 1 never did anything." text))
    (check (search "You never fired." text)) (check (not (search "(circle right)" text)))))
;;; Bench
(let* ((dir (merge-pathnames "build/test-save/" (uiop:getcwd))) (programs (merge-pathnames "programs/rivals/" (uiop:getcwd))))
  (flet ((fresh () (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))
         (open* (&optional (starter "(fire right-arm)")) (b:open-bench :starter starter :programs programs :directory dir))
         (put (name text) (ensure-directories-exist dir) (with-open-file (o (merge-pathnames name dir) :direction :output :if-exists :supersede) (write-string text o))))
    (fresh)
    (let ((b (open* (file "first-steps"))))
      (check (eql 1 (s:fight-winner (b:bench-fight b)))) (check (not (b:beaten-p b))) (check (equal p:+basic+ (b:bench-build b)))
      (check (<= 2 (length (b:report (b:bench-fight b))) 8))
      (check (b:next-hit b 1)) (check (plusp (b:bench-tick b)))
      (b:edit b "(oops" 5) (check (b:bench-problem b)) (check (null (b:fight b))) (check (b:stale-p b))
      (b:undo b) (check (null (b:bench-problem b))) (b:redo b) (check (b:bench-problem b)) (b:undo b)
      (b:refit b "missile") (check (equal p:+basic+ (b:bench-build b)))   ; not won yet
      (b:edit b "(cond ((> (distance rival) 12) (advance)) (else (circle right))) (when (< (off-aim) 25) (fire right-arm))" 0)
      (b:seek b 40) (b:fight-on b) (check (eql 40 (b:bench-joined b))) (check (not (b:beaten-p b)))
      (b:new-start b) (check (not (b:beaten-p b))) (b:fight b) (check (<= (b:rounds-won b) 1)) (loop until (b:beaten-p b) repeat 15 do (b:new-start b))
      (check (b:beaten-p b)) (check (null (set-exclusive-or '("skater" "survey" "hop") (b:bench-prizes b) :test #'string=)))
      (check (= 100 (reduce #'+ (subseq (b:try-many b) 0 3)))) (check (= 4 (length (b:bench-score b)))) (b:edit b (format nil "~a " (b:bench-text b)) 0) (check (= 6 (length (b:try-many b)))) (check (= (b:best-of b "orbit") (first (b:bench-score b))))
      (when (b:bench-lost b) (check (= (length (b:bench-lost b)) (- 100 (first (b:bench-score b))))) (check (b:watch-loss b)) (check (not (eql 0 (s:fight-winner (b:bench-fight b))))) (check (<= 1000 (b:bench-seed b) 1099)))
      ;; Marks: the least words, weight and time of any mech that wins most starts. They are kept with their programs.
      (check (= 5 (b:word-count (format nil "; two words (here)~%(when x ; no~% (fire))(fire left-shoulder)"))))
      (let ((text (b:bench-text b)) (build (b:bench-build b)))
        (b:edit b "(cond ((> (distance rival) 12) (advance)) (else (circle right))) (when (< (off-aim) 25) (fire))" 0)
        (let* ((wins (first (b:try-many b))) (first (b:marks-of b "orbit")))
          (check (eq (>= wins b:+worthy+) (and (b:bench-made b) t)))
          (when first
            (check (equal first (subseq (b:bench-made b) 0 3))) (check (= 14 (first first))) (check (= (p:weight-of build) (second first)))
            (b:edit b (format nil "~a (vent) (retreat)" (b:bench-text b)) 0) (b:try-many b) (check (= 14 (first (b:marks-of b "orbit"))))
            (check (equal (b:marks-of b "orbit") (b:marks-of (open*) "orbit"))) (check (b:use-mark b "orbit" 0)) (check (= 14 (b:word-count (b:bench-text b)))))
          (check (null (b:use-mark b "hammer" 0))))
        (b:edit b text 0))
      (check (equal "orbit" (car (first (b:try-ladder b))))) (check (= 1 (length (b:bench-sweep b)))) (check (= 1 (b:bench-whole b)))
      ;; A new part, a new word, and what happens when it goes.
      (check (null (b:rebuilt-p b))) (b:refit b "skater") (check (b:rebuilt-p b)) (check (null (b:fight-on b))) (check (b:fight b)) (check (b:bench-prizes b)) (b:prizes-seen b) (check (null (b:bench-prizes b)))
      (b:edit b "(move (spot rival back 8)) (fire right-arm)" 0) (check (b:bench-problem b)) (b:refit b "survey") (check (null (b:bench-problem b)))
      (b:refit b "survey") (check (b:bench-problem b)) (b:refit b "survey")
      (b:choose b "hammer") (check (string= "HAMMER" (b:rival-name b))) (check (b:fight b))
      ;; Everything comes back, and so does the program that won.
      (let ((again (open*)))
        (check (string= (string-right-trim '(#\Newline) (b:bench-text again)) (b:bench-text b))) (check (b:beaten-p again "orbit")) (check (string= "hammer" (b:rival-id again)))
        (check (equal (b:bench-build b) (b:bench-build again))) (check (member "survey" (b:bench-build again) :test #'string=))
        (check (null (b:winning-program again "kite"))) (b:choose again "orbit") (check (b:use-winner again)) (check (search "(circle right)" (b:bench-text again))) (check (null (b:bench-problem again)))
        (b:undo again) (check (search "spot rival" (b:bench-text again)))))
    ;; Cards: the same mech again, and one from somebody else.
    (let ((b (open*)))
      (check (null (b:cards b))) (b:choose b "orbit") (b:edit b "; Night Owl, second try
(fire right-arm)" 0)
      (let ((card (b:make-card b)))
        (check (string= "NIGHT-OWL" (la:rival-name card))) (check (string= (la:rival-id card) (la:rival-id (b:make-card b)))) (check (= 1 (length (b:cards b))))
        (b:edit b "; Night Owl
(retreat)" 0) (check (string= "NIGHT-OWL-2" (la:rival-name (b:make-card b)))) (check (= 2 (length (b:cards b t))))
        (let ((beaten (b:bench-beaten b)) (owned (b:bench-owned b)))
          (b:choose b "card/night-owl") (check (b:beaten-p b)) (check (b:fight b)) (loop repeat 3 do (b:new-start b)) (check (b:try-many b))
          (check (equal beaten (b:bench-beaten b))) (check (equal owned (b:bench-owned b))) (check (null (b:bench-prizes b)))) ; nothing to win
        (check (string= "card/night-owl" (b:rival-id (open*)))) (check (= 2 (length (b:try-cards b))))
        (check (null (b:use-card b card))) (check (search "(fire right-arm)" (b:bench-text b)))
        ;; In a league every fight is won once, or by nobody, and the same league ends the same way.
        (flet ((table () (let ((league (b:start-league b))) (loop until (b:league-done-p league) do (b:league-step league)) (check (= 1 (b:league-share league))) (check (<= (+ (b:league-total league 0) (b:league-total league 1)) b:+bout+)) (b:league-wins league))))
          (check (equalp (table) (table))))))
    (put "cards/friend.lisp" (format nil ";parts: rail obsidian~%; Hello.~%(fire)~%")) (put "cards/junk.lisp" "hello") (put "cards/broken.lisp" (format nil ";; parts:~%(fire left-shoulder)"))
    (put "cards/odd.lisp" (format nil ";parts: walker walker zork~%(fire)"))
    (let* ((b (open*)) (cards (b:cards b)) (friend (find "FRIEND" cards :key #'la:rival-name :test #'string=)))
      (check (= 4 (length cards))) (check (null (b:card-problem friend))) (check (b:card-problem (find "BROKEN" cards :key #'la:rival-name :test #'string=)))
      (check (equal '("obsidian" "rail") (sort (b:use-card b friend) #'string<))) (check (not (member "rail" (b:bench-build b) :test #'string=))) (b:choose b "card/friend") (check (string= "FRIEND" (b:rival-name b))) (check (b:fight b)))
    ;; When a card goes away, the game starts with the first rival again.
    (delete-file (merge-pathnames "cards/friend.lisp" dir)) (check (string= "orbit" (b:rival-id (open*))))
    ;; Advice names a part only if it can be had.
    (let ((b (open* "(advance) (fire right-arm) (dodge left)"))) (b:edit b "(advance) (fire right-arm) (dodge left)" 0) (b:choose b "orbit") (b:fight b)
      (let ((advice (b:advice b))) (check (or (null advice) (stringp advice)))))
    ;; Nonsense in the save is dropped.
    (put "garage.txt" (format nil "rival zork~%beaten orbit zork~%build steel walker~%extra zork missile~%what is this~%"))
    (let ((b (open*))) (check (equal p:+basic+ (b:bench-build b))) (check (string= "orbit" (b:rival-id b))) (check (member "missile" (b:bench-owned b) :test #'string=)))
    ;; A player from before the garage keeps the program and gets the parts it needs. The old files stay.
    (loop for (text . parts) in '(("(when missile (jump)) (move (beyond pillar rival 4)) (fire left-shoulder)" "oracle" "survey" "missile" "brass") ("(when missile (jump))" "hound") ("(when (clear? rival) (fire right-arm))" "bat")
                                  ("(move (least distance (keep clear? pillars)))" "bat" "sorter" "brass") ("(fire right-arm)")) do
      (fresh) (put "pilot.lisp" text) (put "beaten.txt" "orbit")
      (let ((b (open*))) (check (null (b:bench-problem b))) (check (null (b:buildable-p b))) (check (b:beaten-p b "orbit"))
        (check (null (set-exclusive-or parts (set-difference (b:bench-build b) p:+basic+ :test #'string=) :test #'string=)))))
    ;; A save from before the four mounts is turned into the present language once, and a copy of it stays.
    (fresh) (put "pilot.lisp" (format nil "; the rack~%(fire) (launch)~%(when (ready? rack) (fire cannon missile))~%"))
    (put "garage.txt" (format nil "rival hammer~%beaten orbit kite~%build skater steel auto missile comet eye fan tin survey~%"))
    (let ((b (open*)))
      (check (string= (b:bench-text b) (format nil "; the rack~%(fire right-arm) (fire left-shoulder)~%(when (ready? left-shoulder) (fire right-arm missile))~%")))
      (check (equal '("skater" "steel" "hand" "auto" "missile" "none" "comet" "eye" "fan" "cell" "tin" "solo" "survey") (b:bench-build b)))
      (check (string= "hammer" (b:rival-id b))) (check (b:beaten-p b "kite"))
      (check (search "(launch)" (b:read-text (merge-pathnames "before-mounts/pilot.lisp" dir)))) (check (search "auto missile" (b:read-text (merge-pathnames "before-mounts/garage.txt" dir))))
      (check (search "language 2" (b:read-text (merge-pathnames "garage.txt" dir))))
      ;; The second time there is nothing to turn.
      (b:edit b "(fire) " 0) (b:save b) (let ((again (open*))) (check (string= "(fire)" (string-trim '(#\Space #\Newline) (b:bench-text again)))) (check (equal (b:bench-build b) (b:bench-build again)))))
    (fresh)
    (let ((old (format nil "; Keep distance here~%(cond ((> distance 12) (advance)) (else ()))~%(when (and (not missile) (< rival-heat heat)) (fire))~%")))
      (put "program.lisp" old)
      (let ((up (open*)))
        (check (null (b:bench-problem up)))
        (check (string= (b:bench-text up) (format nil "; Keep distance here~%(cond ((> (distance rival) 12) (advance)) (else ()))~%(when (and (not (distance missile)) (< (heat rival) (heat))) (fire right-arm))~%")))
        (b:save up) (check (string= old (b:read-text (merge-pathnames "program.lisp" dir))))
        (check (probe-file (merge-pathnames "pilot.lisp" dir)))))))
(format t "~:d checks passed.~%" *checks*)
