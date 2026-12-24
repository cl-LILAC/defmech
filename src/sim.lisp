;;;; The arena. Lengths are millimetres, a tick is 1/30 second and a full turn is
;;;; 4096. Everything is an integer, so a replay agrees on every machine.
(defpackage :defmech.sim
  (:use :cl :defmech.space) (:local-nicknames (:l :defmech.lang))
  (:export :mech :mech-x :mech-y :mech-z :mech-vx :mech-vy :mech-vz :mech-heading :mech-armor :mech-heat :mech-down :mech-dash
           :shot :shot-x :shot-y :shot-z :shot-dx :shot-dy :shot-dz :shot-life :shot-kind :shot-owner :shot-cause
           :frame :frame-tick :frame-mechs :frame-shots :frame-orders :frame-events
           :event :event-kind :event-who :event-amount :event-cause :event-rear
           :fight :fight-p :fight-frames :fight-programs :fight-seed :fight-winner :fight-end
           :play :resume :frame-at :things :consult :series
           :+arena+ :+rate+ :+full-circle+ :+last-tick+ :sine :cosine :angle-to :turn-between))
(in-package :defmech.sim)

(defconstant +rate+ 30)
(defconstant +last-tick+ (* 75 +rate+))

(defconstant +turn-rate+ 18 "How fast a body turns, about 47 degrees a second.")
(defconstant +accel+ 45)
(defconstant +gravity+ 28)
(defconstant +chest+ 1800 "Height of the middle of a mech above its feet.")
(defconstant +hit-radius+ 2000)
(defconstant +cone+ 340 "The cannon swings 30 degrees either side of the nose.")
(defconstant +cooling+ 5)
(defconstant +intercept+ 900 "How close a shell must pass to a missile to stop it.")
(defconstant +boil+ 1000)
(defconstant +shutdown+ 75)

(defstruct mech
  (x 0 :type fixnum) (y 0 :type fixnum) (z 0 :type fixnum)
  (vx 0 :type fixnum) (vy 0 :type fixnum) (vz 0 :type fixnum)
  (heading 0 :type fixnum) (armor 100 :type fixnum) (heat 0 :type fixnum)
  (down 0 :type fixnum)                 ; ticks left before restarting
  (dash 0 :type fixnum) (dash-angle 0 :type fixnum)
  (gun 0 :type fixnum) (rack 60 :type fixnum) (legs 0 :type fixnum)) ; cooldowns
(defstruct shot kind owner cause (x 0 :type fixnum) (y 0 :type fixnum) (z 0 :type fixnum)
  (dx 0 :type fixnum) (dy 0 :type fixnum) (dz 0 :type fixnum) (life 0 :type fixnum) lock)
(defstruct event kind who amount cause rear)
;; ORDERS are the ones that produced this frame from the previous one.
(defstruct frame (tick 0 :type fixnum) mechs shots (orders (vector nil nil)) events (rng 1 :type fixnum))
(defstruct fight programs seed frames winner)
(defun fight-end (fight) (1- (length (fight-frames fight))))
(defun frame-at (fight tick) (aref (fight-frames fight) (max 0 (min tick (fight-end fight)))))

(defun roll (frame n)
  (setf (frame-rng frame) (logand #xffffffff (+ 12345 (* 1103515245 (frame-rng frame)))))
  (mod (ash (frame-rng frame) -12) n))

(defun first-frame (seed)
  (let ((f (make-frame :rng (logand #xffffffff (+ 9781 (* 6271 (1+ seed)))))))
    (dotimes (i 5) (roll f 2))
    (let* ((a (roll f 4096)) (d (+ 22000 (roll f 6000)))
           (x (floor (* d (cosine a)) +unit+)) (y (floor (* d (sine a)) +unit+)))
      (flet ((heading (base) (logand 4095 (+ base -200 (roll f 401)))))
        (setf (frame-mechs f)
              (vector (make-mech :x x :y y :heading (heading (+ a 2048)))
                      (make-mech :x (- x) :y (- y) :heading (heading a))))))
    f))

(defun bearing (me foe) (angle-to (- (mech-x foe) (mech-x me)) (- (mech-y foe) (mech-y me))))
;;; What a pilot can see
(defun as-thing (mech name)
  (make-thing :name name :x (mech-x mech) :y (mech-y mech) :z (mech-z mech) :heading (mech-heading mech)
              :vx (mech-vx mech) :vy (mech-vy mech) :heat (floor (mech-heat mech) 10) :armor (mech-armor mech) :middle +chest+))
(defun part-thing (name ready) (make-thing :name name :part-p t :ready ready))
(defun away (thing mech) (len (- (thing-x thing) (mech-x mech)) (- (thing-y thing) (mech-y mech))))
(defun things (frame who)
  "What WHO can name, in the order of DEFMECH.LANG:+THINGS+."
  (let* ((me (aref (frame-mechs frame) who)) (foe (aref (frame-mechs frame) (- 1 who)))
         (d (len (mech-x me) (mech-y me)))
         (missiles (stable-sort
                    (loop for s in (frame-shots frame)
                          when (and (eq (shot-kind s) :missile) (/= who (shot-owner s)) (shot-lock s))
                            collect (make-thing :name :missile :x (shot-x s) :y (shot-y s) :z (shot-z s) :middle 0
                                                :vx (shot-dx s) :vy (shot-dy s) :heading (angle-to (shot-dx s) (shot-dy s))))
                    #'< :key (lambda (m) (away m me))))
         (pillars (stable-sort (copy-list +pillars+) #'< :key (lambda (p) (away p me)))))
    (vector (as-thing me :me) (as-thing foe :rival) (first missiles) missiles
            (if (zerop d) (make-thing :name :wall :x +arena+)
                (make-thing :name :wall :x (truncate (* +arena+ (mech-x me)) d) :y (truncate (* +arena+ (mech-y me)) d)))
            (first pillars) pillars
            (part-thing :cannon (zerop (mech-gun me))) (part-thing :rack (zerop (mech-rack me)))
            (part-thing :boosters (and (zerop (mech-legs me)) (zerop (mech-z me)))))))
(defun consult (frame who program)
  "What PROGRAM's last form comes to at this moment. Nothing is changed."
  (nth-value 1 (l:run program (things frame who))))

(defun direction (me toward)
  "The heading that goes TOWARD something: degrees from the nose, or a thing."
  (if (thing-p toward)
      (angle-to (- (thing-x toward) (mech-x me)) (- (thing-y toward) (mech-y me)))
      (logand 4095 (+ (mech-heading me) (units toward)))))
(defun pace (off)
  "Legs run best sideways and worst backwards. OFF is the angle from the nose."
  (let ((off (abs off)))
    (if (< off 1024) (+ 350 (floor (* 70 off) 1024)) (- 420 (floor (* 150 (- off 1024)) 1024)))))
(defun steer (me foe orders)
  (let* ((move (and orders (l:orders-move orders))) (turn (and orders (l:orders-turn orders)))
         (angle (if move (direction me (l:order-toward move)) 0))
         (speed (if move (pace (turn-between (mech-heading me) angle)) 0)))
    ;; Slow down to stop at a spot, not run past it.
    (when (and move (thing-p (l:order-toward move))) (setf speed (min speed (floor (away (l:order-toward move) me) 6))))
    (when (plusp (mech-dash me))
      (decf (mech-dash me))
      (setf speed 1150 angle (mech-dash-angle me)))
    (let* ((wx (floor (* speed (cosine angle)) +unit+)) (wy (floor (* speed (sine angle)) +unit+))
           (grip (cond ((plusp (mech-dash me)) 500) ((plusp (mech-z me)) 8) (t +accel+))))
      (incf (mech-vx me) (clamp (- wx (mech-vx me)) grip))
      (incf (mech-vy me) (clamp (- wy (mech-vy me)) grip)))
    ;; With no order to turn, a mech turns to its rival.
    (when (zerop (mech-down me))
      (let ((to (if turn (direction me (l:order-toward turn)) (bearing me foe))))
        (setf (mech-heading me)
              (logand 4095 (+ (mech-heading me) (clamp (turn-between (mech-heading me) to) +turn-rate+))))))))

(defun walk (me)
  (incf (mech-x me) (mech-vx me)) (incf (mech-y me) (mech-vy me)) (incf (mech-z me) (mech-vz me))
  (if (plusp (mech-z me))
      (decf (mech-vz me) +gravity+)
      (setf (mech-z me) 0 (mech-vz me) 0))
  (let ((d (len (mech-x me) (mech-y me))))
    (when (> d +arena+)
      (setf (mech-x me) (truncate (* (mech-x me) +arena+) d)
            (mech-y me) (truncate (* (mech-y me) +arena+) d))))
  ;; Slide round a pillar. A mech walking dead centre is nudged to one side.
  (dolist (p +pillars+)
    (let* ((dx (- (mech-x me) (thing-x p))) (dy (- (mech-y me) (thing-y p))) (d (len dx dy)) (gap (+ +pillar-radius+ 1500)))
      (when (and (< d gap) (< (mech-z me) +pillar-height+))
        (let ((angle (+ 12 (angle-to dx dy))))
          (setf (mech-x me) (+ (thing-x p) (floor (* gap (cosine angle)) +unit+))
                (mech-y me) (+ (thing-y p) (floor (* gap (sine angle)) +unit+))))))))

(defun part (a b)
  "Two mechs cannot stand in the same place."
  (let* ((dx (- (mech-x b) (mech-x a))) (dy (- (mech-y b) (mech-y a))) (d (len dx dy)) (gap 4500))
    (when (< d gap)
      (let* ((angle (if (zerop d) 0 (angle-to dx dy))) (push (ceiling (- gap d) 2))
             (px (floor (* push (cosine angle)) +unit+)) (py (floor (* push (sine angle)) +unit+)))
        (decf (mech-x a) px) (decf (mech-y a) py) (incf (mech-x b) px) (incf (mech-y b) py)))))

(defun aimed (speed dx dy dz)
  (let ((d (max 1 (len dx dy dz))))
    (values (truncate (* speed dx) d) (truncate (* speed dy) d) (truncate (* speed dz) d))))

(defun shoot (frame who kind order)
  "Launch from the chest. A weapon only reaches what is within its cone, and otherwise shoots straight ahead."
  (let* ((me (aref (frame-mechs frame) who)) (toward (l:order-toward order)) (thing (thing-p toward))
         (to (direction me toward)) (reach (<= (abs (turn-between (mech-heading me) to)) +cone+))
         (missile (eq kind :missile)) (lock (and missile reach thing (eq :rival (thing-name toward))))
         (angle (if reach (+ to (if thing (- (roll frame 15) 7) 0)) (mech-heading me)))
         (d (if (and thing reach) (max 1 (away toward me)) 10000)))
    (multiple-value-bind (vx vy vz)
        (aimed (if missile 1050 2700) (floor (* d (cosine angle)) +unit+) (floor (* d (sine angle)) +unit+)
               (if (and thing reach) (- (+ (thing-z toward) (thing-middle toward)) (mech-z me) +chest+) 0))
      (push (make-shot :kind kind :owner who :cause order :lock lock :life (if missile 130 45)
                       :x (mech-x me) :y (mech-y me) :z (+ +chest+ (mech-z me)) :dx vx :dy vy :dz vz)
            (frame-shots frame)))
    (push (make-event :kind (if missile :launch :fire) :who who :cause order) (frame-events frame))))

(defun home (shot foe)
  (when (and (eq (shot-kind shot) :missile) (shot-lock shot))
    (let* ((dx (- (mech-x foe) (shot-x shot))) (dy (- (mech-y foe) (shot-y shot)))
           (now (angle-to (shot-dx shot) (shot-dy shot))) (turn (turn-between now (angle-to dx dy)))
           (angle (+ now (clamp turn 34))) (d (max 1 (len dx dy)))
           (rise (- (+ +chest+ (mech-z foe)) (shot-z shot))))
      ;; It loses sight of anything that gets behind it.
      (when (> (abs turn) 1100) (setf (shot-lock shot) nil))
      (setf (shot-dx shot) (floor (* 1050 (cosine angle)) +unit+)
            (shot-dy shot) (floor (* 1050 (sine angle)) +unit+)
            (shot-dz shot) (+ (shot-dz shot) (clamp (- (truncate (* 1050 rise) d) (shot-dz shot)) 14))))))

(defun fly (shot foe)
  "Move SHOT one tick. Return true if it passed through FOE."
  (let* ((rx (- (mech-x foe) (shot-x shot))) (ry (- (mech-y foe) (shot-y shot)))
         (rz (- (+ +chest+ (mech-z foe)) (shot-z shot)))
         (dx (shot-dx shot)) (dy (shot-dy shot)) (dz (shot-dz shot))
         (l2 (max 1 (+ (* dx dx) (* dy dy) (* dz dz))))
         (at (max 0 (min 1024 (floor (* 1024 (+ (* rx dx) (* ry dy) (* rz dz))) l2))))
         (miss (len (- rx (floor (* at dx) 1024)) (- ry (floor (* at dy) 1024)) (- rz (floor (* at dz) 1024)))))
    (incf (shot-x shot) dx) (incf (shot-y shot) dy) (incf (shot-z shot) dz) (decf (shot-life shot))
    (<= miss +hit-radius+)))

(defun land-hit (frame shot)
  (let* ((who (- 1 (shot-owner shot))) (foe (aref (frame-mechs frame) who))
         ;; Armour is thin at the back.
         (rear (< (abs (turn-between (angle-to (shot-dx shot) (shot-dy shot)) (mech-heading foe))) 700))
         (amount (* (if rear 2 1) (if (eq (shot-kind shot) :missile) 12 3))))
    (setf (mech-armor foe) (max 0 (- (mech-armor foe) amount)))
    (push (make-event :kind (if (eq (shot-kind shot) :missile) :blast :hit) :who who :amount amount
                      :cause (shot-cause shot) :rear rear)
          (frame-events frame))))

(defun act (frame who orders)
  (let* ((me (aref (frame-mechs frame) who)) (boost (l:orders-boost orders)))
    (when (and boost (zerop (mech-legs me)) (zerop (mech-z me)))
      (setf (mech-legs me) 45)
      (incf (mech-heat me) 90)
      (let ((up (eq :up (l:order-toward boost))))
        (if up
            (setf (mech-vz me) 520)
            (setf (mech-dash me) 10 (mech-dash-angle me) (direction me (l:order-toward boost))))
        (push (make-event :kind (if up :jump :dodge) :who who :cause boost) (frame-events frame))))
    (when (and (l:orders-cannon orders) (zerop (mech-gun me)))
      (setf (mech-gun me) 10) (incf (mech-heat me) 75)
      (shoot frame who :shell (l:orders-cannon orders)))
    (when (and (l:orders-rack orders) (zerop (mech-rack me)))
      (setf (mech-rack me) 120) (incf (mech-heat me) 180)
      (shoot frame who :missile (l:orders-rack orders)))))

(defun stopped-p (shell missile)
  "True if SHELL and MISSILE pass close to each other during this tick."
  (let* ((rx (- (shot-x missile) (shot-x shell))) (ry (- (shot-y missile) (shot-y shell))) (rz (- (shot-z missile) (shot-z shell)))
         (vx (- (shot-dx shell) (shot-dx missile))) (vy (- (shot-dy shell) (shot-dy missile))) (vz (- (shot-dz shell) (shot-dz missile)))
         (l2 (max 1 (+ (* vx vx) (* vy vy) (* vz vz))))
         (at (max 0 (min 1024 (floor (* 1024 (+ (* rx vx) (* ry vy) (* rz vz))) l2)))))
    (<= (len (- rx (floor (* at vx) 1024)) (- ry (floor (* at vy) 1024)) (- rz (floor (* at vz) 1024))) +intercept+)))
(defun fused-p (shot)
  "Only a shell aimed at a missile bursts beside one. Others fly past."
  (let ((toward (l:order-toward (shot-cause shot)))) (and (eq :shell (shot-kind shot)) (thing-p toward) (eq :missile (thing-name toward)))))
(defun intercept (frame shots)
  "SHOTS without the shells and missiles that met."
  (let ((gone '()))
    (dolist (m shots)
      (when (eq :missile (shot-kind m))
        (let ((shell (find-if (lambda (s) (and (fused-p s) (/= (shot-owner s) (shot-owner m)) (not (member s gone)) (stopped-p s m))) shots)))
          (when shell
            (push shell gone) (push m gone)
            ;; AMOUNT is where it happened. Nobody was hurt.
            (push (make-event :kind :intercept :who (shot-owner shell) :cause (shot-cause shell) :amount (list (shot-x m) (shot-y m) (shot-z m)))
                  (frame-events frame))))))
    (if gone (remove-if (lambda (s) (member s gone)) shots) shots)))

(defun cool (frame who)
  (let ((me (aref (frame-mechs frame) who)))
    (macrolet ((tick (place) `(setf ,place (max 0 (1- ,place)))))
      (tick (mech-gun me)) (tick (mech-rack me)) (tick (mech-legs me))
      (cond ((plusp (mech-down me))
             (setf (mech-heat me) (max 0 (- (mech-heat me) 9)))
             (tick (mech-down me)))
            ((>= (mech-heat me) +boil+)
             (setf (mech-heat me) +boil+ (mech-down me) +shutdown+)
             (push (make-event :kind :overheat :who who) (frame-events frame)))
            (t (setf (mech-heat me) (max 0 (- (mech-heat me) +cooling+))))))))

(defun next-frame (old programs)
  (let* ((before (frame-mechs old)) (mechs (map 'vector #'copy-mech before))
         (new (make-frame :tick (1+ (frame-tick old)) :mechs mechs :shots nil :rng (frame-rng old)
                          :orders (vector nil nil))))
    ;; Both programs read the same moment. Neither gets to react first.
    (dotimes (who 2)
      (when (zerop (mech-down (aref before who)))
        (setf (aref (frame-orders new) who) (values (l:run (aref programs who) (things old who))))))
    (dotimes (who 2) (steer (aref mechs who) (aref before (- 1 who)) (aref (frame-orders new) who)))
    (dotimes (who 2)
      (let ((orders (aref (frame-orders new) who))) (when orders (act new who orders))))
    (dotimes (who 2) (walk (aref mechs who)))
    (part (aref mechs 0) (aref mechs 1))
    (let ((kept (frame-shots new)))
      (dolist (s (intercept new (mapcar #'copy-shot (frame-shots old))))
        (let* ((x (shot-x s)) (y (shot-y s)) (foe (aref mechs (- 1 (shot-owner s)))))
          (home s foe)
          (cond ((and (fly s foe) (not (blocked-p x y (mech-x foe) (mech-y foe)))) (land-hit new s))
                ((and (< (shot-z s) +pillar-height+) (blocked-p x y (shot-x s) (shot-y s)))
                 (push (make-event :kind :cover :who (shot-owner s) :cause (shot-cause s) :amount (list (shot-x s) (shot-y s) (shot-z s))) (frame-events new)))
                ((and (plusp (shot-life s)) (plusp (shot-z s))
                      (< (len (shot-x s) (shot-y s)) (+ +arena+ 4000)))
                 (push s kept)))))
      (setf (frame-shots new) kept))
    (dotimes (who 2) (cool new who))
    new))

(defun verdict (frame)
  "The winner, :DRAW, or NIL while the fight continues."
  (let ((a (mech-armor (aref (frame-mechs frame) 0))) (b (mech-armor (aref (frame-mechs frame) 1))))
    (when (or (zerop a) (zerop b) (>= (frame-tick frame) +last-tick+))
      (cond ((> a b) 0) ((> b a) 1) (t :draw)))))

(defun carry-on (frames programs seed)
  (loop for last = (aref frames (1- (length frames)))
        for verdict = (verdict last)
        when verdict
          return (make-fight :programs programs :seed seed :frames (coerce frames 'simple-vector) :winner verdict)
        do (vector-push-extend (next-frame last programs) frames)))

(defun play (ours theirs seed)
  (let ((frames (make-array 512 :adjustable t :fill-pointer 0)))
    (vector-push-extend (first-frame seed) frames)
    (carry-on frames (vector ours theirs) seed)))

(defun resume (fight tick ours)
  "Keep everything up to TICK and fight on from there with a new program."
  (let ((frames (make-array 512 :adjustable t :fill-pointer 0)))
    (loop for i from 0 to (max 0 (min tick (1- (fight-end fight))))
          do (vector-push-extend (aref (fight-frames fight) i) frames))
    (carry-on frames (vector ours (aref (fight-programs fight) 1)) (fight-seed fight))))

(defun series (ours theirs count &key (from 0))
  "Wins, losses and draws over COUNT different starts."
  (let ((wins 0) (losses 0) (draws 0))
    (loop for seed from from below (+ from count)
          do (case (fight-winner (play ours theirs seed)) (0 (incf wins)) (1 (incf losses)) (t (incf draws))))
    (values wins losses draws)))
