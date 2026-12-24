;;;; The arena. Lengths are millimetres, a tick is 1/30 second and a full turn is
;;;; 4096. Everything is an integer, so a replay agrees on every machine.
(defpackage :defmech.sim
  (:use :cl) (:local-nicknames (:l :defmech.lang))
  (:export :mech :mech-x :mech-y :mech-z :mech-vx :mech-vy :mech-vz :mech-heading :mech-armor :mech-heat :mech-down :mech-dash
           :shot :shot-x :shot-y :shot-z :shot-dx :shot-dy :shot-dz :shot-life :shot-kind :shot-owner :shot-node
           :frame :frame-tick :frame-mechs :frame-shots :frame-orders :frame-events
           :event :event-kind :event-who :event-amount :event-node :event-rear
           :fight :fight-p :fight-frames :fight-programs :fight-seed :fight-winner :fight-end
           :play :resume :frame-at :senses :series
           :+arena+ :+rate+ :+full-circle+ :+last-tick+ :sine :cosine :angle-to :turn-between))
(in-package :defmech.sim)

(defconstant +rate+ 30)
(defconstant +last-tick+ (* 75 +rate+))
(defconstant +arena+ 60000)
(defconstant +full-circle+ 4096)
(defconstant +unit+ 4096 "One, in sine tables and directions.")

(defconstant +turn-rate+ 18 "How fast a body turns, about 47 degrees a second.")
(defconstant +accel+ 45)
(defconstant +gravity+ 28)
(defconstant +chest+ 1800 "Height of the middle of a mech above its feet.")
(defconstant +hit-radius+ 2000)
(defconstant +cone+ 340 "The cannon swings 30 degrees either side of the nose.")
(defconstant +cooling+ 5)
(defconstant +boil+ 1000)
(defconstant +shutdown+ 75)

(defparameter *sines*
  (let ((v (make-array +full-circle+ :element-type 'fixnum)))
    (dotimes (i +full-circle+ v)
      (setf (aref v i) (round (* +unit+ (sin (/ (* 2 pi i) +full-circle+))))))))
(defun sine (a) (aref (the (simple-array fixnum (*)) *sines*) (logand a 4095)))
(defun cosine (a) (sine (+ a 1024)))

(defun angle-to (dx dy)
  "The heading from the origin to DX, DY."
  (let ((ax (abs dx)) (ay (abs dy)) (lo 0) (hi 1024))
    (loop while (< (1+ lo) hi)
          for mid = (ash (+ lo hi) -1)
          do (if (<= (* (sine mid) ax) (* (cosine mid) ay)) (setf lo mid) (setf hi mid)))
    (when (and (zerop ax) (plusp ay)) (setf lo 1024))
    (logand 4095 (cond ((and (>= dx 0) (>= dy 0)) lo) ((>= dy 0) (- 2048 lo))
                       ((< dx 0) (+ 2048 lo)) (t (- lo))))))
(defun turn-between (from to)
  "The shorter turn, from -2048 to 2047."
  (- (logand 4095 (+ 2048 (- to from))) 2048))
(defun clamp (v limit) (max (- limit) (min limit v)))
(defun len (x y &optional (z 0)) (isqrt (+ (* x x) (* y y) (* z z))))

(defstruct mech
  (x 0 :type fixnum) (y 0 :type fixnum) (z 0 :type fixnum)
  (vx 0 :type fixnum) (vy 0 :type fixnum) (vz 0 :type fixnum)
  (heading 0 :type fixnum) (armor 100 :type fixnum) (heat 0 :type fixnum)
  (down 0 :type fixnum)                 ; ticks left before restarting
  (dash 0 :type fixnum) (dash-angle 0 :type fixnum)
  (gun 0 :type fixnum) (rack 60 :type fixnum) (legs 0 :type fixnum)) ; cooldowns
(defstruct shot kind owner node (x 0 :type fixnum) (y 0 :type fixnum) (z 0 :type fixnum)
  (dx 0 :type fixnum) (dy 0 :type fixnum) (dz 0 :type fixnum) (life 0 :type fixnum) lock)
(defstruct event kind who amount node rear)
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
(defun degrees (a) (floor (* 360 (abs a)) 4096))
(defun senses (frame who)
  "What WHO can read, in the order of DEFMECH.LANG:+SENSES+."
  (let* ((me (aref (frame-mechs frame) who)) (foe (aref (frame-mechs frame) (- 1 who))) (near nil))
    (dolist (s (frame-shots frame))
      (when (and (eq (shot-kind s) :missile) (/= who (shot-owner s)) (shot-lock s))
        (let ((d (len (- (shot-x s) (mech-x me)) (- (shot-y s) (mech-y me)))))
          (when (or (null near) (< d near)) (setf near d)))))
    (vector (floor (len (- (mech-x foe) (mech-x me)) (- (mech-y foe) (mech-y me))) 1000)
            (degrees (turn-between (mech-heading me) (bearing me foe)))
            (floor (mech-heat me) 10) (mech-armor me)
            (and near (floor near 1000))
            (floor (mech-heat foe) 10))))

(defun side-sign (node)
  (let ((args (l:node-args node)))
    (if (and (plusp (length args)) (eq :right (l:node-op (svref args 0)))) -1 1)))

(defun steer (me foe orders)
  (let* ((to (bearing me foe)) (move (and orders (l:orders-move orders)))
         (op (and move (l:node-op move))) (angle to) (speed 0))
    (ecase op
      ((nil))
      (:advance (setf speed 350))
      (:retreat (setf speed 270 angle (+ to 2048)))
      ;; Headings run clockwise on screen, so left is a quarter turn less.
      (:circle (setf speed 420 angle (+ to (* -1024 (side-sign move))))))
    (when (plusp (mech-dash me))
      (decf (mech-dash me))
      (setf speed 1150 angle (mech-dash-angle me)))
    (let* ((wx (floor (* speed (cosine angle)) +unit+)) (wy (floor (* speed (sine angle)) +unit+))
           (grip (cond ((plusp (mech-dash me)) 500) ((plusp (mech-z me)) 8) (t +accel+))))
      (incf (mech-vx me) (clamp (- wx (mech-vx me)) grip))
      (incf (mech-vy me) (clamp (- wy (mech-vy me)) grip)))
    (when (zerop (mech-down me))
      (setf (mech-heading me)
            (logand 4095 (+ (mech-heading me) (clamp (turn-between (mech-heading me) to) +turn-rate+)))))))

(defun walk (me)
  (incf (mech-x me) (mech-vx me)) (incf (mech-y me) (mech-vy me)) (incf (mech-z me) (mech-vz me))
  (if (plusp (mech-z me))
      (decf (mech-vz me) +gravity+)
      (setf (mech-z me) 0 (mech-vz me) 0))
  (let ((d (len (mech-x me) (mech-y me))))
    (when (> d +arena+)
      (setf (mech-x me) (truncate (* (mech-x me) +arena+) d)
            (mech-y me) (truncate (* (mech-y me) +arena+) d)))))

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

(defun shoot (frame who foe-then kind node)
  "Launch from the chest towards where the rival stood when the order was given."
  (let* ((me (aref (frame-mechs frame) who)) (off (turn-between (mech-heading me) (bearing me foe-then)))
         (lock (<= (abs off) +cone+)) (missile (eq kind :missile)) (speed (if missile 1050 2700))
         (dx (- (mech-x foe-then) (mech-x me))) (dy (- (mech-y foe-then) (mech-y me)))
         (d (max 1 (len dx dy)))
         (angle (if lock (+ (bearing me foe-then) (- (roll frame 15) 7)) (mech-heading me))))
    (multiple-value-bind (vx vy vz)
        (aimed speed (floor (* d (cosine angle)) +unit+) (floor (* d (sine angle)) +unit+)
               (if lock (- (mech-z foe-then) (mech-z me)) 0))
      (push (make-shot :kind kind :owner who :node node :lock lock :life (if missile 130 45)
                       :x (mech-x me) :y (mech-y me) :z (+ +chest+ (mech-z me)) :dx vx :dy vy :dz vz)
            (frame-shots frame)))
    (push (make-event :kind (if missile :launch :fire) :who who :node node) (frame-events frame))))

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
                      :node (shot-node shot) :rear rear)
          (frame-events frame))))

(defun act (frame who before orders)
  (let ((me (aref (frame-mechs frame) who)) (foe (aref before (- 1 who))))
    (let ((burst (l:orders-burst orders)))
      (when (and burst (zerop (mech-legs me)) (zerop (mech-z me)))
        (setf (mech-legs me) 45)
        (incf (mech-heat me) 90)
        (if (eq (l:node-op burst) :jump)
            (setf (mech-vz me) 520)
            (setf (mech-dash me) 10
                  (mech-dash-angle me) (+ (bearing (aref before who) foe) (* -1024 (side-sign burst)))))
        (push (make-event :kind (l:node-op burst) :who who :node burst) (frame-events frame))))
    (when (and (l:orders-fire orders) (zerop (mech-gun me)))
      (setf (mech-gun me) 10) (incf (mech-heat me) 75)
      (shoot frame who foe :shell (l:orders-fire orders)))
    (when (and (l:orders-launch orders) (zerop (mech-rack me)))
      (setf (mech-rack me) 120) (incf (mech-heat me) 180)
      (shoot frame who foe :missile (l:orders-launch orders)))))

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
        (setf (aref (frame-orders new) who) (l:run (aref programs who) (senses old who)))))
    (dotimes (who 2) (steer (aref mechs who) (aref before (- 1 who)) (aref (frame-orders new) who)))
    (dotimes (who 2)
      (let ((orders (aref (frame-orders new) who))) (when orders (act new who before orders))))
    (dotimes (who 2) (walk (aref mechs who)))
    (part (aref mechs 0) (aref mechs 1))
    (let ((kept (frame-shots new)))
      (dolist (old-shot (frame-shots old))
        (let* ((s (copy-shot old-shot)) (foe (aref mechs (- 1 (shot-owner s)))))
          (home s foe)
          (cond ((fly s foe) (land-hit new s))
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
