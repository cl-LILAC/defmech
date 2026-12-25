;;;; The arena. Lengths are millimetres, a tick is 1/30 second and a full turn is
;;;; 4096. Everything is an integer, so a replay agrees on every machine.
(defpackage :defmech.sim
  (:use :cl :defmech.space) (:local-nicknames (:l :defmech.lang) (:p :defmech.parts))
  (:export :mech :mech-x :mech-y :mech-z :mech-vx :mech-vy :mech-vz :mech-heading :mech-armor :mech-heat :mech-down :mech-dash :mech-spec :mech-vent :mech-rests :frame-seen :sight-x :sight-y :sight-seen :mech-limbs :mech-energy :limb :hurt :clone
           :shot :shot-x :shot-y :shot-z :shot-dx :shot-dy :shot-dz :shot-life :shot-kind :shot-owner :shot-cause :shot-weapon
           :frame :frame-tick :frame-mechs :frame-shots :frame-orders :frame-events :frame-pillars :frame-memory
           :event :event-kind :event-who :event-amount :event-cause :event-rear :event-weapon :event-mount :event-place
           :fight :fight-p :fight-frames :fight-programs :fight-seed :fight-winner :fight-end :+plain+
           :play :resume :posed :frame-at :things :consult :series
           :+arena+ :+rate+ :+full-circle+ :+last-tick+ :sine :cosine :angle-to :turn-between))
(in-package :defmech.sim)

(defconstant +rate+ 30)
(defconstant +last-tick+ (* 75 +rate+))

(defconstant +accel+ 45)
(defconstant +gravity+ 28)
(defconstant +chest+ 1800 "Height of the middle of a mech above its feet.")
(defconstant +hit-radius+ 2000)
(defconstant +cone+ 340 "The cannon swings 30 degrees either side of the nose.")
(defconstant +intercept+ 900 "How close a shell must pass to a missile to stop it.")
(defconstant +boil+ 1000)
(defconstant +shutdown+ 75)

(defvar +plain+ (p:make-spec) "A mech with the plain values, for tests.")
(defstruct mech
  (spec +plain+ :type p:spec)
  (x 0 :type fixnum) (y 0 :type fixnum) (z 0 :type fixnum)
  (vx 0 :type fixnum) (vy 0 :type fixnum) (vz 0 :type fixnum)
  (heading 0 :type fixnum) (armor 100 :type fixnum) (heat 0 :type fixnum)
  (down 0 :type fixnum)                 ; ticks left before restarting
  (dash 0 :type fixnum) (dash-angle 0 :type fixnum)
  (rests (make-array 4 :element-type 'fixnum :initial-contents '(0 0 60 60)) :type (simple-array fixnum (4))) ; ticks until each mount can fire again
  (legs 0 :type fixnum) (vent 0 :type fixnum) ; cooldowns
  (energy 10000 :type fixnum)                 ; in hundredths
  ;; What is left of the left arm, right arm, left shoulder, right shoulder and legs. ARMOR is the body's.
  (limbs (make-array 5 :element-type 'fixnum :initial-contents '(30 30 30 30 50)) :type (simple-array fixnum (5))))
(defun clone (mech) "A copy of MECH that shares nothing that changes."
  (let ((new (copy-mech mech))) (setf (mech-rests new) (copy-seq (mech-rests mech)) (mech-limbs new) (copy-seq (mech-limbs mech))) new))
(defun limb (mech i) (aref (mech-limbs mech) i))
(defun fresh-mech (spec &rest keys) "A mech with SPEC that nothing has happened to yet."
  (apply #'make-mech :spec spec :armor (p:spec-armor spec) :energy (p:spec-energy spec) :limbs (coerce (p:spec-limbs spec) '(simple-array fixnum (5))) keys))
(defun hurt (mech) "How much armor MECH has lost, anywhere."
  (+ (- (p:spec-armor (mech-spec mech)) (mech-armor mech)) (loop for i below 5 sum (- (svref (p:spec-limbs (mech-spec mech)) i) (limb mech i)))))
(defstruct shot kind owner cause (weapon (p:spec-mount +plain+ 1)) (x 0 :type fixnum) (y 0 :type fixnum) (z 0 :type fixnum)
  (dx 0 :type fixnum) (dy 0 :type fixnum) (dz 0 :type fixnum) (life 0 :type fixnum) lock)
(defstruct event kind who amount cause rear weapon mount place) ; WEAPON is the kind of shot that hit, MOUNT what fired, PLACE where it landed
;; ORDERS are the ones that produced this frame from the previous one.
(defstruct frame (tick 0 :type fixnum) mechs shots (orders (vector nil nil)) events (rng 1 :type fixnum)
  (pillars +pillars+) (memory (vector nil nil)) ; what each program told itself to remember
  (seen (vector nil nil))                       ; where each radar puts its rival
  (thought (vector nil nil)))                   ; what each main computer last ordered, until it thinks again
(defstruct sight (x 0 :type fixnum) (y 0 :type fixnum) (z 0 :type fixnum) (vx 0 :type fixnum) (vy 0 :type fixnum) (heading 0 :type fixnum) (seen t))
(defstruct fight programs seed frames winner)
(defun fight-end (fight) (1- (length (fight-frames fight))))
(defun frame-at (fight tick) (aref (fight-frames fight) (max 0 (min tick (fight-end fight)))))

(defun roll (frame n)
  (setf (frame-rng frame) (logand #xffffffff (+ 12345 (* 1103515245 (frame-rng frame)))))
  (mod (ash (frame-rng frame) -12) n))

(defun first-frame (seed &optional (specs (list +plain+ +plain+)) (pillars +pillars+))
  (let ((f (make-frame :pillars pillars :rng (logand #xffffffff (+ 9781 (* 6271 (1+ seed)))))))
    (dotimes (i 5) (roll f 2))
    (let* ((a (roll f 4096)) (d (+ 22000 (roll f 6000)))
           (x (floor (* d (cosine a)) +unit+)) (y (floor (* d (sine a)) +unit+)))
      (flet ((heading (base) (logand 4095 (+ base -200 (roll f 401)))))
        (setf (frame-mechs f)
              (vector (fresh-mech (first specs) :x x :y y :heading (heading (+ a 2048)))
                      (fresh-mech (second specs) :x (- x) :y (- y) :heading (heading a))))))
    f))

(defun posed (spec)
  "A fight of one tick in which a mech with SPEC only stands in the middle, for its picture."
  (make-fight :frames (vector (make-frame :pillars nil :mechs (vector (fresh-mech spec) (make-mech :x 30000))))))
(defun bearing (me foe) (angle-to (- (mech-x foe) (mech-x me)) (- (mech-y foe) (mech-y me))))
;;; What a pilot can see
(defun mix (&rest numbers) "A number that depends on all of NUMBERS and on nothing else."
  (let ((h 2166136261)) (dolist (n numbers (logand #xffffffff (logxor h (ash h -15)))) (setf h (logand #xffffffff (* 16777619 (logxor h (logand #xffffffff n))))))))
(defun look (frame who)
  "Where WHO's radar puts its rival now. A rival out of range or out of the arc stays where it was last seen. Beyond the
clear distance the place is a little wrong, and wrong the same way for a fifth of a second."
  (let* ((me (aref (frame-mechs frame) who)) (foe (aref (frame-mechs frame) (- 1 who))) (spec (mech-spec me)) (theirs (mech-spec foe))
         (old (aref (frame-seen frame) who))
         (jam (+ (if (plusp (limb foe 2)) (svref (p:spec-jams theirs) 0) 0) (if (plusp (limb foe 3)) (svref (p:spec-jams theirs) 1) 0))) ; a jammer that is shot off is silent
         (range (floor (* (p:spec-range spec) (p:spec-hidden theirs)) 100))
         (clear (if (plusp jam) (floor (p:spec-clear spec) 2) (p:spec-clear spec)))
         (decoy (and (not (p:spec-sharp spec)) (find-if (lambda (s) (and (eq :decoy (shot-kind s)) (/= who (shot-owner s)))) (frame-shots frame)))))
    (flet ((in-view (x y) (let ((d (len (- x (mech-x me)) (- y (mech-y me)))))
                            ;; Anything within 15 metres is heard, wherever it is.
                            (and (<= d range) (or (<= d 15000) (<= (abs (turn-between (mech-heading me) (angle-to (- x (mech-x me)) (- y (mech-y me))))) (p:spec-arc spec))) d))))
      (let ((d (in-view (mech-x foe) (mech-y foe))) (fake (and decoy (in-view (shot-x decoy) (shot-y decoy)))))
        (cond ((and fake (or (null d) (< fake d))) (make-sight :x (shot-x decoy) :y (shot-y decoy)))
              (d (let* ((most (floor (* (max 0 (- d clear)) (+ jam (p:spec-noise spec))) 100))
                        (h (mix (frame-rng frame) who (floor (frame-tick frame) 6))) (off (if (plusp most) (mod (ash h -12) (1+ most)) 0)) (a (logand 4095 h)))
                   (make-sight :x (+ (mech-x foe) (floor (* off (cosine a)) +unit+)) :y (+ (mech-y foe) (floor (* off (sine a)) +unit+)) :z (mech-z foe)
                               :vx (mech-vx foe) :vy (mech-vy foe) :heading (mech-heading foe))))
              (old (make-sight :x (sight-x old) :y (sight-y old) :heading (sight-heading old) :seen nil))
              (t (make-sight :x (mech-x foe) :y (mech-y foe) :heading (mech-heading foe) :seen nil)))))))
(defun sighted (frame who mech)
  "MECH as WHO's radar has it."
  (let ((thing (as-thing mech :rival)) (sight (or (aref (frame-seen frame) who) (look frame who))))
    (setf (thing-x thing) (sight-x sight) (thing-y thing) (sight-y sight) (thing-z thing) (sight-z sight) (thing-vx thing) (sight-vx sight)
          (thing-vy thing) (sight-vy sight) (thing-heading thing) (sight-heading sight) (thing-seen thing) (sight-seen sight))
    thing))
(defun as-thing (mech name)
  (make-thing :name name :x (mech-x mech) :y (mech-y mech) :z (mech-z mech) :heading (mech-heading mech)
              :vx (mech-vx mech) :vy (mech-vy mech) :heat (floor (mech-heat mech) 10) :armor (mech-armor mech) :middle +chest+ :energy (floor (mech-energy mech) 100)
              :places (vector (limb mech 0) (limb mech 1) (limb mech 2) (limb mech 3) (limb mech 4) (mech-armor mech))))
(defun part-thing (name ready &optional armor) (make-thing :name name :part-p t :ready ready :armor armor))
(defun mount-thing (mech i)
  "An arm or a shoulder. It is ready if it holds a weapon that has rested, and has not been shot off."
  (let ((weapon (p:spec-mount (mech-spec mech) i)))
    (part-thing (nth i p:+mounts+) (and weapon (plusp (limb mech i)) (zerop (aref (mech-rests mech) i)) (>= (mech-energy mech) (* 100 (p:weapon-energy weapon)))) (limb mech i))))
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
         (mines (stable-sort
                 (loop for s in (frame-shots frame)
                       when (and (eq (shot-kind s) :mine) (/= who (shot-owner s)))
                         collect (make-thing :name :mine :x (shot-x s) :y (shot-y s) :middle 0))
                 #'< :key (lambda (m) (away m me))))
         (pillars (stable-sort (copy-list (frame-pillars frame)) #'< :key (lambda (p) (away p me)))))
    (vector (as-thing me :me) (sighted frame who foe) (first missiles) missiles
            (if (zerop d) (make-thing :name :wall :x +arena+)
                (make-thing :name :wall :x (truncate (* +arena+ (mech-x me)) d) :y (truncate (* +arena+ (mech-y me)) d)))
            (first pillars) pillars
            (mount-thing me 0) (mount-thing me 1) (mount-thing me 2) (mount-thing me 3)
            (part-thing :boosters (and (zerop (mech-legs me)) (zerop (mech-z me)) (plusp (limb me 4)) (>= (mech-energy me) (p:spec-dash-energy (mech-spec me)))))
            (first mines) mines
            (part-thing :cooler (and (p:spec-vent (mech-spec me)) (zerop (mech-vent me)) (>= (mech-energy me) (p:spec-vent-energy (mech-spec me)))))
            (part-thing :legs (plusp (limb me 4)) (limb me 4)) (part-thing :body t (mech-armor me)))))
(defun happened (frame who)
  "What happened to WHO in the last tick that a reflex can answer."
  (let ((found '()))
    (dolist (e (frame-events frame) found)
      (let ((what (case (event-kind e) ((:hit :blast) (and (eql who (event-who e)) :hit)) (:lost (and (eql who (event-who e)) :loss))
                    (:launch (and (not (eql who (event-who e))) :launch)))))
        (when what (pushnew what found))))))
(defun think (frame who program)
  "What PROGRAM wants at this moment, its last value, what it would remember and what the main computer ordered.
The main computer thinks every few ticks and its orders stand until it thinks again. A second computer runs every tick and
fills in what the first left open. A reflex runs in the tick after something happened, and its orders come first."
  (let* ((spec (mech-spec (aref (frame-mechs frame) who))) (things (things frame who)) (memory (aref (frame-memory frame) who))
         (luck (logand #xffffffff (+ (* 69069 (frame-rng frame)) (* 7919 who) (* 104729 (frame-tick frame)))))
         (main (aref (frame-thought frame) who)) (value nil))
    (when (or (null main) (zerop (mod (frame-tick frame) (p:spec-every spec))))
      (multiple-value-setq (main value memory) (l:run program things :budget (p:spec-steps spec) :memory memory :clock (frame-tick frame) :luck luck)))
    (let ((orders main))
      (flet ((also (mode budget first-p)
               (when (l:blocks-p program mode)
                 (multiple-value-bind (more v kept) (l:run program things :budget budget :memory memory :clock (frame-tick frame) :luck luck :mode mode)
                   (declare (ignore v))
                   (setf memory kept orders (if first-p (l:merge-orders more orders) (l:merge-orders orders more)))))))
        (when (plusp (p:spec-second spec)) (also :second (p:spec-second spec) nil))
        (when (plusp (p:spec-reflex spec)) (dolist (what (happened frame who)) (also what (p:spec-reflex spec) t))))
      (values orders value memory main))))
(defun consult (frame who program)
  "What PROGRAM's last form comes to at this moment. Nothing is changed."
  (nth-value 1 (l:run program (things frame who) :clock (frame-tick frame))))

(defun direction (me toward)
  "The heading that goes TOWARD something: degrees from the nose, or a thing."
  (if (thing-p toward)
      (angle-to (- (thing-x toward) (mech-x me)) (- (thing-y toward) (mech-y me)))
      (logand 4095 (+ (mech-heading me) (units toward)))))
(defun pace (off spec)
  "Legs run best sideways and worst backwards. OFF is the angle from the nose."
  (let ((off (abs off)))
    (when (p:spec-even-p spec) (setf off (min off (- 2048 off))))
    (if (< off 1024) (+ 350 (floor (* 70 off) 1024)) (- 420 (floor (* 150 (- off 1024)) 1024)))))
(defun steer (me foe orders)
  "FOE is the direction in which the radar has the rival."
  (let* ((move (and orders (l:orders-move orders))) (turn (and orders (l:orders-turn orders)))
         (angle (if move (direction me (l:order-toward move)) 0))
         (spec (mech-spec me)) (speed (if move (floor (* (p:spec-speed spec) (pace (turn-between (mech-heading me) angle) spec)) 100) 0)))
    ;; On wrecked legs a mech only crawls.
    (when (zerop (limb me 4)) (setf speed (floor (* speed 35) 100)))
    ;; Slow down to stop at a spot, not run past it.
    (when (and move (thing-p (l:order-toward move))) (setf speed (min speed (floor (away (l:order-toward move) me) 6))))
    (when (plusp (mech-dash me))
      (decf (mech-dash me))
      (setf speed (floor (* 1150 (p:spec-speed (mech-spec me))) 100) angle (mech-dash-angle me)))
    (let* ((wx (floor (* speed (cosine angle)) +unit+)) (wy (floor (* speed (sine angle)) +unit+))
           (grip (cond ((plusp (mech-dash me)) 500) ((plusp (mech-z me)) (p:spec-glide spec)) (t +accel+))))
      (incf (mech-vx me) (clamp (- wx (mech-vx me)) grip))
      (incf (mech-vy me) (clamp (- wy (mech-vy me)) grip)))
    ;; With no order to turn, a mech turns to its rival.
    (when (zerop (mech-down me))
      (let ((to (if turn (direction me (l:order-toward turn)) foe)))
        (setf (mech-heading me)
              (logand 4095 (+ (mech-heading me) (clamp (turn-between (mech-heading me) to) (if (zerop (limb me 4)) (floor (p:spec-turn spec) 2) (p:spec-turn spec))))))))))

(defun walk (me pillars)
  (incf (mech-x me) (mech-vx me)) (incf (mech-y me) (mech-vy me)) (incf (mech-z me) (mech-vz me))
  (if (plusp (mech-z me))
      (decf (mech-vz me) +gravity+)
      (setf (mech-z me) 0 (mech-vz me) 0))
  (let ((d (len (mech-x me) (mech-y me))))
    (when (> d +arena+)
      (setf (mech-x me) (truncate (* (mech-x me) +arena+) d)
            (mech-y me) (truncate (* (mech-y me) +arena+) d))))
  ;; Slide round a pillar. A mech walking dead centre is nudged to one side.
  (dolist (p pillars)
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

(defconstant +bomb-rise+ 28 "What gravity takes from a bomb each tick.")
(defun shoot (frame who weapon order mount)
  "Launch from the chest. A weapon only reaches what is within its cone, and otherwise shoots straight ahead."
  (let* ((me (aref (frame-mechs frame) who)) (kind (p:weapon-kind weapon)) (missile (eq kind :missile)) (count (p:weapon-count weapon)))
    (case kind
      ((:mine :decoy)
        (push (make-shot :kind kind :owner who :cause order :weapon weapon :life (p:weapon-life weapon) :x (mech-x me) :y (mech-y me)) (frame-shots frame)))
      (:bomb
       ;; It goes up and comes down on a place between 8 and 45 metres away, whichever way the mech faces.
       ;; That always takes as long as the weapon's life.
       (let* ((toward (l:order-toward order)) (thing (thing-p toward)) (to (direction me toward))
              (reach t) (angle to)
              (d (max 8000 (min 45000 (if (and thing reach) (away toward me) 20000)))) (time (p:weapon-life weapon)))
         (push (make-shot :kind kind :owner who :cause order :weapon weapon :life (+ 9 time)
                          :x (mech-x me) :y (mech-y me) :z (+ +chest+ 900 (mech-z me))
                          :dx (floor (* d (cosine angle)) (* time +unit+)) :dy (floor (* d (sine angle)) (* time +unit+))
                          :dz (- (floor (* +bomb-rise+ time) 2) (floor (+ +chest+ 900 (mech-z me)) time)))
               (frame-shots frame))))
      (t
        (let* ((toward (l:order-toward order)) (thing (thing-p toward))
               (to (direction me toward)) (reach (<= (abs (turn-between (mech-heading me) to)) +cone+))
               (lock (and missile reach thing (eq :rival (thing-name toward)) (thing-seen toward)))
               (d (if (and thing reach) (max 1 (away toward me)) 10000)))
          (dotimes (i count)
            (let* ((fan (if (= count 1) 0 (- (floor (* 2 i (p:weapon-spread weapon)) (1- count)) (p:weapon-spread weapon))))
                   (angle (+ fan (if reach (+ to (if thing (- (roll frame 15) 7) 0)) (mech-heading me)))))
              (multiple-value-bind (vx vy vz)
                  (aimed (p:weapon-speed weapon) (floor (* d (cosine angle)) +unit+) (floor (* d (sine angle)) +unit+)
                         (if (and thing reach) (- (+ (thing-z toward) (thing-middle toward)) (mech-z me) +chest+) 0))
                (push (make-shot :kind kind :owner who :cause order :weapon weapon :lock lock :life (p:weapon-life weapon)
                                 :x (mech-x me) :y (mech-y me) :z (+ +chest+ (mech-z me)) :dx vx :dy vy :dz vz)
                      (frame-shots frame))))))))
    (push (make-event :kind (case kind ((:missile :bomb) :launch) ((:mine :decoy) :drop) (t :fire)) :who who :cause order :mount mount) (frame-events frame))))

(defun home (shot foe &optional decoy)
  "A missile follows what it was locked to, or a decoy that is nearer to it."
  (when (and (eq (shot-kind shot) :missile) (shot-lock shot))
    (let* ((fooled (and decoy (< (len (- (shot-x decoy) (shot-x shot)) (- (shot-y decoy) (shot-y shot))) (len (- (mech-x foe) (shot-x shot)) (- (mech-y foe) (shot-y shot))))))
           (dx (- (if fooled (shot-x decoy) (mech-x foe)) (shot-x shot))) (dy (- (if fooled (shot-y decoy) (mech-y foe)) (shot-y shot)))
           (speed (p:weapon-speed (shot-weapon shot))) (now (angle-to (shot-dx shot) (shot-dy shot))) (turn (turn-between now (angle-to dx dy)))
           (angle (+ now (clamp turn (p:weapon-turn (shot-weapon shot))))) (d (max 1 (len dx dy)))
           (rise (- (if fooled 300 (+ +chest+ (mech-z foe))) (shot-z shot))))
      ;; It loses sight of anything that gets behind it.
      (when (> (abs turn) 1100) (setf (shot-lock shot) nil))
      (setf (shot-dx shot) (floor (* speed (cosine angle)) +unit+)
            (shot-dy shot) (floor (* speed (sine angle)) +unit+)
            (shot-dz shot) (+ (shot-dz shot) (clamp (- (truncate (* speed rise) d) (shot-dz shot)) 14))))))

(defconstant +trip+ 2600 "How close a mech must walk to a mine.")
(defconstant +arming+ 20)
(defun trodden-p (shot foe)
  "Age a mine one tick. Return true if FOE set it off."
  (decf (shot-life shot))
  (and (< (shot-life shot) (- (p:weapon-life (shot-weapon shot)) +arming+)) (< (mech-z foe) 1200)
       (< (len (- (mech-x foe) (shot-x shot)) (- (mech-y foe) (shot-y shot))) +trip+)))
(defun fly (shot foe)
  "Move SHOT one tick. If it passed through FOE, return where its path came closest to the chest, measured from the chest."
  (let* ((rx (- (mech-x foe) (shot-x shot))) (ry (- (mech-y foe) (shot-y shot)))
         (rz (- (+ +chest+ (mech-z foe)) (shot-z shot)))
         (dx (shot-dx shot)) (dy (shot-dy shot)) (dz (shot-dz shot))
         (l2 (max 1 (+ (* dx dx) (* dy dy) (* dz dz))))
         (at (max 0 (min 1024 (floor (* 1024 (+ (* rx dx) (* ry dy) (* rz dz))) l2))))
         (miss (len (- rx (floor (* at dx) 1024)) (- ry (floor (* at dy) 1024)) (- rz (floor (* at dz) 1024)))))
    (incf (shot-x shot) dx) (incf (shot-y shot) dy) (incf (shot-z shot) dz) (decf (shot-life shot))
    (and (<= miss +hit-radius+) (list (- (floor (* at dx) 1024) rx) (- (floor (* at dy) 1024) ry) (- (floor (* at dz) 1024) rz)))))

(defun place-hit (foe shot at from)
  "Where on FOE a shot lands. AT is where its path came closest to the chest, measured from the chest.
A little before that point it met the mech, and the place nearest there is hit: a shot from the
side finds an arm before it finds the body. A shield takes what comes from the front on its side."
  (destructuring-bind (ox oy oz) (or at '(0 0 0))
    (let* ((dx (shot-dx shot)) (dy (shot-dy shot)) (d (max 1 (len dx dy)))
           (x (- ox (floor (* 1100 dx) d))) (y (- oy (floor (* 1100 dy) d)))
           (right (+ (mech-heading foe) 1024))
           (side (floor (+ (* x (cosine right)) (* y (sine right))) +unit+)) (up (+ +chest+ oz))
           (front (> (abs from) 1365)) (best 5) (least most-positive-fixnum))
      (loop for (s u) across +place-at+ for i from 0 do
        (let ((miss (- (+ (abs (- side s)) (abs (- up u))) (if (= i 5) 650 0)))) ; the body is the biggest thing there
          (when (and (< miss least) (or (= i 5) (plusp (limb foe i)))) (setf best i least miss))))
      (cond ((p:weapon-pierce (shot-weapon shot)) 5) ; it goes through whatever is in the way
            ((and front (< side 600) (plusp (limb foe 0)) (svref (p:spec-guards (mech-spec foe)) 0) (/= best 4)) 0)
            ((and front (> side -600) (plusp (limb foe 1)) (svref (p:spec-guards (mech-spec foe)) 1) (/= best 4)) 1)
            ;; A missile goes for the middle. Only a shield gets in its way.
            ((eq :missile (shot-kind shot)) 5)
            (t best)))))
(defun land-hit (frame shot &optional at)
  (let* ((who (- 1 (shot-owner shot))) (foe (aref (frame-mechs frame) who))
         ;; Armour is thin at the back, on most mechs.
         (from (turn-between (angle-to (shot-dx shot) (shot-dy shot)) (mech-heading foe))) ; 0 is from behind
         (place (let ((place (if (member (shot-kind shot) '(:mine :bomb)) 4 (place-hit foe shot at from))))
                  (if (and (< place 5) (zerop (limb foe place))) 5 place))) ; what is gone cannot be hit again
         ;; Armour is thin at the back, on most mechs.
         (rear (and (= place 5) (not (eq :mine (shot-kind shot))) (> (p:spec-rear (mech-spec foe)) 1) (< (abs from) 700)))
         (amount (* (if rear 2 1) (p:weapon-damage (shot-weapon shot)))))
    (if (= place 5)
        (setf (mech-armor foe) (max 0 (- (mech-armor foe) amount)))
        ;; A limb takes the hit, and half of it goes on into the body.
        (setf (mech-armor foe) (max 0 (- (mech-armor foe) (max 1 (floor amount 2))))
              amount (min amount (limb foe place)) (aref (mech-limbs foe) place) (- (limb foe place) amount)))
    (setf (mech-energy foe) (max 0 (- (mech-energy foe) (* 100 (p:weapon-drain (shot-weapon shot))))))
    ;; Some weapons heat what they hit, and some shove it.
    (incf (mech-heat foe) (p:weapon-burn (shot-weapon shot)))
    (let ((push (p:weapon-push (shot-weapon shot))))
      (when (plusp push)
        (let ((d (max 1 (len (shot-dx shot) (shot-dy shot)))))
          (incf (mech-vx foe) (truncate (* push (shot-dx shot)) d)) (incf (mech-vy foe) (truncate (* push (shot-dy shot)) d)))))
    (push (make-event :kind (if (member (shot-kind shot) '(:shell :stab)) :hit :blast) :who who :amount amount
                      :cause (shot-cause shot) :rear rear :weapon (shot-kind shot) :place place)
          (frame-events frame))
    (when (and (< place 5) (zerop (limb foe place)))
      (push (make-event :kind :lost :who who :cause (shot-cause shot) :place place) (frame-events frame)))))

(defun act (frame who orders)
  (let* ((me (aref (frame-mechs frame) who)) (spec (mech-spec me)) (boost (l:orders-boost orders)))
    (when (and (l:orders-vent orders) (p:spec-vent spec) (zerop (mech-vent me)) (>= (mech-energy me) (p:spec-vent-energy spec)))
      (decf (mech-energy me) (p:spec-vent-energy spec))
      (setf (mech-vent me) (p:spec-vent-rest spec) (mech-heat me) (max 0 (- (mech-heat me) (p:spec-vent spec))))
      (push (make-event :kind :vent :who who :cause (l:orders-vent orders)) (frame-events frame)))
    (when (and boost (zerop (mech-legs me)) (zerop (mech-z me)) (plusp (limb me 4)) ; wrecked legs cannot burst or jump
               (>= (mech-energy me) (p:spec-dash-energy spec)))
      (decf (mech-energy me) (p:spec-dash-energy spec))
      (setf (mech-legs me) (p:spec-dash-rest spec))
      (incf (mech-heat me) (p:spec-dash-heat spec))
      (let ((up (eq :up (l:order-toward boost))))
        (if up
            (setf (mech-vz me) (p:spec-jump spec))
            (setf (mech-dash me) (p:spec-dash spec) (mech-dash-angle me) (direction me (l:order-toward boost))))
        (push (make-event :kind (if up :jump :dodge) :who who :cause boost) (frame-events frame))))
    ;; The right arm first, as it was when there was only one cannon.
    (dolist (i '(1 0 2 3))
      (let ((weapon (p:spec-mount spec i)) (order (svref (l:orders-fire orders) i)))
        (when (and weapon order (plusp (limb me i)) (zerop (aref (mech-rests me) i)) (>= (mech-energy me) (* 100 (p:weapon-energy weapon))))
          (decf (mech-energy me) (* 100 (p:weapon-energy weapon)))
          (setf (aref (mech-rests me) i) (p:weapon-rest weapon)) (incf (mech-heat me) (p:weapon-heat weapon))
          (shoot frame who weapon order i))))))

(defun stopped-p (shell missile)
  "True if SHELL and MISSILE pass close to each other during this tick."
  (let* ((rx (- (shot-x missile) (shot-x shell))) (ry (- (shot-y missile) (shot-y shell))) (rz (- (shot-z missile) (shot-z shell)))
         (vx (- (shot-dx shell) (shot-dx missile))) (vy (- (shot-dy shell) (shot-dy missile))) (vz (- (shot-dz shell) (shot-dz missile)))
         (l2 (max 1 (+ (* vx vx) (* vy vy) (* vz vz))))
         (at (max 0 (min 1024 (floor (* 1024 (+ (* rx vx) (* ry vy) (* rz vz))) l2)))))
    (<= (len (- rx (floor (* at vx) 1024)) (- ry (floor (* at vy) 1024)) (- rz (floor (* at vz) 1024))) +intercept+)))
(defun fused-p (shot)
  "Only a shell aimed at a missile or a mine bursts beside one. Others fly past."
  (let ((toward (l:order-toward (shot-cause shot)))) (and (eq :shell (shot-kind shot)) (thing-p toward) (member (thing-name toward) '(:missile :mine)))))
(defun intercept (frame shots)
  "SHOTS without the shells and missiles that met."
  (let ((gone '()))
    (dolist (m shots)
      (when (member (shot-kind m) '(:missile :mine))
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
      (tick (mech-vent me)) (dotimes (i 4) (tick (aref (mech-rests me) i)))
      (setf (mech-energy me) (min (p:spec-energy (mech-spec me)) (+ (mech-energy me) (p:spec-charge (mech-spec me)))))
      (when (zerop (mech-z me)) (tick (mech-legs me))) ; boosters recover on the ground
      (cond ((plusp (mech-down me))
             (setf (mech-heat me) (max 0 (- (mech-heat me) 9)))
             (tick (mech-down me)))
            ((>= (mech-heat me) +boil+)
             (setf (mech-heat me) +boil+ (mech-down me) +shutdown+)
             (push (make-event :kind :overheat :who who) (frame-events frame)))
            (t (setf (mech-heat me) (max 0 (- (mech-heat me) (p:spec-cooling (mech-spec me))))))))))

(defun next-frame (old programs)
  (let* ((before (frame-mechs old)) (mechs (map 'vector #'clone before))
         (new (make-frame :tick (1+ (frame-tick old)) :mechs mechs :shots nil :rng (frame-rng old)
                          :orders (vector nil nil) :pillars (frame-pillars old) :memory (copy-seq (frame-memory old)))))
    ;; Both programs read the same moment. Neither gets to react first.
    (dotimes (who 2)
      (when (zerop (mech-down (aref before who)))
        (multiple-value-bind (orders value memory main) (think old who (aref programs who))
          (declare (ignore value))
          (setf (aref (frame-orders new) who) orders (aref (frame-memory new) who) memory (aref (frame-thought new) who) main))))
    (dotimes (who 2) (steer (aref mechs who) (let ((sight (aref (frame-seen old) who))) (if sight (angle-to (- (sight-x sight) (mech-x (aref mechs who))) (- (sight-y sight) (mech-y (aref mechs who)))) (bearing (aref mechs who) (aref before (- 1 who))))) (aref (frame-orders new) who)))
    (dotimes (who 2)
      (let ((orders (aref (frame-orders new) who))) (when orders (act new who orders))))
    (dotimes (who 2) (walk (aref mechs who) (frame-pillars old)))
    (part (aref mechs 0) (aref mechs 1))
    (let ((kept (frame-shots new)))
      (dolist (s (intercept new (mapcar #'copy-shot (frame-shots old))))
        (let* ((x (shot-x s)) (y (shot-y s)) (foe (aref mechs (- 1 (shot-owner s)))))
          (home s foe (find-if (lambda (d) (and (eq :decoy (shot-kind d)) (/= (shot-owner d) (shot-owner s)))) (frame-shots old)))
          (cond ((eq :decoy (shot-kind s)) (when (plusp (decf (shot-life s))) (push s kept)))
                ((eq :mine (shot-kind s))
                 (cond ((trodden-p s foe) (land-hit new s)) ((plusp (shot-life s)) (push s kept))))
                ((eq :bomb (shot-kind s))
                 (incf (shot-x s) (shot-dx s)) (incf (shot-y s) (shot-dy s)) (incf (shot-z s) (shot-dz s)) (decf (shot-dz s) +bomb-rise+) (decf (shot-life s))
                 ;; Pillars are not in its way. One that comes down on top of a pillar is wasted.
                 (cond ((plusp (shot-z s)) (when (plusp (shot-life s)) (push s kept)))
                       ((blocked-p (frame-pillars old) (shot-x s) (shot-y s) (1+ (shot-x s)) (shot-y s))
                        (push (make-event :kind :crater :who (shot-owner s) :cause (shot-cause s) :amount (list (shot-x s) (shot-y s) +pillar-height+)) (frame-events new)))
                       ((and (< (mech-z foe) 2500) (< (len (- (mech-x foe) (shot-x s)) (- (mech-y foe) (shot-y s))) (p:weapon-spread (shot-weapon s)))) (land-hit new s))
                       (t (push (make-event :kind :crater :who (shot-owner s) :cause (shot-cause s) :amount (list (shot-x s) (shot-y s) 0)) (frame-events new)))))
                ((let ((at (fly s foe))) (and at (not (blocked-p (frame-pillars old) x y (mech-x foe) (mech-y foe))) (progn (land-hit new s at) t))))
                ((and (< (shot-z s) +pillar-height+) (blocked-p (frame-pillars old) x y (shot-x s) (shot-y s)))
                 (push (make-event :kind :cover :who (shot-owner s) :cause (shot-cause s) :amount (list (shot-x s) (shot-y s) (shot-z s))) (frame-events new)))
                ((and (plusp (shot-life s)) (plusp (shot-z s))
                      (< (len (shot-x s) (shot-y s)) (+ +arena+ 4000)))
                 (push s kept)))))
      (setf (frame-shots new) kept))
    (dotimes (who 2) (cool new who))
    (setf (frame-seen new) (vector nil nil))
    (let ((was (frame-seen old))) (setf (frame-seen new) (copy-seq was)) (dotimes (who 2) (setf (aref (frame-seen new) who) (look new who))))
    new))

(defun verdict (frame)
  "The winner, :DRAW, or NIL while the fight continues. When time runs out, whoever was hurt less
wins: thick plate is no way to win by waiting."
  (let* ((one (aref (frame-mechs frame) 0)) (two (aref (frame-mechs frame) 1)) (a (mech-armor one)) (b (mech-armor two)))
    (cond ((or (zerop a) (zerop b)) (cond ((> a b) 0) ((> b a) 1) (t :draw)))
          ((>= (frame-tick frame) +last-tick+)
           (let ((a (hurt one)) (b (hurt two)))
             (cond ((< a b) 0) ((< b a) 1) (t :draw)))))))

(defun carry-on (frames programs seed)
  (loop for last = (aref frames (1- (length frames)))
        for verdict = (verdict last)
        when verdict
          return (make-fight :programs programs :seed seed :frames (coerce frames 'simple-vector) :winner verdict)
        do (vector-push-extend (next-frame last programs) frames)))

(defun play (ours theirs seed &key (specs (list +plain+ +plain+)) (pillars +pillars+))
  (let ((frames (make-array 512 :adjustable t :fill-pointer 0)))
    (vector-push-extend (first-frame seed specs pillars) frames)
    (carry-on frames (vector ours theirs) seed)))

(defun resume (fight tick ours)
  "Keep everything up to TICK and fight on from there with a new program."
  (let ((frames (make-array 512 :adjustable t :fill-pointer 0)))
    (loop for i from 0 to (max 0 (min tick (1- (fight-end fight))))
          do (vector-push-extend (aref (fight-frames fight) i) frames))
    ;; A new program cannot use what the old one remembered.
    (unless (or (eq ours (aref (fight-programs fight) 0)) (null (aref (frame-memory (aref frames (1- (length frames)))) 0)))
      (let ((last (copy-frame (aref frames (1- (length frames))))))
        (setf (frame-memory last) (vector nil (aref (frame-memory last) 1)) (aref frames (1- (length frames))) last)))
    (carry-on frames (vector ours (aref (fight-programs fight) 1)) (fight-seed fight))))

(defun series (ours theirs count &key (from 0) (specs (list +plain+ +plain+)) (pillars +pillars+))
  "Wins, losses and draws over COUNT different starts, the armor the rival had left on average, the seeds that were not won, in how many fights we ran out of steps, and how many ticks a win took on average."
  (let ((ticks 0) (short 0) (lost '()) (wins 0) (losses 0) (draws 0) (left 0))
    (loop for seed from from below (+ from count)
          for fight = (play ours theirs seed :specs specs :pillars pillars)
          do (unless (eql 0 (fight-winner fight)) (push seed lost))
             (when (loop for f across (fight-frames fight) for orders = (aref (frame-orders f) 0) thereis (and orders (l:orders-stalled orders))) (incf short))
             (case (fight-winner fight) (0 (incf wins) (incf ticks (fight-end fight))) (1 (incf losses)) (t (incf draws)))
             (incf left (mech-armor (aref (frame-mechs (frame-at fight (fight-end fight))) 1))))
    (values wins losses draws (round left (max 1 count)) (nreverse lost) short (round ticks (max 1 wins)))))
