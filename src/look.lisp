;;;; What a fight looks like. Every picture is a function of the replay and a
;;;; tick, so scrubbing backwards works and nothing here can change a fight.
(defpackage :defmech.look
  (:use :cl :defmech.raster)
  (:local-nicknames (:s :defmech.sim) (:l :defmech.lang) (:sp :defmech.space) (:p :defmech.parts))
  (:export :film :make-film* :film-fight :footfall-p :film-mood :draw :spot :portrait :portrait-film))
(in-package :defmech.look)

(defmacro f (x) `(coerce ,x 'single-float))
(defconstant +pi+ 3.1415927f0)
(defconstant +tau+ 6.2831855f0)
(defun radians (a) (* (f a) (/ +tau+ 4096f0)))
(defun hash (a &optional (b 0) (c 0))
  "A repeatable number from 0 to 255."
  (let ((h (logand #xffffffff (+ (* a 374761393) (* b 668265263) (* c 1274126177)))))
    (setf h (logand #xffffffff (* 1103515245 (logxor h (ash h -13)))))
    (logand 255 (ash h -16))))
(defun unit (a b &optional (c 0)) (/ (hash a b c) 255f0))

;;; Light. A mood is everything that changes with the hour and the weather.
(defun blend (a b k) (mapcar (lambda (x y) (+ x (* k (- y x)))) a b))
(defstruct mood
  fog (near 30000) (far 150000)
  sky                                   ; 256 colours from the horizon up
  sun-angle sun light                   ; where the sun is, and its colour with the sky's and the shade's
  disc (glow '(90 44)) (stars 1)        ; a banded sun, a pale moon or nothing
  city window (lit 22) earth ground lamp weather)
(defun make-light (shade sun sky)
  (make-array 9 :element-type 'single-float :initial-contents (mapcar (lambda (v) (f v)) (append shade sun sky))))
(defun sky-of (low middle high top)
  "Colours from the horizon to straight up."
  (coerce (loop for i below 256 for up = (/ i 255f0)
                collect (mapcar #'round (cond ((< up 0.08) (blend low middle (/ up 0.08))) ((< up 0.35) (blend middle high (/ (- up 0.08) 0.27)))
                                              (t (blend high top (min 1 (/ (- up 0.35) 0.65)))))))
          'simple-vector))
(defun mood-of (&key fog (near 30000) (far 150000) sky (angle 0.62f0) (height 0.39f0) light disc (glow '(90 44)) (stars 1) city window (lit 22) earth
                  (ground '(150 128 146)) (lamp '(150 120 80)) weather)
  (let ((flat (if (= height 0.39f0) 0.92f0 (sqrt (- 1f0 (* height height))))))
    (make-mood :fog fog :near near :far far :sky (apply #'sky-of sky) :sun-angle angle :sun (list (* flat (cos angle)) (* flat (sin angle)) height)
               :light (apply #'make-light light) :disc disc :glow glow :stars stars :city city :window window :lit lit :earth earth
               :ground (mapcar (lambda (v) (f v)) ground) :lamp (mapcar (lambda (v) (f v)) lamp) :weather weather)))
(defparameter *moods*
  (list
   (cons :dusk (mood-of :fog '(112 66 84) :sky '((206 108 74) (150 72 88) (62 40 84) (20 16 40)) :light '((0.29 0.26 0.36) (1.00 0.72 0.48) (0.24 0.24 0.38))
                        :disc :sun :city '(74 42 66) :window '(214 140 84) :earth '(104 62 80)))
   (cons :noon (mood-of :fog '(186 172 146) :sky '((222 204 166) (186 190 176) (118 152 176) (66 104 150)) :angle 2.3f0 :height 0.74f0
                        :light '((0.34 0.34 0.38) (0.86 0.80 0.66) (0.26 0.28 0.32)) :disc nil :stars 0 :city '(150 138 126) :window '(150 138 126) :lit 0
                        :earth '(172 156 130) :ground '(176 164 144) :lamp '(0 0 0)))
   (cons :dawn (mood-of :fog '(186 142 146) :sky '((255 196 150) (232 146 146) (120 122 172) (50 72 124)) :angle 4.1f0 :height 0.30f0
                        :light '((0.30 0.32 0.42) (1.04 0.76 0.62) (0.22 0.28 0.40)) :disc :sun :stars 1 :city '(128 90 120) :window '(255 206 150) :lit 8
                        :earth '(160 118 128) :ground '(158 140 150) :lamp '(90 70 60)))
   (cons :night (mood-of :fog '(26 34 62) :sky '((52 70 118) (32 42 84) (16 20 48) (6 8 22)) :angle 5.2f0 :height 0.50f0
                         :light '((0.20 0.23 0.36) (0.44 0.58 0.86) (0.12 0.16 0.28)) :disc :moon :glow '(20 34) :stars 3 :city '(16 20 40) :window '(255 214 130) :lit 60
                         :earth '(26 32 56) :ground '(118 128 160) :lamp '(210 180 120)))
   (cons :fog (mood-of :fog '(134 144 138) :near 9000 :far 74000 :sky '((134 144 138) (130 141 137) (112 126 126) (88 104 108)) :angle 0.62f0 :height 0.62f0
                       :light '((0.40 0.43 0.42) (0.42 0.44 0.40) (0.24 0.26 0.26)) :disc nil :stars 0 :city '(122 132 128) :window '(150 156 140) :lit 6
                       :earth '(130 140 134) :ground '(138 142 136) :lamp '(170 170 130)))
   (cons :ember (mood-of :fog '(92 34 26) :sky '((255 120 40) (176 50 28) (72 20 26) (22 8 14)) :angle 1.2f0 :height 0.26f0
                         :light '((0.32 0.20 0.22) (1.10 0.56 0.28) (0.26 0.12 0.12)) :disc :sun :glow '(120 40) :stars 0 :city '(40 14 18) :window '(255 130 40) :lit 34
                         :earth '(84 34 28) :ground '(140 108 104) :lamp '(180 90 40) :weather :embers))
   (cons :storm (mood-of :fog '(60 72 84) :near 20000 :far 120000 :sky '((104 120 128) (70 84 98) (42 52 68) (24 30 44)) :angle 3.4f0 :height 0.66f0
                         :light '((0.30 0.34 0.40) (0.46 0.52 0.58) (0.22 0.26 0.32)) :disc nil :stars 0 :city '(40 50 62) :window '(230 210 140) :lit 26
                         :earth '(58 70 82) :ground '(116 126 138) :lamp '(150 160 150) :weather :rain))
   (cons :void (mood-of :fog '(0 14 8) :near 16000 :far 100000 :sky '((0 70 40) (0 26 16) (0 10 8) (0 2 2)) :angle 0.62f0 :height 0.45f0
                        :light '((0.34 0.52 0.42) (0.70 1.10 0.84) (0.16 0.34 0.24)) :disc nil :stars 5 :city '(0 6 4) :window '(60 255 140) :lit 90
                        :earth '(0 16 9) :ground '(40 78 58) :lamp '(40 220 120) :weather :code)))
  "By name. Dusk is the first and the plain one.")
(defvar *mood* (cdr (first *moods*)))
(defparameter *sun-angle* 0.62f0 "Towards the sun.")
(defparameter *sun* (mood-sun *mood*))
(declaim (type (simple-array single-float (9)) *light*))
(defvar *light* (mood-light *mood*))
(defmacro with-mood ((mood) &body body)
  `(let* ((*mood* ,mood) (*sun-angle* (mood-sun-angle *mood*)) (*sun* (mood-sun *mood*)) (*light* (mood-light *mood*))) ,@body))
(defstruct side main trim dark eye flame back-knees halo)
(defparameter *sides*
  (vector (make-side :main '(176 142 240) :trim '(226 216 200) :dark '(82 78 100) :eye '(130 255 205) :flame '(150 170 255))
          (make-side :main '(232 92 54) :trim '(96 84 92) :dark '(66 58 66) :eye '(255 214 90) :flame '(255 150 70)
                     :back-knees t :halo t)))

;;; Textures are only brightness, so the palette stays in charge.
(defmacro texture-of ((x y) &body body) `(make-texture (lambda (,x ,y) (declare (ignorable ,x ,y)) ,@body)))
(defun rim (x y w) (or (< x w) (< y w) (>= x (- 64 w)) (>= y (- 64 w))))
(defparameter *plain* (texture-of (x y) 128))
(defparameter *plate*
  (texture-of (x y)
    (let ((grain (/ (- (hash x y 3) 128) 14f0)))
      (cond ((rim x y 2) 74)
            ((and (= y 40) (< 6 x 58)) 84) ((and (= x 22) (< y 40)) 88)
            ((or (< y 5) (< x 5)) (+ 160 grain))
            ((and (< 46 x 58) (< 8 y 14)) 70)
            ((and (member x '(8 54)) (member y '(46 56))) 178)
            (t (+ 126 grain (if (> y 40) -10 0) (if (< (hash (ash x -1) (ash y -2) 7) 9) -34 0)))))))
(defparameter *vents* (texture-of (x y) (cond ((rim x y 4) 128) ((< (mod y 10) 4) 44) (t 120))))
(defparameter *hazard* (texture-of (x y) (cond ((< y 6) 150) ((< (mod (+ x y) 32) 16) 150) (t 40))))
(defun concrete (kind)
  (texture-of (x y)
    (let* ((grain (- (/ (hash x y kind) 14f0) 9)) (blotch (- (/ (hash (ash x -3) (ash y -3) (+ 9 kind)) 20f0) 6))
           (base (+ 122 grain blotch)))
      (cond ((rim x y 1) 74) ((rim x y 2) 96)
            ((and (= kind 1) (< (abs (- x 32 (* 9 (sin (/ y 7.0))))) 1.1)) 78)
            ((and (= kind 2) (< 20 x 44) (< 20 y 44)) (if (< (mod x 6) 2) 70 (+ base 6)))
            ((and (= kind 3) (< (+ (expt (- x 30) 2) (expt (- y 36) 2)) (+ 150 (hash (ash x -2) (ash y -2) 5)))) (- base 30))
            (t base)))))
(defparameter *floors* (vector (concrete 0) (concrete 1) (concrete 2) (concrete 3)))
(defun disc (fn) (texture-of (x y) (let ((d (/ (sqrt (+ (expt (- x 31.5) 2) (expt (- y 31.5) 2))) 32))) (if (>= d 1) 0 (funcall fn d x y)))))
(defparameter *glow* (disc (lambda (d x y) (declare (ignore x y)) (* 250 (expt (- 1 d) 1.6)))))
(defparameter *smoke* (disc (lambda (d x y) (* (- 1 (* d d)) (+ 70 (/ (hash (ash x -3) (ash y -3) 1) 4))))))
(defparameter *shade* (disc (lambda (d x y) (declare (ignore x y)) (if (< d 0.8) 110 60))))
(defparameter *burst*
  (texture-of (x y)
    (let* ((dx (- x 31.5)) (dy (- y 31.5)) (d (/ (sqrt (+ (* dx dx) (* dy dy))) 32))
           (spike (+ 0.45 (* 0.5 (expt (abs (cos (* 3.5 (atan dy dx)))) 3)))))
      (if (< d spike) (* 255 (expt (- 1 (/ d spike)) 0.5)) 0))))
(defparameter *ribbon* (texture-of (x y) (* 255 (expt (max 0 (- 1 (/ (abs (- y 31.5)) 32))) 1.3))))
;; The mark on the shoulder.
(defparameter *lambda*
  (texture-of (x y)
    (if (and (< 8 y 56) (or (< (abs (- x (+ 14 (* 0.72 (- y 8))))) 5)
                            (and (> y 27) (< (abs (- x (- 47 (* 0.72 (- y 8)) -12 ))) 5) (< x 33))))
        140 0)))

;;; What cannot be read from one frame: strides, recoil and wreckage.
(defstruct film fight (mood :dusk) (sides *sides*) phase fired launched hurt burst)
;; A foot comes down twice in every turn of the phase.
(defun footfall-p (film tick who)
  (let ((lane (aref (film-phase film) who)))
    (and (< 0 tick (length lane)) (< (s:mech-z (aref (s:frame-mechs (s:frame-at (film-fight film) tick)) who)) 50)
         (/= (floor (aref lane tick) +pi+) (floor (aref lane (1- tick)) +pi+)))))
(defun make-film* (fight &key (mood :dusk) paint)
  (let* ((n (1+ (s:fight-end fight))) (film (make-film :fight fight :mood mood :sides (if paint (vector (aref *sides* 0) (apply #'make-side paint)) *sides*))))
    (flet ((lanes (type init) (vector (make-array n :element-type type :initial-element init) (make-array n :element-type type :initial-element init))))
      (setf (film-phase film) (lanes 'single-float 0f0) (film-fired film) (lanes 'fixnum 999) (film-launched film) (lanes 'fixnum 999)
            (film-hurt film) (lanes 'fixnum 999) (film-burst film) (lanes 'fixnum 999))
      (loop for i from 1 below n for frame = (s:frame-at fight i) for old = (s:frame-at fight (1- i)) do
        (dotimes (who 2)
          (let* ((a (aref (s:frame-mechs old) who)) (b (aref (s:frame-mechs frame) who))
                 (moved (sqrt (f (+ (expt (- (s:mech-x a) (s:mech-x b)) 2) (expt (- (s:mech-y a) (s:mech-y b)) 2))))))
            (setf (aref (aref (film-phase film) who) i)
                  (mod (+ (aref (aref (film-phase film) who) (1- i)) (* moved (/ +tau+ 5600f0))) +tau+))
            (dolist (lane (list (film-fired film) (film-launched film) (film-hurt film) (film-burst film)))
              (setf (aref (aref lane who) i) (min 999 (1+ (aref (aref lane who) (1- i))))))))
        (dolist (e (s:frame-events frame))
          (let ((lane (case (s:event-kind e) (:fire (film-fired film)) (:launch (film-launched film))
                        ((:hit :blast) (film-hurt film)) ((:jump :dodge) (film-burst film)))))
            (when lane (setf (aref (aref lane (s:event-who e)) i) 0))))))
    film))

;;; Solids. A frame is an origin with forward, right and up.
(deftype frame () '(simple-array single-float (12)))
(defun frame (x y z angle)
  (let ((c (cos angle)) (n (sin angle)))
    (make-array 12 :element-type 'single-float
                   :initial-contents (list (f x) (f y) (f z) c n 0f0 (- n) c 0f0 0f0 0f0 1f0))))
(declaim (inline at))
(defun at (fr x y z)
  (declare (type frame fr) (type single-float x y z))
  (values (+ (aref fr 0) (* x (aref fr 3)) (* y (aref fr 6)) (* z (aref fr 9)))
          (+ (aref fr 1) (* x (aref fr 4)) (* y (aref fr 7)) (* z (aref fr 10)))
          (+ (aref fr 2) (* x (aref fr 5)) (* y (aref fr 8)) (* z (aref fr 11)))))
(defun joint (fr x y z &key (yaw 0f0) (pitch 0f0) (roll 0f0))
  "A frame hanging from FR at X Y Z. Positive pitch looks up, positive yaw turns right."
  (let ((new (copy-seq fr)))
    (multiple-value-bind (a b c) (at fr (f x) (f y) (f z)) (setf (aref new 0) a (aref new 1) b (aref new 2) c))
    (flet ((spin (i j angle)            ; turn axis I towards axis J
             (let ((c (cos angle)) (n (sin angle)))
               (dotimes (k 3)
                 (let ((p (aref new (+ i k))) (q (aref new (+ j k))))
                   (setf (aref new (+ i k)) (+ (* c p) (* n q)) (aref new (+ j k)) (- (* c q) (* n p))))))))
      (unless (zerop yaw) (spin 3 6 yaw)) (unless (zerop pitch) (spin 3 9 pitch)) (unless (zerop roll) (spin 6 9 roll)))
    new))

(declaim (type (simple-array single-float (24)) *hull*))
(defvar *hull* (make-array 24 :element-type 'single-float :initial-element 0f0) "Four corners, then the four opposite them.")
(declaim (type (simple-array fixnum (24)) *faces*))
(defparameter *faces* (make-array 24 :element-type 'fixnum :initial-contents '(0 1 2 3 4 5 6 7 0 1 5 4 1 2 6 5 2 3 7 6 3 0 4 7)))
(defvar *flash* 0f0 "Extra light on the solids being drawn.")
(declaim (type single-float *flash*))

(defun hull (s texture colour &optional bright)
  "Draw *HULL* with flat faces, a low warm sun and a violet sky."
  (declare (type surface s) (optimize (speed 1)))
  (destructuring-bind (cr cg cb) colour
    (let ((h *hull*) (mx 0f0) (my 0f0) (mz 0f0) (low 1f9) (high -1f9) (sun *sun*) (light *light*))
      (declare (type single-float mx my mz low high))
      (dotimes (i 8)
        (let ((z (aref h (+ 2 (* 3 i)))))
          (incf mx (aref h (* 3 i))) (incf my (aref h (1+ (* 3 i)))) (incf mz z) (setf low (min low z) high (max high z))))
      (setf mx (/ mx 8f0) my (/ my 8f0) mz (/ mz 8f0))
      (dotimes (face 6)
        (macrolet ((c (corner k) `(aref h (+ ,k (* 3 (aref *faces* (+ ,corner (* 4 face))))))))
          (let* ((ax (- (c 2 0) (c 0 0))) (ay (- (c 2 1) (c 0 1))) (az (- (c 2 2) (c 0 2)))
                 (bx (- (c 3 0) (c 1 0))) (by (- (c 3 1) (c 1 1))) (bz (- (c 3 2) (c 1 2)))
                 (nx (- (* ay bz) (* az by))) (ny (- (* az bx) (* ax bz))) (nz (- (* ax by) (* ay bx)))
                 (len (max 1f0 (sqrt (+ (* nx nx) (* ny ny) (* nz nz)))))
                 (px (/ (+ (c 0 0) (c 1 0) (c 2 0) (c 3 0)) 4f0)) (py (/ (+ (c 0 1) (c 1 1) (c 2 1) (c 3 1)) 4f0))
                 (pz (/ (+ (c 0 2) (c 1 2) (c 2 2) (c 3 2)) 4f0))
                 (out (if (minusp (+ (* nx (- px mx)) (* ny (- py my)) (* nz (- pz mz)))) (- (/ 1f0 len)) (/ 1f0 len))))
            (declare (type single-float ax ay az bx by bz nx ny nz len px py pz out))
            (setf nx (* nx out) ny (* ny out) nz (* nz out))
            (when (plusp (+ (* nx (- (eye-x s) px)) (* ny (- (eye-y s) py)) (* nz (- (eye-z s) pz))))
              (let* ((key (max 0f0 (+ (* nx (f (first sun))) (* ny (f (second sun))) (* nz (f (third sun)))))) (sky (+ 0.5f0 (* 0.5f0 nz)))
                     (r (if bright 1f0 (+ (aref light 0) (* (aref light 3) key) (* (aref light 6) sky) *flash*)))
                     (g (if bright 1f0 (+ (aref light 1) (* (aref light 4) key) (* (aref light 7) sky) (* 0.8f0 *flash*))))
                     (b (if bright 1f0 (+ (aref light 2) (* (aref light 5) key) (* (aref light 8) sky) (* 0.5f0 *flash*)))))
                (with-corners (s)
                  (dotimes (k 4)
                    (let* ((z (c k 2)) (shade (if bright 1f0 (+ 0.74f0 (* 0.26f0 (/ (- z low) (max 1f0 (- high low))))))))
                      (corner s (c k 0) (c k 1) z (if (or (= k 1) (= k 2)) 63.9f0 0f0) (if (< k 2) 63.9f0 0f0)
                              (* cr r shade) (* cg g shade) (* cb b shade)))))
                (polygon s texture)))))))))

(defun box (s fr texture colour x0 x1 y0 y1 z0 z1 &key (in-x 0) (in-y 0) (shift 0) bright)
  "A box in frame FR. The top can be drawn in by IN-X and IN-Y, and moved forward by SHIFT."
  (flet ((put (i x y z) (multiple-value-bind (a b c) (at fr (f x) (f y) (f z))
                          (setf (aref *hull* (* 3 i)) a (aref *hull* (+ 1 (* 3 i))) b (aref *hull* (+ 2 (* 3 i))) c))))
    (put 0 x0 y0 z0) (put 1 x1 y0 z0) (put 2 x1 y1 z0) (put 3 x0 y1 z0)
    (let ((x0 (+ x0 in-x shift)) (x1 (+ (- x1 in-x) shift)) (y0 (+ y0 in-y)) (y1 (- y1 in-y)))
      (put 4 x0 y0 z1) (put 5 x1 y0 z1) (put 6 x1 y1 z1) (put 7 x0 y1 z1))
    (hull s texture colour bright)))
(defun limb (s fr texture colour ax ay az bx by bz wide deep &optional (wide-b wide) (deep-b deep))
  "A bar from A to B in world space, square to the frame FR."
  (let ((i 0))
    (flet ((put (x y z w d)
             (loop for (sx sy) in '((-1 -1) (1 -1) (1 1) (-1 1)) do
               (loop for k below 3 for p in (list x y z)
                     do (setf (aref *hull* (+ i k)) (f (+ p (* sx d 1/2 (aref fr (+ 3 k))) (* sy w 1/2 (aref fr (+ 6 k)))))))
               (incf i 3))))
      (put ax ay az wide deep) (put bx by bz wide-b deep-b))
    (hull s texture colour)))

;;; Mechs
(defun part-of (mech slot plain)
  "The id of MECH's part in SLOT, or PLAIN for a mech that was never built from parts."
  (let ((build (p:spec-build (s:mech-spec mech)))) (if build (p:part-id (p:build-part build slot)) plain)))
(defun draw-leg (s fr side sign phase amount dx dy ground crouch kind)
  "SIGN is -1 for the left leg. DX and DY point where the mech is going."
  (multiple-value-bind (hx hy hz) (at fr 0f0 (* sign 620f0) (- 1500f0 crouch))
    (let* ((skater (equal kind "skater")) (back (or (equal kind "springer") (and (null kind) (side-back-knees side)))) (thin (if (or skater (equal kind "springer")) 0.72f0 1f0))
           (air (> (aref fr 2) (+ ground 60f0))) (swing (+ phase (if (plusp sign) +pi+ 0f0)))
           ;; Skates glide: a long stride and feet that stay down.
           (along (if air -350f0 (* (if skater -900f0 -1150f0) amount (cos swing)))) (lift (cond (air 520f0) (skater (* 60f0 amount (max 0f0 (sin swing)))) (t (* 480f0 amount (max 0f0 (sin swing))))))
           (wide (if skater 330f0 130f0))
           (fx (+ hx (* dx along) (* sign wide (aref fr 6)))) (fy (+ hy (* dy along) (* sign wide (aref fr 7))))
           (fz (+ (aref fr 2) 260f0 lift))
           (vx (- fx hx)) (vy (- fy hy)) (vz (- fz hz)) (d (sqrt (+ (* vx vx) (* vy vy) (* vz vz))))
           (bend (* (if back -1f0 1f0) (sqrt (max 40000f0 (- (* 930f0 930f0) (* 0.25f0 d d))))))
           (kx (+ (/ (+ hx fx) 2) (* bend (aref fr 3)))) (ky (+ (/ (+ hy fy) 2) (* bend (aref fr 4)))) (kz (+ (/ (+ hz fz) 2) 60f0)))
      (limb s fr *plate* (side-main side) hx hy (+ hz 120) kx ky kz (* thin 520) (* thin 620) (* thin 400) (* thin 460))
      (limb s fr *vents* (side-dark side) kx ky kz fx fy fz (* thin 300) (* thin 380) (* thin 260) (* thin 300))
      ;; Shin guard and knee
      (unless (equal kind "springer")
        (limb s fr *plate* (side-main side) (+ kx (* 130 (aref fr 3))) (+ ky (* 130 (aref fr 4))) (+ kz 190)
              (+ fx (* 60 (aref fr 3))) (+ fy (* 60 (aref fr 4))) (+ fz 130) (* thin 440) (* thin 330) (* thin 520) (* thin 430)))
      ;; The spring behind the knee
      (when (equal kind "springer")
        (limb s fr *hazard* (side-trim side) (- hx (* 260 (aref fr 3))) (- hy (* 260 (aref fr 4))) (- hz 60) (- fx (* 200 (aref fr 3))) (- fy (* 200 (aref fr 4))) (+ fz 160) 130 130))
      (let ((foot (joint fr 0 0 0 :pitch (if air -0.35f0 (* (if skater 0f0 -0.4f0) amount (max 0f0 (sin swing)))))))
        (setf (aref foot 0) fx (aref foot 1) fy (aref foot 2) fz)
        (cond (skater (box s foot *plate* (side-dark side) -640 900 -170 170 -160 40 :in-x 200 :in-y 40)
                      (box s foot *plain* (side-flame side) -600 860 -60 60 -260 -170 :bright t))
              (t (box s foot *plate* (side-dark side) -420 760 -330 330 -260 60 :in-x 240 :in-y 110 :shift -90)))))))
(defun draw-treads (s fr side phase crouch)
  "Two tracks and a deck. The plates move with PHASE."
  (dolist (sign '(-1 1))
    (let* ((y0 (if (minusp sign) -1250 560)) (y1 (+ y0 690)))
      (box s fr *vents* (side-dark side) -1500 1500 y0 y1 40 (- 900 (* 0.2 crouch)) :in-x 260)
      (dotimes (i 5)
        (let ((x (- (mod (+ (* i 580f0) (* phase 461f0)) 2900f0) 1450f0)))
          (box s fr *plain* (side-trim side) (- x 90) (+ x 90) (- y0 30) (+ y1 30) 20 110)))
      (box s fr *plate* (side-main side) -1250 1250 (+ y0 60) (- y1 60) 860 1040 :in-x 160 :in-y 60)))
  (box s fr *plate* (side-main side) -760 760 -640 640 620 1240 :in-x 160 :in-y 120))

;; The gun follows its rival, except just after firing at something else.
(defun aim-of (fight tick who)
  "Where WHO's gun points, as x, y and height above the ground."
  (loop for past from tick downto (max 0 (- tick 8)) do
    (dolist (e (s:frame-events (s:frame-at fight past)))
      (when (and (eq :fire (s:event-kind e)) (eql who (s:event-who e)))
        (let ((at (l:order-toward (s:event-cause e))))
          (when (and (sp:thing-p at) (not (eq :rival (sp:thing-name at))))
            (return-from aim-of (values (sp:thing-x at) (sp:thing-y at) (+ (sp:thing-z at) (sp:thing-middle at) -1800))))))))
  (let ((foe (aref (s:frame-mechs (s:frame-at fight tick)) (- 1 who)))) (values (s:mech-x foe) (s:mech-y foe) (s:mech-z foe))))
(defun draw-mech (s film tick who)
  (let* ((fight (film-fight film)) (frame (s:frame-at fight tick)) (m (aref (s:frame-mechs frame) who))
         (aim (multiple-value-list (aim-of fight tick who))) (aim-x (- (first aim) (s:mech-x m))) (aim-y (- (second aim) (s:mech-y m))) (side (aref (film-sides film) who))
         (main (side-main side)) (trim (side-trim side)) (dark (side-dark side))
         (dead (zerop (s:mech-armor m))) (down (plusp (s:mech-down m))) (limp (or dead down))
         (fired (aref (aref (film-fired film) who) tick)) (launched (aref (aref (film-launched film) who) tick))
         (hurt (aref (aref (film-hurt film) who) tick)) (burst (aref (aref (film-burst film) who) tick))
         (phase (aref (aref (film-phase film) who) tick))
         (built (p:spec-build (s:mech-spec m))) (legs (part-of m :legs nil)) (plate (part-of m :plate "steel")) (gun (part-of m :cannon "auto")) (load (part-of m :rack "missile"))
         (boosters (part-of m :boosters "burst")) (radar (part-of m :radar (if (side-halo side) "oracle" "eye"))) (cooler (part-of m :cooler "fan"))
         (vx (f (s:mech-vx m))) (vy (f (s:mech-vy m))) (speed (sqrt (+ (* vx vx) (* vy vy))))
         (dx (if (> speed 1) (/ vx speed) 1f0)) (dy (if (> speed 1) (/ vy speed) 0f0))
         (dash (plusp (s:mech-dash m))) (amount (if dash 0.25f0 (min 1f0 (/ speed 330f0))))
         (z (f (s:mech-z m))) (heading (radians (s:mech-heading m)))
         (crouch (cond (dead 620f0) (down 330f0) (dash 240f0) ((and (zerop z) (< burst 3)) 260f0) (t 0f0)))
         (base (frame (s:mech-x m) (s:mech-y m) z heading))
         (ahead (+ (* dx (aref base 3)) (* dy (aref base 4)))) (across (+ (* dx (aref base 6)) (* dy (aref base 7))))
         (lean (* (min 1f0 (/ speed 420f0)) (if dash 0.34f0 0.13f0)))
         (off (radians (s:turn-between (s:mech-heading m) (s:angle-to aim-x aim-y))))
         (twist (if limp 0f0 (max -0.52f0 (min 0.52f0 off))))
         (rise (if limp -0.5f0 (atan (f (- (third aim) (s:mech-z m)))
                                     (max 1f0 (sqrt (f (+ (expt aim-x 2) (expt aim-y 2))))))))
         (kick (if (< fired 5) (* 60f0 (- 5 fired)) 0f0))
         (*flash* (cond ((< hurt 2) 0.45f0) ((< fired 2) 0.35f0) (t 0f0))))
    (cond ((equal legs "treads") (draw-treads s base side phase crouch))
          (t (draw-leg s base side -1 phase amount dx dy 0f0 crouch legs) (draw-leg s base side 1 phase amount dx dy 0f0 crouch legs)))
    (let* ((bob (* 70f0 amount (abs (sin phase))))
           (hips (joint base 0 0 (- (+ 1500 bob) crouch) :pitch (- (* -1 lean ahead) (cond (dead 0.55f0) (down 0.3f0) (t 0f0)))
                             :roll (* -1 lean across)))
           (torso (joint hips 0 0 240 :yaw twist)) (gun-arm (joint torso (- kick) 1130 560 :pitch rise)) (rack (joint torso 0 -1130 560)))
      (box s hips *vents* dark -430 430 -560 560 -260 260 :in-x 60 :in-y 120)
      ;; Chest, wide at the shoulders, with a cockpit block pushed forward.
      (cond ((equal plate "foil")       ; ribs, and little on them
             (box s torso *vents* dark -540 480 -480 480 20 820 :in-x 120 :in-y -60 :shift 40)
             (box s torso *plate* main -300 660 -560 560 480 860 :in-x 120 :in-y -40 :shift 20))
            (t (box s torso *plate* main -620 640 -640 640 20 860 :in-x 130 :in-y -90 :shift 40)))
      (box s torso *plate* trim 420 960 -340 340 180 640 :in-x 90 :in-y 90 :shift -60)
      (when (equal plate "slab")        ; a second skin, front and sides
        (box s torso *plate* main 700 1120 -800 800 -120 900 :in-x 60 :in-y 160 :shift -160)
        (box s hips *plate* main 420 640 -620 -120 -760 120 :in-y 40) (box s hips *plate* main 420 640 120 620 -760 120 :in-y 40))
      (box s torso *vents* dark -960 -560 -520 520 120 820 :in-x 70 :in-y 60)
      (if (equal plate "turtle")
          (progn (box s torso *plate* main -1420 -760 -820 820 -80 1000 :in-x 240 :in-y 260 :shift 160)
                 (box s torso *plate* trim -1500 -1380 -420 420 180 700 :in-y 120))
          ;; The thin plate that makes a hit from behind count double.
          (box s torso *hazard* '(214 70 60) -1030 -950 -330 330 260 640))
      (cond ((equal boosters "comet") (box s torso *vents* dark -1560 -900 -320 320 -140 420 :in-x -40 :in-y -60))
            ((equal boosters "flicker") (dolist (y '(-430 -150 150 430)) (box s torso *vents* dark -1180 -900 (- y 90) (+ y 90) -60 140 :in-x 20 :in-y 20)))
            (t (dolist (y '(-330 330)) (box s torso *vents* dark -1240 -900 (- y 150) (+ y 150) -40 220 :in-x 30 :in-y 30))))
      (cond ((equal cooler "fins") (dolist (y '(-420 -140 140 420)) (box s torso *vents* trim -1240 -560 (- y 35) (+ y 35) 760 1480 :in-x 160)))
            ((equal cooler "flush") (dolist (y '(-600 600)) (box s torso *plate* trim -940 -560 (- y 150) (+ y 150) 520 1260 :in-x 60 :in-y 50))))
      ;; One small light on the chest for each chip
      (loop for nil in (and built (p:build-chips built)) for i from 0
            do (box s torso *plain* (if limp '(40 36 44) (side-eye side)) 940 965 (- (* i 120) 260) (- (* i 120) 200) 220 280 :bright (not limp)))
      ;; Head
      (let ((head (joint torso 160 0 880 :pitch (* 0.6f0 rise))))
        (box s head *plate* trim -300 330 -240 240 0 330 :in-x 90 :in-y 60)
        (box s head *plain* (if limp '(40 36 44) (side-eye side)) 300 350 -190 190 110 200 :bright (not limp))
        (cond ((equal radar "oracle")
               (dotimes (i 8)
                 (flet ((ring (k) (let ((a (* k (/ +tau+ 8f0)))) (multiple-value-list (at head (- (* 620f0 (cos a)) 60f0) (* 620f0 (sin a)) (+ 430f0 (* -120f0 (cos a))))))))
                   (destructuring-bind (ax ay az) (ring i) (destructuring-bind (bx by bz) (ring (1+ i))
                     (limb s head *plain* (side-main side) ax ay az bx by bz 150 150))))))
              ((equal radar "hound") (dolist (y '(-250 250)) (box s head *plate* main -240 60 (- y 60) (+ y 60) 220 820 :in-x 110 :in-y 30 :shift -60)))
              ((equal radar "bat") (dolist (y '(-1 1)) (box s head *vents* main -60 60 (if (plusp y) 200 -860) (if (plusp y) 860 -200) 180 700 :in-y 160)))
              (t (box s head *plain* dark -260 -200 190 230 200 900) (box s head *plain* dark -260 -200 -230 -190 200 640))))
      ;; Shoulders
      (let ((big (cond ((equal plate "slab") 130) ((equal plate "foil") -130) (t 0))))
        (box s gun-arm *plate* main (- -440 big) (+ 440 big) -260 (+ 420 big) -180 (+ 380 big) :in-x 130 :in-y 60)
        (box s rack *plate* main (- -440 big) (+ 440 big) (- -420 big) 260 -180 (+ 380 big) :in-x 130 :in-y 60)
        (multiple-value-bind (ax ay az) (at rack -300f0 (- -424f0 big) 330f0)
          (multiple-value-bind (bx by bz) (at rack 300f0 (- -424f0 big) 330f0)
            (multiple-value-bind (cx cy cz) (at rack 300f0 (- -432f0 big) -130f0)
              (multiple-value-bind (ex ey ez) (at rack -300f0 (- -432f0 big) -130f0)
                (with-corners (s)
                  (corner s ax ay az 0f0 0f0 235f0 228f0 214f0) (corner s bx by bz 63.9f0 0f0 235f0 228f0 214f0)
                  (corner s cx cy cz 63.9f0 63.9f0 200f0 190f0 190f0) (corner s ex ey ez 0f0 63.9f0 200f0 190f0 190f0))
                (when (zerop who) (polygon s *lambda* :bias 60000)))))))
      ;; Cannon
      (box s gun-arm *vents* dark -260 520 -110 330 -560 -120 :in-x 60 :in-y 60)
      (cond ((equal gun "scatter")      ; short, wide, three mouths
             (box s gun-arm *plate* trim 420 1500 -140 360 -620 -130 :in-y 40)
             (dolist (y '(-60 110 280)) (box s gun-arm *plain* dark 1500 1820 (- y 65) (+ y 65) -460 -290)))
            ((equal gun "rail")         ; two long rails with a glow between them
             (box s gun-arm *plate* trim 420 1100 -60 280 -540 -140 :in-y 40)
             (box s gun-arm *plain* dark 1100 3300 20 200 -300 -210) (box s gun-arm *plain* dark 1100 3300 20 200 -500 -410)
             (box s gun-arm *plain* (if limp '(40 36 44) (side-flame side)) 1100 (if (< fired 12) 3200 2300) 80 140 -400 -310 :bright (not limp)))
            (t (box s gun-arm *plate* trim 420 1250 -60 280 -500 -170 :in-x 0 :in-y 40)
               (box s gun-arm *plain* dark 1250 2350 40 180 -410 -270)
               (box s gun-arm *vents* trim 2200 2480 0 220 -450 -230)))
      ;; Missile rack and left arm
      (box s rack *vents* dark -240 300 -280 60 -780 -150 :in-x 40 :in-y 40)
      (let ((ready (>= launched (let ((w (p:spec-rack (s:mech-spec m)))) (if w (max 10 (- (p:weapon-rest w) 20)) 999)))))
        (cond ((equal load "none"))
              ((equal load "swarm")
               (box s rack *plate* trim -480 560 -420 300 380 1120 :in-x 40 :in-y 30)
               (dolist (y '(-240 120)) (dolist (z '(570 900)) (box s rack *plain* (if ready (side-eye side) '(70 60 70)) 540 580 (- y 110) (+ y 110) (- z 110) (+ z 110) :bright ready))))
              ((equal load "mines")     ; a drum, hanging out behind
               (dotimes (i 3) (box s rack *hazard* '(222 170 84) (- -900 (* i 10)) -200 -320 180 (+ 380 (* i 210)) (+ 540 (* i 210)) :in-x 60 :in-y 60)))
              (t (box s rack *plate* trim -420 640 -330 210 380 880 :in-x 40 :in-y 30)
                 (box s rack *hazard* (if ready (side-eye side) '(70 60 70)) 640 670 -270 150 450 820 :bright ready))))
      (list :muzzle (multiple-value-list (at gun-arm (cond ((equal gun "rail") 3380f0) ((equal gun "scatter") 1900f0) (t 2560f0)) 110f0 -340f0))
            :left (multiple-value-list (at torso -1240f0 -330f0 60f0)) :right (multiple-value-list (at torso -1240f0 330f0 60f0))
            :back (list (- (aref torso 3)) (- (aref torso 4))) :chest (multiple-value-list (at torso 0f0 0f0 500f0))
            :fired fired :dash dash :rising (and (plusp z) (plusp (s:mech-vz m))) :limp limp :dead dead :side side
            :armor (s:mech-armor m)))))

;;; The place
(defparameter *skyline*
  (let ((v (make-array 1024 :element-type 'fixnum)))
    (dotimes (i 1024 v)
      (let ((block (floor i 12)))
        (setf (aref v i) (+ 5 (floor (hash block 1) 22)
                            (if (< (hash block 2) 46) (+ 14 (floor (hash block 3) 12)) 0) ; towers
                            (if (and (< (hash block 2) 20) (< 4 (mod i 12) 7)) 9 0)))))))
(defun draw-sky (s)
  (declare (type surface s) (optimize speed (safety 1)))
  (let* ((w (surface-w s)) (h (surface-h s)) (line (the fixnum (round (the (single-float -1f5 1f5) (f (horizon s))))))
         (focal (the single-float (surface-focal s))) (bottom (min h (+ line 6)))
         (mood *mood*) (sky (mood-sky mood)) (disc (mood-disc mood)) (stars (mood-stars mood)) (lit (mood-lit mood)))
    (declare (type (integer 0 4096) w h) (type fixnum bottom stars lit) (type simple-vector sky))
    (destructuring-bind ((cr cg cb) (wr wg wb) (er eg eb) (gr gg)) (list (mood-city mood) (mood-window mood) (mood-earth mood) (mood-glow mood))
     (declare (type (integer 0 255) cr cg cb wr wg wb er eg eb gr gg))
    (dotimes (x w)
      (let* ((angle (the (single-float -100f0 100f0) (column-angle s x))) (compass (logand 1023 (the fixnum (floor (* angle (/ 1024f0 +tau+))))))
             (tall (the fixnum (round (* (aref (the (simple-array fixnum (1024)) *skyline*) compass) (/ focal 260f0)))))
             (away (- angle *sun-angle*)) (sun-x (* focal (- (the single-float away) (* +tau+ (the fixnum (round (the (single-float -100f0 100f0) (/ (the single-float away) +tau+)))))))))
        (declare (type fixnum tall) (type single-float sun-x))
        (loop for y of-type fixnum from 0 below bottom do
          (let* ((above (- line y)) (up (max 0 (min 255 (the fixnum (floor (* 255 above) (max 1 (the fixnum (round focal)))))))))
            (declare (type fixnum above up))
            (destructuring-bind (r g b) (svref sky up)
              (declare (type (integer 0 255) r g b))
              (let* ((sy (- (f above) (* focal 0.13f0))) (d2 (+ (* sun-x sun-x) (* sy sy))) (size (* focal 0.115f0)))
                (cond ((< above tall)   ; a city with a few lit windows
                       (if (and (> above 2) (zerop (mod compass 3)) (< (the fixnum (hash compass (floor above 3))) lit))
                           (setf r wr g wg b wb)
                           (setf r cr g cg b cb)))
                      ((and (eq disc :moon) (< d2 (* 0.3f0 size size))) (setf r 226 g 232 b 240))
                      ((and (eq disc :sun) (< d2 (* size size))) ; a sun cut by bands
                       (unless (and (< sy (* 0.2f0 size)) (< (mod (+ above 400) 6) (- 2 (floor sy size))))
                         (setf r 255 g (max 96 (min 214 (+ 150 (the fixnum (round (* 60 (/ sy size))))))) b 92)))
                      ((and disc (< d2 (* 9 size size))) ; and its glow
                       (let ((k (- 1f0 (/ (sqrt (the (single-float 0f0 1f12) d2)) (* 3 size)))))
                         (setf r (min 255 (+ r (the fixnum (round (* gr k k))))) g (min 255 (+ g (the fixnum (round (* gg k k))))))))
                      ((and (> up 60) (< (the fixnum (hash compass (floor y 2) 77)) stars) (evenp y)) (setf r 210 g 200 b 230))))
              (put-pixel s x y r g b))))
        ;; Far ground. Nearer ground is drawn over it.
        (loop for y of-type fixnum from (max 0 bottom) below h do (put-pixel s x y er eg eb)))))))

(defun ground-light (x y)
  "Floodlit in the middle, darker at the wall."
  (let ((d (/ (sqrt (+ (* x x) (* y y))) 62000f0))) (max 0.55f0 (- 1.08f0 (* 0.4f0 d d)))))
(defun ground-quad (s texture x0 y0 x1 y1 r g b)
  (declare (type single-float x0 y0 x1 y1 r g b))
  (with-corners (s)
    (flet ((put (x y u v) (let ((k (ground-light x y))) (corner s x y 0f0 u v (* k r) (* k g) (* k b)))))
      (put x0 y0 0f0 0f0) (put x1 y0 63.9f0 0f0) (put x1 y1 63.9f0 63.9f0) (put x0 y1 0f0 63.9f0)))
  (polygon s texture))
(defun draw-ground (s)
 (destructuring-bind (gr gg gb) (mood-ground *mood*)
  (declare (type single-float gr gg gb))
  (loop for i from -16 below 16 do
    (loop for j from -16 below 16
          for x = (* 10000f0 i) for y = (* 10000f0 j) for mx = (+ x 5000f0) for my = (+ y 5000f0)
          for r = (sqrt (+ (* mx mx) (* my my))) for d = (depth-of s mx my 0f0)
          when (and (< r 160000) (> d -8000)) do
            (let ((kind (let ((h (hash i j 11))) (cond ((< h 150) 0) ((< h 190) 1) ((< h 215) 2) (t 3)))) (k (+ 0.92f0 (* 0.16f0 (unit i j 4)))))
              (if (> r 67000)
                  (ground-quad s *plain* x y (+ x 10000f0) (+ y 10000f0) (* 0.8f0 gr) (* 0.75f0 gg) (* 0.794521f0 gb))
                  ;; Smaller pieces near the camera keep the warping in hand.
                  (let* ((n (if (< d 26000) 2 1)) (step (/ 10000f0 n)))
                    (dotimes (a n) (dotimes (b n)
                      (ground-quad s (aref *floors* (if (= n 2) (logand 3 (if (< (hash (+ a (* 2 i)) (+ b (* 2 j)) 5) 190) 0 kind)) kind))
                                   (+ x (* a step)) (+ y (* b step)) (+ x (* (1+ a) step)) (+ y (* (1+ b) step))
                                   (* k gr) (* k gg) (* k gb)))))))))
  ;; Two great parentheses hold the middle of the arena.
  (dolist (half '(0f0 1f0))
    (dotimes (i 12)
      (flet ((put (k r u v) (let ((a (+ (* half +pi+) (* (- k 6) 0.17f0))))
                              (corner s (* r (cos a)) (* r (sin a)) 12f0 u v 226f0 206f0 190f0))))
        (let* ((mid (abs (- i 5.5f0))) (w (- 1500f0 (* 210f0 mid))) (r0 (- 15000f0 (/ w 2))) (r1 (+ 15000f0 (/ w 2))))
          (with-corners (s) (put i r0 0f0 0f0) (put i r1 63.9f0 0f0) (put (1+ i) r1 63.9f0 63.9f0) (put (1+ i) r0 0f0 63.9f0))
          (polygon s (aref *floors* 0) :mode :mix :alpha 150 :bias 30000)))))))
(defun draw-wall (s)
 (let* ((ground (mood-ground *mood*)) (tr (/ (first ground) 150f0)) (tg (/ (second ground) 128f0)) (tb (/ (third ground) 146f0)))
  (dotimes (i 40)
    (let* ((a (* i (/ +tau+ 40f0))) (b (* (1+ i) (/ +tau+ 40f0))) (r 64500f0)
           (ax (* r (cos a))) (ay (* r (sin a))) (bx (* r (cos b))) (by (* r (sin b))))
      (when (or (plusp (depth-of s ax ay 0f0)) (plusp (depth-of s bx by 0f0)))
        (loop for (z0 z1 texture c) in `((0f0 1900f0 ,(aref *floors* 0) (118f0 96f0 116f0)) (1900f0 2700f0 ,*hazard* (222f0 160f0 84f0)))
              for (cr cg cb) = (list (* tr (first c)) (* tg (second c)) (* tb (third c)))
              do (with-corners (s)
                   (corner s ax ay z1 0f0 0f0 cr cg cb) (corner s bx by z1 127.9f0 0f0 cr cg cb)
                   (corner s bx by z0 127.9f0 63.9f0 (* cr 0.7f0) (* cg 0.7f0) (* cb 0.7f0))
                   (corner s ax ay z0 0f0 63.9f0 (* cr 0.7f0) (* cg 0.7f0) (* cb 0.7f0)))
                 (polygon s texture))
        (when (and (zerop (mod i 5)) (> (+ (expt (- ax (eye-x s)) 2) (expt (- ay (eye-y s)) 2)) 4f8)) ; not in the camera's face
          (let ((fr (frame ax ay 0 (+ a +pi+))))
            (box s fr *vents* '(96 84 104) -500 500 -500 500 0 12000 :in-x 260 :in-y 260)
            (box s fr *vents* '(120 106 124) -300 900 -1500 1500 12000 13400)
            (box s fr *plain* '(255 226 178) 900 940 -1300 1300 12200 13200 :bright t))))))))
(defun hidden-by-p (p ex ey mech)
  "True if the pillar P stands between the camera and MECH, or right in front of the camera."
  (let* ((dx (- (f (s:mech-x mech)) ex)) (dy (- (f (s:mech-y mech)) ey)) (px (- (f (sp:thing-x p)) ex)) (py (- (f (sp:thing-y p)) ey))
         (at (max 0f0 (min 1f0 (/ (+ (* px dx) (* py dy)) (max 1f0 (+ (* dx dx) (* dy dy))))))))
    (< (sqrt (+ (expt (- px (* at dx)) 2) (expt (- py (* at dy)) 2))) 3400f0)))
(defun draw-pillars (s mechs pillars)
  "Cover. One that would hide a mech is cut down to a stump."
  (loop for p in pillars for i from 0 for x = (sp:thing-x p) for y = (sp:thing-y p) do
    (let* ((fr (frame x y 0 (* 0.7f0 i))) (stump (some (lambda (m) (hidden-by-p p (eye-x s) (eye-y s) m)) mechs)))
      (with-corners (s)
        (loop with c = (cos *sun-angle*) with n = (sin *sun-angle*)
              for (a b u v) in '((-11000f0 -2300f0 0f0 0f0) (2600f0 -2300f0 63.9f0 0f0) (2600f0 2300f0 63.9f0 63.9f0) (-11000f0 2300f0 0f0 63.9f0))
              do (corner s (+ x (- (* a c) (* b n))) (+ y (* a n) (* b c)) 14f0 u v 16f0 10f0 24f0)))
      (polygon s *shade* :mode :mix :alpha 190 :bias 35000)
      (box s fr (aref *floors* 0) '(126 108 126) -1900 1900 -1900 1900 0 700 :in-x 260 :in-y 260)
      (cond (stump (box s fr *hazard* '(214 150 84) -1400 1400 -1400 1400 700 1100))
            (t (box s fr *hazard* '(222 160 84) -1420 1420 -1420 1420 700 1500)
               (box s fr (aref *floors* 1) '(158 134 150) -1300 1300 -1300 1300 1500 4600)
               (box s fr (aref *floors* 3) '(150 126 144) -1300 1300 -1300 1300 4600 7700)
               (box s fr *vents* '(116 98 118) -1600 1600 -1600 1600 7700 9000 :in-x 240 :in-y 240)
               (box s fr *plain* (if (evenp i) '(150 255 214) '(255 176 96)) 1310 1340 -180 180 2300 6900 :bright t)
               (box s fr *plain* (if (evenp i) '(150 255 214) '(255 176 96)) -1340 -1310 -180 180 2300 6900 :bright t))))))
(defun draw-lamps (s)
  (dotimes (i 8)
    (let ((a (* i (/ +tau+ 8f0))) (lamp (mood-lamp *mood*)))
      (sprite s *glow* (* 63000f0 (cos a)) (* 63000f0 (sin a)) 12700f0 9000f0 (first lamp) (second lamp) (third lamp)))))

(defun draw-shadow (s m)
  (let* ((z (f (s:mech-z m))) (slide (* 2.0f0 (+ z 900f0))) (x (- (f (s:mech-x m)) (* slide 0.75f0 (first *sun*)))) (y (- (f (s:mech-y m)) (* slide 0.75f0 (second *sun*))))
         (c (cos *sun-angle*)) (n (sin *sun-angle*)))
    (with-corners (s)
      (loop for (a b u v) in '((-3300f0 -1700f0 0f0 0f0) (2300f0 -1700f0 63.9f0 0f0) (2300f0 1700f0 63.9f0 63.9f0) (-3300f0 1700f0 0f0 63.9f0))
            do (corner s (+ x (- (* a c) (* b n))) (+ y (* a n) (* b c)) 16f0 u v 16f0 10f0 24f0)))
    (polygon s *shade* :mode :mix :alpha 210 :bias 40000)))

;;; Fire and smoke
(defun puff (s x y z size age life seed tint)
  "Smoke that swells, drifts and thins out."
  (let ((k (/ age (f life))))
    (sprite s *smoke* (+ x (* 700f0 k (- (unit seed 1) 0.5f0))) (+ y (* 700f0 k (- (unit seed 2) 0.5f0))) (+ z (* 1500f0 k)) (* size (+ 0.5f0 (* 1.3f0 k)))
            (f (first tint)) (f (second tint)) (f (third tint)) :mode :mix :alpha (round (* 230 (- 1 k))))))
(defun draw-effects (s film tick parts)
  (let* ((fight (film-fight film)) (frame (s:frame-at fight tick)))
    ;; Dust from bursts and hard running, where the mech was.
    (dotimes (who 2)
      (loop for age from 2 to 16 by 2 for past = (- tick age) while (plusp past)
            for m = (aref (s:frame-mechs (s:frame-at fight past)) who)
            do (when (and (< (s:mech-z m) 300) (evenp past)
                          (or (plusp (s:mech-dash m)) (< (aref (aref (film-burst film) who) past) 3)
                              (and (zerop (mod past 6)) (> (+ (abs (s:mech-vx m)) (abs (s:mech-vy m))) 330))))
                 (puff s (f (s:mech-x m)) (f (s:mech-y m)) 300f0 (if (plusp (s:mech-dash m)) 2600f0 1500f0) age 17 (+ past who) '(150 116 120)))))
    (loop for p in parts for who from 0 do
      (destructuring-bind (x y z) (getf p :chest)
        (when (or (getf p :limp) (< (getf p :armor) 35))
          (let ((steam (and (getf p :limp) (not (getf p :dead)))))
            (loop for age from 0 to 24 by 3
                  do (puff s x y (+ z 200f0) (if (getf p :dead) 1900f0 1100f0) (+ age (mod tick 3)) 28 (+ (* 3 (- (floor tick 3) (floor age 3))) who)
                           (if steam '(216 206 214) '(58 46 56))))))))
    ;; Shots
    (dolist (shot (s:frame-shots frame))
      (let ((x (f (s:shot-x shot))) (y (f (s:shot-y shot))) (z (f (s:shot-z shot)))
            (dx (f (s:shot-dx shot))) (dy (f (s:shot-dy shot))) (dz (f (s:shot-dz shot))))
        (destructuring-bind (r g b) (side-flame (aref (film-sides film) (s:shot-owner shot)))
          (when (eq (s:shot-kind shot) :mine)
            (let ((fr (frame x y 0 0.6f0)) (blink (zerop (logand 8 (+ tick (floor (s:shot-x shot) 1000))))))
              (box s fr *hazard* '(222 170 84) -520 520 -520 520 0 190 :in-x 160 :in-y 160)
              (box s fr *plain* (if blink (list r g b) '(60 50 56)) -130 130 -130 130 190 330 :in-x 40 :in-y 40 :bright blink)
              (when blink (sprite s *glow* x y 420f0 1300f0 (f r) (f g) (f b)))))
          (case (s:shot-kind shot)
              (:mine)
              (:missile
              (let ((px (s:shot-x shot)) (py (s:shot-y shot)) (pz (s:shot-z shot)) (cx (s:shot-dx shot)) (cy (s:shot-dy shot)) (cz (s:shot-dz shot)))
                ;; Follow the missile backwards. Each step undoes one move.
                (loop for age from 1 to 22
                      do (decf px cx) (decf py cy) (decf pz cz)
                         (let ((old (find-if (lambda (o) (and (= (s:shot-x o) px) (= (s:shot-y o) py) (= (s:shot-z o) pz)))
                                             (s:frame-shots (s:frame-at fight (max 0 (- tick age)))))))
                           (unless old (return))
                           (puff s (f px) (f py) (f pz) 900f0 age 23 (- tick age) '(190 176 190))
                           (setf cx (s:shot-dx old) cy (s:shot-dy old) cz (s:shot-dz old))))
                (let ((fr (joint (frame x y z (atan dy dx)) 0 0 0 :pitch (atan dz 1050f0))))
                  (box s fr *plain* '(226 216 210) -500 420 -110 110 -110 110)
                  (box s fr *plain* '(214 70 60) 420 700 -110 110 -110 110 :in-y 60))
                (sprite s *glow* (- x (* 0.6f0 dx)) (- y (* 0.6f0 dy)) (- z (* 0.6f0 dz)) (+ 1900f0 (* 500f0 (unit tick 1))) (f r) (f g) (f b))))
              (t
                ;; A new shell has no trail yet. It must not seem to come from behind the gun.
                (let ((back (min 1.5f0 (* 0.9f0 (- 44 (s:shot-life shot))))))
                  (when (plusp back)
                    (streak s *ribbon* (- x (* back dx)) (- y (* back dy)) (- z (* back dz)) x y z 60f0 380f0 (f r) (f g) (f b))
                    (sprite s *glow* x y z 900f0 255f0 236f0 200f0))))))))
    ;; Engines, muzzles
    (loop for p in parts for who from 0 for side = (getf p :side) do
      (destructuring-bind (r g b) (side-flame side)
        (when (or (getf p :dash) (getf p :rising))
          (dolist (nozzle '(:left :right))
            (destructuring-bind (x y z) (getf p nozzle)
              (destructuring-bind (bx by) (getf p :back)
                (let ((long (+ 1900f0 (* 900f0 (unit tick who 3)))) (drop (if (getf p :rising) 2200f0 300f0)))
                  (streak s *ribbon* x y z (+ x (* bx long)) (+ y (* by long)) (- z drop) 620f0 60f0 (f r) (f g) (f b))
                  (sprite s *glow* x y z 1500f0 (f r) (f g) (f b)))))))
        (when (< (getf p :fired) 2)
          (destructuring-bind (x y z) (getf p :muzzle)
            (sprite s *burst* x y z (- 1500f0 (* 500f0 (getf p :fired))) 255f0 176f0 84f0)
            (sprite s *glow* x y z 1900f0 (f r) (f g) (f b))))))
    ;; Hits
    (loop for age from 0 to 18 for past = (- tick age) while (>= past 0) for old = (s:frame-at fight past) do
      (dolist (e (s:frame-events old))
        (when (consp (s:event-amount e)) ; stopped in the air, or by a pillar
          (destructuring-bind (x y z) (mapcar (lambda (v) (f v)) (s:event-amount e))
            (if (eq :intercept (s:event-kind e))
                (progn (when (< 1 age) (puff s x y z 2000f0 age 19 past '(120 100 110)))
                       (when (< age 7) (sprite s *glow* x y z (+ 2600f0 (* 200f0 age)) (- 240f0 (* 30f0 age)) (- 200f0 (* 24f0 age)) 120f0))
                       (when (< age 4) (sprite s *burst* x y z (- 2600f0 (* 420f0 age)) 255f0 240f0 190f0)))
                (progn (when (< age 3) (sprite s *burst* x y z 900f0 255f0 200f0 140f0 :bias 3000000))
                       (when (< 0 age 12) (puff s x y z 900f0 age 12 past '(170 148 156)))))))
        (let* ((kind (s:event-kind e)) (m (aref (s:frame-mechs old) (s:event-who e)))
               (x (+ (f (s:mech-x m)) (* 900f0 (- (unit past 5) 0.5f0)))) (y (+ (f (s:mech-y m)) (* 900f0 (- (unit past 6) 0.5f0))))
               (z (+ 1500f0 (f (s:mech-z m)) (* 900f0 (unit past 7)))))
          (case kind
            (:vent (when (< 0 age) (dotimes (i 3) (puff s (+ x (* 700f0 (- i 1))) y (+ z 400f0) 2400f0 age 19 (+ past i) '(236 230 236)))))
            (:hit (when (< age 4)
                    (sprite s *burst* x y z (* (if (s:event-rear e) 3000f0 1800f0) (- 1f0 (* 0.2f0 age))) 255f0 (if (s:event-rear e) 70f0 170f0) 60f0 :bias 6000000))
                  (dotimes (i 5)        ; sparks
                    (when (< age 9)
                      (let* ((a (* +tau+ (unit past i 8))) (out (* age (+ 120f0 (* 260f0 (unit past i 9)))))
                             (sx (+ x (* out (cos a)))) (sy (+ y (* out (sin a)))) (sz (max 60f0 (- (+ z (* age 190f0 (unit past i 2))) (* 22f0 age age)))))
                        (sprite s *glow* sx sy sz (- 260f0 (* 18f0 age)) 255f0 160f0 70f0)))))
            (:blast (when (< 1 age) (puff s x y z 3000f0 age 19 past '(92 66 70)))
                    (when (< age 9)     ; fire goes in front of its own smoke
                      (sprite s *glow* x y z (+ 3600f0 (* 260f0 age)) (- 255f0 (* 26f0 age)) (- 130f0 (* 14f0 age)) (- 50f0 (* 5f0 age)) :bias 6000000))
                    (when (< age 5)
                      (sprite s *burst* x y z (- 3000f0 (* 420f0 age)) 255f0 190f0 90f0 :bias 6000000)))))))
    (loop for p in parts do
      (when (getf p :dead)
        (destructuring-bind (x y z) (getf p :chest)
          ;; The replay stops on the kill, so this one picture has to say it.
          (sprite s *glow* x y z 7000f0 150f0 62f0 26f0 :bias 6000000)
          (sprite s *burst* x y (+ z 900f0) 3000f0 255f0 170f0 70f0 :bias 6000000)
          (dotimes (i 9)
            (let ((a (* i 2.4f0)) (out (+ 900f0 (* 1900f0 (unit i 3 tick)))))
              (sprite s *glow* (+ x (* out (cos a))) (+ y (* out (sin a))) (+ z -900f0 (* 3000f0 (unit i 4 tick))) (+ 700f0 (* 1500f0 (unit i 5))) 255f0 130f0 44f0 :bias 3000000))))))))

;;; Weather
(defun draw-weather (s tick)
  "Things in the air, in a box that travels with the camera."
  (let ((kind (mood-weather *mood*)) (ex (eye-x s)) (ey (eye-y s)))
    (flet ((near (i k) (- (mod (* 257f0 (hash i k 3)) 36000f0) 18000f0))
           (wrap (v) (- (mod (+ v 18000f0) 36000f0) 18000f0)))
      (case kind
        (:rain
         (dotimes (i 90)
           (let* ((x (+ ex (near i 1))) (y (+ ey (near i 2))) (z (- 12000f0 (mod (+ (* 900f0 tick) (* 97f0 (hash i 5))) 12000f0))))
             (streak s *ribbon* x y z (+ x 60f0) (+ y 40f0) (+ z 900f0) 26f0 26f0 70f0 84f0 96f0))))
        (:embers
         (dotimes (i 46)
           (let* ((x (+ ex (wrap (+ (near i 1) (* 24f0 tick))))) (y (+ ey (near i 2) (* 500f0 (sin (+ i (/ tick 17f0)))))) (z (mod (+ (* 55f0 tick) (* 53f0 (hash i 5))) 9000f0)))
             (sprite s *glow* x y z (+ 130f0 (f (hash i 6))) 255f0 (+ 70f0 (* 0.4f0 (hash i 7))) 30f0))))
        (:code                          ; the arena is only a listing
         (dotimes (i 60)
           (let* ((x (+ ex (near i 1))) (y (+ ey (near i 2))) (z (mod (+ (* 40f0 tick) (* 71f0 (hash i 5))) 14000f0)))
             (streak s *ribbon* x y z x y (+ z 500f0 (* 5f0 (hash i 6))) 60f0 60f0 20f0 130f0 70f0))))))))

;;; Cameras
(defun average (fight tick span fn)
  "The mean of FN's values over the last SPAN ticks. FN takes both mechs."
  (let ((sum nil) (n 0))
    (loop for past from tick downto (max 0 (- tick span)) by 2
          for mechs = (s:frame-mechs (s:frame-at fight past))
          for values = (multiple-value-list (funcall fn (aref mechs 0) (aref mechs 1)))
          do (incf n) (setf sum (if sum (mapcar #'+ sum values) values)))
    (mapcar (lambda (v) (/ (f v) n)) sum)))
(defun aim-camera (s film tick view turn)
  (let ((fight (film-fight film)))
    (destructuring-bind (ax ay az bx by bz) (average fight tick 8 (lambda (a b) (values (s:mech-x a) (s:mech-y a) (s:mech-z a) (s:mech-x b) (s:mech-y b) (s:mech-z b))))
      (destructuring-bind (dx dy)
          (average fight tick 26 (lambda (a b) (let* ((dx (f (- (s:mech-x b) (s:mech-x a)))) (dy (f (- (s:mech-y b) (s:mech-y a)))) (d (max 1f0 (sqrt (+ (* dx dx) (* dy dy))))))
                                                 (values (/ dx d) (/ dy d)))))
        (let* ((gap (sqrt (+ (expt (- bx ax) 2) (expt (- by ay) 2)))) (shake (if (< (aref (aref (film-hurt film) 0) tick) 5) (* 130f0 (- (unit tick 3) 0.5f0)) 0f0))
               (angle (+ turn (if (eq view :chase) (atan dy dx) (- (atan dy dx) 1.75f0)))) (c (cos angle)) (n (sin angle)))
          (flet ((inside (x y)          ; never look through the wall
                   (let ((d (sqrt (+ (* x x) (* y y))))) (if (> d 62500f0) (values (* x (/ 62500f0 d)) (* y (/ 62500f0 d))) (values x y)))))
            (ecase view
              (:chase
               (multiple-value-bind (ex ey) (inside (- ax (* 9800f0 c) (* 5400f0 n)) (+ (- ay (* 9800f0 n)) (* 5400f0 c)))
                 (let ((reach (min 11000f0 (max 5000f0 (* 0.7f0 gap)))))
                   (look s ex ey (+ 4900f0 (* 0.8f0 az) shake) (+ ax (* reach c)) (+ ay (* reach n)) (+ 900f0 shake (* 0.65f0 az) (* 0.3f0 bz)) :width 1.45f0))))
              (:side
               (let ((back (+ 10500f0 (* 0.66f0 gap))) (mx (/ (+ ax bx) 2)) (my (/ (+ ay by) 2)))
                 ;; The view turns late on purpose. Step back if that would leave a mech outside the picture.
                 (loop for m across (s:frame-mechs (s:frame-at fight tick)) for ox = (- (f (s:mech-x m)) mx) for oy = (- (f (s:mech-y m)) my)
                       do (setf back (max back (- (/ (abs (- (* oy c) (* ox n))) 0.52f0) (+ (* ox c) (* oy n))))))
                 (let* ((ex (- mx (* back c))) (ey (- my (* back n))) (past (max 0f0 (- (sqrt (+ (* ex ex) (* ey ey))) 60000f0))))
                   ;; The wall is low. From outside, the camera rises a little to see over it.
                   (look s ex ey (+ 1500f0 (* 0.16f0 back) (min 2500f0 past) (* 0.12f0 past)) mx my (+ 2000f0 (* 0.3f0 (+ az bz))) :width 1.25f0)))))))))))

(defun draw (s film tick &key (view :side) (turn 0f0))
  "Paint TICK of FILM. TURN swings the camera round, in radians."
  (with-mood ((cdr (or (assoc (film-mood film) *moods*) (first *moods*))))
   (let* ((tick (max 0 (min tick (s:fight-end (film-fight film))))) (frame (s:frame-at (film-fight film) tick)) (mechs (s:frame-mechs frame)))
    (destructuring-bind (r g b) (mood-fog *mood*) (set-fog s r g b (mood-near *mood*) (mood-far *mood*)))
    (clear s)
    (aim-camera s film tick view (f turn))
    (draw-sky s) (draw-ground s) (draw-wall s) (draw-pillars s mechs (s:frame-pillars frame))
    (dotimes (who 2) (draw-shadow s (aref mechs who)))
    (let ((parts (list (draw-mech s film tick 0) (draw-mech s film tick 1))))
      (draw-lamps s)
      (draw-effects s film tick parts)
      (draw-weather s tick))
    s)))
(defun spot (s x y z)
  "Where a point of the arena is on the picture, or NIL."
  (project s (f x) (f y) (f z)))
(defun portrait-film (build &key (mood :dusk) paint)
  "A film one tick long: a mech made of BUILD, standing, with something to look at."
  (make-film* (s:posed (p:spec-of build)) :mood mood :paint paint))
(defun portrait (s film &key (turn 0f0))
  "Paint the first mech of FILM, a PORTRAIT-FILM, from close by."
  (with-mood ((cdr (or (assoc (film-mood film) *moods*) (first *moods*))))
    (destructuring-bind (r g b) (mood-fog *mood*) (set-fog s r g b (mood-near *mood*) (mood-far *mood*)))
    (clear s)
    (let ((a (+ 0.72f0 (f turn))))
      (look s (* 7600f0 (cos a)) (* 7600f0 (sin a)) 2700f0 0f0 0f0 1900f0 :width (* 0.92f0 (max 1f0 (/ (surface-w s) (* 1.55f0 (surface-h s)))))))
    (draw-sky s) (draw-ground s) (draw-wall s)
    (draw-shadow s (aref (s:frame-mechs (s:frame-at (film-fight film) 0)) 0))
    (draw-mech s film 0 0) (draw-lamps s)
    s))
