;;;; Integer geometry and the things a pilot can talk about. Lengths are
;;;; millimetres and a full turn is 4096, so results agree on every machine.
(defpackage :defmech.space
  (:use :cl)
  (:export :+arena+ :+full-circle+ :+unit+ :sine :cosine :angle-to :turn-between :clamp :len
           :units :degrees-of :bearing-units
           :thing :thing-p :make-thing :thing-name :thing-x :thing-y :thing-z :thing-heading :thing-vx :thing-vy
           :thing-seen :thing-heat :thing-armor :thing-energy :thing-middle :thing-part-p :thing-ready :thing-places :+place-at+
           :+pillars+ :+arenas+ :arena-pillars :+pillar-radius+ :+pillar-height+ :blocked-p))
(in-package :defmech.space)

(defconstant +arena+ 60000)
(defconstant +full-circle+ 4096)
(defconstant +unit+ 4096 "One, in sine tables and directions.")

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
(defun units (degrees) (round (* degrees +full-circle+) 360))
(defun degrees-of (units) (round (* 360 units) +full-circle+))

;;; Anything with a place. A part has no place, only whether it is ready.
(defparameter +place-at+ #((-1130 1500) (1130 1500) (-1130 2500) (1130 2500) (0 600) (0 1800))
  "Where each place on a mech is: millimetres to its right, and above the ground. In the order left arm, right arm, left shoulder, right shoulder, legs, body.")
(defstruct thing
  (name :spot :type symbol)
  (x 0 :type fixnum) (y 0 :type fixnum) (z 0 :type fixnum) (heading 0 :type fixnum)
  (vx 0 :type fixnum) (vy 0 :type fixnum)
  heat armor energy                     ; only mechs have these
  (middle 1800 :type fixnum) ; where to aim, above Z
  part-p ready
  (seen t)                              ; false for a rival the radar has lost
  places)                               ; a mech's armor in each place, in the order of +PLACE-AT+
(defun bearing-units (from to)
  "How far FROM must turn to face TO."
  (turn-between (thing-heading from) (angle-to (- (thing-x to) (thing-x from)) (- (thing-y to) (thing-y from)))))

;;; Cover. The layout looks the same from opposite sides, so neither start is better.
(defconstant +pillar-radius+ 1700)
(defconstant +pillar-height+ 9000)
(defun pillars-at (places) (loop for (x y) in places collect (make-thing :name :pillar :x x :y y)))
(defun mirrored (places) (append places (loop for (x y) in places collect (list (- x) (- y)))))
(defparameter +arenas+
  (list (cons "yard" (pillars-at '((13000 11000) (-11000 13000) (-13000 -11000) (11000 -13000))))
        (cons "flat" '())
        (cons "gate" (pillars-at (mirrored '((0 7000) (0 24000)))))
        (cons "ring" (pillars-at (mirrored '((20000 0) (10000 17300) (-10000 17300)))))
        (cons "spine" (pillars-at (append '((0 0)) (mirrored '((14000 0) (28000 0))))))
        (cons "grove" (pillars-at (mirrored '((9000 9000) (-9000 9000) (27000 3000) (-3000 27000) (20000 22000))))))
  "Places to fight, by name.")
(defun arena-pillars (name) (cdr (or (assoc name +arenas+ :test #'string=) (error "No arena called ~a" name))))
(defparameter +pillars+ (arena-pillars "yard"))

(defun blocked-p (pillars ax ay bx by &optional but-a but-b)
  "The first of PILLARS that a line from A to B crosses, ignoring BUT-A and BUT-B."
  (let* ((dx (- bx ax)) (dy (- by ay)) (l2 (max 1 (+ (* dx dx) (* dy dy)))))
    (find-if (lambda (p)
               (unless (or (eq p but-a) (eq p but-b))
                 (let* ((px (- (thing-x p) ax)) (py (- (thing-y p) ay))
                        (at (max 0 (min 4096 (floor (* 4096 (+ (* px dx) (* py dy))) l2)))))
                   (< (len (- px (floor (* at dx) 4096)) (- py (floor (* at dy) 4096))) +pillar-radius+))))
             pillars)))
