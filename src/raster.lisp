;;;; A small software rasterizer that keeps the PlayStation's habits: vertices
;;;; snap to whole pixels, textures warp because they ignore depth, and colour is
;;;; dithered to 15 bits. It has no dependencies. Lengths are millimetres, the
;;;; ground is X and Y, and Z is up.
(defpackage :defmech.raster
  (:use :cl)
  (:export :surface :make-surface* :surface-count :surface-w :surface-h :surface-pixels
           :clear :look :project :put-pixel :pack :+near+
           :texture :make-texture :with-corners :corner :polygon :sprite :streak
           :eye-x :eye-y :eye-z :set-fog :horizon :column-angle :surface-focal :depth-of))
(in-package :defmech.raster)

(deftype f () 'single-float)
(deftype texture () '(simple-array (unsigned-byte 8) (4096))) ; 64 by 64. 128 is neutral, 0 is a hole
(deftype floats () '(simple-array single-float (*)))
(deftype pixels () '(simple-array (unsigned-byte 32) (*)))
(defconstant +near+ 400f0)
(defconstant +stride+ 9)                ; x y z u v r g b fog
(defconstant +most+ 12)

(defstruct (surface (:constructor %make-surface))
  (w 0 :type fixnum) (h 0 :type fixnum)
  (pixels nil :type pixels) (depth nil :type (simple-array (signed-byte 32) (*)))
  (view (make-array 12 :element-type 'f :initial-element 0f0) :type floats) ; eye, forward, right, up
  (focal 1f0 :type f) (centre 0f0 :type f)
  (fog (make-array 5 :element-type 'f :initial-element 0f0) :type floats)  ; r g b start depth
  (in (make-array (* +stride+ +most+) :element-type 'f :initial-element 0f0) :type floats)
  (cut (make-array (* +stride+ +most+) :element-type 'f :initial-element 0f0) :type floats)
  (count 0 :type fixnum))
(defun make-surface* (w h)
  (%make-surface :w w :h h :pixels (make-array (* w h) :element-type '(unsigned-byte 32) :initial-element 0)
                 :depth (make-array (* w h) :element-type '(signed-byte 32) :initial-element 0)))
(defun make-texture (fn)
  "FN takes a column and row from 0 to 63 and returns a brightness."
  (let ((v (make-array 4096 :element-type '(unsigned-byte 8))))
    (dotimes (y 64 v) (dotimes (x 64) (setf (aref v (+ x (* 64 y))) (max 0 (min 255 (round (funcall fn x y)))))))))

(macrolet ((view (name i) `(defun ,name (s) (aref (surface-view s) ,i))))
  (view eye-x 0) (view eye-y 1) (view eye-z 2))

(defun set-fog (s r g b start depth)
  (loop for v in (list r g b start depth) for i from 0 do (setf (aref (surface-fog s) i) (float v 1f0))))
(defun clear (s) (fill (surface-depth s) 0))

(defun look (s ex ey ez tx ty tz &key (width 1.1f0))
  "Stand at E and look at T. WIDTH is how much is seen at a distance of one."
  (let* ((v (surface-view s)) (dx (- tx ex)) (dy (- ty ey)) (dz (- tz ez))
         (flat (max 1f0 (sqrt (+ (* dx dx) (* dy dy))))) (d (sqrt (+ (* flat flat) (* dz dz))))
         (fx (/ dx d)) (fy (/ dy d)) (fz (/ dz d)) (rx (- (/ dy flat))) (ry (/ dx flat)))
    (loop for value in (list ex ey ez fx fy fz rx ry 0f0) for i from 0
          do (setf (aref v i) (float value 1f0)))
    ;; Up is perpendicular to both.
    (setf (aref v 9) (float (- (* fz (/ dx flat))) 1f0) (aref v 10) (float (- (* fz (/ dy flat))) 1f0)
          (aref v 11) (float (/ flat d) 1f0)
          (surface-focal s) (/ (surface-w s) (float width 1f0))
          (surface-centre s) (/ (surface-h s) 2f0))
    s))
(defun horizon (s)
  "The row where the ground would end."
  (let ((v (surface-view s))) (+ (surface-centre s) (* (surface-focal s) (/ (aref v 5) (aref v 11))))))
(defun column-angle (s x)
  "The compass angle, in radians, that column X looks along."
  (let ((v (surface-view s)))
    (+ (atan (aref v 4) (aref v 3)) (atan (/ (- x (/ (surface-w s) 2f0)) (surface-focal s))))))

(defun depth-of (s x y z)
  (let ((v (surface-view s)))
    (+ (* (- x (aref v 0)) (aref v 3)) (* (- y (aref v 1)) (aref v 4)) (* (- z (aref v 2)) (aref v 5)))))
(defun project (s x y z)
  "Column, row and depth, or NIL behind the camera."
  (let* ((v (surface-view s)) (dx (- x (aref v 0))) (dy (- y (aref v 1))) (dz (- z (aref v 2)))
         (depth (depth-of s x y z)))
    (when (> depth +near+)
      (values (+ (/ (surface-w s) 2f0) (/ (* (surface-focal s) (+ (* dx (aref v 6)) (* dy (aref v 7)))) depth))
              (- (surface-centre s) (/ (* (surface-focal s) (+ (* dx (aref v 9)) (* dy (aref v 10)) (* dz (aref v 11)))) depth))
              depth))))

;;; Pixels
(declaim (type (simple-array fixnum (16)) *dither*) (inline pack put-pixel))
(defparameter *dither*
  (make-array 16 :element-type 'fixnum :initial-contents '(-4 0 -3 1 2 -2 3 -1 -3 1 -4 0 3 -1 2 -2)))
(defun pack (x y r g b)
  "Dither a colour to five bits a channel, as opaque ARGB."
  (declare (type fixnum x y r g b) (optimize speed (safety 0)))
  (let ((d (aref *dither* (logior (logand x 3) (ash (logand y 3) 2)))))
    (flet ((five (v) (let ((v (logand #xf8 (max 0 (min 255 (the fixnum (+ v d))))))) (logior v (ash v -5)))))
      (declare (inline five))
      (logior #xff000000 (ash (the (unsigned-byte 8) (five r)) 16) (ash (the (unsigned-byte 8) (five g)) 8)
              (the (unsigned-byte 8) (five b))))))
(defun put-pixel (s x y r g b)
  (setf (aref (surface-pixels s) (+ x (* y (surface-w s)))) (pack x y r g b)))

;;; Polygons
(defmacro with-corners ((s) &body body) `(progn (setf (surface-count ,s) 0) ,@body))
(declaim (inline corner))
(defun corner (s x y z u v r g b)
  "Add a corner in world space. Colour channels run from 0 to 255."
  (declare (type f x y z u v r g b) (type surface s))
  (let* ((view (surface-view s)) (in (surface-in s)) (fog (surface-fog s)) (i (* +stride+ (surface-count s)))
         (dx (- x (aref view 0))) (dy (- y (aref view 1))) (dz (- z (aref view 2)))
         (depth (+ (* dx (aref view 3)) (* dy (aref view 4)) (* dz (aref view 5)))))
    (setf (aref in i) (+ (* dx (aref view 6)) (* dy (aref view 7)))
          (aref in (+ i 1)) (+ (* dx (aref view 9)) (* dy (aref view 10)) (* dz (aref view 11)))
          (aref in (+ i 2)) depth
          (aref in (+ i 3)) u (aref in (+ i 4)) v
          (aref in (+ i 5)) r (aref in (+ i 6)) g (aref in (+ i 7)) b
          (aref in (+ i 8)) (max 0f0 (min 256f0 (/ (* 256f0 (- depth (aref fog 3))) (aref fog 4)))))
    (incf (surface-count s))))

(defun clip-near (s)
  "Cut the corners at the near plane. The result is in CUT."
  (declare (type surface s) (optimize speed (safety 0)))
  (let ((in (surface-in s)) (out (surface-cut s)) (n (surface-count s)) (made 0))
    (declare (type fixnum made n) (type (integer 0 12) n))
    (dotimes (a n made)
      (let* ((b (if (= (1+ a) n) 0 (1+ a))) (ai (* +stride+ a)) (bi (* +stride+ b))
             (za (aref in (+ ai 2))) (zb (aref in (+ bi 2))) (ina (> za +near+)) (inb (> zb +near+)))
        (declare (type fixnum ai bi))
        (when ina
          (dotimes (k +stride+) (setf (aref out (+ (* +stride+ made) k)) (aref in (+ ai k))))
          (incf made))
        (when (not (eq ina inb))
          (let ((at (/ (- +near+ za) (- zb za))))
            (dotimes (k +stride+)
              (setf (aref out (+ (* +stride+ made) k))
                    (+ (aref in (+ ai k)) (* at (- (aref in (+ bi k)) (aref in (+ ai k))))))))
          (incf made))))))

(declaim (inline fill-with))
(defun fill-with (s ai bi ci texture mode alpha bias)
  "Corners are offsets into CUT, already in pixels, with the inverse of depth third."
  (declare (type surface s) (type fixnum ai bi ci alpha bias) (type texture texture) (type symbol mode)
           (optimize speed (safety 0)))
  (let* ((c (surface-cut s)) (w (surface-w s)) (h (surface-h s))
         (pixels (surface-pixels s)) (depths (surface-depth s)) (fog (surface-fog s)))
    (declare (type (integer 0 4096) w h))
    (macrolet ((at (i k) `(aref c (+ ,i ,k)))
               (int (form) `(the (signed-byte 32) (truncate (the (single-float -1f9 1f9) ,form)))))
      (let* ((x0 (at ai 0)) (y0 (at ai 1)) (x1 (at bi 0)) (y1 (at bi 1)) (x2 (at ci 0)) (y2 (at ci 1))
             (area (- (* (- x1 x0) (- y2 y0)) (* (- x2 x0) (- y1 y0)))))
        (declare (type f area))
        (when (< (abs area) 0.5f0) (return-from fill-with nil))
        (let* ((left (max 0 (int (min x0 x1 x2)))) (right (min (1- w) (int (max x0 x1 x2))))
               (top (max 0 (int (min y0 y1 y2)))) (bottom (min (1- h) (int (max y0 y1 y2))))
               (fr (int (aref fog 0))) (fg (int (aref fog 1))) (fb (int (aref fog 2))))
          (declare (type (signed-byte 32) left right top bottom) (type (integer 0 255) fr fg fb))
          ;; Everything is linear on the screen. That is what makes the textures warp.
          (macrolet
              ((with-slopes (specs &body body)
                 `(let* ,(loop for (name k scale) in specs
                               for dx = (intern (format nil "~a/X" name)) for dy = (intern (format nil "~a/Y" name))
                               append `((a (* ,scale (at ai ,k))) (b (- (* ,scale (at bi ,k)) a)) (d (- (* ,scale (at ci ,k)) a))
                                        (gx (/ (- (* b (- y2 y0)) (* d (- y1 y0))) area))
                                        (gy (/ (- (* d (- x1 x0)) (* b (- x2 x0))) area))
                                        (,dx (int (max -1f9 (min 1f9 gx)))) (,dy (int (max -1f9 (min 1f9 gy))))
                                        (,name (the fixnum (truncate (the (single-float -1f15 1f15)
                                                                          (+ a (* gx (- left x0)) (* gy (- top y0)))))))))
                    (declare (type fixnum ,@(loop for (name) in specs append
                                              (list name (intern (format nil "~a/X" name)) (intern (format nil "~a/Y" name)))))
                             (ignorable ,@(loop for (name) in specs append
                                              (list name (intern (format nil "~a/X" name)) (intern (format nil "~a/Y" name))))))
                    ,@body)))
            (with-slopes ((iz 2 1f0) (u 3 65536f0) (v 4 65536f0) (r 5 65536f0) (g 6 65536f0) (b* 7 65536f0) (fogged 8 65536f0))
              (loop for y of-type fixnum from top to bottom do
                ;; Find the covered run of this row. Edges are followed downwards and pixels are
                ;; judged by their centres, so neighbours never both claim one.
                (let ((lo 0) (hi 0) (fy (+ 0.5f0 y)) (from 1f6) (to -1f6))
                  (declare (type (signed-byte 32) lo hi) (type f fy from to))
                  (flet ((edge (xa ya xb yb)
                           (declare (type f xa ya xb yb))
                           (when (> ya yb) (rotatef xa xb) (rotatef ya yb))
                           (when (and (< ya fy) (< fy yb))
                             (let ((x (+ xa (/ (* (- fy ya) (- xb xa)) (- yb ya)))))
                               (setf from (min from x) to (max to x))))))
                    (declare (inline edge))
                    (edge x0 y0 x1 y1) (edge x1 y1 x2 y2) (edge x2 y2 x0 y0))
                  (setf lo (max left (int (fceiling (- from 0.5f0)))) hi (min right (1- (int (fceiling (- to 0.5f0))))))
                  (when (<= lo hi)
                    (let* ((skip (- lo left)) (down (- y top)) (row (* y w)))
                      (declare (type (signed-byte 32) skip down) (type fixnum row))
                      (macrolet ((start (name)
                                   (let ((dx (intern (format nil "~a/X" name))) (dy (intern (format nil "~a/Y" name))))
                                     `(the (signed-byte 60) (+ ,name (the (signed-byte 58) (* skip (the (signed-byte 32) ,dx)))
                                                               (the (signed-byte 58) (* down (the (signed-byte 32) ,dy))))))))
                        (let ((ziz (start iz)) (zu (start u)) (zv (start v)) (zr (start r)) (zg (start g)) (zb (start b*)) (zf (start fogged)))
                          (declare (type (signed-byte 60) ziz zu zv zr zg zb zf))
                          (loop for x of-type fixnum from lo to hi do
                            (let* ((i (+ row x)) (near (the (signed-byte 31) (max 0 (min 1000000000 (the (signed-byte 60) (+ ziz bias))))))
                                   (texel (aref texture (logior (logand 63 (ash zu -16)) (ash (logand 63 (ash zv -16)) 6)))))
                              (when (and (> texel 0) (>= near (aref depths i)))
                                (let ((mist (max 0 (min 256 (ash zf -16)))))
                                  (declare (type (integer 0 256) mist))
                                  (flet ((light (v f)
                                           (declare (type (signed-byte 60) v) (type (integer 0 255) f))
                                           (let ((lit (min 255 (ash (* texel (the (integer 0 255) (max 0 (min 255 (ash v -16))))) -7))))
                                             (declare (type (integer 0 255) lit))
                                             (if (eq mode :add)
                                                 (ash (* lit (- 256 mist)) -8)
                                                 (ash (+ (* lit (- 256 mist)) (* f mist)) -8)))))
                                    (declare (inline light))
                                    (let ((pr (light zr fr)) (pg (light zg fg)) (pb (light zb fb)))
                                      (declare (type (integer 0 255) pr pg pb))
                                      (case mode
                                        (:solid (setf (aref depths i) near (aref pixels i) (pack x y pr pg pb)))
                                        (t (let* ((old (aref pixels i)) (a (if (eq mode :add) 256 (min 256 (ash (* alpha texel) -7))))
                                                  (keep (if (eq mode :add) 256 (- 256 a))))
                                             (declare (type (integer 0 256) a keep))
                                             (flet ((mix (new shift)
                                                      (declare (type (integer 0 255) new) (type (integer -16 0) shift))
                                                      (min 255 (ash (+ (* a new) (* keep (logand 255 (ash old shift)))) -8))))
                                               (setf (aref pixels i) (pack x y (mix pr -16) (mix pg -8) (mix pb 0)))))))))))
                              (incf ziz iz/x) (incf zu u/x) (incf zv v/x) (incf zr r/x) (incf zg g/x) (incf zb b*/x) (incf zf fogged/x))))))))))
            nil))))))

(defun fill-triangle (s ai bi ci texture mode alpha bias)
  "One loop for each MODE, so no pixel has to ask which it is."
  (declare (type surface s) (type fixnum ai bi ci alpha bias) (type texture texture) (optimize speed (safety 0)))
  (case mode
    (:solid (fill-with s ai bi ci texture :solid alpha bias))
    (:add (fill-with s ai bi ci texture :add alpha bias))
    (t (fill-with s ai bi ci texture :mix alpha bias))))
(declaim (notinline fill-with))

(defun polygon (s texture &key (mode :solid) (alpha 256) (bias 0))
  "Draw the corners added since WITH-CORNERS began. MODE is :SOLID, :MIX or :ADD."
  (declare (type surface s) (type fixnum alpha bias) (optimize speed (safety 0)))
  (let* ((n (clip-near s)) (c (surface-cut s)) (focal (surface-focal s))
         (cx (/ (the (integer 0 4096) (surface-w s)) 2f0)) (cy (surface-centre s)))
    (declare (type (integer 0 13) n))
    (when (>= n 3)
      (dotimes (i n)
        (let* ((k (* i +stride+)) (scale (/ focal (aref c (+ k 2)))))
          ;; Whole pixels only. This is the wobble.
          (flet ((snap (v) (float (the (signed-byte 32) (round (the (single-float -1f9 1f9) (max -20000f0 (min 20000f0 v))))) 1f0)))
            (setf (aref c k) (snap (+ cx (* (aref c k) scale)))
                  (aref c (+ k 1)) (snap (- cy (* (aref c (+ k 1)) scale)))
                  (aref c (+ k 2)) (/ 1f11 (aref c (+ k 2)))))))
      (loop for i of-type fixnum from 1 below (1- n)
            do (fill-triangle s 0 (* i +stride+) (* (1+ i) +stride+) texture mode alpha bias))
      t)))

(defun sprite (s texture x y z size r g b &key (mode :add) (alpha 256) (bias 200000))
  "A square that faces the camera."
  (declare (type f x y z size r g b))
  (let* ((v (surface-view s)) (h (/ size 2f0))
         (rx (* h (aref v 6))) (ry (* h (aref v 7))) (ux (* h (aref v 9))) (uy (* h (aref v 10))) (uz (* h (aref v 11))))
    (with-corners (s)
      (corner s (+ (- x rx) ux) (+ (- y ry) uy) (+ z uz) 0f0 0f0 r g b)
      (corner s (+ x rx ux) (+ y ry uy) (+ z uz) 63.9f0 0f0 r g b)
      (corner s (- (+ x rx) ux) (- (+ y ry) uy) (- z uz) 63.9f0 63.9f0 r g b)
      (corner s (- x rx ux) (- y ry uy) (- z uz) 0f0 63.9f0 r g b))
    (polygon s texture :mode mode :alpha alpha :bias bias)))

(defun streak (s texture ax ay az bx by bz wide-a wide-b r g b &key (mode :add) (alpha 256))
  "A ribbon from A to B that faces the camera."
  (declare (type f ax ay az bx by bz wide-a wide-b r g b))
  (let* ((v (surface-view s)) (dx (- bx ax)) (dy (- by ay)) (dz (- bz az))
         (ex (- ax (aref v 0))) (ey (- ay (aref v 1))) (ez (- az (aref v 2)))
         (sx (- (* dy ez) (* dz ey))) (sy (- (* dz ex) (* dx ez))) (sz (- (* dx ey) (* dy ex)))
         (len (max 1f0 (sqrt (+ (* sx sx) (* sy sy) (* sz sz)))))
         (a (/ wide-a 2f0 len)) (b* (/ wide-b 2f0 len)))
    (with-corners (s)
      (corner s (+ ax (* a sx)) (+ ay (* a sy)) (+ az (* a sz)) 0f0 0f0 r g b)
      (corner s (+ bx (* b* sx)) (+ by (* b* sy)) (+ bz (* b* sz)) 63.9f0 0f0 r g b)
      (corner s (- bx (* b* sx)) (- by (* b* sy)) (- bz (* b* sz)) 63.9f0 63.9f0 r g b)
      (corner s (- ax (* a sx)) (- ay (* a sy)) (- az (* a sz)) 0f0 63.9f0 r g b))
    (polygon s texture :mode mode :alpha alpha)))
