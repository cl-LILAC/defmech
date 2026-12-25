;mech: treads slab auto swarm flicker oracle fins obsidian survey sorter memory dice
; One program for the whole ladder: aim ahead, keep the distance, dodge, and
; change sides when it hurts. Without the aiming ahead it wins about half.

(state side right)
(state last (armor))
(when (= (mod (clock) 60) 0)
  (when (> (- last (armor)) 9) (set side (- side)))
  (set last (armor)))

(define d (distance rival))
(define (ahead-of-it)
  (spot rival (course rival) (/ (* (min 11 (speed rival)) d) 81)))
(define (near? m) (< (distance m) 9))

(cond ((< (distance wall) 6) (move (+ (bearing wall) 110)))
      ((> d 22) (move (+ (bearing rival) 40)))
      ((< d 12) (move (+ (bearing rival) 135)))
      (else (circle side)))
(when (find near? missiles) (dodge side))

(when (and (clear? rival) (< (off-aim) 28))
  (when (< (heat) 75) (fire right-arm (ahead-of-it)))
  (when (< (heat) 60) (fire left-shoulder)))
