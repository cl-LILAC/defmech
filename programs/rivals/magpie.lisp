; MAGPIE, by Pim
; Shiny things on the floor! Do not plan.
; If I do not know, they do not know.

(state side left)
(when (= (roll 50) 1)
  (set side (if (= (roll 2) 1) left right)))

(cond
  ((< (distance wall) 8) (move (+ (bearing wall) 110)))
  ((> (distance rival) 20) (move (+ (bearing rival) (/ side 3))))
  ((< (distance rival) 11)
   (move (+ (bearing rival) side side (- (roll 60) 30))))
  (else (circle side)))

(when (< (distance rival) 20) (fire rack))      ; oops, dropped one
(when (= (roll 25) 1) (dodge side))
(when (and (< (off-aim) 25) (< (heat) 70)) (fire))
