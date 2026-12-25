; MAGPIE, by Pim
; Shiny things on the floor! Do not plan.
; If I do not know, they do not know.

(state side left)
(when (= (roll 50) 1)
  (set side (if (= (roll 2) 1) left right)))

(cond
  ((< (distance wall) 8) (move (+ (bearing wall) 110)))
  ((> (distance rival) 24) (move (+ (bearing rival) (/ side 2))))
  ((< (distance rival) 14)
   (move (+ (bearing rival) side side (- (roll 60) 30))))
  (else (circle side)))

(when (< (distance rival) 24) (fire left-shoulder)) ; oops, dropped one
(when (= (roll 60) 1) (dodge side))

; Aim where they are, or where they will be. Roll for it.
(define (ahead-of-them)
  (spot rival (course rival)
        (/ (* (min 11 (speed rival)) (distance rival)) 81)))

(when (and (< (off-aim) 25) (< (heat) 75))
  (fire right-arm (if (= (roll 6) 1) rival (ahead-of-them))))
