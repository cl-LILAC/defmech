; ANVIL, by Marl
; I do not dodge. I wrote one word and I use it a lot.

(macro (steady limit order)
  (when (and (< (off-aim) 28) (< (heat) limit)) order))

; A burst ends before the shell arrives. Only walking counts.
(define (where-it-goes)
  (spot rival (course rival)
        (/ (* (min 11 (speed rival)) (distance rival)) 81)))

(cond
  ((> (distance rival) 26) (move (+ (bearing rival) 40)))
  ((< (distance rival) 14) (move (+ (bearing rival) 140)))
  ; Out of my sights? Then I come and get you.
  ((> (off-aim) 22) (move (+ (bearing rival) 40)))
  (else (circle left)))

(steady 50 (fire right-arm (where-it-goes)))
(steady 50 (fire left-shoulder))

; Nobody leans on me for long.
(when (and (< (distance rival) 9) (< (heat) 60))
  (boost (+ (bearing rival) 110)))
