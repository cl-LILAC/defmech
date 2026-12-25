; SPRINT, by Dash
; In, out, in, out. Try to keep up.

(define tired (< (energy) 8))

; Never in a straight line. Never for long.
(cond
  ((> (distance rival) 8) (move (+ (bearing rival) 25)))
  ((> (distance rival) 3) (advance))
  (else (circle left)))

(when (and (not tired) (< (heat) 70))
  (if (> (distance rival) 4)
      (boost (+ (bearing rival) 15))
      (boost (+ (bearing rival) 100))))

(when (and (< (off-aim) 30) (< (heat) 85)) (fire))
