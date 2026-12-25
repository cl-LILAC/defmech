; VIGIL, by Wick
; I can see you from here. Can you see me from there?

(define (lead shell)
  (spot rival (course rival)
        (/ (* (speed rival) (distance rival)) shell)))

; Stay further away than a plain radar can see.
(cond
  ((< (distance wall) 5) (circle left))
  ((< (distance rival) 62) (move (+ (bearing rival) 150)))
  (else (circle left)))

(when (and (< (distance rival) 20) (< (heat) 50)) (boost back))

; Fast shells for a target that keeps its line. Slow ones as well,
; when it is far enough away to walk into them.
(when (and (seen? rival) (< (off-aim) 20))
  (when (and (< (heat) 60) (> (energy) 30))
    (fire right-arm (lead 162)))
  (when (< (heat) 75) (fire left-arm (lead 75))))

; What I can hear coming, I can shoot down.
(when (< (or (distance missile) 99) 30) (fire left-arm missile))

; Something is coming. Be somewhere else.
(when (< (or (distance missile) 99) 9) (jump))
