; PICADOR, by Inez
; Shooting is for people who are afraid to say hello.

(advance)

; A long run up, and no further.
(when (and (> (distance rival) 16) (< (heat) 50)) (boost rival))

; Round the back, where it counts twice.
(when (and (< (distance rival) 5) (not (behind? me rival)))
  (circle right))

(when (and (< (distance rival) 8) (< (off-aim) 25))
  (fire right-arm))

; The other hand is only for getting your attention.
(when (and (> (distance rival) 8) (< (off-aim) 20) (< (heat) 40))
  (fire left-arm))
