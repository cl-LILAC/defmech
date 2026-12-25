;; mech: treads turtle carbine longbow missile none comet hound fins cell brass solo survey macro
; Its pick goes through plate, so carry little plate and make it
; shoot at missiles instead.
(cond
  ((> (distance rival) 14) (move (+ (bearing rival) 0)))
  ((< (distance rival) 8) (move (+ (bearing rival) -140)))
  (else (circle left)))
(when (and (< (off-aim) 25) (< (distance rival) 30) (< (heat) 90))
  (fire))
(when (and (< (off-aim) 25) (< (heat) 75)) (fire left-shoulder))
