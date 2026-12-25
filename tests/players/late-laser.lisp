;mech: walker steel pulse laser seeker burst owl fan dynamo brass
; What a test player beat four of the last eight rivals with.
(cond ((> (distance rival) 24) (advance))
      ((< (distance rival) 12) (retreat))
      (else (circle left)))
(when (< (heat) 75) (fire))
