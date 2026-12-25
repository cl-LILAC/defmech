;; mech: treads slab rail swarm bat flush brass
; It cannot plan, so it cannot hide. Keep it at arm's length and hit harder than it does.
(cond ((> (distance rival) 24) (move (+ (bearing rival) 15))) (else (circle left)))
(when (< (distance rival) 8) (dodge left))
(when (and (< (off-aim) 25) (< (heat) 45) (clear? rival)) (fire))
