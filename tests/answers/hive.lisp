;; mech: skater shade carbine laser none missile burst hound flush dynamo abacus solo
; Jump the swarm, and it cannot find you again. Shade plate keeps the next one from locking.
(if (> (distance rival) 18) (move (+ (bearing rival) 35)) (circle left))
(when (< (distance missile) 12) (jump))
(when (and (< (off-aim) 25) (< (heat) 60)) (fire))
