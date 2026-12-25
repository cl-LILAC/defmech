;; mech: walker shade scatter carbine missile decoy burst lens fan dynamo abacus solo
; It only looks out when its missile is ready, and it cannot lock what it cannot see.
(if (> (distance rival) 30) (move (+ (bearing rival) 35)) (circle right))
(when (and (< (off-aim) 25) (< (distance rival) 30) (< (heat) 90)) (fire))
