;; mech: scatter missile survey
; It comes to you. Stay at arm's length and let it walk into the pellets.
(cond ((> (distance rival) 30) (move (+ (bearing rival) 35))) ((< (distance rival) 12) (move (+ (bearing rival) 110))) (else (circle left)))
(when (> (off-aim) 40) (dodge right))
(when (and (< (off-aim) 25) (< (distance rival) 30) (< (heat) 70)) (fire right-arm))
(when (and (< (off-aim) 25) (< (heat) 45)) (fire left-shoulder))
