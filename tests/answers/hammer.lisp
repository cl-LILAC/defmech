;; mech:
(cond ((< (distance rival) 24) (move (+ (bearing rival) 150))) (else (circle right)))
(when (and (< (distance rival) 11) (ready? boosters)) (boost (+ (bearing rival) 110)))
(when (and (< (off-aim) 25) (< (heat) 70)) (fire right-arm))
