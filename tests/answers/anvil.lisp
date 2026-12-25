;; mech: skater missile flicker hound fins survey
; It turns slowly and its missiles need room. Stay close, keep going round, jump what comes.
(cond ((> (distance rival) 12) (move (+ (bearing rival) 50))) (else (circle right)))
(when (< (distance missile) 12) (jump))
(when (and (< (off-aim) 25) (< (distance rival) 18) (< (heat) 90)) (fire right-arm))
(when (< (heat) 60) (fire left-shoulder))
