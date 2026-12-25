;; mech: skater scatter missile comet brass
; It has to come out to shoot. Be there with the scatter cannon.
(cond ((> (distance rival) 18) (move (+ (bearing rival) -35))) ((< (distance rival) 6) (move (+ (bearing rival) 135))) (else (circle right)))
(when (< (distance rival) 8) (dodge left))
(when (and (< (off-aim) 25) (< (distance rival) 18) (< (heat) 60)) (fire right-arm))
(when (and (< (off-aim) 25) (< (heat) 60)) (fire left-shoulder))
