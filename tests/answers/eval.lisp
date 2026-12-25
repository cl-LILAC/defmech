;; mech: skater swarm flicker hound brass
; It thinks about the long shot. Stand on its toes, and shoot down what it sends.
(cond ((> (distance rival) 14) (move (+ (bearing rival) 35))) (else (circle right)))
(when missile (fire right-arm missile))
(when (and (< (off-aim) 25) (< (heat) 45)) (fire right-arm))
(when (< (distance rival) 12) (fire left-shoulder))
