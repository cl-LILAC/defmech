;; mech: walker steel laser buckler decoy none burst lens fan reactor tin solo
; The one who shoots only has the arms. A shield takes what they send, and a beam does not miss.
(if (> (distance rival) 18) (move (+ (bearing rival) 35)) (circle left))
(when (and (< (off-aim) 25) (< (heat) 45)) (fire))
(when (< (distance rival) 12) (fire left-shoulder))
