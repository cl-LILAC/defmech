;; mech: skater scatter missile
; A spike is six metres long. Back away as fast as it comes, and shoot.
(cond ((> (distance rival) 20) (move (+ (bearing rival) -35)))
      (else (retreat)))
(when (< (off-aim) 25) (fire))
