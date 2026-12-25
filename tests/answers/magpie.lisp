;; parts: treads turtle missile bat fins survey
; Its shells need a clear line, and its mines need you to follow it. Wait behind a pillar.
(cond ((not (ready? cannon)) (move (beyond pillar rival 4)))
      ((> (distance rival) 12) (move (+ (bearing rival) 50)))
      (else (circle right)))
(when (and (< (off-aim) 25) (< (heat) 60)) (fire))
(when (and (< (off-aim) 25) (< (heat) 45)) (launch))
