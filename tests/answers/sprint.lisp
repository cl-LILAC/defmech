;; mech: walker cage flak hand seeker mines hop hound fins cell brass solo memory scope
; It has to come to you. Have something waiting at arm's length.
(cond
  ((> (distance rival) 30) (move (+ (bearing rival) 0)))
  ((< (distance rival) 6) (move (+ (bearing rival) 110)))
  (else (circle right)))
(when (> (off-aim) 40) (dodge right))
(when (< (distance mine) 6) (move (+ (bearing mine) back)))
(when (and (< (off-aim) 25) (< (distance rival) 13) (< (heat) 90))
  (fire))
(when (and (< (off-aim) 25) (< (heat) 75)) (fire left-shoulder))
