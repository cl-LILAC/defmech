;; mech: treads padded torch buckler mines volley flicker bat bellows bank tin solo survey
; It only sees a narrow strip. Come in from the side, close, and
; burn.
(cond
  ((> (distance rival) 14) (move (+ (bearing rival) 50)))
  (else (circle right)))
(when (and (< (off-aim) 25) (< (distance rival) 60) (< (heat) 45))
  (fire))
