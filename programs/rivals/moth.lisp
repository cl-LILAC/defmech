; MOTH, by Ilse
; A missile is a slow thing that wants you. Let it want.

(define close 13)

(cond
  ((> (distance rival) 20) (move (+ (bearing rival) 35)))
  (else (circle left)))

; Shoot it down. If that fails, be somewhere above it.
(cond
  ((and missile (< (distance missile) close)) (jump))
  (missile (fire right-arm missile))
  ((and (< (off-aim) 25) (< (heat) 65)) (fire right-arm)))

(when (and (> (off-aim) 60) (not missile)) (dodge left))
(when (and (< (off-aim) 25) (< (heat) 55) (< (distance rival) 40))
  (fire left-shoulder))
