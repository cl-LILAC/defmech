; ECHO, by Ash
; I try a way of fighting. If it hurts, I try the next one.
; I keep notes.

; Whoever goes round and round has already told me.
(define (ahead-of-it)
  (spot rival (course rival)
        (/ (* (min 11 (speed rival)) (distance rival)) 81)))

(define (ring side)  (lambda () (circle side)))
(define (stand-off)
  (move (+ (bearing rival) (if (< (distance rival) 26) 135 50))))
(define (behind-it)
  (move (beyond (nearest pillars) rival 4)))

(state plan (ring right))
(state last (armor))
(state turn-of 0)

(define hurt (- last (armor)))

(when (> hurt 14)
  (set last (armor))
  (set turn-of (+ turn-of 1))
  (set plan (cond ((= turn-of 1) stand-off)
                  ((= turn-of 2) (ring left))
                  ((= turn-of 3) behind-it)
                  (else (set turn-of 0) (ring right)))))

(if (> (distance rival) 30) (advance) (plan))

(define danger
  (find (lambda (m) (< (distance m) 10)) missiles))
(when danger (jump))
(when (> (heat) 80) (vent))

(when (and (clear? rival) (< (off-aim) 25))
  (when (< (heat) 65) (fire left-shoulder))
  (when (< (heat) 75) (fire right-arm (ahead-of-it))))
