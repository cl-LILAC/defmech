; PARALLAX, by Odile
; Two sightings make a line. A line has a next point.

(state old rival)     ; where they were 8 to 16 ticks ago
(state newer rival)
(state beat 0)

(set beat (+ beat 1))
(when (> beat 7)
  (set old newer)
  (set newer rival)
  (set beat 0))

; Where they will be when the shell arrives, if they go on as they are.
(define (lead)
  (let ((went (distance old rival))
        (took (+ beat 8))
        (flight (/ (distance rival) 5)))
    (spot rival (+ (bearing rival old) 180) (/ (* went flight) took))))

(cond
  ((< (distance wall) 6)    (circle left))
  ((< (distance rival) 28)  (move (+ (bearing rival) 130)))
  (else                     (circle left)))

; Too close to calculate.
(when (and (< (distance rival) 11) (< (heat) 60))
  (boost (+ (bearing rival) 120)))

(when (and (< (off-aim) 28) (< (heat) 70))
  (fire right-arm (lead)))
