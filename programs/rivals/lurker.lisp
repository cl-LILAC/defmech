; LURKER, by Tamsin
; Pick a pillar. Stand behind it. Lean out, shoot, lean in.

(define (hiding-place)
  (beyond (least distance pillars) rival 4))

(define hot (> (heat) 45))

(cond
  ((or hot (not (ready? left-shoulder))) (move (hiding-place)))
  ((clear? rival) (circle right))
  (else (move (+ (bearing rival) 55))))

; Nobody follows me round the back.
(when (< (distance rival) 8) (dodge right))

(when (and (clear? rival) (< (off-aim) 25))
  (fire left-shoulder)
  (when (< (heat) 70) (fire right-arm)))
