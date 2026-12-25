;mech: walker steel scatter swarm flicker hound fins obsidian survey memory
(define (incoming) (or (distance missile) 99))
(when (< (incoming) 8) (boost (+ (bearing rival) 90)))
(cond ((> (distance rival) 6) (advance))
      (else (circle left)))
(when (> (distance rival) 14) (boost rival))
(when (and (< (distance rival) 14) (< (off-aim) 28) (< (heat) 88)) (fire right-arm))
(when (< (heat) 75) (fire left-shoulder))
