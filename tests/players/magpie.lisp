;parts: walker steel scatter swarm flicker hound fins obsidian survey memory
; stand off and shell him; never walk where he has been
(define (near-mine) (< (or (distance mine) 99) 5))
(cond ((near-mine) (move (+ (bearing mine) 180)))
      ((< (distance wall) 4) (move rival))
      ((< (distance rival) 20) (retreat))
      ((> (distance rival) 30) (advance))
      (else (circle right)))
(when (< (off-aim) 25)
  (launch)
  (when (< (heat) 60) (fire)))
(when (< (or (distance missile) 99) 8) (boost (+ (bearing rival) 90)))
