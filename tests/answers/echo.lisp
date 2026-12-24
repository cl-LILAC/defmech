;; parts: rail bat glass survey sorter missile turtle
(define (hide) (move (beyond pillar rival 4)))
(cond ((not (ready? cannon)) (hide)) ((clear? rival) (circle right)) (else (move (+ (bearing rival) 40))))
(when (and (clear? rival) (< (off-aim) 25) (< (heat) 70)) (fire) (launch))
