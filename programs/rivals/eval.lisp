; EVAL
; found running in the cellar. no author. do not stop it.

(macro (every n form)
  (when (= (- (clock) (* n (/ (clock) n))) 0) form))
(macro (sure form)
  (when (and (< (off-aim) 28) (clear? rival)) form))

(state side right)
(state last (armor))

(define (lead)
  (spot rival (course rival)
        (/ (* (min 11 (speed rival)) (distance rival)) 162)))

(every 90
  (do (when (> (- last (armor)) 9) (set side (- side)))
      (set last (armor))))

(cond
  ((and (> (heat) 60) pillar) (move (beyond pillar rival 4)))
  ((> (distance rival) 34)    (advance))
  ((< (distance rival) 16)    (move (+ (bearing rival) 140)))
  (else                       (circle side)))

(cond
  (missile (fire right-arm (least distance missiles)))
  (t (sure (when (< (heat) 70) (fire right-arm (lead))))))

(sure (when (< (heat) 60) (fire left-shoulder)))
(when (find (lambda (m) (< (distance m) 9)) missiles)
  (dodge side))
(when (> (heat) 75) (vent))
(when (and (< (distance rival) 11) (< (heat) 70))
  (boost (+ (bearing rival) 130)))
