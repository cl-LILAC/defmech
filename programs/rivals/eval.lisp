; EVAL
; found running in the cellar. no author. do not stop it.

(macro (every n form)
  (when (= (- (clock) (* n (/ (clock) n))) 0) form))
(macro (sure form)
  (when (and (< (off-aim) 28) (clear? rival)) form))

(state old rival)
(state newer rival)
(state side right)
(state last (armor))

(define beat   (- (clock) (* 8 (/ (clock) 8))))
(define flight (/ (distance rival) 5))
(define (lead)
  (spot rival (+ (bearing rival old) 180)
        (/ (* (distance old rival) flight) (+ beat 8))))

(every 8  (do (set old newer) (set newer rival)))
(every 90
  (do (when (> (- last (armor)) 9) (set side (- side)))
      (set last (armor))))

(cond
  ((and (> (heat) 60) pillar) (move (beyond pillar rival 4)))
  ((> (distance rival) 34)    (advance))
  ((< (distance rival) 16)    (move (+ (bearing rival) 140)))
  (else                       (circle side)))

(cond
  (missile (fire cannon (least distance missiles)))
  (t (sure (when (< (heat) 70) (fire cannon (lead))))))

(sure (when (< (heat) 60) (launch)))
(when (find (lambda (m) (< (distance m) 9)) missiles)
  (dodge side))
(when (> (heat) 75) (vent))
(when (and (< (distance rival) 11) (< (heat) 70))
  (boost (+ (bearing rival) 130)))
