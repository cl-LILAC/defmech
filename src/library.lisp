;;;; Words written in the pilot language itself. The manual shows these
;;;; definitions, and a player's own define can replace any of them.
(defpackage :defmech.library (:use :cl) (:export :+library+))
(in-package :defmech.library)

(defparameter +library+ "
(define (advance) (move rival))
(define (retreat) (move (+ (bearing rival) back)))
(define (circle side) (move (+ (bearing rival) side)))
(define (dodge side) (boost (+ (bearing rival) side)))
(define (jump) (boost up))
(define (launch) (fire rack))
(define (off-aim) (abs (bearing rival)))
(define (nearest things) (least distance things))
(define (behind? a b) (> (abs (bearing b a)) 120))
(define (beyond a b metres)
  (spot b (bearing b a) (+ (distance b a) metres)))
(define (mod a b) (- a (* b (/ a b))))
")
