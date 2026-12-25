;;;; Editing plain program text. Each function takes a string and a caret and
;;;; returns the new pair, so the desktop client holds no editing rules.
(defpackage :defmech.text
  (:use :cl)
  (:export :insert :newline :backspace :delete-next :nudge :partner :line-of :line-start :line-end
           :move-line :lines :rows :row-of))
(in-package :defmech.text)

(defun splice (text start end new)
  (concatenate 'string (subseq text 0 start) new (subseq text end)))
(defun insert (text caret new) (values (splice text caret caret new) (+ caret (length new))))
(defun backspace (text caret)
  (if (plusp caret) (values (splice text (1- caret) caret "") (1- caret)) (values text caret)))
(defun delete-next (text caret)
  (values (if (< caret (length text)) (splice text caret (1+ caret) "") text) caret))

(defun line-start (text caret) (let ((p (position #\Newline text :end caret :from-end t))) (if p (1+ p) 0)))
(defun line-end (text caret) (or (position #\Newline text :start caret) (length text)))
(defun line-of (text caret) (count #\Newline text :end caret))
(defun lines (text)
  "The (start . end) of every line."
  (loop with start = 0
        for end = (or (position #\Newline text :start start) (length text))
        collect (cons start end)
        while (< end (length text)) do (setf start (1+ end))))
(defun rows (text columns)
  "The (start . end) of every row on screen. A line longer than COLUMNS goes on in the next row, from a space if there is one."
  (loop for (start . end) in (lines text)
        append (loop for from = start then to
                     for to = (if (<= (- end from) columns)
                                  end
                                  (let ((space (position #\Space text :start (+ from (floor columns 2)) :end (+ from columns) :from-end t)))
                                    (if space (1+ space) (+ from columns))))
                     collect (cons from to) while (< to end))))
(defun row-of (rows caret)
  "The number of the row that holds CARET."
  (max 0 (1- (or (position-if (lambda (r) (> (car r) caret)) rows) (length rows)))))
(defun move-line (text caret delta &optional (lines (lines text)))
  "Go DELTA of LINES down, keeping the column where the line is long enough."
  (let* ((line (row-of lines caret)) (column (- caret (car (nth line lines))))
         (to (max 0 (min (1- (length lines)) (+ line delta)))) (span (nth to lines)))
    (min (cdr span) (+ (car span) column))))

(defun map-parens (text fn)
  "Call FN with each parenthesis outside a comment."
  (let ((comment nil))
    (dotimes (i (length text))
      (let ((c (char text i)))
        (cond ((char= c #\Newline) (setf comment nil))
              (comment)
              ((char= c #\;) (setf comment t))
              ((find c "()") (funcall fn c i)))))))
(defun enclosing (text caret)
  "Positions of the parentheses still open at CARET, innermost first."
  (let ((open '()))
    (map-parens (subseq text 0 caret) (lambda (c i) (if (char= c #\() (push i open) (pop open))))
    open))
(defun partner (text caret)
  "The parenthesis at or just before CARET and the one that matches it."
  (let ((open '()) (pairs '()))
    (map-parens text (lambda (c i)
                       (if (char= c #\() (push i open) (when open (push (cons (pop open) i) pairs)))))
    (flet ((at (p) (find-if (lambda (pair) (or (= p (car pair)) (= p (cdr pair)))) pairs)))
      (let ((pair (or (at caret) (at (1- caret))))) (if pair (values (car pair) (cdr pair)))))))

(defun newline (text caret)
  "Break the line and indent two past the innermost open parenthesis."
  (let* ((open (first (enclosing text caret)))
         (indent (if open (+ 2 (- open (line-start text open))) 0)))
    (insert text caret (concatenate (quote string) (string #\Newline) (make-string indent :initial-element #\Space)))))

(defun nudge (text caret delta)
  "Change the number under CARET by DELTA."
  (flet ((digit (i) (and (<= 0 i) (< i (length text)) (digit-char-p (char text i)))))
    (let ((start (cond ((digit caret) caret) ((digit (1- caret)) (1- caret)))))
      (if (null start)
          (values text caret)
          (let ((end start))
            (loop while (digit (1- start)) do (decf start))
            (loop while (digit end) do (incf end))
            (let ((new (princ-to-string (max 0 (+ delta (parse-integer text :start start :end end))))))
              (values (splice text start end new) (min caret (+ start (length new))))))))))
