;;;; The manual. Every word belongs to the part of the mech that provides it, so
;;;; a mech with other parts can offer other words.
(defpackage :defmech.manual
  (:use :cl) (:local-nicknames (:l :defmech.lang) (:x :defmech.text))
  (:export :entry :entry-words :entry-part :entry-usage :entry-text :entry-example
           :+entries+ :+shelves+ :lookup :sense-index :word-at :completions))
(in-package :defmech.manual)

(defstruct entry words part usage text example)
(defparameter +entries+
  (mapcar
   (lambda (e) (destructuring-bind (words part usage text example) e
                 (make-entry :words words :part part :usage usage :text text :example example)))
   '((("distance") "radar" "distance"
      "Metres to your rival. Fights start about 50 apart, and the arena is 120 across."
      "(when (< distance 12) (retreat))")
     (("off-aim") "radar" "off-aim"
      "Degrees from your nose to your rival. 0 is dead ahead, 180 is behind you. Past 30 the cannon cannot reach."
      "(when (< off-aim 25) (fire))")
     (("missile") "radar" "missile"
      "Metres to the nearest missile chasing you, or nil if there is none. Comparing nil is always false, so this is safe in clear air."
      "(when (< missile 15) (dodge left))")
     (("rival-heat") "radar" "rival-heat"
      "Your rival's heat, from 0 to 100. At 100 it shuts down and cannot turn. That is your opening."
      "(when (> rival-heat 90) (advance))")
     (("heat") "core" "heat"
      "Your heat, from 0 to 100. At 100 you shut down for 2.5 seconds. You cool by 15 a second."
      "(when (< heat 70) (fire))")
     (("armor") "core" "armor"
      "Your armor, from 100 down to 0. A shell takes 3 and a missile 12. Hits from behind take double."
      "(when (< armor 30) (retreat))")
     (("advance") "legs" "(advance)"
      "Walk at your rival, 10 metres a second."
      "(when (> distance 20) (advance))")
     (("retreat") "legs" "(retreat)"
      "Back away while facing your rival, 8 metres a second. It is slower than advancing."
      "(when (< distance 10) (retreat))")
     (("circle") "legs" "(circle left)  (circle right)"
      "Run around your rival, 12 metres a second. The side matters. If one is going badly, try the other."
      "(circle right)")
     (("dodge") "boosters" "(dodge left)  (dodge right)"
      "A sidestep at three times running speed. Costs 9 heat. The boosters need 1.5 seconds between bursts."
      "(when (> off-aim 40) (dodge right))")
     (("jump") "boosters" "(jump)"
      "Up to 5 metres high for just over a second. Costs 9 heat, and you cannot steer much in the air."
      "(when (< missile 12) (jump))")
     (("fire") "cannon" "(fire)"
      "Shoot up to three times a second. Each shell costs 7.5 heat, so firing nonstop will overheat you."
      "(when (and (< off-aim 25) (< heat 70)) (fire))")
     (("launch") "rack" "(launch)"
      "Send a homing missile. Costs 18 heat, and the rack needs 4 seconds to reload. It only locks on within 30 degrees of your nose."
      "(when (and (< off-aim 25) (< heat 60)) (launch))")
     (("when") "computer" "(when test order ...)"
      "Give the orders only if the test is true."
      "(when (< heat 70) (fire))")
     (("unless") "computer" "(unless test order ...)"
      "Give the orders only if the test is false."
      "(unless (> heat 70) (fire))")
     (("if") "computer" "(if test this that)"
      "Do this when the test is true, otherwise that."
      "(if (> distance 15) (advance) (retreat))")
     (("cond" "else") "computer" "(cond (test order ...) (else order ...))"
      "Try each test from the top and stop at the first that is true. else is always true."
      "(cond ((> distance 20) (advance)) (else (circle left)))")
     (("do") "computer" "(do order order ...)"
      "Several orders where only one fits. If two orders use the same part, the later one wins."
      "(if (< heat 60) (do (fire) (launch)) (retreat))")
     (("and" "or" "not") "computer" "(and a b)  (or a b)  (not a)"
      "Combine tests. and needs all of them, or needs any of them, not turns one around."
      "(when (and (< heat 70) (not missile)) (fire))")
     (("<" ">" "<=" ">=" "=") "computer" "(< a b)"
      "Compare two numbers. The sign comes first: (< heat 70) means heat is less than 70."
      "(when (>= distance 20) (advance))")
     (("+" "-" "*") "computer" "(+ a b)"
      "Arithmetic on whole numbers. There is no division."
      "(when (< (+ heat 20) rival-heat) (fire))")
     (("t" "nil") "computer" "t  nil"
      "True and nothing. A reading is nil when there is nothing to read, and nil counts as false."
      "(if missile (jump) nil)")
     (("left" "right") "legs" "(circle left)"
      "Sides, as your mech sees them. Used by circle and dodge."
      "(dodge left)"))))
(defparameter +shelves+
  '(("radar" "distance" "off-aim" "missile" "rival-heat") ("core" "heat" "armor")
    ("legs" "advance" "retreat" "circle" "left" "right") ("boosters" "dodge" "jump")
    ("cannon" "fire") ("rack" "launch")
    ("computer" "when" "unless" "if" "cond" "else" "do") ("" "and" "or" "not" "t" "nil")
    ("" "<" ">" "<=" ">=" "=" "+" "-" "*"))
  "How the words are laid out: a part and what it gives you.")

(defun lookup (word) (find-if (lambda (e) (member word (entry-words e) :test #'string-equal)) +entries+))
(defun sense-index (word) (position word l:+senses+ :test #'string-equal))

(defun plain-p (c) (not (find c '(#\Space #\Newline #\Tab #\( #\) #\;))))
(defun word-at (text caret)
  "The word touching CARET, and where it starts."
  (let* ((from (or (let ((p (position-if-not #'plain-p text :end caret :from-end t))) (and p (1+ p))) 0))
         (to (or (position-if-not #'plain-p text :start caret) (length text))))
    (when (and (< from to) (not (find #\; text :start (x:line-start text caret) :end from)))
      (values (subseq text from to) from))))
(defun completions (text caret)
  "Words that could finish the one being typed, and where it starts."
  (multiple-value-bind (word from) (word-at text caret)
    (when (and word (= caret (+ from (length word))))
      (let ((found (loop for (nil . words) in +shelves+
                         append (remove-if-not (lambda (w) (and (> (length w) (length word)) (string-equal word (subseq w 0 (length word))))) words))))
        (and found (values found from))))))
