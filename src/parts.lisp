;;;; Parts. A build is one part for each slot and some chips. Together they decide
;;;; what the mech can do and which words its program may use.
(defpackage :defmech.parts
  (:use :cl)
  (:export :fact :part :part-id :part-slot :part-name :part-weight :part-text :part-words :part-facts :find-part :parts-for
           :+parts+ :+slots+ :+basic+ :build-part :build-chips :fit :fit-chip :weight-of :load-of :problem-with
           :spec :make-spec :spec-of :spec-armor :spec-speed :spec-even-p :spec-turn :spec-jump :spec-glide
           :spec-dash :spec-dash-heat :spec-dash-rest :spec-cooling :spec-vent :spec-rear :spec-steps :spec-gun :spec-rack :spec-build
           :weapon :make-weapon :weapon-kind :weapon-speed :weapon-life :weapon-rest :weapon-heat :weapon-damage
           :weapon-count :weapon-spread :weapon-turn
           :givers :missing :sockets))
(in-package :defmech.parts)

(defstruct weapon
  (kind :shell :type symbol) (speed 2700 :type fixnum) (life 45 :type fixnum) (rest 10 :type fixnum) (heat 75 :type fixnum)
  (damage 3 :type fixnum) (count 1 :type fixnum) (spread 0 :type fixnum) ; how far COUNT shots fan out
  (turn 0 :type fixnum))                                                 ; how sharply it can steer
;; The plain values are the first mech the game ever had. Tests use them.
(defstruct spec
  (armor 100 :type fixnum) (speed 100 :type fixnum) ; percent
  even-p                                            ; as fast backwards as forwards
  (turn 18 :type fixnum) (jump 520 :type fixnum) (glide 8 :type fixnum)
  (dash 10 :type fixnum) (dash-heat 90 :type fixnum) (dash-rest 45 :type fixnum)
  (cooling 5 :type fixnum) vent (rear 2 :type fixnum) (steps 256 :type fixnum)
  (gun (make-weapon)) (rack (make-weapon :kind :missile :speed 1050 :life 130 :rest 120 :heat 180 :damage 12 :turn 26))
  build)

(defstruct part id slot name (weight 0) text words facts)
(defparameter +slots+ '(:legs :plate :cannon :rack :boosters :radar :cooler :computer))
(defparameter +parts+
  (mapcar
   (lambda (e) (destructuring-bind (slot id name weight text words &rest facts) e
                 (make-part :slot slot :id id :name name :weight weight :text text :words words :facts facts)))
   '((:legs "walker" "Walker legs" 0 "Two honest legs. No surprises." ()
      :load 100)
     (:legs "skater" "Skater legs" 0 "Quick on their feet and quick to turn, but they carry less." ()
      :load 84 :speed 112 :turn 22)
     (:legs "springer" "Springer legs" 0 "They jump half as high again, and can steer in the air." ()
      :load 92 :speed 98 :jump 660 :glide 40)
     (:legs "treads" "Treads" 0 "They carry almost anything, and go backwards as fast as forwards. They hardly leave the ground." ()
      :load 135 :speed 88 :turn 15 :jump 300 :even-p t)
     (:plate "foil" "Foil plate" 8 "Thin and light." () :armor 75)
     (:plate "steel" "Steel plate" 18 "The usual." () :armor 100)
     (:plate "slab" "Slab plate" 42 "Forty points more, and you will feel every one of them in the legs." () :armor 140)
     (:plate "turtle" "Turtle plate" 32 "Twenty points more, and the back is as thick as the front, so hits from behind count once." () :armor 120 :rear 1)
     (:cannon "auto" "Autocannon" 10 "Three shells a second. Each takes 3 armor." ("cannon"))
     (:cannon "scatter" "Scatter cannon" 13 "Six pellets of 2 armor at once. They fan out, and die after 20 metres." ("cannon")
      :speed 2400 :life 8 :rest 26 :heat 165 :damage 2 :count 6 :spread 230)
     (:cannon "rail" "Rail cannon" 25 "One shell every 2.5 seconds. It takes 13 armor and flies twice as fast." ("cannon")
      :speed 5400 :life 26 :rest 75 :heat 300 :damage 13)
     (:rack "none" "Empty rack" 0 "Nothing on the shoulder. Nothing to carry, either." ())
     (:rack "missile" "Missile rack" 10 "One missile every 4 seconds. It follows your rival and takes 12 armor." ("rack")
      :kind :missile :speed 1050 :life 130 :rest 120 :heat 180 :damage 12 :turn 26)
     (:rack "swarm" "Swarm rack" 15 "Four small missiles every 6 seconds. They turn sharply and take 4 armor each." ("rack")
      :kind :missile :speed 950 :life 110 :rest 180 :heat 230 :damage 4 :count 4 :spread 420 :turn 42)
     (:rack "mines" "Mine rack" 9 "Drops a mine where you stand, one every 3 seconds. It takes 15 armor from whoever walks on it." ("rack")
      :kind :mine :speed 0 :life 900 :rest 90 :heat 60 :damage 15)
     (:boosters "burst" "Burst boosters" 6 "A burst every 1.5 seconds. Each heats you by 16." ("boost" "up" "boosters") :dash-heat 165)
     (:boosters "flicker" "Flicker boosters" 8 "Short bursts, twice as often and with less heat." ("boost" "up" "boosters")
      :dash 6 :dash-heat 100 :dash-rest 24)
     (:boosters "comet" "Comet boosters" 13 "One burst that crosses half the arena. Hot, and slow to recover." ("boost" "up" "boosters")
      :dash 22 :dash-heat 270 :dash-rest 90)
     (:radar "eye" "Eye radar" 3 "Sees your rival and the wall." ())
     (:radar "hound" "Hound radar" 5 "Also hears missiles and mines coming." ("missile" "missiles" "mine" "mines"))
     (:radar "bat" "Bat radar" 5 "Also feels out the pillars, and knows when one is in the way." ("pillar" "pillars" "clear?"))
     (:radar "oracle" "Oracle radar" 12 "Sees everything, and which way it is going." ("missile" "missiles" "mine" "mines" "pillar" "pillars" "clear?" "course"))
     (:cooler "fan" "Fan cooler" 5 "Cools by 15 a second." ())
     (:cooler "fins" "Fin cooler" 15 "Cools by 21 a second. Heavy, but it never needs asking." () :cooling 7)
     (:cooler "flush" "Flush cooler" 9 "Cools like a fan, and can throw off 40 heat at once every 10 seconds." ("vent" "cooler") :vent 400)
     (:computer "tin" "Tin computer" 8 "64 steps a tick, and room for one chip. A step is one word or number your program looks at." () :steps 64 :sockets 1)
     (:computer "brass" "Brass computer" 11 "140 steps and two chips." () :steps 140 :sockets 2)
     (:computer "glass" "Glass computer" 15 "300 steps and three chips." () :steps 300 :sockets 3)
     (:computer "obsidian" "Obsidian computer" 21 "700 steps and five chips." () :steps 700 :sockets 5)
     (:chip "survey" "Survey chip" 1 "Names places, like 8 metres behind your rival. Move there, or fire at where it will be." ("spot"))
     (:chip "sorter" "Sorter chip" 1 "Picks one of several things, like the pillar furthest from your rival. You write the test." ("least" "most" "find" "keep" "count"))
     (:chip "memory" "Memory chip" 1 "Your program forgets everything 30 times a second. This lets it keep what you name." ("state" "set"))
     (:chip "dice" "Dice chip" 1 "A clock to do things in turn, and a die to be hard to predict." ("clock" "roll"))
     (:chip "macro" "Macro chip" 1 "Lets you add forms of your own to the language, such as an order that waits until it can hit." ("macro")))))
(defun find-part (id) (or (find id +parts+ :key #'part-id :test #'string=) (error "No part called ~a" id)))
(defun parts-for (slot) (remove slot +parts+ :key #'part-slot :test-not #'eq))
(defun fact (part key &optional default) (getf (part-facts part) key default))

;;; A build is a list of ids: one for each slot in order, then the chips.
(defparameter +basic+ '("walker" "steel" "auto" "none" "burst" "eye" "fan" "tin"))
(defun same-id (a b) (string= a b))
(defun build-part (build slot) (find-part (nth (position slot +slots+) build)))
(defun build-chips (build) (nthcdr (length +slots+) build))
(defun sockets (build) (fact (build-part build :computer) :sockets 1))
(defun fit (build id)
  "BUILD with the part ID in its slot. A smaller computer drops the chips it cannot hold."
  (let* ((part (find-part id)) (new (copy-list build)))
    (setf (nth (position (part-slot part) +slots+) new) id)
    (subseq new 0 (min (length new) (+ (length +slots+) (sockets new))))))
(defun fit-chip (build id)
  "BUILD with the chip ID added, or taken out if it was there. Return BUILD itself if there is no room."
  (cond ((member id (build-chips build) :test #'same-id) (remove id build :test #'same-id))
        ((< (length (build-chips build)) (sockets build)) (append build (list id)))
        (t build)))
(defun weight-of (build) (reduce #'+ build :key (lambda (id) (part-weight (find-part id)))))
(defun load-of (build) (fact (build-part build :legs) :load))
(defun problem-with (build)
  "Why BUILD cannot fight, or NIL."
  (let ((over (- (weight-of build) (load-of build))))
    (when (plusp over) (format nil "~d too heavy for ~a." over (string-downcase (part-name (build-part build :legs)))))))

(defun weapon-of (part)
  (unless (string= "none" (part-id part))
    (apply #'make-weapon (part-facts part))))
(defun spec-of (build)
  "What BUILD can do. Half a load walks at full speed, an empty mech faster and a full one slower."
  (flet ((get-fact (slot key default) (fact (build-part build slot) key default)))
    (make-spec :build build :armor (get-fact :plate :armor 100) :rear (get-fact :plate :rear 2)
               :speed (floor (* (get-fact :legs :speed 100) (- 130 (floor (* 60 (weight-of build)) (load-of build)))) 100)
               :even-p (get-fact :legs :even-p nil) :turn (get-fact :legs :turn 18) :jump (get-fact :legs :jump 520) :glide (get-fact :legs :glide 8)
               :dash (get-fact :boosters :dash 10) :dash-heat (get-fact :boosters :dash-heat 90) :dash-rest (get-fact :boosters :dash-rest 45)
               :cooling (get-fact :cooler :cooling 5) :vent (get-fact :cooler :vent nil) :steps (get-fact :computer :steps 64)
               :gun (weapon-of (build-part build :cannon)) :rack (weapon-of (build-part build :rack)))))

;;; Words
(defun givers (word)
  "The parts that provide WORD. NIL means every mech knows it."
  (remove-if-not (lambda (p) (member word (part-words p) :test #'string-equal)) +parts+))
(defun missing (word build)
  "What to say if BUILD has no part for WORD, or NIL if it can be used."
  (let ((givers (givers word)))
    (unless (or (null givers) (some (lambda (p) (member (part-id p) build :test #'same-id)) givers))
      (format nil "~a needs ~:[the~;a~] ~a." (string-downcase word) (rest givers)
              (if (rest givers)
                  (format nil "~(~a~), like the ~a" (part-slot (first givers)) (string-downcase (part-name (first givers))))
                  (string-downcase (part-name (first givers))))))))
