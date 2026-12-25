;;;; Measure and look at fights without a window.
(load "tests/brief.lisp")
(load "tests/load.lisp")
(load "tools/png.lisp")
(defpackage :defmech.bench (:use :cl)
  (:local-nicknames (:l :defmech.lang) (:sp :defmech.space) (:s :defmech.sim) (:b :defmech.session) (:r :defmech.raster) (:k :defmech.look) (:p :defmech.parts) (:la :defmech.ladder) (:n :defmech.sound)))
(in-package :defmech.bench)

(defparameter *help* "tools/bench COMMAND ...
A fighter is a rival's name, a path, or the program itself in quotes, on the first
mech. Add parts after an @, like first-steps@missile,hound. The arena is the one of
B if B is a rival, unless ARENA is set in the environment.

  fight A B [COUNT]              how A does against B over many starts, and why
  table COUNT A B C ...          everyone against everyone, wins in 100
  answers [COUNT]                every answer in tests/answers against its rival
  search RIVAL [TRIES] [SEED]    random sensible mechs from the parts a player can have
                                 by then: how many win, and the best ones
  usage [TRIES] [SEED]           how much each part helps a random sensible mech, and where
  marks RIVAL [ROUNDS] [SEED]    evolve the shortest, lightest and quickest winner, to
                                 set the targets in src/ladder.lisp
  gauntlet A [COUNT]             A against every rival in turn
  story A B START                what happened, in words, second by second
  sheet A B START VIEW [TICK..]  pictures on one page (VIEW: side or chase).
                                 With no ticks, the first of each kind of moment.
                                 A tick can be 120, 120.5, end or end+12
  sounds                         every sound: length, loudness and a picture of its pitches
  listen A B START               a fight's sound as build/bench/fight.wav, and its loudness
  parts                          every part on a mech, and every rival, close up
  arenas [VIEW] [TICK]           every rival in its own arena
  strip A B START VIEW FROM STEP [COUNT]   the same, at regular steps
  golden save                    remember a standard set of pictures
  golden check                   compare them with the present look
Pictures go to build/bench/.
")
(defun complain (control &rest args) (format *error-output* "~&~?~%" control args) (sb-ext:exit :code 2 :abort t))
(defstruct fighter name program spec rival)
(defun fighter (name)
  (let* ((at (position #\@ name)) (base (subseq name 0 at)) (rival (la:find-rival base))
         (build (if (and rival (null at)) (la:rival-build rival) (la::build-from (and at (remove "" (uiop:split-string (subseq name (1+ at)) :separator ",") :test #'string=)))))
         (text (cond ((find #\( base) base)
                     (rival (b:read-text (format nil "programs/rivals/~a.lisp" base)))
                     ((probe-file (format nil "programs/~a.lisp" base)) (b:read-text (format nil "programs/~a.lisp" base)))
                     ((probe-file base) (b:read-text base))
                     (t (complain "No fighter called ~a." base)))))
    (when (p:problem-with build) (complain "~a is ~a" name (p:problem-with build)))
    (make-fighter :name (if (find #\( base) "text" (pathname-name base)) :spec (p:spec-of build) :rival rival
                  :program (handler-case (l:parse text (lambda (w) (p:missing w build)))
                             (l:pilot-error (e) (complain "~a does not run: ~a (at character ~d)" name (l:pilot-error-text e) (l:pilot-error-start e)))))))
(defun pillars-for (b) (sp:arena-pillars (or (uiop:getenv "ARENA") (if (fighter-rival b) (la:rival-arena (fighter-rival b)) "yard"))))
(defun play (a b seed) (s:play (fighter-program a) (fighter-program b) seed :specs (list (fighter-spec a) (fighter-spec b)) :pillars (pillars-for b)))
(defun wins (a b count) (values (s:series (fighter-program a) (fighter-program b) count :from 1000 :specs (list (fighter-spec a) (fighter-spec b)) :pillars (pillars-for b))))

(defparameter +workers+ (parse-integer (or (uiop:getenv "WORKERS") "14")))
(defun spread (count fn)
  "Call FN on 0 to COUNT - 1 in several threads and return a vector of results."
  (let ((out (make-array count)) (next 0) (lock (sb-thread:make-mutex)))
    (mapc #'sb-thread:join-thread
          (loop repeat (min count +workers+)
                collect (sb-thread:make-thread
                         (lambda () (loop for i = (sb-thread:with-mutex (lock) (prog1 next (incf next)))
                                          while (< i count) do (setf (aref out i) (funcall fn i)))))))
    out))

;;; Numbers
(defun tally (fight)
  "What one fight says about its first mech, as a plist."
  (let ((shots 0) (landed 0) (hurt 0) (rear 0) (rear-given 0) (down 0) (boiled 0) (stalled 0) (puzzles 0) (steps 0) (thinks 0) (gap 0) (n 0) (used '())
        (places (make-array '(2 6) :initial-element 0)) (lost (make-array '(2 6) :initial-element 0)))
    (loop for f across (s:fight-frames fight) for o = (aref (s:frame-orders f) 0)
          for a = (aref (s:frame-mechs f) 0) for b = (aref (s:frame-mechs f) 1) do
      (incf n) (incf gap (floor (sp:len (- (s:mech-x a) (s:mech-x b)) (- (s:mech-y a) (s:mech-y b))) 1000))
      (when (plusp (s:mech-down a)) (incf down))
      (when o
        (incf thinks) (setf steps (max steps (l:orders-steps o)))
        (when (l:orders-stalled o) (incf stalled)) (when (l:orders-puzzle o) (incf puzzles))
        (dolist (x (l:orders-list o)) (incf (getf used (l:node-id (l:shown-node x)) 0))))
      (dolist (e (s:frame-events f))
        (let ((mine (eql 0 (s:event-who e))))
          (case (s:event-kind e)
            ((:fire :launch) (when mine (incf shots)))
            (:lost (incf (aref lost (s:event-who e) (s:event-place e))))
            ((:hit :blast) (incf (aref places (s:event-who e) (s:event-place e))) (cond (mine (incf hurt) (when (s:event-rear e) (incf rear))) (t (incf landed) (when (s:event-rear e) (incf rear-given)))))
            (:overheat (when mine (incf boiled)))))))
    (list :winner (s:fight-winner fight) :ticks (s:fight-end fight) :shots shots :landed landed :hurt hurt :rear rear :rear-given rear-given :down down
          :boiled boiled :stalled stalled :puzzles puzzles :steps steps :thinks thinks :gap (floor gap n) :used used :places places :lost lost
          :armor (s:mech-armor (aref (s:frame-mechs (s:frame-at fight (s:fight-end fight))) 0))
          :theirs (s:mech-armor (aref (s:frame-mechs (s:frame-at fight (s:fight-end fight))) 1)))))
(defun flat (text) (format nil "~{~a~^ ~}" (remove "" (uiop:split-string text :separator '(#\Space #\Newline #\Tab)) :test #'string=)))
(defun fight-command (a b &optional (count "200"))
  (let* ((count (parse-integer count)) (us (fighter a)) (them (fighter b)) (ours (fighter-program us))
         (all (spread count (lambda (i) (tally (play us them (+ 1000 i)))))))
    (labels ((total (key) (reduce #'+ all :key (lambda (p) (getf p key)))) (mean (key) (/ (total key) count 1.0)) (per (key) (round (total key) count))
             (won (who) (count who all :key (lambda (p) (getf p :winner)))))
      (format t "~d starts: ~d won, ~d lost, ~d drawn (~d%)~%" count (won 0) (won 1) (won :draw) (round (* 100 (won 0)) count))
      (format t "Length ~,1f s on average, ~d went to time. Armor left ~d to ~d. Mean distance ~d m.~%"
              (/ (mean :ticks) 30) (count-if (lambda (p) (>= (getf p :ticks) s:+last-tick+)) all) (per :armor) (per :theirs) (per :gap))
      (format t "Shots ~d, landed ~d (~d from behind). Taken ~d (~d from behind).~%" (per :shots) (per :landed) (per :rear-given) (per :hurt) (per :rear))
      (format t "Overheated ~,1f times, ~,1f s shut down. Most steps ~d. Stalled ~d ticks, puzzled ~d.~%"
              (mean :boiled) (/ (mean :down) 30) (reduce #'max all :key (lambda (p) (getf p :steps))) (per :stalled) (per :puzzles))
      (dotimes (who 2)
        (format t "~:[Its hits on you~;Your hits on it~] landed on:~{ ~(~a~) ~d%~}. Shot off, in 100 fights:~{ ~(~a~) ~d~}~%" (= who 1)
                (let ((sum (max 1 (loop for i below 6 sum (loop for p across all sum (aref (getf p :places) who i))))))
                  (loop for place in p:+places+ for i from 0 append (list place (round (* 100 (loop for p across all sum (aref (getf p :places) who i))) sum))))
                (loop for place in (butlast p:+places+) for i from 0 append (list place (round (* 100 (loop for p across all sum (aref (getf p :lost) who i))) count)))))
      (let ((used (make-hash-table)) (thinks (total :thinks)))
        (loop for p across all do (loop for (id n) on (getf p :used) by #'cddr do (incf (gethash id used 0) n)))
        (format t "Orders given, as a share of ticks:~%")
        (loop for (id . n) in (sort (loop for id being the hash-keys of used using (hash-value n) collect (cons id n)) #'> :key #'cdr)
              do (format t "  ~5,1f%  ~a~%" (/ (* 100.0 n) thinks) (flat (l:node-text (aref (l:program-nodes ours) id)))))
        ;; An order nobody ever reaches is a dead branch.
        (loop for node across (l:program-nodes ours)
              when (and (eq :prim (l:node-kind node)) (null (gethash (l:node-id node) used))
                        (member (l:prim-op (l:node-op node)) '(:move :turn :boost :fire)))
                do (format t "  never   ~a~%" (flat (l:node-text node))))))))
(defun table-command (count &rest names)
  (let* ((count (parse-integer count)) (n (length names)) (all (map 'vector #'fighter names)) (names (map 'list #'fighter-name all))
         (cells (spread (* n n) (lambda (i) (multiple-value-bind (row col) (floor i n)
                                              (if (= row col) nil (round (* 100 (wins (aref all row) (aref all col) count)) count)))))))
    (format t "~&~20a~{~6@a~}  mean~%" "wins in 100" (mapcar (lambda (s) (subseq s 0 (min 5 (length s)))) names))
    (loop for name in names for row from 0
          for line = (coerce (subseq cells (* row n) (* (1+ row) n)) 'list)
          do (format t "~20a~{~6@a~}~6d~%" (subseq name 0 (min 19 (length name))) (mapcar (lambda (c) (or c "-")) line)
                     (if (= n 1) 0 (round (reduce #'+ (remove nil line)) (1- n)))))))

(defun answer (path)
  "A fighter from a file whose first line names its parts, like ;; parts: missile hound."
  (let* ((text (b:read-text path)) (line (subseq text 0 (position #\Newline text))))
    (fighter (format nil "~a@~{~a~^,~}" (namestring path) (remove "" (uiop:split-string (subseq line (1+ (position #\: line)))) :test #'string=)))))
(defun answers-command (&optional (count "200"))
  (let ((count (parse-integer count)) (paths (sort (directory "tests/answers/*.lisp") #'string< :key #'namestring)))
    (loop for line across (spread (length paths)
                                  (lambda (i) (let* ((path (nth i paths)) (a (answer path)) (id (subseq (pathname-name path) 0 (position #\- (pathname-name path)))))
                                                (format nil "~20a ~3d%" (pathname-name path) (round (* 100 (wins a (fighter id) count)) count)))))
          do (write-line line))))

(defun gate-command (&optional (count "30") &rest names)
  "Every test player against the rivals it could face: those by whose time all of its parts can have been won.
The yard is not counted. A simple program should not beat more than half of them."
  (let* ((count (parse-integer count)) (worst 0)
         (paths (remove-if-not (lambda (p) (or (null names) (member (pathname-name p) names :test #'string=))) (sort (directory "tests/players/*.lisp") #'string< :key #'namestring))))
    (dolist (path paths)
      (let* ((a (answer (namestring path))) (build (p:spec-build (fighter-spec a)))
             (rivals (remove-if-not (lambda (r) (and (plusp (la:rival-group r)) (subsetp build (la:reachable r) :test #'string=))) la:+rivals+))
             (cells (spread (length rivals) (lambda (i) (round (* 100 (wins a (fighter (la:rival-id (nth i rivals))) count)) count))))
             (beaten (count-if (lambda (c) (>= c 50)) cells)))
        (when rivals (setf worst (max worst (/ beaten (length rivals)))))
        (if rivals
            (format t "~18a beats ~d of ~d ~{  ~a ~d~}~%" (pathname-name path) beaten (length rivals) (loop for r in rivals for c across cells collect (la:rival-id r) collect c))
            (format t "~18a needs parts that are only won at the end~%" (pathname-name path)))))
    (format t "The most any of them beats is ~d% of what it could face.~%" (round (* 100 worst)))))
(defun gauntlet-command (a &optional (count "60"))
  (let* ((a (if (uiop:string-suffix-p a ".lisp") (answer a) (fighter a))) (count (parse-integer count)) (rivals (mapcar #'la:rival-id la:+rivals+))
         (cells (spread (length rivals) (lambda (i) (round (* 100 (wins a (fighter (nth i rivals)) count)) count)))))
    (format t "~{~a ~d~^, ~}  (beats ~d of ~d)~%" (loop for r in rivals for c across cells collect r collect c) (count-if (lambda (c) (>= c 50)) cells) (length rivals))))

;;; Search
(defun pick (&rest things) (nth (random (length things)) things))
(defun random-program ()
  "The sort of program a player might write after an evening with the game."
  (let* ((far (pick 12 14 18 24 30)) (near (pick 0 0 6 8 12 20)) (side (pick "left" "right"))
         (hide (pick nil nil nil "(> (heat) 45)" "(> (heat) 65)" "(not (ready? left-shoulder))" "(not (ready? right-arm))"))
         (clear (pick nil t)) (range (pick 60 60 30 18 13)) (hot (pick 45 60 70 80 90)))
    (format nil "(cond~@[ (~a (move (beyond pillar rival 4)))~] ((> (distance rival) ~d) (move (+ (bearing rival) ~d))) ((< (distance rival) ~d) (move (+ (bearing rival) ~d))) (else (circle ~a)))~%~@[~a~%~]~@[~a~%~](when (and (< (off-aim) 25) (< (distance rival) ~d) (< (heat) ~d)~:[~; (clear? rival)~]) (fire))~@[~%~a~]"
            hide far (pick 0 15 35 50 -35) near (pick 180 150 135 110 -140) side
            (pick nil nil "(when (> (off-aim) 40) (dodge right))" "(when (< (distance rival) 8) (dodge left))" "(when (< 14 (distance rival) 30) (boost rival))" "(when (= (roll 40) 1) (dodge left))")
            (pick nil "(when (< (distance missile) 12) (jump))" "(when (< (distance missile) 10) (dodge right))" "(when missile (fire right-arm missile))" "(when (< (distance mine) 6) (move (+ (bearing mine) back)))" "(when (> (heat) 75) (vent))")
            range hot clear
            (pick nil (format nil "(when (and (< (off-aim) 25) (< (heat) ~d)~:[~; (clear? rival)~]) (fire left-shoulder))" (pick 45 60 75) clear) (format nil "(when (< (distance rival) ~d) (fire left-shoulder))" (pick 12 25))))))
(defun random-build (parts)
  (flet ((some-of (slot) (let ((all (remove-if-not (lambda (id) (eq (p:slot-kind slot) (p:part-slot (p:find-part id)))) parts))) (and all (nth (random (length all)) all)))))
    (let ((build p:+basic+)) (dolist (slot p:+slots+) (setf build (p:fit build (some-of slot) slot))) (loop repeat 3 for chip = (some-of :chip) do (when (and chip (not (member chip build :test #'string=))) (setf build (p:fit-chip build chip)))) build)))
(defun search-command (rival &optional (tries "1500") (seed "1"))
  (let* ((*random-state* (sb-ext:seed-random-state (parse-integer seed))) (foe (fighter rival)) (parts (la:reachable (fighter-rival foe))) (tries (parse-integer tries))
         (all (loop with found = '() while (< (length found) tries) do
           (let* ((text (random-program)) (build (random-build parts)) (program (and (null (p:problem-with build)) (ignore-errors (l:parse text (lambda (w) (p:missing w build)))))))
             (when program (push (make-fighter :name (format nil "~{~a~^,~}" build) :program program :spec (p:spec-of build)) found)))
                    finally (return (coerce found 'vector))))
         (scores (spread tries (lambda (i) (let ((w (wins (aref all i) foe 10))) (cons w i)))))
         (best (subseq (sort (copy-seq scores) #'> :key #'car) 0 12))
         (final (sort (spread (length best) (lambda (k) (cons (wins (aref all (cdr (aref best k))) foe 100) (cdr (aref best k))))) #'> :key #'car)))
    (format t "~a: ~,1f% of sensible mechs win at least half their fights, ~,1f% nearly always.~%" (string-upcase rival)
            (/ (count-if (lambda (s) (>= (car s) 5)) scores) tries 0.01) (/ (count-if (lambda (s) (>= (car s) 9)) scores) tries 0.01))
    (loop for (w . i) across (subseq final 0 (parse-integer (or (uiop:getenv "BEST") "1")))
          do (format t "  ~d in 100 with ~a~%~a~%" w (fighter-name (aref all i)) (l:program-source (fighter-program (aref all i)))))))

;;; Which parts matter
(defun usage-command (&optional (tries "60") (seed "1"))
  "Random sensible mechs out of every part there is, against every rival. For each part: how much
more often a mech with it wins than one without, over all rivals, and against the rival where it
helps most and least. A part that helps nowhere is dead weight. One that helps everywhere leaves no choice."
  (let* ((*random-state* (sb-ext:seed-random-state (parse-integer seed))) (tries (parse-integer tries)) (ids (mapcar #'p:part-id p:+parts+))
         (mechs (loop with found = '() while (< (length found) tries) do
                  (let* ((text (random-program)) (build (random-build ids)) (program (and (null (p:problem-with build)) (ignore-errors (l:parse text (lambda (w) (p:missing w build)))))))
                    (when program (push (cons build (make-fighter :name "" :program program :spec (p:spec-of build))) found)))
                      finally (return (coerce found 'vector))))
         (rivals (mapcar #'la:rival-id la:+rivals+)) (foes (mapcar #'fighter rivals)) (fights 6)
         (scores (spread (* tries (length rivals)) (lambda (i) (multiple-value-bind (r m) (floor i tries) (wins (cdr (aref mechs m)) (nth r foes) fights)))))
         (rows '()))
    (flet ((lift (id r)                 ; in points of 100
             (let ((with 0) (n 0) (without 0) (m 0))
               (dotimes (i tries) (let ((w (if r (aref scores (+ i (* r tries))) (loop for k below (length rivals) sum (aref scores (+ i (* k tries))))))) (if (member id (car (aref mechs i)) :test #'string=) (setf with (+ with w) n (1+ n)) (setf without (+ without w) m (1+ m)))))
               (values (if (or (zerop n) (zerop m)) 0 (round (* 100 (- (/ with n) (/ without m))) (* fights (if r 1 (length rivals))))) n))))
      (dolist (id ids)
        (multiple-value-bind (all n) (lift id nil)
          (let ((each (loop for r below (length rivals) collect (cons (lift id r) (nth r rivals)))))
            (push (list id n all (first (sort (copy-list each) #'> :key #'car)) (first (sort (copy-list each) #'< :key #'car))) rows))))
      (format t "~d mechs, ~d fights each against ~d rivals. Points of 100 that a mech wins more often with the part.~%~12a ~5a ~5a  ~18a ~18a~%" tries fights (length rivals) "part" "on" "all" "best against" "worst against")
      (loop for (id n all best worst) in (sort rows #'> :key #'third)
            do (format t "~12a ~5d ~5@d  ~4@d ~13a ~4@d ~13a~:[~;  never helps~]~:[~;  always helps~]~%" id n all (car best) (cdr best) (car worst) (cdr worst) (<= (car best) 3) (>= (car worst) 3))))))

;;; Words
(defun event-words (e a b)
  (let ((who (if (eql 0 (s:event-who e)) a b)) (foe (if (eql 0 (s:event-who e)) b a)))
    (case (s:event-kind e)
      (:hit (format nil "~a takes a shell~:[~; from behind~]" who (s:event-rear e))) (:blast (format nil "~a takes a missile~:[~; from behind~]" who (s:event-rear e)))
      (:launch (format nil "~a launches a missile" who)) (:overheat (format nil "~a overheats and shuts down" who))
      (:jump (format nil "~a jumps" who)) (:dodge (format nil "~a bursts sideways" who))
      (:intercept (format nil "~a shoots down a missile from ~a" who foe)) (:cover nil))))
(defun story-command (a b start)
  (let* ((fight (play (fighter a) (fighter b) (parse-integer start))) (end (s:fight-end fight)) (pending '()))
    (loop for f across (s:fight-frames fight) for tick from 0 do
      (dolist (e (reverse (s:frame-events f)))
        (let ((w (event-words e "A" "B"))) (when w (push w pending))))
      (when (or (zerop (mod tick 30)) (= tick end))
        (let* ((m (s:frame-mechs f)) (x (aref m 0)) (y (aref m 1)) (things (s:things f 0)) (o (aref (s:frame-orders f) 0)))
          (format t "~5,1f s  A ~3d armor ~3d heat  B ~3d armor ~3d heat  ~2d m apart, B at ~4d degrees~:[, view blocked~;~]~%"
                  (/ tick 30.0) (s:mech-armor x) (floor (s:mech-heat x) 10) (s:mech-armor y) (floor (s:mech-heat y) 10)
                  (floor (sp:len (- (s:mech-x x) (s:mech-x y)) (- (s:mech-y x) (s:mech-y y))) 1000)
                  (sp:degrees-of (sp:bearing-units (svref things 0) (svref things 1)))
                  (not (sp:blocked-p (s:frame-pillars f) (s:mech-x x) (s:mech-y x) (s:mech-x y) (s:mech-y y))))
          (loop for (w . rest) on (remove-duplicates (reverse pending) :test #'string= :from-end t)
                for n = (count w pending :test #'string=) do (format t "           ~a~@[ ~d times~]~%" w (and (> n 1) n)))
          (when o (format t "           A's orders: ~{~a~^  ~}~%" (mapcar (lambda (x) (flat (l:node-text (l:shown-node x)))) (l:orders-list o))))
          (setf pending '()))))
    (format t "~a~%" (case (s:fight-winner fight) (0 "A wins.") (1 "B wins.") (t "A draw.")))
    (format t "~{~a~%~}" (b:report fight))))

;;; Pictures
(defconstant +wide+ 338) (defconstant +tall+ 160)
(defun picture (film tick view)
  ;; The scratch buffer for solids is shared, so each thread needs its own.
  (let ((k::*hull* (make-array 24 :element-type 'single-float :initial-element 0f0)) (s (r:make-surface* +wide+ +tall+))) (k:draw s film tick :view view) (map 'vector (lambda (p) (logand p #xffffff)) (r:surface-pixels s))))
(defun page (path pictures &key (columns 2) (zoom 2) (w +wide+) (h +tall+))
  (let* ((gap 6) (rows (ceiling (length pictures) columns)) (cw (+ gap (* zoom w))) (ch (+ gap (* zoom h)))
         (pw (+ gap (* columns cw))) (ph (+ gap (* rows ch))) (out (make-array (* pw ph) :initial-element #x202020)))
    (loop for picture in pictures for i from 0 do
      (multiple-value-bind (row col) (floor i columns)
        (dotimes (y (* zoom h)) (dotimes (x (* zoom w))
          (setf (aref out (+ gap (* col cw) x (* pw (+ gap (* row ch) y)))) (aref picture (+ (floor x zoom) (* w (floor y zoom)))))))))
    (defmech.png:write-png path out pw ph)
    (format t "~a~%" (truename path))))
(defun moments (fight)
  (loop for kind in '(:fire :dodge :jump :launch :blast :hit :overheat :cover :intercept)
        for at = (loop for f across (s:fight-frames fight) when (find kind (s:frame-events f) :key #'s:event-kind) return (s:frame-tick f))
        when at collect (cons (+ at (case kind (:jump 12) (:overheat 30) (:launch 9) (t 3))) kind)))
(defun film (fight foe) (if (fighter-rival foe) (k:make-film* fight :mood (la:rival-mood (fighter-rival foe)) :paint (la:rival-paint (fighter-rival foe))) (k:make-film* fight)))
(defun sheet (fight foe view ticks name)
  (let* ((film (film fight foe)) (found (if ticks (mapcar #'list ticks) (append (moments fight) (list (list (s:fight-end fight)))))) (*print-case* :downcase))
    (loop for (tick . kind) in found for i from 0
          do (format t "picture ~d (row ~d, ~:[left~;right~]): tick ~a, ~,1f s~@[, ~a~]~%" (1+ i) (1+ (floor i 2)) (oddp i) tick (/ tick 30.0) kind))
    (page (format nil "build/bench/~a.png" name) (map 'list #'identity (spread (length found) (lambda (i) (picture film (car (nth i found)) view)))))))
(defun when-of (text fight)
  "TEXT as a time in ticks: 120, 120.5, end or end+12."
  (let* ((end (and (<= 3 (length text)) (string-equal "end" text :end2 3))) (rest (if end (subseq text 3) text)) (dot (position #\. rest)))
    (+ (if end (s:fight-end fight) 0)
       (cond ((string= rest "") 0) (dot (+ (parse-integer rest :end dot) (/ (parse-integer rest :start (1+ dot)) (expt 10 (- (length rest) dot 1))))) (t (parse-integer rest))))))
(defun view (name) (intern (string-upcase name) :keyword))
(defun sheet-command (a b start view &rest ticks)
  (let ((fight (play (fighter a) (fighter b) (parse-integer start)))) (sheet fight (fighter b) (view view) (mapcar (lambda (text) (when-of text fight)) ticks) "sheet")))
(defun strip-command (a b start view from step &optional (count "8"))
  (let ((fight (play (fighter a) (fighter b) (parse-integer start)))) (sheet fight (fighter b) (view view)
         (loop repeat (parse-integer count) for tick from (when-of from fight) by (when-of step fight) collect tick) "strip")))
(defun pitches (wave w h)
  "A picture of WAVE: time goes right, pitch goes up, from 60 to 11000 Hz."
  (let ((out (make-array (* w h) :initial-element 0)) (size 512))
    (dotimes (x w out)
      (let ((from (floor (* x (max 1 (- (length wave) size))) w)))
        (dotimes (y h)
          (let* ((hz (* 60 (expt (/ 11000 60.0) (/ (- h 1 y) (float h))))) (c 0.0) (s 0.0))
            (loop for i from 0 below size by 1 for at = (+ from i) while (< at (length wave))
                  do (let ((a (/ (* 6.2832 hz i) n:+rate+)) (v (* (aref wave at) (- 0.5 (* 0.5 (cos (/ (* 6.2832 i) size))))))) (incf c (* v (cos a))) (incf s (* v (sin a)))))
            (let ((k (max 0 (min 255 (round (* 42 (+ 5 (log (+ 1e-4 (/ (sqrt (+ (* c c) (* s s))) 64))))))))))
              (setf (aref out (+ x (* w y))) (logior (ash k 16) (ash (floor (* k k) 255) 8) (floor k 3))))))))))
(defun loudness (wave &optional (from 0) (to (length wave))) (sqrt (/ (loop for i from from below to sum (expt (aref wave i) 2)) (max 1 (- to from)))))
(defun sounds-command ()
  (loop for (name . wave) in (n:sounds) do (format t "~10a ~4,2f s  peak ~4,2f  mean ~5,3f~%" name (/ (length wave) n:+rate+ 1.0) (reduce #'max wave :key #'abs) (loudness wave)))
  (page "build/bench/sounds.png" (loop for (nil . wave) in (n:sounds) collect (pitches wave 120 80)) :columns 6 :w 120 :h 80))
(defun listen-command (a b start)
  (let* ((foe (fighter b)) (fight (play (fighter a) foe (parse-integer start))) (mixer (n:make-mixer* (film fight foe) 0 1)) (blocks (time (loop until (n:mixer-done-p mixer) collect (n:mix mixer)))))
    (with-open-file (o "build/bench/fight.wav" :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      (flet ((int (n v) (dotimes (i n) (write-byte (ldb (byte 8 (* 8 i)) v) o))) (tag (text) (map nil (lambda (c) (write-byte (char-code c) o)) text)))
        (let ((size (* 2 (reduce #'+ blocks :key #'length))))
          (tag "RIFF") (int 4 (+ 36 size)) (tag "WAVEfmt ") (int 4 16) (int 2 1) (int 2 2) (int 4 n:+rate+) (int 4 (* 4 n:+rate+)) (int 2 4) (int 2 16) (tag "data") (int 4 size)
          (dolist (b blocks) (write-sequence (n:octets b) o)))))
    (format t "~a~%Loudness each half second: ~{~a~}~%Loudest sample ~,2f~%" (truename "build/bench/fight.wav")
            (loop while blocks collect (let ((l (loop repeat 15 while blocks maximize (loudness (pop blocks))))) (char " .:-=+*#%@" (min 9 (floor (* 24 l))))))
            (reduce #'max (loop with m = (n:make-mixer* (film fight foe) 0 1) until (n:mixer-done-p m) collect (reduce #'max (n:mix m) :key #'abs))))))
(defun portrait-of (film turn)
  (let ((k::*hull* (make-array 24 :element-type 'single-float :initial-element 0f0)) (s (r:make-surface* 160 150)))
    (k:portrait s film :turn turn) (map 'vector (lambda (p) (logand p #xffffff)) (r:surface-pixels s))))
(defun parts-command ()
  (let ((parts (remove :chip p:+parts+ :key #'p:part-slot)))
    (page "build/bench/parts.png" (loop for part in parts collect (portrait-of (k:portrait-film (p:fit p:+basic+ (p:part-id part))) (if (member (p:part-slot part) '(:boosters :cooler)) 2.4 0)))
          :columns 7 :w 160 :h 150)
    (format t "~{~a ~}~%" (mapcar #'p:part-id parts))
    (page "build/bench/rivals.png" (loop for r in la:+rivals+ collect (portrait-of (k:portrait-film (la:rival-build r) :mood (la:rival-mood r)) 0)) :columns 4 :w 160 :h 150)))
(defun arenas-command (&optional (view "side") (tick "260"))
  (let ((tick (parse-integer tick)))
    (page "build/bench/arenas.png" (coerce (spread (length la:+rivals+) (lambda (i) (let* ((r (nth i la:+rivals+)) (foe (fighter (la:rival-id r))) (us (answer (format nil "tests/answers/~a.lisp" (la:rival-id r)))))
                                                    (picture (film (play us foe 3) foe) tick (view view))))) 'list))
    (format t "In reading order: ~{~a ~}~%" (mapcar #'la:rival-id la:+rivals+))))
(defun golden-pictures ()
  (let* ((busy "(cond ((> (off-aim) 40) (dodge left)) ((< (distance missile) 15) (jump)) (else (circle right))) (when missile (fire right-arm missile)) (unless missile (fire right-arm)) (fire left-shoulder)")
         (film (k:make-film* (s:play (l:parse busy) (fighter-program (fighter "orbit")) 7))) (end (s:fight-end (k:film-fight film))))
    (coerce (spread 12 (lambda (i) (picture film (if (= i 11) end (floor (* i end) 11)) (if (evenp i) :side :chase)))) 'list)))
(defun golden-command (what)
  (let ((path "build/bench/golden.raw") (now (golden-pictures)))
    (if (string= what "save")
        (with-open-file (o path :direction :output :if-exists :supersede :element-type '(unsigned-byte 32))
          (dolist (p now) (write-sequence p o)) (format t "Saved ~d pictures.~%" (length now)))
        (with-open-file (in path :element-type '(unsigned-byte 32))
          (let ((rows '()))
            (loop for p in now for i from 1 for old = (make-array (* +wide+ +tall+)) do
              (read-sequence old in)
              (let* ((diff (map 'vector (lambda (a b) (max (abs (- (ldb (byte 8 16) a) (ldb (byte 8 16) b))) (abs (- (ldb (byte 8 8) a) (ldb (byte 8 8) b))) (abs (- (ldb (byte 8 0) a) (ldb (byte 8 0) b))))) old p))
                     (mean (/ (reduce #'+ diff) (length diff) 1.0)) (off (count-if (lambda (d) (> d 24)) diff)))
                (format t "picture ~2d: mean difference ~,2f, ~,2f% of pixels clearly different~%" i mean (/ (* 100.0 off) (length diff)))
                (when (plusp mean) (setf rows (append rows (list old p (map 'vector (lambda (d) (* #x010101 (min 255 (* 3 d)))) diff)))))))
            (if rows (page "build/bench/golden.png" rows :columns 3 :zoom 1) (format t "Nothing changed.~%")))))))

;;; Marks
(defun a-statement ()
  (let ((n (pick 8 10 12 14 16 18 20 24)) (a (pick 30 45 60 90 110 135 150)) (hot (pick 45 55 65 75 85)) (side (pick "left" "right")))
    (pick (format nil "(circle ~a)" side) "(advance)" "(retreat)" (format nil "(move (+ (bearing rival) ~d))" a) (format nil "(if (> (distance rival) ~d) (advance) (circle ~a))" n side)
          (format nil "(if (> (distance rival) ~d) (advance) (retreat))" n) (format nil "(if (> (distance rival) ~d) (advance) (move (+ (bearing rival) ~d)))" n a)
          (format nil "(when (< (distance wall) ~d) (move (+ (bearing wall) ~d)))" (pick 4 6 8) a)
          "(fire right-arm)" (format nil "(when (< (heat) ~d) (fire right-arm))" hot) (format nil "(when (and (< (heat) ~d) (< (off-aim) ~d)) (fire right-arm))" hot (pick 10 20 30)) (format nil "(when (< (distance rival) ~d) (fire right-arm))" n)
          "(fire left-shoulder)" (format nil "(when (< (heat) ~d) (fire left-shoulder))" hot) (format nil "(when (> (heat) ~d) (vent))" hot) (format nil "(boost ~a)" side) (format nil "(dodge ~a)" side) "(boost rival)" "(jump)"
          (format nil "(when (< (distance missile) ~d) (jump))" n) (format nil "(when (< (distance missile) ~d) (dodge ~a))" n side) (format nil "(when (> (heat) ~d) (move (beyond pillar rival 4)))" hot)
          (format nil "(fire right-arm (spot rival (course rival) (/ (* (speed rival) (distance rival)) ~d)))" (pick 60 81 100 160)))))
(defun nudge (text)
  "TEXT with one of its numbers changed."
  (let ((spots (loop for i from 1 below (length text) when (and (digit-char-p (char text i)) (char= #\Space (char text (1- i)))) collect i)))
    (if (null spots) (a-statement)
        (let ((at (nth (random (length spots)) spots))) (multiple-value-bind (n end) (parse-integer text :start at :junk-allowed t) (format nil "~a~d~a" (subseq text 0 at) (max 0 (+ n (pick -20 -8 -4 -2 -1 1 2 4 8 20))) (subseq text end)))))))
(defun change (genome)
  (destructuring-bind (lines . build) genome
    (loop repeat (pick 1 1 2 3) do
      (let ((at (random (max 1 (length lines)))))
        (case (random 7)
          (0 (setf lines (append (subseq lines 0 at) (list (a-statement)) (subseq lines at))))
          (1 (when (rest lines) (setf lines (append (subseq lines 0 at) (nthcdr (1+ at) lines)))))
          (2 (setf lines (substitute (a-statement) (nth at lines) lines :count 1)))
          ((3 4) (setf lines (substitute (nudge (nth at lines)) (nth at lines) lines :count 1)))
          (t (let ((part (nth (random (length p:+parts+)) p:+parts+))) (setf build (if (eq :chip (p:part-slot part)) (p:fit-chip build (p:part-id part))
                                                                                    (p:fit build (p:part-id part) (let ((slots (remove (p:part-slot part) p:+slots+ :key #'p:slot-kind :test-not #'eq))) (nth (random (length slots)) slots))))))))))
    (cons lines build)))
(defun judge (genome foe)
  "Words, weight and tenths of a second to win for GENOME, and how many of 100 it wins; NIL if it cannot fight or hardly wins."
  (let* ((text (format nil "~{~a~^ ~}" (car genome))) (build (cdr genome)) (program (and (null (p:problem-with build)) (ignore-errors (l:parse text (lambda (w) (p:missing w build)))))))
    (when program
      (let ((me (make-fighter :name "x" :program program :spec (p:spec-of build))) (won 0) (ticks 0))
        (loop for i below 100 for fight = (play me foe (+ 1000 i)) do
          (when (eql 0 (s:fight-winner fight)) (incf won) (incf ticks (s:fight-end fight)))
          (when (or (and (= i 7) (< won 3)) (and (= i 24) (< won 15))) (return-from judge nil)))
        (list (b:word-count text) (p:weight-of build) (round ticks (* 3 (max 1 won))) won)))))
(defun top-forms (text)
  "The forms of TEXT as strings, without its comments."
  (let ((forms '()) (depth 0) (start nil) (text (format nil "~{~a~^ ~}" (mapcar (lambda (line) (subseq line 0 (position #\; line))) (uiop:split-string text :separator '(#\Newline))))))
    (loop for c across text for i from 0 do
      (case c (#\( (when (zerop depth) (setf start i)) (incf depth))
              (#\) (decf depth) (when (and (zerop depth) start) (push (format nil "~{~a~^ ~}" (remove "" (uiop:split-string (subseq text start (1+ i))) :test #'string=)) forms) (setf start nil)))))
    (nreverse forms)))
(defun marks-command (rival &optional (rounds "40") (seed "1"))
  "Evolve the shortest, the lightest and the quickest winner against RIVAL."
  (setf (sb-ext:bytes-consed-between-gcs) (* 200 1024 1024)) ; fights are mostly garbage
  (let* ((foe (fighter rival)) (state (parse-integer seed)) (rounds (parse-integer rounds)) (width 40) (lock (sb-thread:make-mutex)))
    (loop for key in '(0 1 2) for name in '("words" "weight" "tenths") do
      (let ((pool '()))
        (flet ((cost (m) (if (>= (fourth m) 75) (+ (nth key m) (* 0.001 (reduce #'+ (subseq m 0 3)))) (+ 10000 (- 100 (fourth m))))))
          ;; Start from the proofs there are, so that a change to the rules only asks for a short search.
          (dolist (which '("words" "weight" "seconds"))
            (let ((path (format nil "tests/marks/~a-~a.lisp" rival which)))
              (when (probe-file path)
                (multiple-value-bind (text build) (b::parse-card (b:read-text path))
                  (let* ((kid (cons (top-forms text) build)) (m (ignore-errors (judge kid foe))))
                    (when m (push (cons (cons (cost m) m) kid) pool)))))))
          (loop for round below rounds do
            (let* ((*random-state* (sb-ext:seed-random-state (+ (* 1000 state) (* 100 key) round)))
                   (kids (coerce (loop repeat width collect
                           (if (or (< (length pool) 4) (zerop (random 8))) (cons (loop repeat (pick 2 3 4 5) collect (a-statement)) (random-build (mapcar #'p:part-id p:+parts+)))
                               (change (cdr (nth (min (random (length pool)) (random (length pool))) pool))))) 'vector))
                   (marks (spread width (lambda (i) (judge (aref kids i) foe)))))
              (sb-thread:with-mutex (lock)
                (loop for k across kids for m across marks when m do (push (cons (cons (cost m) m) k) pool))
                (setf pool (remove-duplicates pool :key #'cdr :test #'equal :from-end t) pool (sort pool #'< :key #'caar) pool (subseq pool 0 (min 14 (length pool)))))))
          (when pool (destructuring-bind ((cost . m) lines . build) (first pool) (declare (ignore cost))
            (format t "~a ~a ~{~a~^/~} :: ~{~a~^ ~} @ ~{~a~^,~}~%" rival name m lines build) (finish-output))))))))

(let* ((args (rest sb-ext:*posix-argv*)) (command (and args (find-symbol (format nil "~:@(~a~)-COMMAND" (first args)) :defmech.bench))))
  (if command
      (handler-case (apply command (rest args))
        (sb-int:simple-program-error () (write-string *help* *error-output*) (sb-ext:exit :code 2 :abort t)))
      (write-string *help*)))
