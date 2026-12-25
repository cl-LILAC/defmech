;;;; One player at the bench: a program, a rival, the last fight and a place in it.
(defpackage :defmech.session
  (:use :cl) (:local-nicknames (:l :defmech.lang) (:m :defmech.manual) (:s :defmech.sim) (:x :defmech.text)
                               (:p :defmech.parts) (:la :defmech.ladder) (:sp :defmech.space))
  (:export :bench :make-bench :open-bench :bench-text :bench-caret :bench-program :bench-problem
           :bench-problem-at :bench-fight :bench-tick :bench-seed :bench-beaten :bench-rival-text
           :bench-score :renew :card-text :build-of :parse-card :word-count :+worthy+ :bench-made :marks-of :marks-reached :use-mark :bench-short :bench-lost :watch-loss :bench-joined :bench-build :bench-prizes :bench-prized :prizes-seen :bench-quiet :bench-losses :rounds-won :rounds-needed :try-ladder :bench-sweep :bench-whole :+sweep+ :held :best-of :bench-entry
           :bench-owned :rival-id :rival-name :beaten-p :open-p :choose :refit :buildable-p :ready-p :winning-program :use-winner
           :edit :undo :redo :fight :fight-on :new-start :try-many :seek :next-hit :stale-p :rebuilt-p :start-over
           :cards :card-lines :card-folder :make-card :card-name :use-card :card-problem :try-cards :bench-duels :start-league :league-step :league-done-p :league-cards :league-wins :league-total :league-share :+bout+ :now :explain :report :advice :save :read-text :modernise))
(in-package :defmech.session)

(defstruct bench
  (text "" :type string) (caret 0 :type fixnum) (past '()) (future '())
  program problem (problem-at 0)        ; the newest text, or why it cannot run
  (build p:+basic+) (extra '())         ; ids of the parts fitted, and of parts owned without winning them
  programs entry                        ; where the rivals' programs are, and the LADDER:RIVAL being fought
  (losses 0) (best '())                 ; fights lost in a row to this rival. Best results of TRY-MANY, as (id . wins)
  round                                 ; the program, the build and the starts it has won in a row, before the rival gives in
  (marks '())                           ; (id words weight tenths), the least of each that still won most starts
  made                                  ; what the last TRY-MANY came to, as (words weight tenths better...)
  (short 0)                             ; in how many of those starts the program ran out of steps
  lost                                  ; seeds that TRY-MANY did not win
  sweep (whole 0)                       ; TRY-LADDER's last result, and the most rivals one program has beaten
  old                                   ; true if the save is from before the four mounts
  (cards :unread) duels                 ; rivals out of files, and TRY-CARDS's last result
  quiet                                 ; true if the player wants no sound
  prizes prized                         ; parts won and not yet shown to the player, and who from
  rival (rival-text "") fight (tick 0 :type fixnum) (seed 0 :type fixnum)
  joined                                ; tick where a revised program took over
  (beaten '()) score scored directory)  ; SCORED outlives a change of program, to compare with. BEATEN holds the ids of rivals

(defun read-text (path)
  (with-open-file (in path :external-format :utf-8)
    (with-output-to-string (out)
      (loop for line = (read-line in nil) while line do (write-line line out)))))
(defun write-text (path text)
  (ensure-directories-exist path)
  (let ((draft (make-pathname :type "new" :defaults path)))
    (with-open-file (out draft :direction :output :if-exists :supersede :external-format :utf-8)
      (write-string text out))
    (rename-file draft path)))
(defun save-file (bench name) (merge-pathnames name (bench-directory bench)))
(defun rival-id (bench) (la:rival-id (bench-entry bench)))
(defun rival-name (bench) (la:rival-name (bench-entry bench)))
(defun card-id-p (id) (uiop:string-prefix-p "card/" id))
(defun beaten-p (bench &optional (id (rival-id bench)))
  "Has the player won the right to read this program? A card hides nothing."
  (and (or (card-id-p id) (member id (bench-beaten bench) :test #'string=)) t))
(defun open-p (bench rival) (la:open-p rival (bench-beaten bench)))
(defun bench-owned (bench)
  "Every part the player has: the first mech, prizes from beaten rivals, and a maker's part for each mark reached."
  (la:owned (bench-beaten bench)
            (append (bench-extra bench)
                    (loop for (id . marks) in (bench-marks bench) for r = (la:find-rival id) when r append (la:bonus-for r marks)))))
(defun save (bench)
  (when (bench-directory bench)
    (write-text (save-file bench "pilot.lisp") (bench-text bench))
    (write-text (save-file bench "garage.txt")
                (format nil "language 2~%rival ~a~%beaten~{ ~a~}~%build~{ ~a~}~%extra~{ ~a~}~%best~{ ~a~}~%whole ~d~%~@[marks~{ ~a~}~%~]~:[~;sound off~%~]" (rival-id bench) (bench-beaten bench) (bench-build bench) (bench-extra bench) (loop for (id . wins) in (bench-best bench) collect id collect wins) (bench-whole bench) (loop for m in (bench-marks bench) append m) (bench-quiet bench)))))
(defun words-of (line) (remove "" (uiop:split-string line :separator '(#\Space #\Newline #\Return)) :test #'string=))
(defun known-part (id) (find id p:+parts+ :key #'p:part-id :test #'string=))
(defun good-build-p (ids)
  (let ((slots (mapcar (lambda (id) (let ((part (known-part id))) (and part (p:part-slot part)))) ids)) (n (length p:+slots+)))
    (and (<= n (length ids)) (equal (mapcar #'p:slot-kind p:+slots+) (subseq slots 0 n)) (every (lambda (s) (eq s :chip)) (nthcdr n slots))
         (<= (- (length ids) n) (p:sockets ids)))))
(defun build-of (ids)
  "The mech IDS describe, or NIL: every slot in order, or only what differs from the first mech. A mech from before the four mounts is the second kind."
  (cond ((good-build-p ids) ids)
        ((every #'known-part ids) (let ((build (la::build-from ids))) (and (<= (length (p:build-chips build)) (p:sockets build)) build)))))
;;; Programs from before 2026-12-25 had one cannon and one rack. A plain (fire) meant the cannon.
(defun renew (text)
  "TEXT in the present language: the cannon is the right arm and the rack the left shoulder. Comments stay as they are."
  (let ((own (search "(define (launch" text :test #'char-equal)))
    (with-output-to-string (out)
      (loop with at = 0 while (< at (length text)) do
        (let ((c (char text at)))
          (cond ((char= c #\;) (let ((end (or (position #\Newline text :start at) (length text)))) (write-string text out :start at :end end) (setf at end)))
                ((char= c #\()
                 ;; (fire) and (launch), with nothing else inside
                 (let* ((from (position-if-not (lambda (c) (find c " ")) text :start (1+ at))) (word (and from (m:word-at text from)))
                        (after (and word (position-if-not (lambda (c) (find c " ")) text :start (+ from (length word)))))
                        (new (and after (char= #\) (char text after))
                                  (cond ((string-equal word "fire") "(fire right-arm)") ((and (string-equal word "launch") (not own)) "(fire left-shoulder)")))))
                   (cond (new (write-string new out) (setf at (1+ after))) (t (write-char c out) (incf at)))))
                ((find c '(#\Space #\Newline #\Tab #\Return #\))) (write-char c out) (incf at))
                (t (multiple-value-bind (word from) (m:word-at text at)
                     (write-string (cond ((string-equal word "cannon") "right-arm") ((string-equal word "rack") "left-shoulder") (t word)) out)
                     (setf at (+ from (length word)))))))))))
(defun load-garage (bench)
  "Read progress. Anything this version does not know is left out. Return the id of the last rival."
  (let ((path (probe-file (save-file bench "garage.txt"))) (rival nil))
    (setf (bench-old bench) (and path t))
    (when path
      (dolist (line (uiop:split-string (read-text path) :separator '(#\Newline)))
        (destructuring-bind (&optional key . ids) (words-of line)
          (cond ((equal key "rival") (setf rival (first ids)))
                ((equal key "language") (setf (bench-old bench) nil))
                ((equal key "beaten") (setf (bench-beaten bench) (remove-if-not #'la:find-rival ids)))
                ((equal key "extra") (setf (bench-extra bench) (remove-if-not #'known-part ids)))
                ((equal key "whole") (setf (bench-whole bench) (min (length la:+rivals+) (or (parse-integer (or (first ids) "") :junk-allowed t) 0))))
                ((equal key "best")
                 (setf (bench-best bench) (loop for (id wins) on ids by #'cddr for n = (and wins (parse-integer wins :junk-allowed t)) when (and n (<= 0 n 100) (la:find-rival id)) collect (cons id n))))
                ((equal key "marks")
                 (setf (bench-marks bench) (loop for (id . rest) on ids by (lambda (l) (nthcdr 4 l)) for n = (loop for r in rest repeat 3 collect (parse-integer r :junk-allowed t))
                                                 when (and (= 3 (length n)) (every (lambda (x) (and x (<= 0 x 99999))) n) (la:find-rival id)) collect (cons id n))))
                ((equal key "sound") (setf (bench-quiet bench) (equal ids '("off"))))
                ((equal key "build") (let ((build (build-of ids))) (when build (setf (bench-build bench) build))))))))
    rival))
(defun equip-for (bench text)
  "Give the mech of a player from before the garage whatever parts TEXT needs."
  (let* ((needed (remove-duplicates
                  (loop with at = 0 while (< at (length text))
                        append (multiple-value-bind (word from) (m:word-at text at)
                                 (setf at (if word (+ from (length word) 1) (1+ at)))
                                 (and word (or (l:word-kind word) (l:definition word)) (remove-if-not #'p:givers (l:needs word)))))
                  :test #'string-equal))
         (build (bench-build bench)))
    ;; Something to shoot with, where the program expects it.
    (when (search "left-shoulder" text) (setf build (p:fit build "missile" :left-shoulder)))
    (flet ((serves (part) (remove-if-not (lambda (w) (member w (p:part-words part) :test #'string-equal)) needed)))
      (let ((chips (remove-if-not #'serves (p:parts-for :chip))))
        (dolist (slot (set-difference p:+slots+ (cons :computer p:+mounts+)))
          (let ((words (remove-if-not (lambda (w) (some (lambda (g) (eq slot (p:part-slot g))) (p:givers w))) needed)))
            (when words (setf build (p:fit build (p:part-id (find (length words) (p:parts-for slot) :key (lambda (part) (length (serves part))))))))))
        (when (or chips (> (length text) 400))
          (setf build (p:fit build (p:part-id (find-if (lambda (c) (<= (max 2 (length chips)) (getf (p:part-facts c) :sockets))) (sort (remove-if #'p:part-maker (p:parts-for :computer)) #'< :key (lambda (c) (getf (p:part-facts c) :sockets))))))))
        (dolist (c chips) (setf build (p:fit-chip build (p:part-id c))))))
    (setf (bench-extra bench) (set-difference build p:+basic+ :test #'string=) (bench-build bench) build)))

;; Programs saved before 2026-12-23 used bare readings, like distance. They were kept in
;; program.lisp, which is left as it was.
(defparameter +old-words+
  '(("distance" . "(distance rival)") ("off-aim" . "(off-aim)") ("heat" . "(heat)") ("armor" . "(armor)")
    ("missile" . "(distance missile)") ("rival-heat" . "(heat rival)")))
(defun modernise (text)
  "Rewrite an old program in the present language. Comments stay as they are."
  (with-output-to-string (out)
    (loop with at = 0 while (< at (length text)) do
      (let ((c (char text at)))
        (cond ((char= c #\;) (let ((end (or (position #\Newline text :start at) (length text)))) (write-string text out :start at :end end) (setf at end)))
              ((find c '(#\Space #\Newline #\Tab #\( #\))) (write-char c out) (incf at))
              (t (multiple-value-bind (word from) (m:word-at text at)
                   (write-string (or (cdr (assoc word +old-words+ :test #'string-equal)) word) out)
                   (setf at (+ from (length word))))))))))
(defun saved-text (bench)
  (let ((new (probe-file (save-file bench "pilot.lisp"))) (old (probe-file (save-file bench "program.lisp"))))
    (cond (new (read-text new)) (old (renew (modernise (read-text old)))))))

(defun check-text (bench)
  (handler-case (setf (bench-program bench) (l:parse (bench-text bench) (lambda (w) (p:missing w (bench-build bench)))) (bench-problem bench) nil)
    (l:pilot-error (e)
      (setf (bench-program bench) nil (bench-problem bench) (l:pilot-error-text e)
            (bench-problem-at bench) (l:pilot-error-start e)))))

;;; Cards. A card is a file with a mech on it: its parts on the first line, then its
;;; program. Winners are saved the same way. Anyone's card can be put in the folder.
(defun parse-card (text)
  "The program and the build on a card, or NIL."
  (let* ((end (or (position #\Newline text) (length text))) (line (string-left-trim "; " (subseq text 0 end)))
         (old (uiop:string-prefix-p "parts:" line))) ; from before the four mounts
    (when (or old (uiop:string-prefix-p "mech:" line))
      (let ((build (build-of (words-of (subseq line (1+ (position #\: line)))))) (rest (subseq text (min (length text) (1+ end)))))
        (when build (values (if old (renew rest) rest) build))))))
(defun card-text (build text) "A mech as a file." (format nil ";mech:~{ ~a~}~%~a" build text))
(defun card-problem (card)
  "Why CARD cannot fight, or NIL."
  (or (let ((p (p:problem-with (la:rival-build card)))) (and p (format nil "It is ~a" p)))
      (handler-case (progn (l:parse (la:rival-text card) (lambda (w) (p:missing w (la:rival-build card)))) nil)
        (l:pilot-error (e) (l:pilot-error-text e)))))
(defun card-lines (card) "The comments that open CARD's program."
  (or (loop for line in (uiop:split-string (la:rival-text card) :separator '(#\Newline)) while (eql 0 (position #\; line)) collect (string-left-trim "; " line)) (list "")))
(defun card-folder (bench) "Where cards are kept, as a player would type it."
  (let ((path (if (bench-directory bench) (uiop:native-namestring (merge-pathnames "cards/" (bench-directory bench))) "nowhere")) (home (uiop:native-namestring (user-homedir-pathname))))
    (if (uiop:string-prefix-p home path) (format nil "~~/~a" (subseq path (length home))) path)))
(defun load-cards (bench)
  (when (bench-directory bench)
    (loop for path in (sort (directory (merge-pathnames "cards/*.lisp" (bench-directory bench))) #'string< :key #'namestring) repeat 200
          for card = (ignore-errors     ; not text, or gone again
                      (when (< (with-open-file (in path :element-type '(unsigned-byte 8)) (file-length in)) 40000)
                        (multiple-value-bind (text build) (parse-card (read-text path)) (and text (la:make-card (slug (pathname-name path) 6 28) build text)))))
          when card collect card)))
(defun cards (bench &optional again)
  "Every card in the player's folder. AGAIN looks at the folder anew."
  (when (or again (eq :unread (bench-cards bench))) (setf (bench-cards bench) (load-cards bench)))
  (bench-cards bench))
(defun slug (text &optional (most 3) (long 20))
  "At most MOST words of TEXT, fit for a file name."
  (let* ((end (or (position-if (lambda (c) (find c ",.:;!?")) text) (length text)))
         (words (remove "" (uiop:split-string (map 'string (lambda (c) (if (and (alphanumericp c) (< (char-code c) 128)) (char-downcase c) #\Space)) (subseq text 0 end)) :separator " ") :test #'string=))
         (name (format nil "~{~a~^-~}" (subseq words 0 (min most (length words))))))
    (if (string= name "") "mech" (subseq name 0 (min long (length name))))))
(defun card-name (bench) "What a card made now would be called: the first words of the program's first comment."
  (let* ((text (bench-text bench)) (at (position #\; text))) (slug (if at (string-left-trim "; " (subseq text at (position #\Newline text :start at))) ""))))
(defun make-card (bench)
  "Put the present mech on a card. No card is ever written over. Return it, or the one that is already the same."
  (when (and (ready-p bench) (bench-directory bench))
    (let ((name (card-name bench)) (build (bench-build bench)) (text (bench-text bench)))
      (or (find-if (lambda (c) (and (equal build (la:rival-build c)) (string= (string-right-trim '(#\Newline) text) (string-right-trim '(#\Newline) (la:rival-text c))))) (cards bench t))
          (let ((free (loop for n from 1 for try = (if (= n 1) name (format nil "~a-~d" name n))
                            unless (probe-file (save-file bench (format nil "cards/~a.lisp" try))) return try)))
            (write-text (save-file bench (format nil "cards/~a.lisp" free)) (card-text build text))
            (find (format nil "card/~a" free) (cards bench t) :key #'la:rival-id :test #'string=))))))
(defun use-card (bench card)
  "Load CARD's program, and its parts if the player has them all. Return the parts that are missing."
  (let ((missing (set-difference (la:rival-build card) (bench-owned bench) :test #'string=)))
    (unless missing (setf (bench-build bench) (copy-list (la:rival-build card))))
    (edit bench (la:rival-text card) 0) (check-text bench)
    missing))
(defun entry-of (bench id) (if (card-id-p id) (find id (cards bench) :key #'la:rival-id :test #'string=) (la:find-rival id)))
(defun text-of (bench entry) (or (la:rival-text entry) (read-text (merge-pathnames (format nil "~a.lisp" (la:rival-id entry)) (bench-programs bench)))))

(defun choose (bench id)
  "Face the rival ID. The program and the build stay as they are."
  (let* ((entry (entry-of bench id)) (text (text-of bench entry)))
    (setf (bench-entry bench) entry (bench-rival-text bench) text (bench-rival bench) (l:parse text) (bench-score bench) nil (bench-scored bench) nil (bench-seed bench) 0 (bench-losses bench) 0 (bench-round bench) nil)))
(defun open-bench (&key starter programs directory)
  "STARTER is program text and PROGRAMS the directory of the rivals'. DIRECTORY holds the
player's save, or NIL to keep nothing."
  (let* ((bench (make-bench :programs programs :directory directory)) (saved (and directory (saved-text bench))) (last nil) (converted nil))
    (setf (bench-text bench) (or saved starter))
    (when directory
      (cond ((probe-file (save-file bench "garage.txt"))
             (setf last (load-garage bench))
             (when (and saved (bench-old bench))
               ;; A save from before the four mounts. Keep it as it was, and go on in the present language.
               (unless (probe-file (save-file bench "before-mounts/garage.txt"))
                 (write-text (save-file bench "before-mounts/pilot.lisp") saved) (write-text (save-file bench "before-mounts/garage.txt") (read-text (save-file bench "garage.txt"))))
               (setf (bench-text bench) (renew saved) converted t)))
            (saved (when (probe-file (save-file bench "beaten.txt")) (setf (bench-beaten bench) (list "orbit")))
                   (setf (bench-text bench) (renew saved))
                   (equip-for bench (bench-text bench)))))
    (let ((entry (and last (entry-of bench last)))) (choose bench (if (and entry (open-p bench entry) (not (and (la:card-p entry) (card-problem entry)))) last "orbit")))
    (check-text bench)
    (or (fight bench)
        ;; The saved program does not run. Show the first one losing until it does.
        (setf (bench-fight bench) (play-from bench (l:parse starter) p:+basic+)))
    (when converted (save bench))
    bench))
(defun specs (bench &optional (build (bench-build bench))) (list (p:spec-of build) (p:spec-of (la:rival-build (bench-entry bench)))))
(defun pillars (bench) (sp:arena-pillars (la:rival-arena (bench-entry bench))))
(defun play-from (bench program build) (s:play program (bench-rival bench) (bench-seed bench) :specs (specs bench build) :pillars (pillars bench)))
(defun buildable-p (bench) "Why the mech cannot fight as it is built, or NIL." (p:problem-with (bench-build bench)))
(defun refit (bench id &optional slot)
  "Fit the part or chip ID, if the player has it, in SLOT if that is given. Taking away a part can leave words nobody provides."
  (when (member id (bench-owned bench) :test #'string=)
    (setf (bench-build bench) (if (eq :chip (p:part-slot (p:find-part id))) (p:fit-chip (bench-build bench) id) (p:fit (bench-build bench) id slot))
          (bench-score bench) nil (bench-sweep bench) nil (bench-duels bench) nil)
    (check-text bench)))
(defun ready-p (bench) (and (bench-program bench) (null (buildable-p bench))))

(defun edit (bench text caret)
  (unless (string= text (bench-text bench))
    (push (cons (bench-text bench) (bench-caret bench)) (bench-past bench))
    (setf (bench-future bench) nil (bench-text bench) text (bench-score bench) nil (bench-sweep bench) nil (bench-duels bench) nil)
    (check-text bench))
  (setf (bench-caret bench) (max 0 (min caret (length text)))))
(defun travel (bench from to)
  (when from
    (setf (bench-text bench) (car (first from)) (bench-caret bench) (cdr (first from))
          (bench-past bench) (first to) (bench-future bench) (second to) (bench-score bench) nil (bench-sweep bench) nil (bench-duels bench) nil)
    (check-text bench)))
(defun undo (bench)
  (travel bench (bench-past bench)
          (list (rest (bench-past bench))
                (cons (cons (bench-text bench) (bench-caret bench)) (bench-future bench)))))
(defun redo (bench)
  (travel bench (bench-future bench)
          (list (cons (cons (bench-text bench) (bench-caret bench)) (bench-past bench))
                (rest (bench-future bench)))))
(defun start-over (bench text) (edit bench text 0))

(defun winner-file (id) (format nil "winners/~a.lisp" id))
(defun winning-program (bench &optional (id (rival-id bench)))
  "The text and build that last beat ID, or NIL."
  (let ((path (and (bench-directory bench) (probe-file (save-file bench (winner-file id))))))
    (when path
      (multiple-value-bind (text build) (parse-card (read-text path)) (and text (values text build))))))
(defun use-winner (bench)
  "Go back to the program and parts that beat this rival."
  (multiple-value-bind (text build) (winning-program bench)
    (when text (setf (bench-build bench) build) (edit bench text 0) (check-text bench) t)))
(defparameter +rounds+ #(2 2 2 3 3 4) "Starts one program has to win in a row to beat a rival, for each group. Fewer could be luck.")
(defun rounds-needed (bench) (aref +rounds+ (la:rival-group (bench-entry bench))))
(defun rounds-won (bench) (length (third (bench-round bench))))
(defun count-round (bench fight)
  "Note the result of a whole FIGHT. True if the rival gives in."
  (destructuring-bind (&optional text build starts) (bench-round bench)
    (let ((now (l:program-source (aref (s:fight-programs fight) 0))))
      (setf (bench-round bench)
            (and (eql 0 (s:fight-winner fight))
                 (list now (bench-build bench) (if (and (equal text now) (equal build (bench-build bench))) (adjoin (bench-seed bench) starts) (list (bench-seed bench))))))
      (>= (rounds-won bench) (rounds-needed bench)))))
(defun finish (bench fight)
  (setf (bench-fight bench) fight)
  ;; A win joined halfway is practice. Whole fights earn the rival's program and parts.
  (when (and (null (bench-joined bench)) (or (count-round bench fight) (and (beaten-p bench) (eql 0 (s:fight-winner fight)))))
    (unless (beaten-p bench)
      (let ((had (bench-owned bench)))
        (setf (bench-beaten bench) (append (bench-beaten bench) (list (rival-id bench)))
              (bench-prized bench) (bench-entry bench)
              (bench-prizes bench) (append (bench-prizes bench) (set-difference (la:rival-prizes (bench-entry bench)) had :test #'string=)))))
    (setf (bench-losses bench) 0)
    (when (and (bench-directory bench) (not (la:card-p (bench-entry bench))))
      (write-text (save-file bench (winner-file (rival-id bench))) (card-text (bench-build bench) (l:program-source (aref (s:fight-programs fight) 0))))))
  (when (and (eql 1 (s:fight-winner fight)) (null (bench-joined bench))) (incf (bench-losses bench)))
  (save bench)
  fight)
(defun prizes-seen (bench) (setf (bench-prizes bench) nil))
(defun fight (bench)
  "Fight from the beginning with the current text and parts."
  (when (ready-p bench)
    (setf (bench-tick bench) 0 (bench-joined bench) nil)
    (finish bench (play-from bench (bench-program bench) (bench-build bench)))))
(defun fight-on (bench)
  "Keep what happened up to now and let the current text take over. The parts stay as they were."
  (when (and (ready-p bench) (bench-fight bench) (not (rebuilt-p bench)))
    (let ((tick (min (bench-tick bench) (1- (s:fight-end (bench-fight bench))))))
      (setf (bench-joined bench) (if (zerop tick) nil tick) (bench-tick bench) tick)
      (finish bench (s:resume (bench-fight bench) tick (bench-program bench))))))
(defun new-start (bench)
  (when (ready-p bench) (incf (bench-seed bench)) (fight bench)))
(defun best-of (bench id) "The most of 100 starts the player ever won against the rival ID, or NIL." (cdr (assoc id (bench-best bench) :test #'string=)))

;;; Marks. A beaten rival can be beaten again with fewer words, less weight or in less time.
(defconstant +worthy+ 75 "Of 100 starts, the wins it takes to set a mark.")
(defparameter +mark-files+ '("words" "weight" "seconds"))
(defun word-count (text)
  "The words and numbers in TEXT. Brackets and comments are free."
  (let ((count 0) (inside nil) (comment nil))
    (loop for c across text do
      (cond (comment (when (char= c #\Newline) (setf comment nil)))
            ((char= c #\;) (setf comment t inside nil))
            ((find c '(#\Space #\Newline #\Tab #\Return #\( #\))) (setf inside nil))
            ((not inside) (setf inside t) (incf count))))
    count))
(defun marks-of (bench id) "The player's (words weight tenths) against ID, or NIL." (cdr (assoc id (bench-marks bench) :test #'string=)))
(defun marks-reached (bench)
  (loop for r in la:+rivals+ sum (count t (mapcar (lambda (mine target) (<= mine target)) (marks-of bench (la:rival-id r)) (la:rival-targets r)))))
(defun mark-file (id which) (format nil "marks/~a-~a.lisp" id (nth which +mark-files+)))
(defun make-marks (bench wins ticks)
  "Keep what the present mech did better than any before. Return its three numbers and which of them are new marks."
  (let ((id (rival-id bench)))
    (when (and (>= wins +worthy+) (not (card-id-p id)))
      (let* ((now (list (word-count (bench-text bench)) (p:weight-of (bench-build bench)) (round ticks 3))) (old (marks-of bench id)) (better (mapcar (lambda (a b) (or (null b) (< a b))) now (or old '(nil nil nil)))))
        (when (some #'identity better)
          (setf (bench-marks bench) (acons id (if old (mapcar #'min now old) now) (remove id (bench-marks bench) :key #'car :test #'string=)))
          (when (bench-directory bench)
            (loop for b in better for which from 0 when b do (write-text (save-file bench (mark-file id which)) (card-text (bench-build bench) (bench-text bench)))))
          (save bench))
        (append now better)))))
(defun use-mark (bench id which)
  "Load the program and parts that set a mark, if they were kept."
  (let ((path (and (bench-directory bench) (probe-file (save-file bench (mark-file id which))))))
    (when path
      (multiple-value-bind (text build) (parse-card (read-text path))
        (when text (setf (bench-build bench) build) (edit bench text 0) (check-text bench) t)))))
(defun try-many (bench)
  "Fight from 100 other starts and remember (wins losses draws armor-left)."
  (when (ready-p bench)
    (let* ((score (multiple-value-list (s:series (bench-program bench) (bench-rival bench) 100 :from 1000 :specs (specs bench) :pillars (pillars bench)))) (id (rival-id bench)))
      (setf (bench-lost bench) (fifth score) (bench-short bench) (sixth score) (bench-made bench) (make-marks bench (first score) (seventh score)) score (subseq score 0 4))
      (when (> (first score) (or (best-of bench id) 0))
        (setf (bench-best bench) (acons id (first score) (remove id (bench-best bench) :key #'car :test #'string=)))
        (save bench))
      ;; After these come the wins and the armor of the try before this one, to compare with.
      (setf (bench-score bench) (append score (bench-scored bench)) (bench-scored bench) (list (first score) (fourth score)))
      (bench-score bench))))

(defun watch-loss (bench)
  "Fight from a start that TRY-MANY did not win. Each call takes the next one."
  (when (and (ready-p bench) (bench-lost bench))
    (let ((seed (pop (bench-lost bench))))
      (setf (bench-lost bench) (append (bench-lost bench) (list seed)) (bench-seed bench) seed)
      (fight bench))))
(defconstant +sweep+ 20 "Starts against each rival in TRY-LADDER.")
(defun held (sweep) "How many rivals lost most of their starts." (count-if (lambda (r) (> (* 2 (cdr r)) +sweep+)) sweep))
(defun duel (bench r)
  "Wins, losses and draws of the present program and mech against R."
  (s:series (bench-program bench) (l:parse (text-of bench r)) +sweep+
            :from 2000 :specs (list (p:spec-of (bench-build bench)) (p:spec-of (la:rival-build r))) :pillars (sp:arena-pillars (la:rival-arena r))))
(defun against (bench rivals)
  "The present program and mech against each of RIVALS, as (id . wins)."
  (loop for r in rivals collect (cons (la:rival-id r) (values (duel bench r)))))
(defun try-cards (bench)
  (when (ready-p bench) (setf (bench-duels bench)
                                     (loop for c in (remove-if #'card-problem (cards bench))
                                           collect (cons (la:rival-id c) (subseq (multiple-value-list (duel bench c)) 0 3))))))

;;; The league: every card against every other. It is played one fight at a time, so that a
;;; window can go on painting in between.
(defconstant +bout+ 20 "Starts for each pair in the league.")
(defparameter +stages+ '("yard" "gate" "flat" "ring" "grove" "spine"))
(defstruct league (cards #() :type simple-vector) programs specs wins (pairs '()) (start 0 :type fixnum) (played 0 :type fixnum) (all 0 :type fixnum))
(defun start-league (bench)
  "A league of the first twelve cards that can fight, or NIL if there are not two."
  (let* ((cards (remove-if #'card-problem (cards bench))) (cards (coerce (subseq cards 0 (min 12 (length cards))) 'simple-vector)) (n (length cards)))
    (when (> n 1)
      (let ((pairs (loop for a below n append (loop for b from (1+ a) below n collect (cons a b)))))
        (make-league :cards cards :programs (map 'vector (lambda (c) (l:parse (la:rival-text c))) cards) :specs (map 'vector (lambda (c) (p:spec-of (la:rival-build c))) cards)
                     :wins (make-array (list n n) :initial-element 0) :pairs pairs :all (* +bout+ (length pairs)))))))
(defun league-done-p (league) (null (league-pairs league)))
(defun league-share (league) (/ (league-played league) (league-all league)))
(defun league-step (league)
  "Play one fight. The arena changes from start to start and so does the side, so nobody has a home."
  (unless (league-done-p league)
    (destructuring-bind (a . b) (first (league-pairs league))
      (let* ((start (league-start league)) (swap (oddp start)) (one (if swap b a)) (two (if swap a b))
             (fight (s:play (aref (league-programs league) one) (aref (league-programs league) two) (+ 3000 start) :specs (list (aref (league-specs league) one) (aref (league-specs league) two))
                            :pillars (sp:arena-pillars (nth (mod (floor start 2) 6) +stages+)))))
        (case (s:fight-winner fight) (0 (incf (aref (league-wins league) one two))) (1 (incf (aref (league-wins league) two one))))
        (incf (league-played league))
        (when (= (incf (league-start league)) +bout+) (setf (league-start league) 0) (pop (league-pairs league)))))))
(defun league-total (league card) "Fights CARD has won." (loop for other below (length (league-cards league)) sum (aref (league-wins league) card other)))
(defun try-ladder (bench)
  "Send the present program and mech against every rival beaten so far. Remember (id . wins) for each."
  (when (ready-p bench)
    (setf (bench-sweep bench) (against bench (remove-if-not (lambda (r) (beaten-p bench (la:rival-id r))) la:+rivals+)))
    (when (> (held (bench-sweep bench)) (bench-whole bench)) (setf (bench-whole bench) (held (bench-sweep bench))) (save bench))
    (bench-sweep bench)))

(defun now (bench) (s:frame-at (bench-fight bench) (bench-tick bench)))
(defun seek (bench tick)
  (setf (bench-tick bench) (max 0 (min tick (s:fight-end (bench-fight bench))))))
(defun next-hit (bench direction)
  "Go to the next moment the player was hurt or overheated."
  (loop with fight = (bench-fight bench)
        for tick = (+ (bench-tick bench) direction) then (+ tick direction)
        while (<= 0 tick (s:fight-end fight))
        when (some (lambda (e) (and (eql 0 (s:event-who e)) (member (s:event-kind e) '(:hit :blast :overheat))))
                   (s:frame-events (s:frame-at fight tick)))
          return (seek bench tick)))
(defun stale-p (bench)
  "True if the text has changed since the fight on screen."
  (string/= (bench-text bench) (l:program-source (aref (s:fight-programs (bench-fight bench)) 0))))
(defun rebuilt-p (bench)
  "True if the parts have changed since the fight on screen."
  (not (equal (bench-build bench) (p:spec-build (s:mech-spec (aref (s:frame-mechs (s:frame-at (bench-fight bench) 0)) 0))))))

(defun explain (order)
  "An order as the program wrote it and the test behind it, as two strings."
  (destructuring-bind (&optional test . failed) (first (l:reasons order))
    (values (l:node-text (l:shown-node order))
            (cond ((null test) nil)
                  ((eq :constant (l:node-kind test)) "nothing above applied")
                  (failed (format nil "not ~a" (l:node-text test)))
                  (t (l:node-text test))))))

(defun reach-of (mech)
  "How far MECH's cannon carries, in metres."
  (loop for gun across (p:spec-mounts (s:mech-spec mech))
        when (and gun (eq :shell (p:weapon-kind gun))) maximize (floor (* (p:weapon-speed gun) (p:weapon-life gun)) 1000) into reach
        finally (return (or reach 0))))
(defun idle-orders (fight)
  "The player's own forms that give an order but never had one carried out, in the order they are written."
  (let ((program (aref (s:fight-programs fight) 0)) (used (make-hash-table :test #'eq)))
    (loop for f across (s:fight-frames fight) for orders = (aref (s:frame-orders f) 0)
          do (when orders (dolist (o (l:orders-list orders)) (dolist (n (l:trace-of o)) (setf (gethash n used) t)))))
    (loop for n across (l:program-nodes program)
          for text = (if (member (l:node-kind n) '(:prim :call)) (l:node-text n) "")
          when (and (plusp (length text)) (char= #\( (char text 0)) (not (gethash n used))
                    (intersection (l:needs (subseq text 1 (or (position-if (lambda (c) (find c " ()")) text :start 1) (length text)))) '("move" "turn" "boost" "fire" "vent") :test #'string=))
            collect (let ((flat (format nil "~{~a~^ ~}" (words-of text)))) (format nil "~a on line ~d" (if (> (length flat) 40) (concatenate 'string (subseq flat 0 37) "...") flat) (1+ (count #\Newline (l:program-source program) :end (l:node-start n))))))))
(defun ending (fight)
  "Why the fight ended, unless one mech simply beat the other."
  (let* ((mechs (s:frame-mechs (s:frame-at fight (s:fight-end fight)))) (mine (s:mech-armor (aref mechs 0))) (theirs (s:mech-armor (aref mechs 1))))
    (cond ((and (plusp mine) (plusp theirs))
           (format nil "Time ran out after ~d s. ~a" (round (s:fight-end fight) s:+rate+)
                   (case (s:fight-winner fight) (0 "You were hurt less, so you win.") (1 "Your rival was hurt less, so it wins.") (t "You were both hurt as much, so it is a draw."))))
          ((not (or (plusp mine) (plusp theirs))) "You both went down in the same moment, so it is a draw."))))
(defun advice (bench)
  "One sentence about a part that would have helped in the fight on screen, or NIL. Only parts the player has, or can win now."
  (let* ((fight (bench-fight bench)) (me (aref (s:frame-mechs (s:frame-at fight 0)) 0)) (build (p:spec-build (s:mech-spec me)))
         (boiled 0) (stalled 0) (hurt 0) (behind 0) (covered 0) (fired 0) (missiles 0) (mines 0))
    (when (and build (not (eql 0 (s:fight-winner fight))))
      (loop for f across (s:fight-frames fight) for orders = (aref (s:frame-orders f) 0) do
        (when (and orders (l:orders-stalled orders)) (incf stalled))
        (dolist (e (s:frame-events f))
          (when (eql 0 (s:event-who e))
            (case (s:event-kind e)
              (:overheat (incf boiled)) (:cover (incf covered)) (:fire (incf fired))
              ((:hit :blast) (incf hurt) (when (s:event-rear e) (incf behind))
               (case (s:event-weapon e) (:missile (incf missiles (s:event-amount e))) (:mine (incf mines (s:event-amount e)))))))))
      (flet ((has (&rest ids) (intersection ids build :test #'string=))
             (offer (id why does)
               (let* ((owned (member id (bench-owned bench) :test #'string=)) (name (p:part-name (p:find-part id)))
                      (old (p:build-part build (p:part-slot (p:find-part id))))
                      (gone (remove-if (lambda (w) (member w (p:part-words (p:find-part id)) :test #'string=)) (p:part-words old)))
                      (from (find-if (lambda (r) (and (member id (la:rival-prizes r) :test #'string=) (open-p bench r))) la:+rivals+)))
                 (when (or owned from)
                   (return-from advice (format nil "~a ~a ~a ~a. ~a~@[ It takes the place of your ~a.~]" why (if (find (char name 0) "AEIOU") "An" "A") name does
                                               (if owned "You have one in the garage." (format nil "~a has one to win." (la:rival-name from)))
                                               (and gone (format nil "~a, so you lose ~{~a~^ and ~}" (p:part-name old) (subseq gone 0 (min 2 (length gone)))))))))))
        (declare (ftype function offer))
        (macrolet ((offers (test why does &rest ids) `(when ,test (dolist (id ',ids) (offer id ,why ,does)))))
          (when (> stalled 10)
            (let ((bigger (find-if (lambda (c) (> (p:fact c :steps) (p:fact (p:build-part build :computer) :steps))) (p:parts-for :computer))))
              (when bigger (offer (p:part-id bigger) "Your program needs more steps than your computer has." "gives it more"))))
          (offers (and (>= boiled 2) (has "fan")) "You keep overheating. Look at (heat) before you fire, or cool faster." "helps" "fins" "flush")
          (offers (and (>= missiles 24) (notany (lambda (id) (member "missile" (p:part-words (p:find-part id)) :test #'string=)) build)) "Your radar cannot hear missiles, so your program cannot dodge them." "can" "hound")
          (offers (and (>= mines 30) (notany (lambda (id) (member "mine" (p:part-words (p:find-part id)) :test #'string=)) build)) "Your radar cannot see mines, so your program cannot walk round them." "can" "hound")
          (offers (and (>= behind 4) (> (* 5 behind) (* 2 hurt)) (not (has "turtle"))) "Your back is thin, and it often shows." "is as thick behind as in front" "turtle")
          (offers (and (>= covered 8) (> (* 4 covered) fired) (not (has "bat" "oracle"))) "Many of your shots hit pillars, and your radar cannot tell." "knows when the way is clear" "bat"))
        nil))))
(defun report (fight)
  "What decided the fight, as a list of short sentences about the player."
  (let ((shots 0) (landed 0) (hurt 0) (behind 0) (boiled 0) (stalled 0) (stopped 0) (puzzles 0) (puzzle nil) (covered 0) (reach 0) (drift 0) (stall nil) (volleys 0) (caught 0) (near 0) (shells 0) (theirs 0) (ours 0) (dealt 0)
        (harm (list :shell 0 :missile 0 :mine 0)) (lost '()))
    (loop for f across (s:fight-frames fight) for tick from 0
          for orders = (aref (s:frame-orders f) 0) for (me foe) = (coerce (s:frame-mechs f) 'list)
          do (when (zerop theirs) (setf theirs (reach-of foe) ours (reach-of me)))
             (when (and orders (l:orders-stalled orders)) (incf stalled) (unless stall (setf stall (l:orders-stalled orders))))
             (when (and orders (l:orders-puzzle orders)) (incf puzzles) (unless puzzle (setf puzzle (l:orders-puzzle orders))))
             (dolist (e (s:frame-events f))
               (let ((mine (eql 0 (s:event-who e))))
                 (case (s:event-kind e)
                   (:intercept (when mine (incf stopped)))
                   (:cover (when mine (incf covered)))
                   ((:fire :launch)
                    ;; Every pellet counts, since every pellet can hit.
                    (when mine
                      (let ((weapon (p:spec-mount (s:mech-spec me) (s:event-mount e)))) (incf shots (p:weapon-count weapon)))
                      (let* ((dx (- (s:mech-x foe) (s:mech-x me))) (dy (- (s:mech-y foe) (s:mech-y me))) (gap (max 1 (sp:len dx dy))))
                        (incf volleys) (incf reach (floor gap 1000))
                        ;; How fast the rival was crossing the line of fire, in metres a second
                        (incf drift (floor (* 30 (abs (- (* dx (s:mech-vy foe)) (* dy (s:mech-vx foe))))) (* 1000 gap))))))
                   ((:hit :blast)
                    (when (and mine (eq :shell (s:event-weapon e)))
                      (incf shells) (incf near (floor (sp:len (- (s:mech-x foe) (s:mech-x me)) (- (s:mech-y foe) (s:mech-y me))) 1000)))
                    (unless mine (incf dealt (s:event-amount e)))
                    (cond (mine (incf hurt) (when (s:event-rear e) (incf behind)) (incf (getf harm (s:event-weapon e) 0) (s:event-amount e)))
                          ((eq :mine (s:event-weapon e)) (incf caught))
                          (t (incf landed))))
                   (:lost (push (list mine (s:event-place e) tick (let ((build (p:spec-build (s:mech-spec (if mine me foe))))) (and build (< (s:event-place e) 4) (p:part-name (p:build-part build (nth (s:event-place e) p:+mounts+)))))) lost))
                   (:overheat (when mine (incf boiled)))))))
    (remove nil
            (append (list (when (plusp stalled) (format nil "Your program ran out of steps on ~d tick~:p, in ~a." stalled (let ((text (l:node-text stall))) (if (> (length text) 40) (concatenate 'string (subseq text 0 37) "...") text))))
                  (if (zerop shots) "You never fired." (format nil "~d of your ~d shots hit~@[ for ~d armor~]~:[.~;, fired from about ~d m away.~]" landed shots (and (plusp dealt) dealt) (and (plusp volleys) (< landed (* 0.6 shots))) (and (plusp volleys) (round reach volleys))))
                  (when (and (plusp volleys) (< landed (* 0.4 shots)) (>= (round drift volleys) 4) (not (eql 0 (s:fight-winner fight))))
                    (format nil "Your rival was crossing your line of fire at ~d m a second, so the shells passed behind it. Get closer, move along with it, or aim about ~d m ahead of it with spot." (round drift volleys) (max 1 (round (* (/ drift volleys) (/ reach volleys)) 81))))
                  (when (plusp covered) (format nil "~d hit a pillar instead." covered))
                  (format nil "You were hit ~d time~:p~[~:;, ~:*~d from behind~]." hurt behind)
                  (when (plusp shells)
                    (format nil "Its shells hit you from about ~d m away.~@[ They only reach ~d m, and yours reach ~d.~]" (round near shells) (and (< (* 3 theirs) (* 2 ours)) theirs) ours))
                  (let ((shells (getf harm :shell)) (missiles (getf harm :missile)) (mines (getf harm :mine)))
                    (when (plusp (+ missiles mines))
                      (format nil "You lost ~{~a~^, ~}." (remove nil (list (when (plusp shells) (format nil "~d armor to shells" shells)) (when (plusp missiles) (format nil "~d to missiles" missiles)) (when (plusp mines) (format nil "~d to mines" mines)))))))
                  (when (plusp stopped) (format nil "You shot down ~d missile~:p." stopped))
                  (when (plusp caught) (format nil "~d of your mines went off under it." caught))
                  (when puzzle
                    (format nil "~a ~a. That happened on ~d tick~:p." (l:node-text (car puzzle)) (cdr puzzle) puzzles))
                  (when (plusp boiled) (format nil "You overheated ~d time~:p." boiled))
                  (ending fight)
                  (let ((idle (idle-orders fight)))
                    (when idle (format nil "~{~a~^ and ~} never did anything." (subseq idle 0 (min 2 (length idle))))))
)
                    ;; What was shot off, in the order it happened.
                    (loop for (mine place tick held) in (reverse lost)
                          collect (let ((name (substitute #\Space #\- (string-downcase (nth place p:+places+)))) (held (and held (not (search "Empty" held)) (string-downcase held))))
                                    (cond ((and mine (= place 4)) (format nil "Your legs were wrecked after ~d s. From then on you could only crawl." (floor tick 30)))
                                          (mine (format nil "Your ~a was shot off after ~d s~@[, and the ~a with it~]." name (floor tick 30) held))
                                          ((= place 4) (format nil "You wrecked its legs after ~d s." (floor tick 30)))
                                          (t (format nil "You shot off its ~a after ~d s~@[, and the ~a with it~]." name (floor tick 30) held)))))))))
