;;;; game.lisp — setup, turns, rounds, the match, and MAIN

(in-package #:gwisp)

(defun shuffle (list)
  (let ((v (coerce list 'vector)))
    (loop for i from (1- (length v)) downto 1
          do (rotatef (aref v i) (aref v (random (1+ i)))))
    (coerce v 'list)))

(defun make-match (deck-1 controller-1 deck-2 controller-2
                   &key (names '("Player" "Computer")))
  (let ((players (list (make-instance 'player :name (first names) :controller controller-1)
                       (make-instance 'player :name (second names) :controller controller-2))))
    (loop for p in players
          for deck in (list deck-1 deck-2)
          do (setf (player-deck p)
                   (shuffle (mapcar (lambda (name) (make-instance name :owner p))
                                    (deck-card-names deck))))
             (draw p 10))
    (make-instance 'game :players players)))

(defun take-turn (player)
  "PLAYER plays a card or passes.  With nothing playable, they pass."
  (let* ((options (append (remove-if-not (lambda (c) (playable-p c player))
                                         (player-hand player))
                          (list :pass)))
         (choice (ask player :turn options)))
    (if (eq choice :pass)
        (progn (setf (player-passed-p player) t)
               (log-msg "~a passes." (player-name player)))
        (play-card choice player))))

(defun clear-board ()
  (dolist (p (game-players *game*))
    (dolist (row (player-rows p))
      (dolist (c (row-cards row))
        (push c (player-graveyard p)))
      (when (row-horn row)
        (push (row-horn row) (player-graveyard p)))
      (setf (row-cards row) '()
            (row-horn row) nil)))
  (dolist (w (game-weather *game*))
    (push w (player-graveyard (card-owner w))))
  (setf (game-weather *game*) '()))

(defun finish-round ()
  "Score the round, take lives and clear the board.  Returns the winner or NIL on a tie."
  (destructuring-bind (a b) (game-players *game*)
    (let* ((total-a (player-total a))
           (total-b (player-total b))
           (winner (cond ((> total-a total-b) a)
                         ((> total-b total-a) b))))
      (if winner
          (decf (player-lives (opponent winner)))
          (progn (decf (player-lives a))
                 (decf (player-lives b))))
      (log-msg "Round ~d: ~a ~d - ~d ~a. ~:[Tie, both lose a life~;~:*~a wins the round~]."
               (game-round *game*) (player-name a) total-a total-b (player-name b)
               (and winner (player-name winner)))
      (clear-board)
      winner)))

(defun play-round (first-player)
  (incf (game-round *game*))
  (dolist (p (game-players *game*))
    (setf (player-passed-p p) nil))
  (let ((p first-player))
    (loop until (every #'player-passed-p (game-players *game*))
          do (unless (player-passed-p p)
               (take-turn p))
             (setf p (opponent p))))
  (finish-round))

(defun play-match (game)
  "Play until someone runs out of lives.  Returns the winner, :DRAW or :QUIT."
  (catch 'quit
    (with-handlers (game)
      (let ((first-player (nth (random 2) (game-players game))))
        (loop until (some (lambda (p) (<= (player-lives p) 0)) (game-players game))
              do (let ((winner (play-round first-player)))
                   ;; The loser of a round starts the next one.
                   (when winner
                     (setf first-player (opponent winner)))))
        (let ((alive (remove-if-not (lambda (p) (plusp (player-lives p)))
                                    (game-players game))))
          (if alive (first alive) :draw))))))

(defun main ()
  (let ((*log* *standard-output*)
        (*random-state* (make-random-state t)))
    (format t "Gwisp~%~%Choose your deck:~%")
    (loop for (name) in *decks*
          for i from 1
          do (format t "  ~d) ~:(~a~)~%" i (substitute #\Space #\- (symbol-name name))))
    (format t "> ")
    (finish-output)
    (let* ((n (or (parse-integer (or (read-line *standard-input* nil nil) "") :junk-allowed t) 1))
           (mine (car (nth (1- (max 1 (min n (length *decks*)))) *decks*)))
           (theirs (or (car (find mine *decks* :key #'car :test-not #'eq)) mine))
           (game (make-match mine (make-instance 'human-controller)
                             theirs (make-instance 'ai-controller)))
           (result (play-match game)))
      (format t "~&~a~%" (cond ((eq result :quit) "Bye.")
                               ((eq result :draw) "The match is a draw.")
                               (t (format nil "~a wins the match!" (player-name result))))))))
