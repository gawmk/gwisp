;;;; tests/tests.lisp — a few checks using the scripted handler

(in-package #:gwisp)

(defunit grunt    :power 4  :row melee)
(defunit champion :power 10 :row melee :traits (hero))
(defunit twin     :power 3  :row melee :traits (bond))
(defunit healer   :power 2  :row ranged :traits (medic))
(defspecial frost   :kind weather :affects (melee))
(defspecial trumpet :kind horn)
(defspecial burn    :kind scorch)

(defun new-game ()
  (make-instance 'game :players
                 (list (make-instance 'player :name "A" :controller (make-instance 'scripted-controller))
                       (make-instance 'player :name "B" :controller (make-instance 'scripted-controller)))))

(defun put (player name &rest answers)
  "Play card NAME for PLAYER; ANSWERS are what PLAYER's script will choose."
  (setf (script-answers (player-controller player)) answers)
  (play-card (make-instance name :owner player) player))

(defun run-tests ()
  ;; Power order: weather, then bond, then horn.  3 -> 1 -> 2 -> 4, twice.
  (let ((game (new-game)))
    (with-handlers (game)
      (destructuring-bind (a b) (game-players game)
        (declare (ignore b))
        (put a 'twin)
        (put a 'twin)
        (put a 'trumpet :melee)
        (put a 'frost)
        (assert (= 8 (player-total a))))))

  ;; Medic: the script picks what to revive; heroes are not offered.
  (let ((game (new-game)))
    (with-handlers (game)
      (destructuring-bind (a b) (game-players game)
        (declare (ignore b))
        (push (make-instance 'grunt :owner a) (player-graveyard a))
        (push (make-instance 'champion :owner a) (player-graveyard a))
        (put a 'healer 'grunt)
        (assert (= 6 (player-total a)))
        (assert (equal '(champion) (mapcar #'card-name (player-graveyard a)))))))

  ;; Scorch skips heroes: with a hero as the strongest card, the strongest
  ;; non-hero units burn instead (both sides, ties included).
  (let ((game (new-game)))
    (with-handlers (game)
      (destructuring-bind (a b) (game-players game)
        (put b 'champion)
        (put b 'grunt)
        (put a 'grunt)
        (put a 'burn)
        (assert (= 10 (player-total b)))
        (assert (= 0 (player-total a)))
        (assert (equal '(champion) (mapcar #'card-name (row-cards (player-row b :melee))))))))

  ;; Heroes resist destruction from any effect through the PREVENT restart.
  (let ((game (new-game)))
    (with-handlers (game)
      (destructuring-bind (a b) (game-players game)
        (declare (ignore a))
        (put b 'champion)
        (destroy (first (row-cards (player-row b :melee))))
        (assert (= 10 (player-total b)))
        (assert (null (player-graveyard b))))))

  ;; Whole matches between two AIs finish.
  (dotimes (i 20)
    (let ((game (make-match 'northern-kingdoms (make-instance 'ai-controller)
                            'iron-dominion (make-instance 'ai-controller))))
      (play-match game)
      (assert (<= 2 (game-round game) 3))))

  (format t "~&All tests passed.~%")
  t)
