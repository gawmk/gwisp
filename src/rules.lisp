;;;; rules.lisp — choices, playing cards, destruction
;;;;
;;;; Nothing in here knows about individual cards; rules dispatch on the
;;;; trait and kind classes from model.lisp.

(in-package #:gwisp)

;;; ------------------------------------------------------------------
;;; Choices
;;;
;;; A rule that needs a decision signals CHOICE-REQUIRED and offers two
;;; restarts, CHOOSE and SKIP.  It does not know who decides: the handler
;;; installed by the game loop (human, AI or scripted) picks the restart.

(define-condition choice-required (condition)
  ((player :initarg :player :reader choice-player)
   (kind :initarg :kind :reader choice-kind
         :documentation "What is being decided: :TURN, :ROW, :REVIVE, ...")
   (options :initarg :options :reader choice-options)
   (can-skip :initarg :can-skip :reader choice-can-skip)))

(defun ask (player kind options &key can-skip)
  "Return the option chosen for PLAYER, or NIL if skipped or no options."
  (cond ((null options) nil)
        ((and (null (rest options)) (not can-skip)) (first options))
        (t (restart-case
               (progn
                 (signal 'choice-required :player player :kind kind
                                          :options options :can-skip can-skip)
                 (error "Nobody answered the ~s choice for ~a." kind (player-name player)))
             (choose (option)
               (assert (member option options) () "~s is not an option." option)
               option)
             (skip ()
               nil)))))

;;; ------------------------------------------------------------------
;;; Destruction
;;;
;;; Before a card is destroyed, CARD-WOULD-BE-DESTROYED is signalled with a
;;; PREVENT restart.  DESTROY itself does not check for heroes; a handler
;;; does, so any effect that destroys cards respects heroes.  (Scorch also
;;; skips heroes when picking its targets, as in Gwent.)

(define-condition card-would-be-destroyed (condition)
  ((card :initarg :card :reader doomed-card)))

(defun destroy (card)
  (restart-case
      (progn
        (signal 'card-would-be-destroyed :card card)
        (let ((row (row-of card)))
          (setf (row-cards row) (remove card (row-cards row)))
          (push card (player-graveyard (card-owner card)))
          (log-msg "~a is destroyed." (card-title card))))
    (prevent ()
      (log-msg "~a resists." (card-title card)))))

(defun scorch-targets ()
  "The strongest non-hero units on the board, as (card . power) pairs.
Heroes are not candidates, so a strong hero does not shield weaker units."
  (let* ((units (loop for row in (all-rows)
                      append (loop for c in (row-cards row)
                                   unless (typep c 'hero)
                                     collect (cons c (power c row)))))
         (top (reduce #'max units :key #'cdr :initial-value 0)))
    (when (plusp top)
      (remove top units :key #'cdr :test-not #'=))))

(defun scorch-board ()
  "Destroy every non-hero unit that has the highest power on the board."
  (loop for (c) in (scorch-targets)
        do (destroy c)))

;;; ------------------------------------------------------------------
;;; Playing cards

(defun draw (player n)
  (loop repeat n
        while (player-deck player)
        do (setf (player-hand player)
                 (append (player-hand player) (list (pop (player-deck player)))))))

(defun free-horn-rows (player)
  (remove-if #'row-horn (player-rows player)))

(defun playable-p (card player)
  (or (not (typep card 'horn))
      (free-horn-rows player)))

(defgeneric pick-row (card player)
  (:documentation "Which of PLAYER's rows CARD goes to, or NIL."))

(defmethod pick-row ((c card) player)
  nil)

(defmethod pick-row ((c unit-card) player)
  (player-row player (row-kind c)))

(defmethod pick-row ((c horn) player)
  (player-row player (ask player :row (mapcar #'row-kind (free-horn-rows player)))))

;;; PLAY dispatches on both the card and the row (NIL for cards without one).

(defgeneric play (card row player))

(defmethod play ((c unit-card) row player)
  (setf (card-owner c) player)
  (setf (row-cards row) (append (row-cards row) (list c))))

(defmethod play ((c spy) row player)
  ;; A spy goes to the opponent's side, and its player draws two cards.
  (let ((enemy (opponent player)))
    (call-next-method c (player-row enemy (row-kind c)) enemy)
    (draw player 2)))

(defmethod play ((c horn) row player)
  (setf (card-owner c) player
        (row-horn row) c))

(defmethod play ((c weather) (row null) player)
  (setf (card-owner c) player)
  (push c (game-weather *game*)))

(defmethod play ((c clear-weather) (row null) player)
  (dolist (w (game-weather *game*))
    (push w (player-graveyard (card-owner w))))
  (setf (game-weather *game*) '())
  (push c (player-graveyard player)))

(defmethod play ((c scorch) (row null) player)
  (scorch-board)
  (push c (player-graveyard player)))

(defgeneric on-deploy (card)
  (:documentation "Runs after CARD has been played.  DEFUNIT can add methods.")
  (:method ((c card)) nil))

(defun play-card (card player)
  (let ((*player* player))
    (setf (player-hand player) (remove card (player-hand player)))
    (log-msg "~a plays ~a." (player-name player) (card-title card))
    (play card (pick-row card player) player)
    (on-deploy card)))

(defun revive (card)
  "Take CARD out of its graveyard and play it for the acting player."
  (when card
    (setf (player-graveyard (card-owner card))
          (remove card (player-graveyard (card-owner card))))
    (play-card card *player*)))

;;; The medic's ability.  A card can replace it with its own :ON-DEPLOY.
(defmethod on-deploy ((self medic))
  (revive (choose-card (graveyard self)
                       :filter (and unit (not hero))
                       :kind :revive)))
