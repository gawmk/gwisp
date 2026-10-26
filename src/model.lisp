;;;; model.lisp — cards, traits, rows, players, the game, and card power

(in-package #:gwisp)

(defvar *game* nil "The game being played.")
(defvar *player* nil "The player whose card is being played.")
(defvar *log* nil "Stream for the game log, or NIL to stay quiet.")

(defun log-msg (control &rest args)
  (when *log*
    (fresh-line *log*)
    (apply #'format *log* control args)
    (terpri *log*)))

;;; ------------------------------------------------------------------
;;; Cards

(defclass card ()
  ((owner :initarg :owner :initform nil :accessor card-owner
          :documentation "The player whose side, hand or graveyard holds the card.")))

(defun card-name (card)
  "A card's name is the name of its class, e.g. FIELD-SURGEON."
  (class-name (class-of card)))

(defun card-title (card)
  "FIELD-SURGEON -> \"Field Surgeon\"."
  (string-capitalize (substitute #\Space #\- (symbol-name (card-name card)))))

(defmethod print-object ((c card) stream)
  (print-unreadable-object (c stream)
    (princ (card-title c) stream)))

(defclass unit-card (card)
  ((power :initarg :power :reader base-power)
   (row :initarg :row :reader row-kind)))

(defclass special-card (card) ())

;;; Traits are mixin classes; DEFUNIT combines them with UNIT-CARD.
(defclass hero () ())
(defclass spy () ())
(defclass medic () ())
(defclass bond () ())

;;; Kinds of special cards; DEFSPECIAL picks one.
(defclass weather (special-card)
  ((affects :initarg :affects :reader affects
            :documentation "Row kinds this weather hits, e.g. (:MELEE).")))
(defclass clear-weather (special-card) ())
(defclass horn (special-card) ())
(defclass scorch (special-card) ())

;;; ------------------------------------------------------------------
;;; Rows, players, game

(defclass row ()
  ((kind :initarg :kind :reader row-kind)
   (cards :initform '() :accessor row-cards)
   (horn :initform nil :accessor row-horn)))

(defclass player ()
  ((name :initarg :name :reader player-name)
   (controller :initarg :controller :reader player-controller)
   (hand :initform '() :accessor player-hand)
   (deck :initform '() :accessor player-deck)
   (graveyard :initform '() :accessor player-graveyard)
   (rows :initform (list (make-instance 'row :kind :melee)
                         (make-instance 'row :kind :ranged)
                         (make-instance 'row :kind :siege))
         :reader player-rows)
   (lives :initform 2 :accessor player-lives)
   (passed :initform nil :accessor player-passed-p)))

(defclass game ()
  ((players :initarg :players :reader game-players)
   (round :initform 0 :accessor game-round)
   (weather :initform '() :accessor game-weather
            :documentation "Weather cards in play; they hit both sides.")))

(defun player-row (player kind)
  (find kind (player-rows player) :key #'row-kind))

(defun opponent (player)
  (find player (game-players *game*) :test-not #'eq))

(defun all-rows ()
  (loop for p in (game-players *game*) append (player-rows p)))

(defun row-of (card)
  (find-if (lambda (row) (member card (row-cards row))) (all-rows)))

;;; ------------------------------------------------------------------
;;; Power

(defun weathered-p (row)
  (some (lambda (w) (member (row-kind row) (affects w)))
        (game-weather *game*)))

(defgeneric power (card row)
  (:documentation "The power CARD currently counts for on ROW."))

(defmethod power ((c unit-card) row)
  ;; The order matters: weather, then bond, then horn.
  (let ((p (base-power c)))
    (when (weathered-p row)
      (setf p (min p 1)))
    (when (typep c 'bond)
      (setf p (* p (count (card-name c) (row-cards row) :key #'card-name))))
    (when (row-horn row)
      (setf p (* p 2)))
    p))

(defmethod power ((c hero) row)
  ;; Heroes ignore every modifier.
  (base-power c))

(defun row-total (row)
  (loop for c in (row-cards row) sum (power c row)))

(defun player-total (player)
  (loop for row in (player-rows player) sum (row-total row)))
