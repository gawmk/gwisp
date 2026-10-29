;;;; dsl.lisp — DEFUNIT, DEFSPECIAL, DEFDECK, and helpers for card bodies

(in-package #:gwisp)

(defun keywordize (symbol)
  (intern (symbol-name symbol) :keyword))

(defmacro defunit (name &key power row traits on-deploy)
  "Define a unit card as a class that mixes TRAITS into UNIT-CARD.
ON-DEPLOY, if given, runs when the card is played, with SELF bound to it."
  `(progn
     (defclass ,name (,@traits unit-card) ()
       (:default-initargs :power ,power :row ,(keywordize row)))
     ,@(when on-deploy
         `((defmethod on-deploy ((self ,name))
             ,on-deploy)))
     ',name))

(defmacro defspecial (name &key kind affects)
  "Define a special card of KIND: weather, clear-weather, horn or scorch."
  `(progn
     (defclass ,name (,kind) ()
       ,@(when affects
           `((:default-initargs :affects ',(mapcar #'keywordize affects)))))
     ',name))

(defvar *decks* '()
  "Alist of deck name -> list of card names.")

(defmacro defdeck (name &key cards)
  "Define a deck.  CARDS is a list of (card-name count)."
  `(progn
     (setf *decks* (append (remove ',name *decks* :key #'car)
                           (list (cons ',name ',cards))))
     ',name))

(defun deck-card-names (deck-name)
  (loop for (card count) in (cdr (assoc deck-name *decks*))
        append (make-list count :initial-element card)))

;;; Helpers for ON-DEPLOY bodies

(defun graveyard (card)
  "The graveyard of the player who owns CARD."
  (player-graveyard (card-owner card)))

(defun filter-test (filter var)
  "Turn a filter like (and unit (not hero)) into code that tests VAR."
  (cond ((null filter) t)
        ((eq filter 'unit) `(typep ,var 'unit-card))
        ((symbolp filter) `(typep ,var ',filter))
        (t (ecase (first filter)
             (and `(and ,@(mapcar (lambda (f) (filter-test f var)) (rest filter))))
             (or `(or ,@(mapcar (lambda (f) (filter-test f var)) (rest filter))))
             (not `(not ,(filter-test (second filter) var)))))))

(defmacro choose-card (cards &key filter (kind :choose-card))
  "Let the acting player pick one of CARDS that passes FILTER (or skip)."
  (let ((c (gensym "CARD")))
    `(ask *player* ,kind
          (remove-if-not (lambda (,c) ,(filter-test filter c)) ,cards)
          :can-skip t)))
