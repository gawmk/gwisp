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
