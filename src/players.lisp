;;;; players.lisp — who decides: human, AI or a script
;;;;
;;;; WITH-HANDLERS installs the handlers that answer the rules' conditions.
;;;; For CHOICE-REQUIRED it asks the controller of the deciding player and
;;;; invokes the restart it picked.

(in-package #:gwisp)

(defclass human-controller () ())
(defclass ai-controller () ())
(defclass scripted-controller ()
  ((answers :initarg :answers :initform '() :accessor script-answers)))

(defgeneric decide (controller choice)
  (:documentation "Return one of CHOICE's options, or :SKIP."))

(defun answer-choice (choice)
  (let ((answer (decide (player-controller (choice-player choice)) choice)))
    (if (eq answer :skip)
        (invoke-restart 'skip)
        (invoke-restart 'choose answer))))

(defun protect-heroes (condition)
  (when (typep (doomed-card condition) 'hero)
    (invoke-restart 'prevent)))

(defmacro with-handlers ((game) &body body)
  `(let ((*game* ,game))
     (handler-bind ((choice-required #'answer-choice)
                    (card-would-be-destroyed #'protect-heroes))
       ,@body)))

;;; ------------------------------------------------------------------
;;; Scripted: answers given in advance, for tests.  An answer is :SKIP,
;;; an option itself (e.g. :PASS or :MELEE), or a card name.

(defmethod decide ((s scripted-controller) choice)
  (let ((answer (or (pop (script-answers s))
                    (error "Script ran out at a ~s choice." (choice-kind choice)))))
    (or (find answer (choice-options choice))
        (find answer (choice-options choice)
              :key (lambda (o) (and (typep o 'card) (card-name o))))
        answer)))

;;; ------------------------------------------------------------------
;;; Human: numbered options in the terminal

(defmethod decide ((h human-controller) choice)
  (let ((options (choice-options choice)))
    (when (eq (choice-kind choice) :turn)
      (render-board (choice-player choice)))
    (format t "~&Choose (~(~a~)):~%" (choice-kind choice))
    (loop for o in options
          for i from 1
          do (format t "  ~2d) ~a~%" i (describe-option o)))
    (when (choice-can-skip choice)
      (format t "   s) skip~%"))
    (loop
      (format t "> ")
      (finish-output)
      (let* ((line (or (read-line *standard-input* nil nil) "q"))
             (n (parse-integer line :junk-allowed t)))
        (cond ((and n (<= 1 n (length options)))
               (return (nth (1- n) options)))
              ((and (string-equal line "s") (choice-can-skip choice))
               (return :skip))
              ((string-equal line "q")
               (throw 'quit :quit))
              (t (format t "Enter a number from 1 to ~d.~%" (length options))))))))

;;; ------------------------------------------------------------------
;;; Greedy AI: play the card that scores highest; pass once ahead after
;;; the opponent has passed, or when nothing is worth playing.

(defun revivable (player)
  (remove-if-not (lambda (c) (and (typep c 'unit-card) (not (typep c 'hero))))
                 (player-graveyard player)))

(defun weather-loss (player kinds)
  "Roughly how much PLAYER loses on rows of KINDS if they are weathered."
  (loop for kind in kinds
        for row = (player-row player kind)
        unless (weathered-p row)
          sum (loop for c in (row-cards row)
                    unless (typep c 'hero) sum (1- (power c row)))))

(defgeneric score (card player)
  (:documentation "How good playing CARD looks for PLAYER right now."))

(defmethod score ((c unit-card) player)
  (base-power c))

(defmethod score ((c spy) player)
  (if (player-deck player) 12 0))

(defmethod score ((c medic) player)
  (+ (base-power c)
     (reduce #'max (revivable player) :key #'base-power :initial-value 0)))

(defmethod score ((c weather) player)
  (- (weather-loss (opponent player) (affects c))
     (weather-loss player (affects c))))

(defmethod score ((c clear-weather) player)
  ;; Units under weather count 1; clearing gives them their power back.
  (flet ((loss (p)
           (loop for row in (player-rows p)
                 when (weathered-p row)
                   sum (loop for c in (row-cards row)
                             unless (typep c 'hero) sum (1- (base-power c))))))
    (- (loss player) (loss (opponent player)))))

(defmethod score ((c horn) player)
  (reduce #'max (free-horn-rows player) :key #'row-total :initial-value 0))

(defmethod score ((c scorch) player)
  (let* ((units (loop for row in (all-rows)
                      append (loop for u in (row-cards row)
                                   collect (cons u (power u row)))))
         (top (reduce #'max units :key #'cdr :initial-value 0)))
    (loop for (u . p) in units
          when (and (= p top) (plusp p) (not (typep u 'hero)))
            sum (if (eq (card-owner u) player) (- p) p))))

(defun best-card (cards player)
  (first (sort (copy-list cards) #'> :key (lambda (c) (score c player)))))

(defun ai-turn (me options)
  (let ((best (best-card (remove :pass options) me))
        (lead (- (player-total me) (player-total (opponent me)))))
    (cond ((null best) :pass)
          ((and (player-passed-p (opponent me)) (plusp lead)) :pass)
          ;; Far enough ahead, or too far behind to bother this round.
          ((>= lead 15) :pass)
          ((and (<= lead -20) (> (player-lives me) 1)) :pass)
          ((<= (score best me) 0) :pass)
          (t best))))

(defmethod decide ((ai ai-controller) choice)
  (let ((me (choice-player choice))
        (options (choice-options choice)))
    (case (choice-kind choice)
      (:turn (ai-turn me options))
      ;; Horn: boost the strongest row.
      (:row (first (sort (copy-list options) #'>
                         :key (lambda (kind) (row-total (player-row me kind))))))
      ;; Reviving: take the strongest unit.
      (t (first (sort (copy-list options) #'> :key #'base-power))))))
