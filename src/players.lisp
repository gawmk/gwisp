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
