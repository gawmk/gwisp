;;;; render.lisp — plain-text board

(in-package #:gwisp)

(defgeneric describe-option (option)
  (:method ((c unit-card))
    (format nil "~a (~(~a~) ~d~{, ~(~a~)~})" (card-title c) (row-kind c) (base-power c)
            (remove-if-not (lambda (trait) (typep c trait)) '(hero spy medic bond))))
  (:method ((c weather))
    (format nil "~a (weather: ~{~(~a~)~^, ~})" (card-title c) (affects c)))
  (:method ((c special-card))
    (format nil "~a (~(~a~))" (card-title c)
            (find-if (lambda (kind) (typep c kind)) '(clear-weather horn scorch))))
  (:method ((o symbol))
    (string-capitalize (symbol-name o))))

(defun unit-label (card row)
  (let ((p (power card row)))
    (cond ((typep card 'hero) (format nil "~a *~d*" (card-title card) p))
          ((= p (base-power card)) (format nil "~a ~d" (card-title card) p))
          (t (format nil "~a ~d(~d)" (card-title card) p (base-power card))))))

(defun render-row (row stream)
  (format stream "  ~6a ~:[ ~;W~]~:[ ~;H~] ~3d | ~{~a~^, ~}~%"
          (string-downcase (symbol-name (row-kind row)))
          (weathered-p row) (row-horn row) (row-total row)
          (mapcar (lambda (c) (unit-label c row)) (row-cards row))))

(defun render-player (player stream)
  (format stream " ~a~:[~; (passed)~]   lives ~d   hand ~d   deck ~d   TOTAL ~d~%"
          (player-name player) (player-passed-p player) (player-lives player)
          (length (player-hand player)) (length (player-deck player))
          (player-total player)))

(defun render-board (viewer &optional (stream *standard-output*))
  "Print the board with VIEWER at the bottom."
  (let ((enemy (opponent viewer)))
    (format stream "~&~%--- Round ~d ---~@[  weather: ~{~a~^, ~}~]~%"
            (game-round *game*) (mapcar #'card-title (game-weather *game*)))
    (render-player enemy stream)
    (dolist (row (reverse (player-rows enemy)))
      (render-row row stream))
    (format stream "  ~a~%" (make-string 30 :initial-element #\~))
    (dolist (row (player-rows viewer))
      (render-row row stream))
    (render-player viewer stream)
    (format stream "  (W = weather, H = horn, *n* = hero, n(m) = changed from m)~%")))
