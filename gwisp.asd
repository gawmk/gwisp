;;;; gwisp.asd

(defsystem "gwisp"
  :description "A Gwent-inspired card engine with a card-definition DSL."
  :serial t
  :components ((:module "src"
                :serial t
                :components ((:file "package")
                             (:file "model")
                             (:file "dsl")
                             (:file "rules")
                             (:file "render")
                             (:file "players")
                             (:file "game")))
               ;; Card content, written only in the DSL.
               (:module "cards"
                :serial t
                :components ((:file "neutral")
                             (:file "northern-kingdoms")
                             (:file "iron-dominion")))))
