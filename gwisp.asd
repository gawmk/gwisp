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
                             (:file "game")))))
