;;;; cards/neutral.lisp — cards any deck may use

(in-package #:gwisp)

(defspecial piercing-frost :kind weather :affects (melee))
(defspecial rolling-fog    :kind weather :affects (ranged))
(defspecial torrential-rain :kind weather :affects (siege))
(defspecial clear-skies    :kind clear-weather)
(defspecial war-horn       :kind horn)
(defspecial inferno        :kind scorch)

(defunit grey-wanderer  :power 15 :row melee  :traits (hero))
(defunit swamp-oracle   :power 7  :row ranged :traits (hero medic))
(defunit tavern-brawler :power 5  :row melee)
