;;;; cards/northern-kingdoms.lisp

(in-package #:gwisp)

(defunit blue-belts-commando :power 4 :row melee :traits (bond))

(defunit field-surgeon
  :power 5 :row ranged :traits (medic)
  :on-deploy (revive (choose-card (graveyard self)
                                  :filter (and unit (not hero)))))

(defunit royal-envoy       :power 5  :row melee  :traits (spy))
(defunit cloaked-informant :power 4  :row siege  :traits (spy))
(defunit crossbow-sergeant :power 6  :row ranged)
(defunit longbow-archer    :power 4  :row ranged)
(defunit militia-pikeman   :power 3  :row melee)
(defunit siege-engineer    :power 6  :row siege)
(defunit trebuchet         :power 6  :row siege)
(defunit ballista-crew     :power 5  :row siege)
(defunit veteran-captain   :power 10 :row melee  :traits (hero))
(defunit court-sorceress   :power 10 :row ranged :traits (hero))

(defdeck northern-kingdoms
  :cards ((blue-belts-commando 3)
          (field-surgeon 1)
          (royal-envoy 1)
          (cloaked-informant 1)
          (crossbow-sergeant 2)
          (longbow-archer 2)
          (militia-pikeman 2)
          (siege-engineer 1)
          (trebuchet 2)
          (ballista-crew 1)
          (veteran-captain 1)
          (court-sorceress 1)
          (grey-wanderer 1)
          (piercing-frost 1)
          (torrential-rain 1)
          (clear-skies 1)
          (war-horn 1)
          (inferno 1)))
