# Gwisp

A Gwent-inspired card engine in Common Lisp. Cards and decks are written in
a small macro DSL; the engine contains no card-specific code. See
`gwisp-proposal.org` for the design.

## Running

Requires SBCL (with ASDF), nothing else.

    ./run.sh          # play against the computer
    ./run.sh test     # run the tests

From a REPL:

    (asdf:load-asd #p"/path/to/gwisp/gwisp.asd")
    (asdf:load-system :gwisp)
    (gwisp:main)

## Layout

| File               | Contents                                                 |
|--------------------|----------------------------------------------------------|
| `src/model.lisp`   | card classes and trait mixins, rows, players, power      |
| `src/dsl.lisp`     | `defunit`, `defspecial`, `defdeck`, `choose-card`        |
| `src/rules.lisp`   | choices and destruction (conditions + restarts), `play`  |
| `src/render.lisp`  | text board                                               |
| `src/players.lisp` | handlers: human, greedy AI, scripted (for tests)         |
| `src/game.lisp`    | turns, rounds, lives, the match, `main`                  |
| `cards/`           | card and deck definitions, DSL only                      |
| `tests/`           | a tiny test harness and the tests                        |

## Defining cards

```lisp
(defunit field-surgeon
  :power 5 :row ranged :traits (medic)
  :on-deploy (revive (choose-card (graveyard self)
                                  :filter (and unit (not hero)))))

(defspecial piercing-frost :kind weather :affects (melee))

(defdeck my-deck
  :cards ((field-surgeon 2) (piercing-frost 1)))
```

Traits: `hero spy medic bond`. Special kinds: `weather clear-weather horn scorch`.
