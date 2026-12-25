# Design log

Calls made during the unattended run of 24 to 26 December 2026, and how to undo
each one. After changing a number, run `tools/bench answers` and
`tools/bench gauntlet` on `tests/players/*.lisp`.

## The ladder

| Call | Why | To undo |
|---|---|---|
| A rival is beaten by winning 2 starts in a row, 3 in the towers and 4 in the cellar | A test player beat EVAL with a program that wins 13 of 100, by trying new starts | `+rounds+` in `src/session.lisp` |
| 90 of 100 starts is "mastered" | A reason to improve a program that already wins | the `90`s in `client/rooms.lisp` |
| After two losses the rival gives a hint | Beginners were stuck without knowing why | `+hints+` in `src/ladder.lisp`, shown by `draw-words` |
| "Try them all" runs one program against every beaten rival | The game had no goal after the last win, and general programs are what clever code is good at | `try-ladder` in `src/session.lisp` and its button in `client/rooms.lisp` |
| Beating two of three opens the next group | One rival you cannot beat never stops you | `open-p` in `src/ladder.lisp` |
| Choosing the same rival again keeps the start | It used to jump back to start 1 | `face` in `client/rooms.lisp` |
| HIVE, ANVIL, MAGPIE, ECHO and EVAL aim ahead | One line of boosting and circling beat 9 of 12 | the rivals' files, before `fcbb85d` |
| ECHO is harder than EVAL | It is optional, and softening it only helped lazy programs | its build in `src/ladder.lisp` |

## Rules and parts

| Call | Why | To undo |
|---|---|---|
| Bursts cost 16 heat, not 9 (Flicker 10, Comet 27) | Bursting all the time cost almost nothing | `:dash-heat` in `src/parts.lisp` |
| Heavy mechs burst less far | Slab and Treads dodged as well as Foil | the `1150` line in `steer`, `src/sim.lisp` |
| Boosters recover only on the ground | Springer legs could stay in the air for good | `cool` in `src/sim.lisp` |
| `spot` keeps the height of what it is measured from | Aiming ahead passed under a jumping mech | `:spot` in `src/lang.lisp` |
| Turtle plate gives 120 armor and weighs 32 | Nobody used it | `src/parts.lisp` |
| Treads carry 135, not 175 | Weight stopped mattering with them, and every strong build used them | `:load` in `src/parts.lisp` |
| Rail: 13 damage, 30 heat, weight 25 | It carried simple programs through the late rivals | `src/parts.lisp` |
| Missiles turn less sharply (26, swarm 42) | They could hardly be dodged | `:turn` in `src/parts.lisp` |

## Language

| Call | Why | To undo |
|---|---|---|
| `lambda` needs no part | It is grammar, and the library is easier to read with it | the vocabulary in `src/lang.lisp` |
| `left`, `right`, `back` and `ahead` cannot be redefined | A program that did so broke in puzzling ways | the reserved names in `src/lang.lisp` |
| `mod` is library code | A test player wanted turns on a timer. It is one line of the language | `src/library.lisp` |

## Window, look and sound

| Call | Why | To undo |
|---|---|---|
| Every rival has its colours and every arena its light | You can tell at a glance whom you fight | `mood` and paint in `src/ladder.lisp` |
| Sound is on at first, with a switch that is remembered | It says when you are hit without looking | `bench-quiet` in `src/session.lisp` |
| The report explains range, misses and heat | Test players could not say why they lost | `report` in `src/session.lisp` |
| A cross marks the place your cannon aims at | Players could not tell whether a prediction was any good | `draw-stage` in `client/window.lisp` |
| The side camera steps back to keep both mechs in the picture | One was often cut off at the edge | `aim-camera` in `src/look.lisp` |

## What the test players struggled with

Three rounds of blind players on cheaper models, nine in all. They saw only the game.

| Round | Beginner | Programmer | Expert |
|---|---|---|---|
| 1 | beat none | 6 of 12 | 12 of 12 |
| 2 | 1 (ORBIT) | 12, nine of them with one line | 9, stopped early |
| 3 | 2 (ORBIT, HAMMER) | 12, the last by trying new starts | the last 4 |

- Not knowing why they lost. The report now gives range, misses, damage, rules that never acted and why the fight ended.
- Lazy programs that won too much. See the rules above.
- Predictions nobody could see. Hence the cross and the shell speeds.
- Luck. Hence the longer streaks.
- Still open: the report never suggests a different part, though parts often decide.

## Not on main

- `feat/cyberdeck`: the interface as a cyberdeck. Pictures in its `docs/cyberdeck/`.
- GLisp `feat/depth`: a depth buffer and meshes.
- DEFMESH: the 3D library to share with DEFMOVE. It has no GitHub repo yet.
