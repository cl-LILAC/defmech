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
| "Watch a loss" replays starts that the 100 did not win | A score says how often a program fails, but not how. A test player asked | `watch-loss` in `src/session.lisp` |
| End shows the verdict at once and plays the last blow behind it | Whoever pressed End never saw a kill | `go-to-end` in `client/window.lisp` |
| New parts are marked in the garage and not fitted for you | A button called "Fit them" fitted nothing. Fitting is a choice, since parts have weight | `fresh` in `client/rooms.lisp` |
| A rival's program stays hidden until the win has been watched | It gave the result away | `revealed-p` in `client/window.lisp` |
| Mechs can be kept as cards, which are files | After the ladder there was nobody left to beat. Now there is your older self, and anyone who sends you a file | the Cards tab: `draw-cards` in `client/rooms.lisp` |
| Marks: beat a rival again with fewer words, less weight or in less time | After a win there was no reason to go back. The three pull against each other, and none is needed to go on | `make-marks` in `src/session.lisp`, targets in `src/ladder.lisp` from `tools/bench marks` |
| The league plays every card against every other | The expert of round 4 found three cards that beat each other in a circle and liked it best of all | `draw-league` in `client/rooms.lisp`, `league-step` in `src/session.lisp` |
| "Try 100 starts" says in how many the program ran out of steps | The same player tuned for dozens of runs without noticing that half the program never ran | `bench-short` in `src/session.lisp` |
| Cards give no parts and no progress | They would be a way round the ladder | `finish` in `src/session.lisp` |
| HIVE, ANVIL, MAGPIE, ECHO and EVAL aim ahead | One line of boosting and circling beat 9 of 12 | the rivals' files, before `fcbb85d` |
| ECHO is harder than EVAL | It is optional, and softening it only helped lazy programs | its build in `src/ladder.lisp` |

## Rules and parts

| Call | Why | To undo |
|---|---|---|
| Bursts cost 16 heat, not 9 (Flicker 10, Comet 27) | Bursting all the time cost almost nothing | `:dash-heat` in `src/parts.lisp` |
| Heavy mechs burst less far | Slab and Treads dodged as well as Foil | the `1150` line in `steer`, `src/sim.lisp` |
| Boosters recover only on the ground | Springer legs could stay in the air for good | `cool` in `src/sim.lisp` |
| `spot` keeps the height of what it is measured from | Aiming ahead passed under a jumping mech | `:spot` in `src/lang.lisp` |
| ANVIL closes in when it cannot aim, fires cooler and has a plain cooler | Both mechs circled out of each other's sights until time ran out, so one lucky distance won. Now 8 to 14 m works and it falls off from there | `programs/rivals/anvil.lisp` and its build in `src/ladder.lisp`, before this change |
| Turtle plate gives 120 armor and weighs 32 | Nobody used it | `src/parts.lisp` |
| Treads carry 135, not 175 | Weight stopped mattering with them, and every strong build used them | `:load` in `src/parts.lisp` |
| Rail: 13 damage, 30 heat, weight 25 | It carried simple programs through the late rivals | `src/parts.lisp` |
| Missiles turn less sharply (26, swarm 42) | They could hardly be dodged | `:turn` in `src/parts.lisp` |
| Two arms and two shoulders, named `left-arm` `right-arm` `left-shoulder` `right-shoulder` | One cannon and one rack left nothing to choose between. `left` and `right` already mean directions, hence the long names | `+mounts+` in `src/parts.lisp`, `:fire` in `src/lang.lisp`. The words `cannon`, `rack` and `launch` are gone |
| A plain `(fire)` shoots everything that is ready | The shortest program should still work on any mech. Giving each weapon its own rule is the first thing two guns teach | `:fire` in `src/lang.lisp` |
| There is one of each part. Fitting it in a second place moves it | Two of the best gun would be the only build. Two different guns is a choice, and maker variants will be how you get a second one | `fit` in `src/parts.lisp` |
| Old saves and cards are turned into the new words once. The old files are copied to `before-mounts/` | The user chose a clean break over keeping old words alive | `renew` and `open-bench` in `src/session.lisp` |
| A mortar bomb lands 1.5 seconds after it is fired, whatever the distance, and may be fired in any direction | A flight time you can know is a flight time you can program against. It also makes the mortar unlike a missile | `:bomb` in `shoot`, `src/sim.lisp` |
| A new group, the docks, comes after the yard: TANDEM, PICADOR and PARABOLA | Each gives one of the first parts for the new places: carbine, lance, mortar. The groups will be dealt again when all 36 rivals exist | `+rivals+` in `src/ladder.lisp` |
| The garage lists the places on the mech, and the parts for the place you chose | One row per place would not hold 100 parts | `draw-garage` in `client/rooms.lisp` |
| When time runs out, whoever was hurt less wins | A thick plate and a program that never fired beat rivals by waiting. Old answers that hid until the end had to change (MAGPIE) | `verdict` in `src/sim.lisp` |
| The list of rivals shows one group at a time | Fifteen did not fit, and there will be 36 | `draw-rivals` in `client/rooms.lisp` |
| Hits land on a place: arms, shoulders, legs or body. A limb has its own armor (30% of the plate, legs 50%), and a hit on it does not hurt the body | The user chose damage by place over damage by kind. Shooting a gun off is a trade: it disarms but does not kill | `place-hit` and `land-hit` in `src/sim.lisp`, `:limbs` in `spec-of` |
| The place is the one nearest to where the shot met the mech, and the body counts as 65 cm nearer | Untargeted fire should mostly find the body. Without the bonus every fight ended with both guns shot off | the `650` in `place-hit` |
| A shot-off arm or shoulder cannot fire, wrecked legs crawl at 35% and cannot burst, the body at 0 ends the fight | My assumption from the design talk, not confirmed by the user | `act` and `steer` in `src/sim.lisp` |
| Mines and mortar bombs always land on the legs | They come from the ground. It gives both a job that no gun has | `land-hit` |
| `(part thing place)` needs the scope chip. Asking about your own places with `(armor legs)` does not | Aiming is the skill to win; knowing your own state is not | `:part` in `src/lang.lisp` |
| A shield covers the front on its side and a little past the middle | Geometry alone let too much past it | the `600`s in `place-hit` |
| Three rivals in a group called the range: SCALPEL shoots weapons off, CALTROP wrecks legs, BULWARK hides behind a shield | Prizes: scope, cage, buckler | `src/ladder.lisp` |
| No simple test-player program should beat more than 13 of 18 (was 8 of 12) | `backing-off` beats 13: slab, missiles and retreating got stronger. To look at again when power and sensing arrive | `AGENTS.md` |
| One energy pool. The generator fills it; radars, computers and the flush cooler slow that down; bursts, vents, missiles, the rail, the lance and beams take some for each use | The user chose one live pool over budgets. Guns that throw metal take nothing, so the first mech plays as before | `+power+` and `spec-of` in `src/parts.lisp`, `act` and `cool` in `src/sim.lisp` |
| Without enough energy an order does nothing, and `ready?` says so | A program should be able to ask before it relies on something | `mount-thing` in `src/sim.lisp` |
| A laser is a very fast shell, not a new kind of shot | It lands on places, is stopped by pillars and is drawn like every other shot, for free | `"laser"` in `src/parts.lisp` |
| The arc thrower takes energy from what it hits | A weapon with a side effect, as agreed in the design talk | `weapon-drain`, `land-hit` |
| A shoulder can carry a spare tank and no weapon | Shoulders as places for kit make more builds than shoulders for missiles only | `"tank"` in `src/parts.lisp` |
| Three rivals in a group called the grid: FLASH spends everything at once, LEECH drinks your energy, TURBINE never runs dry | Prizes: laser and bank, arc and tank, dynamo and reactor | `src/ladder.lisp` |
| A radar has a range, a width each side of the nose, and beyond a clear distance an error that grows with distance. The error comes from the seed and holds for a fifth of a second | The user chose both: things can be missing, and numbers can be noisy | `look` in `src/sim.lisp`, radar facts in `src/parts.lisp` |
| A rival the radar has lost stays where it was last seen, and the mech keeps turning to that place. `(seen? rival)` asks | A program should not need a special case to keep working | `sighted`, `:seen?` |
| Every radar hears what is within 15 metres, all round | Without it one fast circle blinded the first mech for good | the `15000` in `look` |
| Missiles need to see their target to lock, and follow a decoy that is nearer to them. Plain radars take a nearer decoy for the rival; the oracle and the lens do not | Decoys had to matter to both kinds of attacker | `home`, `look` |
| A jammer adds to the rival's error and halves its clear distance. Shade plate cuts the range from which you are seen to 4 tenths | Two ways to hide, one that costs energy and one that costs armor | `spec-jams`, `spec-hidden` |
| Three rivals in a group called the fog: GHOST cannot be seen until close, MIRAGE leaves decoys, STATIC jams | Prizes: shade, decoy and lens, jammer | `src/ladder.lisp` |
| A computer thinks every 1 to 5 ticks. Its orders stand until it thinks again. The first mech's tin computer thinks 10 times a second | The user chose reaction time as a trade against weight and energy | `:every` in `src/parts.lisp`, `think` in `src/sim.lisp` |
| A computer has room for 1 to 16 values made with `state` | The user chose memory size. Counted when the program is read, so the editor says so at once | `"state N"` in `p:missing` |
| `(second ...)` at the top of a program is run by a second computer every tick, with its own few steps. It fills in orders the first left open | The user chose a second small program. One text, so definitions are shared and every order still traces to its line | `:block` nodes in `src/lang.lisp`, `merge-orders` |
| `(on hit ...)`, `(on launch ...)` and `(on loss ...)` need the reflex chip. They run in the tick after it happened, with 30 steps, and their orders come first | The user chose reflexes that work even while the main computer is between thoughts | `happened` in `src/sim.lisp` |
| Three rivals in a group called the mill: TWITCH lives on reflexes, DUET has two computers, PONDER thinks slowly and deeply | Prizes: quartz and reflex, page and squire, abacus | `src/ladder.lisp` |
| Half of a hit on a limb goes on into the body | Under damage by place the first fight mostly ran out of time | `land-hit` |
| Limbs have 40 armor and legs 60 under every plate but the cage (was 30% and 50% of the plate) | Heavy plate made every limb thick as well, and 30 was lost to stray fire in most fights | `:limbs` in `spec-of` |
| A missile always goes for the body unless a shield is in the way | Missiles from the side took a gun arm off in four hits, which decided fights by accident | `place-hit` |
| The bat radar reaches 60 metres (was 40 in my first draft) | Fights start 44 to 56 metres apart. A mech that never came closer could not be found | `"bat"` |
| The guard against simple programs now counts only rivals whose time a player's parts could have reached (`tools/bench gate`), with new simple players made of early and mid-game parts. Interim limit 60 in 100 | The old players use parts that are now won only in the last group, so their wins over early rivals meant nothing. Known gap: backing away while firing missiles still beats too many rivals. To be closed when the ladder is regrouped | `gate-command` in `tools/bench.lisp`, `AGENTS.md` |
| Three makers, each changing a part the same way every time: Kestrel lighter and quicker but weaker, Brandt a third harder and hotter and heavier, Lumen cooler and thriftier but heavier | The user asked for a few makers with a house style. One rule per maker means a name tells you what a part does before you read it | `+makers+` and `made-by` in `src/parts.lisp` |
| A win gives plain parts; each of a rival's three marks gives one maker's part | The user chose both: parts from fights and parts from doing a fight well. Marks had no reward before | `rival-bonus`, `bonus-for` in `src/ladder.lisp`, `bench-owned` in `src/session.lisp` |
| Six groups of six, four wins open the next | The user asked for about 36 rivals with one new system per group. Four of six lets a player skip two that do not suit them | `+groups+`, `open-p` in `src/ladder.lisp` |
| Some weapons do a second thing: `burn` (heat for the target), `push` (a shove), `pierce` (straight to the body) | My assumption from the design talk, not yet confirmed by the user: single weapons may have side effects. It gives weapons a reason beyond damage per second | `land-hit`, `place-hit` in `src/sim.lisp` |
| Every radar tells a thing's course. It used to need the oracle | Rivals that could not lead a shot lost to anything that walked sideways. Leading is something to write, not something to buy | `course` in `src/lang.lisp` |
| Rivals lead their shots, come in on a curve and shoot missiles down | Against the ladder of 36, a mech that backed away firing beat 19 of 24. Now no simple test player beats more than half of what it can reach | `programs/rivals/`, `tools/bench gate` |
| The garage shows one button per kind of part, and the makers' versions of the chosen kind on a line below | 45 buttons for one arm did not fit and could not be read | `draw-garage`, `makes-of` in `client/rooms.lisp` |
| An answer may only use parts won in earlier groups | Four of six open the next group, so no prize of the same group can be counted on. HIVE had no such answer and was eased: it no longer leads its shots and lets you come to 11 m | the `reachable` check in `tests/rules.lisp`, `programs/rivals/hive.lisp` |
| Open: beams are strong late. A test player's eleven lines with a pulse laser and a laser beat TWITCH, PONDER and MAGPIE every time (not DUET, ECHO or EVAL). Kept as `tests/players/late-laser.lisp` | It is inside the guard (3 of 6), so it did not hold the ladder back, but those three should learn an answer to light | `tools/bench gate 20 late-laser` |
| The claw takes 5 armor a blow, not 8 | It was the best weapon in the game for 6 weight and no energy. A test player walked a slab, a tower shield, a missile rack and a claw at every rival of the grid with `(advance) (fire)` and won. That player is now `tests/players/claw-rush.lisp`: 11 of 18 before, 8 of 18 after | the claw in `src/parts.lisp` |
| Open: that same mech still beats most of the grid (flash 70, leech 90, the other four 90 to 100 in 100). The group about energy can be won without thinking about energy. The rivals there hit too softly for a thick tank: beams and lightning do 5 to 9 armor a second, an autocannon 9 for nothing. Two ways out, neither taken yet: make energy weapons worth their energy, or make a heavy mech turn slowly so that quick rivals can get behind it. The second changes every fight | `tools/bench gate 20 claw-rush` |
| Power, sensing and computers land together | Each one changes every fight, and proofs for all rivals take an hour to find. One search instead of three | this log |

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
| After a loss the report may name one part that would have helped | Parts often decide, and nothing said so. It only names parts you have or can win now | `advice` in `src/session.lisp` |
| A cross marks the place your cannon aims at | Players could not tell whether a prediction was any good | `draw-stage` in `client/window.lisp` |
| The side camera steps back to keep both mechs in the picture | One was often cut off at the edge | `aim-camera` in `src/look.lisp` |
| Playback draws about 60 pictures a second, between ticks too | At 30 it looked choppy, and the picture is cheap | the `13/1000` in `advance-clock`, `client/window.lisp` |
| A kill plays on for 2.6 s before the verdict | The fight ended in a still picture, and winning felt like nothing | `+aftermath+` in `src/look.lisp`. The fight itself ends as before |
| Damage shows as soot, then as plates that are gone | You can read a fight without the bars | `wear` in `draw-mech`, `src/look.lisp` |
| Hits push the body, shake the camera and show their cost in numbers | You could not see which shot mattered | `jolt`, `shake` in `src/look.lisp`, the numbers in `draw-stage` |
| The last blow is shown at a quarter speed, and any blow of 12 armor or more holds for a tenth of a second | The moments that decide a fight went by as fast as the rest | `make-clock` in `src/look.lisp`. Sound follows the same clock, and the fight does not change |
| From outside, the near wall is only a stripe on the ground | At the wall the camera climbed over it, and the picture was half wall without a sky | `draw-wall` and the `:side` part of `aim-camera`, `src/look.lisp` |
| The camera flies in at the start | It shows the arena before the fight fills the picture | `opening` in `aim-camera` |
| Every kind of part has its own shape, and each maker a colour: Kestrel teal, Brandt rust, Lumen pale gold | With 98 kinds, borrowed shapes made two different mechs look the same | `own-of`, `maker-trim`, `draw-crab` and the branches of `draw-mech`, `src/look.lisp` |
| A beam is drawn whole from the gun, lightning never the same way twice, flame swells and reddens | They were all the same white dash as a shell | the shot branch of `draw-effects` |
| A sound for each new weapon; a maker's part sounds like the plain one | Fourteen weapons borrowed the autocannon's sound | `recipes`, `gun-sound` in `src/sound.lisp` |
| A mech breathes when it stands, steps when it turns, looks about when it has lost its rival, and lifts its guns when it has won | Standing still looked like a paused picture | `idle`, `spin`, `blind`, `cheer` in `draw-mech`; the turning term in `make-film*` |
| A part that is shot off flies off. Heat near shutdown glows. Lights flicker when energy is nearly gone | Damage by place, heat and energy could only be read off the gauges | `draw-effects`, `lit` in `draw-mech` |
| A mark on the ground where each mech believes its rival is, when that is wrong | Radar noise and decoys worked but could not be seen | `draw-effects` |
| Words over a mech for a lost limb, empty energy and lost sight | The new systems decide fights without a visible moment | the callouts in `draw-stage`, `client/window.lisp` |
| Energy has its own gauge beside armor and heat | A test player took the thin line under the heat for decoration, and their lasers starved | `draw-status` |
| The manual gets more room and a shorter word list | The last rows, with `second`, `on` and `state`, were below the edge and could not be opened | `+shelves+`, `paint-arena` |

## What the test players struggled with

Four rounds of blind players on cheaper models, twelve in all. They saw only the game.

| Round | Beginner | Programmer | Expert |
|---|---|---|---|
| 1 | beat none | 6 of 12 | 12 of 12 |
| 2 | 1 (ORBIT) | 12, nine of them with one line | 9, stopped early |
| 3 | 2 (ORBIT, HAMMER) | 12, the last by trying new starts | the last 4 |
| 4 | 5, helped by the advice about parts | 10, seven of them mastered | none of the last 4, but found a circle among the cards |
| 5, ladder of 36 | 7 from nothing (the yard and one more) | started at the grid: all 6 of it, four with a claw and two words | started at the fog: all but DUET and ECHO, four with eleven lines and a laser |

- Round 5: a missed mark shown in green, advice that named a rival where it meant a part, a radar's range printed as its energy, and a manual whose last rows could not be reached. All fixed. Two things are not: the grid can be won without thinking about energy, and beams are strong against the mill. Both are in the table above as open.
- Not knowing why they lost. The report now gives range, misses, damage, rules that never acted and why the fight ended.
- Lazy programs that won too much. See the rules above.
- Predictions nobody could see. Hence the cross and the shell speeds.
- Luck. Hence the longer streaks.
- Parts that decided a fight without anyone noticing. Hence the advice. In round 4 it took the beginner past KITE and the programmer from 74 to 96 against PARALLAX.

- Luck with one number, against ANVIL. Its fights were a dance in which nobody could aim: 19 m won 91 of 100, 18 m won 11 and 20 m none.

## Not on main

- `feat/cyberdeck`: the interface as a cyberdeck. Pictures in its `docs/cyberdeck/`.
- GLisp `feat/depth`: a depth buffer and meshes.
- DEFMESH: the 3D library to share with DEFMOVE. It has no GitHub repo yet.
