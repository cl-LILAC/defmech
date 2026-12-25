# DEFMECH

Program a mech in Lisp, then watch it fight. Part of
[LILAC](https://github.com/cl-LILAC).

You never touch the controls. You write a small program that runs 30 times a
second. When it loses, you scrub back to the moment it went wrong, see which
form was in charge, change it and fight on from there.

![A fight against HIVE](docs/pictures/hive.png)

```lisp
(cond
  ((> (distance rival) 12) (advance))
  (else                    (circle left)))

(fire)
```

That is your first program. It loses. A small change is enough to win, and
there is more than one that works.

Thirty-six rivals wait, in six groups of six: the yard, the docks, the range, the
grid, the fog and the mill. Each has its own mech, arena and way of fighting, and
each group is about one thing: two hands, hitting a place, energy, what a radar
can be told, how a computer thinks. Win from two starts in a row with the same
program (three or four further down) and you get to read its program and take some
of its parts. Beating four of a group opens the next.

## Play

```sh
./defmech
```

The first run copies pinned versions of Generix, GLisp and cl-side2 from
`~/Repos/cl-lilac` into `build/`, then compiles them. It needs SBCL, a C
compiler, Mesa EGL and a Wayland desktop, and a Generix checkout with its
native libraries built. Your program is saved in
`~/.local/share/defmech/pilot.lisp`, your parts and wins in `garage.txt` beside
it, and the program that last beat each rival in `winners/`. Cards go in `cards/`.

```sh
./play-live
```

This opens the game inside the Generix desktop you are already using, with no
nested desktop. Run it again after changing the code and the window reopens
with the new version. Your program is kept.

| Watching | |
|---|---|
| Space | Play or pause |
| Left, Right | Step one tick. Add Shift for a second |
| `[` `]` | Previous or next time you were hurt |
| E | Edit the form behind the current move |
| S | Sound on or off |
| C | Change camera: side, chase, map. Drag the arena to swing round |
| F1 or M | Open the manual |
| Enter | Fight. Add Shift to fight on from here |

| Editing | |
|---|---|
| Ctrl+Enter | Fight. Add Shift to fight on from here |
| Tab | Finish the word you are typing |
| Alt+Up, Alt+Down | Change the number under the caret |
| Ctrl+Z, Ctrl+Y | Undo, redo |
| Escape | Back to the replay |

## Parts

A mech has legs, plate, two arms, two shoulders, boosters, a radar, a cooler and a
computer with room for chips. Each arm and each shoulder can carry a weapon, and
your program names them: `left-arm`, `right-arm`, `left-shoulder`, `right-shoulder`.
There is one of each part, so two guns means two different guns. A plain `(fire)`
shoots everything that is ready, and `(fire left-arm)` only what that hand holds.

A hit lands on a place: an arm, a shoulder, the legs or the body. A shot hits what
its path meets, so a mech that circles shows one arm, and a shield on the other does
nothing. What is shot off stops working, wrecked legs only crawl, and the fight ends
when the body is gone. With the scope chip a program can aim: `(fire right-arm (part
rival legs))`. When time runs out, whoever was hurt less wins.

Energy is one pool. The generator fills it, and every radar and computer you fit
slows that down. Bursts, vents, missiles and beams take some, and do not happen
without it; guns that throw metal take none. A program can ask with `(energy)`.

A radar has a range and a width, and reads far things a little wrong. A rival it
has lost stays where it was last seen. Jammers, decoys and shade plate make that
worse for the other side. `(seen? rival)` asks.

A computer thinks 6 to 30 times a second and keeps only so many values. A second
computer runs `(second ...)` every tick beside the first. A reflex chip runs
`(on hit ...)` the moment something happens.

Parts decide more than numbers: they decide which
words your program knows. The hound radar brings `missile`, the bat radar brings
`pillar` and `clear?`, the survey chip brings `spot`. The manual greys out what
your mech does not know yet and says what it needs.

There are 98 kinds of part, and three makers who build their own versions of
many of them, 197 in all. Kestrel builds light and quick, Brandt heavy and
hard-hitting, Lumen cool and thrifty. A maker's part is not won in a fight: it is
what a rival gives for a mark (see below). Some weapons do a second thing: a
torch heats what it burns, a ram shoves, a pick goes through an arm to the body.

Everything has weight. Legs carry a limited load, and a mech walks faster the
less of it is used. Bursts get shorter with weight too. Pointing at a part in the
garage shows what it would change, and pointing at a rival shows its whole kit.

The computer decides how much your program may think: 64 steps a tick at first,
700 at most. The window shows how many it is using.

Your mech looks like its parts, and so does your rival's. "Try 100 starts" says
how good a program really is. Win 90 of them and the rival is mastered.
"Try them all", in the list of rivals, sends one program against everyone you have
beaten. Beating all of them with one program is the last goal.

![The last blow, and what is left](docs/pictures/kill.png)

## Marks

A rival you have beaten can be beaten better. "Try 100 starts" counts the words in
your program, the weight of your mech and the seconds it needs to win. Win at least
75 of the 100 and your best numbers are kept, with the program that set each one. The
list of rivals shows them beside the marks to reach. Click a number to load its program.

Each mark you reach gives a part from one of the makers. Point at a mark to see
which. There is nothing to buy and nothing to repeat: a fight gives the plain
parts, and doing it well gives the rest.

## Cards

A card is a file with one mech on it: its parts on the first line, after `;mech:`,
then its program. "Make a card" keeps your present mech, so you can fight your older self
later. Put someone else's card in `~/.local/share/defmech/cards/` and it turns up
in the Cards tab, ready to fight. Its program goes through the same reader as yours
and can do nothing but give orders to a mech. Cards win you no parts.

"League" lets every card fight every other and shows who beats whom. The best
leagues have no best mech.

## The language

A small Lisp with one namespace, lexical scope and functions as values. It has
few words on purpose. Tactics come from combining them.

| | |
|---|---|
| **Things** | `me` `rival` `wall` `missile` `missiles` `mine` `mines` `pillar` `pillars` |
| **Questions about any thing** | `distance` `bearing` `height` `speed` `course` `clear?` `heat` `armor` |
| **Orders, given a direction** | `move` `turn` `boost` `fire` |
| **Making words** | `define` `let` `let*` `lambda` `macro` |
| **Remembering** | `state` `set` |
| **Time and chance** | `clock` `roll` |

A direction is a thing, or degrees from your nose. `spot` makes a new thing out
of a place, so you can walk to it, aim at it or measure to it.

`advance`, `circle`, `dodge` and the like are not built in. They are a library
written in the same language, and the manual shows the source:

```lisp
(define (circle side) (move (+ (bearing rival) side)))
```

Your own `define` replaces the library's. Some things that need no word of
their own:

```lisp
(when missile (fire right-arm missile))         ; shoot missiles down
(move (beyond pillar rival 4))                  ; hide from the rival
(move (spot rival back 8))                      ; get behind it
(fire right-arm (spot rival (course rival) 3))  ; aim where it is going
(fire right-arm (or (part rival right-arm) rival)) ; its gun first, then the rest
(move (least (lambda (p) (distance p rival))    ; cover nearest to it
             pillars))
```

- Each part takes one order a tick: legs, turning, boosters, each arm, each
  shoulder and the cooler. A later order replaces an earlier one for the same part.
- When the steps for a tick run out, the program stops thinking and
  keeps the orders it has given. Defining a function is free, calling it is not.
- Nothing is remembered from one tick to the next, except what you name with
  `state`. That needs the memory chip.
- A function gets the values of its inputs. A `macro` gets the forms themselves,
  so it can decide whether an order happens at all.
- Asking about something that is not there gives nil, and comparing nil is false.
- With no `turn` order the mech turns to its rival, but not instantly. Weapons
  reach 30 degrees either side of the nose.
- Pillars stop shells and missiles. A shell aimed at a missile bursts beside it.
- Shooting and boosting make heat. At 100 the mech shuts down for two and a half
  seconds. Hits from behind do double damage.
- Boosters recover on the ground, so nobody can jump all the time.

The replay marks the order being followed, every call it came through and every
test that let it. The manual in the game explains each word and shows its value at
that moment. It opens by itself while you edit.

## Inside

| System | |
|---|---|
| `defmech/core` | Language and simulation. No dependencies, integers only |
| `defmech/look` | The 3D picture. Plain Lisp, no GPU and no dependencies |
| `defmech/session` | Editing, replays, the manual and saves |
| `defmech/generix` | The window |

The picture is drawn in software at about 340 by 160 and enlarged. Corners snap
to whole pixels, textures warp and colour is dithered to 15 bits, as on a
PlayStation. `tools/bench` saves stills and measures programs against each other.

`./check` tests the rules. `./check --desktop` also drives the window in a
headless compositor. `./check --live` rehearses `./play-live` on a throwaway
headless copy of the installed desktop.
