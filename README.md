# DEFMECH

Program a mech in Lisp, then watch it fight. Part of
[LILAC](https://github.com/cl-LILAC).

You never touch the controls. You write a small program that runs 30 times a
second. When it loses, you scrub back to the moment it went wrong, see which
form was in charge, change it and fight on from there.

```lisp
(cond
  ((> (distance rival) 12) (advance))
  (else                    (circle left)))

(fire)
```

That is your first program. It loses. A small change is enough to win, and
there is more than one that works.

## Play

```sh
./defmech
```

The first run copies pinned versions of Generix, GLisp and cl-side2 from
`~/Repos/cl-lilac` into `build/`, then compiles them. It needs SBCL, a C
compiler, Mesa EGL and a Wayland desktop, and a Generix checkout with its
native libraries built. Your program is saved in
`~/.local/share/defmech/pilot.lisp`.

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

## The language

A small Lisp with one namespace, lexical scope and functions as values. It has
few words on purpose. Tactics come from combining them.

| | |
|---|---|
| **Things** | `me` `rival` `missile` `missiles` `wall` `pillar` `pillars` |
| **Questions about any thing** | `distance` `bearing` `height` `speed` `course` `clear?` `heat` `armor` |
| **Orders, given a direction** | `move` `turn` `boost` `fire` |
| **Making words** | `define` `let` `let*` `lambda` |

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
(when missile (fire cannon missile))            ; shoot missiles down
(move (beyond pillar rival 4))                  ; hide from the rival
(move (spot rival back 8))                      ; get behind it
(fire cannon (spot rival (course rival) 3))     ; aim where it is going
(move (least (lambda (p) (distance p rival))    ; cover nearest to it
             pillars))
```

- Each part takes one order a tick: legs, turning, boosters, cannon and rack. A
  later order replaces an earlier one for the same part.
- A program gets 256 evaluation steps a tick. After that it stops thinking and
  keeps the orders it has given. Defining a function is free, calling it is not.
- Nothing is remembered from one tick to the next.
- Asking about something that is not there gives nil, and comparing nil is false.
- With no `turn` order the mech turns to its rival, but not instantly. Weapons
  reach 30 degrees either side of the nose.
- Pillars stop shells and missiles. A shell aimed at a missile bursts beside it.
- Shooting and boosting make heat. At 100 the mech shuts down for two and a half
  seconds. Hits from behind do double damage.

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
