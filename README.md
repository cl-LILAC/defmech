# DEFMECH

Program a mech in Lisp, then watch it fight. Part of
[LILAC](https://github.com/cl-LILAC).

You never touch the controls. You write a small program that runs 30 times a
second. When it loses, you scrub back to the moment it went wrong, see which
form was in charge, change it and fight on from there.

```lisp
(cond
  ((> distance 12) (advance))
  (else            (circle left)))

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
native libraries built. Your program is saved in `~/.local/share/defmech/`.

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

The manual in the game explains every word, shows its value at this moment of the
replay and offers an example to use. It opens by itself while you edit.

**Readings:** `distance` `off-aim` `heat` `armor` `missile` `rival-heat`

**Orders:** `(advance)` `(retreat)` `(circle left)` `(dodge right)` `(jump)`
`(fire)` `(launch)`

**Choices:** `if` `when` `unless` `cond` `do` `and` `or` `not` `<` `>` `<=`
`>=` `=` `+` `-` `*`

- Moving, bursts (`dodge` and `jump`), the cannon and the missile rack are
  separate. A later order replaces an earlier one of the same sort.
- A program gets 64 evaluation steps a tick. After that it stops thinking, and
  keeps the orders it has already given.
- `missile` is nil when nothing is coming. Comparing nil is always false.
- Turning to face the rival is automatic, but not instant. The cannon swings
  30 degrees either side of the nose.
- Firing, launching and bursts make heat. At 100 the mech shuts down for two
  and a half seconds.
- Hits from behind do double damage.

## Inside

| System | |
|---|---|
| `defmech/core` | Language and simulation. No dependencies, integers only |
| `defmech/look` | The 3D picture. Plain Lisp, no GPU and no dependencies |
| `defmech/session` | Editing, replays, the manual and saves |
| `defmech/generix` | The window |

The picture is drawn in software at about 340 by 160 and enlarged. Corners snap
to whole pixels, textures warp and colour is dithered to 15 bits, as on a
PlayStation. `sbcl --script tools/shots.lisp side` saves stills of a fight.

`./check` tests the rules. `./check --desktop` also drives the window in a
headless compositor. `./check --live` rehearses `./play-live` on a throwaway
headless copy of the installed desktop.
