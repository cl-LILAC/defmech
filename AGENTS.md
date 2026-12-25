# Working on DEFMECH

- Work in a git worktree on a branch from `main`. Push `main` after merging.
- `defmech/core` has no dependencies, uses integer arithmetic only and is
  deterministic. The same programs and seed must always give the same match.
- Player programs are parsed by our own reader. Never pass them to `read`,
  `eval` or `compile`.
- Every order, shot and hit keeps the source form that caused it and the calls that
  led there. A new way of calling functions must keep that chain.
- Keep the language general. Before adding a word for a tactic, try to write it in
  `src/library.lisp`. Add a built-in only for something that cannot be written.
- A mistake a program makes while running gives nil and a note for the report. It
  never stops the fight. Catch what can be caught in the parser.
- `defmech/look` turns a replay and a time into a picture. It keeps no other state,
  so scrubbing works, and it can never change a fight. Time may lie between two ticks,
  so use `film-between`, and `film-at` for whole ones. A film goes on after a kill;
  the fight does not.
- Every word in the language needs a page in `src/manual.lisp`, filed under the
  part that provides it. New files also go in the list in `play-live`.
- `./defmech` runs the game in its own SBCL process. `./play-live` loads it into
  the running desktop, where it shares the main thread and heap. Never load it
  there with ASDF: the desktop would rebuild itself.
- Run `./check --all` before merging. It takes about ten seconds.
- `tests/players/` holds simple programs: some that test players won with, and some built
  from early and mid-game parts. Run `tools/bench gate` after a change to parts or rivals.
  It counts only rivals a player's parts could have reached. None should beat more than
  half of those. Until the ladder is regrouped at stage 6 the limit is 60 in 100.
  `tests/general.lisp` is the opposite: one careful program. `tools/bench gauntlet` on it
  should beat all but two rivals.
  If it stops doing so, clever code no longer pays.
- `tools/bench` measures programs against each other, tells a fight in words and
  makes pictures. `tools/bench golden save` before a change to the look, then
  `tools/bench golden check`, shows what moved.
- `tools/drive` opens the real window without a screen and plays it one step at a
  time: press, type, read the screen as text, take a picture. Use it to try a change
  the way a player would.
- Rivals live in `src/ladder.lisp` and `programs/rivals/`. Each has an answer in
  `tests/answers/` made only of parts a player can have by then, and `./check` proves
  it wins. `tools/bench search RIVAL` says how many random sensible mechs win, which
  is the measure of difficulty. After changing any number in `src/parts.lisp`, run
  `tools/bench answers` and look again.
