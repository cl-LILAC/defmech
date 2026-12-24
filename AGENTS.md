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
- `defmech/look` turns a replay and a tick into a picture. It keeps no other state,
  so scrubbing works, and it can never change a fight.
- Every word in the language needs a page in `src/manual.lisp`, filed under the
  part that provides it. New files also go in the list in `play-live`.
- `./defmech` runs the game in its own SBCL process. `./play-live` loads it into
  the running desktop, where it shares the main thread and heap. Never load it
  there with ASDF: the desktop would rebuild itself.
- Run `./check` before merging. Run `./check --live` after touching `play-live`
  or how the window opens.
