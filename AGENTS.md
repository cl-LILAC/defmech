# Working on DEFMECH

- Work in a git worktree on a branch from `main`. Push `main` after merging.
- `defmech/core` has no dependencies, uses integer arithmetic only and is
  deterministic. The same programs and seed must always give the same match.
- Player programs are parsed by our own reader. Never pass them to `read`,
  `eval` or `compile`.
- Every order, shot and hit keeps the source form that caused it.
- `./defmech` runs the game in its own SBCL process. `./play-live` loads it into
  the running desktop, where it shares the main thread and heap. Never load it
  there with ASDF: the desktop would rebuild itself.
- Run `./check` before merging. Run `./check --live` after touching `play-live`
  or how the window opens.
