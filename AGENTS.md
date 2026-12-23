# Working on DEFMECH

- Work in a git worktree on a branch from `main`. Push `main` after merging.
- `defmech/core` has no dependencies, uses integer arithmetic only and is
  deterministic. The same programs and seed must always give the same match.
- Player programs are parsed by our own reader. Never pass them to `read`,
  `eval` or `compile`.
- Every order, shot and hit keeps the source form that caused it.
- The game runs in its own SBCL process, outside the Generix desktop image.
- Run `./check` before merging.
