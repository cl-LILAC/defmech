# The big parts list

Decided with the owner on 2026-12-25. The goal is to grow from 34 parts to about 100
distinct parts, plus maker variants up to about 200, with builds that differ in how
they fight and in how they think.

Not in scope: money or grinding, parts with random traits, damage types with a
resistance table, tuning parts by hand, the hybrid arena mode.

## Decisions

| Area | Decision | Why |
|---|---|---|
| Size | About 100 distinct parts. 3 or 4 makers with a house style bring it to about 200 | You learn four styles once, not 100 variants |
| Mounts | Two arms and two shoulders | The most build variety |
| Damage | By place: arms, shoulders, legs, body | Programs must cope with losing kit |
| Aiming | Shots go for the centre by default, and where they land follows from direction. With a targeting chip, programs can aim at a part with targeting the player writes | Keeps the language general |
| Power | One live energy pool. The generator refills it, fitted kit slows the refill, big actions drain it | One number that matters in the garage and in code |
| Sensing | Range and arc, decoys and jammers, and noisy readings | Filtering what you sense becomes a skill |
| Computers | Reaction time, memory size, reflexes, and a second small program | You build the machine your code runs on |
| Winning parts | A win gives a rival's main parts. Its marks give the rest | Marks get a purpose |
| Ladder | About 36 rivals in six groups of six, one new system per group | The early game stays small |
| Old saves | A clean break: new names only, saves converted | A cleaner language |
| Delivery | Onto `main` in stages | Each step can be tried sooner |

## What must stay true

- The same program and the same start give the same fight. Noise comes from the seed.
- The language keeps general parts, with no word per tactic.
- Every order still traces back to the code that caused it, including orders from
  reflexes and the second program.
- The current look stays, an idle window costs nothing, and painting stays about as fast.
- A saved program is converted at each stage, and a copy of the old save is kept.

## Assumed, not confirmed by the owner

- A knocked-out part stops working, wrecked legs crawl, and the fight ends when the
  body is gone.
- Single weapons may have side effects, such as heating the target or draining its energy.

## Stages

Each stage lands on `main` when `./check --all` passes, and adds its group of rivals.

- [x] 0. Tools that judge parts: `tools/bench usage` says how much each part helps, and against whom
- [x] 1. Mounts: two arms and two shoulders. Three new rivals in a group called the docks (carbine, lance, mortar)
- [x] 2. Damage by place, and targeting. Three new rivals in a group called the range (scope, cage, buckler)
- [x] 3. Power: one energy pool. Three new rivals in a group called the grid (laser, bank, arc, tank, dynamo, reactor)
- [x] 4. Sensing: radar range, width and noise, decoys, a jammer, shade plate. Three new rivals in a group called the fog
- [x] 5. Computers: thinking rate, memory size, a second computer, reflexes. Three new rivals in a group called the mill
- [x] 6. Makers and variants, and the ladder at 36 rivals: 98 kinds of part, 99 makers' versions, six groups of six
- [x] 7. Passes on animation, art and juice, and a round of blind test players
