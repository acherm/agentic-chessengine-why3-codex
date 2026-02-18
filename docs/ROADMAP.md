# WhyML Chess Engine Roadmap

## Phase 1: Correctness baseline

- Split `src/whyml/engine.mlw` into smaller modules:
  - `types`
  - `board`
  - `movegen`
  - `search`
- Implement fully legal move generation:
  - castling
  - en-passant
  - in-check filtering
- Add deterministic perft checks from known FEN positions.

Success criteria:

- perft depth 1..5 match reference counts for core test suite
- no illegal move ever returned by search

## Phase 2: Why3 proofs and invariants

Prove key invariants around board and move application:

- kings always present
- side-to-move toggles correctly
- move application preserves board consistency
- unmake(move(apply(pos,m))) restores position

Success criteria:

- VCs discharge automatically or with manageable interactive proofs

## Phase 3: UCI integration

- Extract WhyML to OCaml.
- Implement thin OCaml UCI loop.
- Add test harness for:
  - `uci`
  - `isready`
  - `position startpos moves ...`
  - `go movetime ...`

Success criteria:

- engine runs under `cutechess-cli` with no protocol errors

## Phase 4: Strength improvements

- iterative deepening
- transposition table
- move ordering (captures, killers, history)
- quiescence
- tapered eval (material + PST + mobility)

Success criteria:

- stable +150 Elo over Phase 3 baseline at same TC

## Phase 5: Rating methodology

- Run fixed suites at 2-3 time controls.
- Use equal-color games, fixed openings, and enough volume.
- Track confidence intervals and publish benchmark reports.

Success criteria:

- reproducible Elo trend with CI narrower than +/- 40 for main baseline
