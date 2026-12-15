# `rolling-stones` 2.0 Findings & Benchmark Log

Running log of solve times, model sizes, performance bottlenecks, and API observations discovered while building `plethora-of-puzzles` against local `rolling-stones` 2.0.

---

## Batch 1 — Tier 1 (Pure Boolean SAT & Weighted Cardinality)

All 6 Tier 1 puzzles solved in **3–10 ms** with minimal conflicts (12 tests, 38 assertions, 0 failures).

| Instance | Time (ms) | Solver | SAT Vars | Clauses | Card | PB | Conflicts | Decisions |
|----------|----------:|--------|---------:|--------:|-----:|---:|----------:|----------:|
| Minesweeper 6×6 | 5.9 | `:sat` | 36 | 20 | 20 | 0 | 0 | 0 |
| Light Up 7×7 | 9.7 | `:sat` | 38 | 48 | 27 | 0 | 0 | 0 |
| Star Battle 5×5 (1-star) | 3.3 | `:sat` | 25 | 0 | 31 | 0 | 1 | 7 |
| Star Battle 8×8 (2-star) | 6.1 | `:sat` | 64 | 0 | 73 | 0 | 19 | 30 |
| Tents 6×6 | 7.7 | `:sat` | 61 | 75 | 44 | 0 | 0 | 0 |
| Dominosa 4×5 (0..3) | 3.1 | `:sat` | 31 | 2 | 28 | 0 | 0 | 0 |
| Dominosa 6×7 (0..5) | 4.6 | `:sat` | 71 | 3 | 60 | 0 | 1 | 1 |
| Kakurasu 5×5 | 3.1 | `:pb` | 25 | 0 | 0 | 20 | 0 | 0 |
| Kakurasu 7×7 | 4.8 | `:pb` | 49 | 0 | 0 | 27 | 0 | 3 |

### Observations & Potential `rolling-stones` Improvements
1. **No bottlenecks in Tier 1:** Native Sat4j cardinality (`exactly`, `at-most`) and automatic `:sat` vs. `:pb` dispatch (as seen in Kakurasu's weighted `exactly` maps) performed cleanly with zero friction.
2. **Projected solution enumeration (`:project` / blocking-variable subset):** In **Tents**, the model introduces helper variables `[:pair tree tent]` alongside primary variables `[:tent r c]`. When checking puzzle uniqueness via `solutions-symbolic-formula`, symmetric tree-tent cycles produce multiple SAT models with identical `[:tent r c]` assignments (handled here via `distinct`). For puzzles with many auxiliary decision variables (which will also come up in Tier 4 graph/flow puzzles), an optional `:project` (or `:decision-vars`) option on `solutions` that blocks only on a chosen subset of user variables could prevent exponential duplicate enumeration during uniqueness checks.
3. **`core` compile-only stats:** `rolling-stones.fd` and `rolling-stones.bv` both expose `stats`, whereas `rolling-stones.core` does not yet expose a top-level `sat/stats` convenience wrapper around `pb/ir-stats` (only post-solve `(meta sol)`).
4. **Puzzle generation bonus:** Combining a separated `base-model` with `{:strategy :random}` made generating verified unique test puzzles fast and idiomatic.

---

## Batch 2 — Tier 2 (Classic FD, `all-different`, Arithmetic & Reification)

All 7 Tier 2 puzzles (including Killer Sudoku and 2-clue Miracle Sudoku) passed (total suite: **25 tests, 73 assertions, 0 failures**).

| Instance | Time (ms) | Solver | SAT Vars | Clauses | Card | PB | Conflicts | Decisions | Encodings |
|----------|----------:|--------|---------:|--------:|-----:|---:|----------:|----------:|-----------|
| Sudoku Classic 9×9 | 24.9 | `:sat` | 576 | 346 | 256 | 0 | 0 | 0 | `:const 17, :direct 64` |
| Sudoku Killer (0 givens, 35 cages) | 47.7 | `:pb` | 684 | 116 | 574 | 60 | 48 | 190 | `:direct 76, :const 5` |
| Sudoku Miracle (2 givens) | 304.6 | `:pb` | 2,651 | 6,536 | 316 | 608 | 1,392 | 8,055 | `:order 144, :direct+order 79, :const 2` |
| KenKen 4×4 | 8.4 | `:pb` | 89 | 34 | 41 | 40 | 1 | 5 | `:direct 15, :const 6` |
| KenKen 6×6 | 11.5 | `:pb` | 201 | 93 | 79 | 62 | 8 | 10 | `:direct 27, :const 12` |
| Futoshiki 5×5 | 4.8 | `:pb` | 166 | 284 | 66 | 2 | 0 | 0 | `:direct+order 14, :direct 8, :const 3` |
| Kakuro 5×5 | 11.0 | `:pb` | 99 | 0 | 83 | 16 | 593 | 1,005 | `:direct 11` |
| `SEND+MORE=MONEY` | 6.3 | `:pb` | 78 | 0 | 18 | 2 | 212 | 281 | `:direct 8` |
| `SEND+MOST=MONEY` (max) | 29.8 | `:pb` | 78 | 0 | 18 | 2 | 1,029 | 1,497 | `:direct 8` |
| Skyscrapers 5×5 | 28.8 | `:sat` | 545 | 2,049 | 94 | 0 | 11 | 27 | `:order 60, :direct+order 25` |
| Skyscrapers 6×6 | 58.7 | `:sat` | 996 | 3,893 | 139 | 0 | 48 | 131 | `:order 96, :direct+order 36` |
| ABC View 5×5 (`A..C`) | 9.1 | `:sat` | 140 | 120 | 75 | 0 | 10 | 71 | `:direct 25` |

### `rolling-stones` 2.0 Optimization Findings & Implemented Fixes (Tier 2)

1. **[FIXED in `rolling-stones/src/rolling_stones/fd.clj`] Singleton-domain (`:const`) variables folded in `flatten-linear-expr`:**
   - **Before:** Futoshiki 5×5 emitted `pb=2` and dispatched to `:solver :pb` because `(fd/< x y)` against a given cell `y` tightened to `:const` left `y` in `:var-coeffs`, bypassing both the 1-var unary fast path and `try-two-order-vars-post!`.
   - **Fix:** Fold singleton-domain variables (`(= (dom-min d) (dom-max d))`) directly into `:offset` inside `flatten-linear-expr`.
   - **Impact:**
     - **Futoshiki 5×5:** `:pb` (`pb=2`, 166 vars, 284 clauses) → **`:sat`** (`pb=0`, 154 vars, 250 clauses).
     - **Bonus win on KenKen:** cages touching `:=` givens folded automatically, cutting PB constraints on KenKen 4×4 from `40 → 20` and on KenKen 6×6 from `62 → 40` (conflicts `8 → 1`, decisions `10 → 1`).

2. **[FIXED in `rolling-stones/src/rolling_stones/fd.clj`] Algebraic rewrite of `|e| <op> k` and `k <op> |e|` for constant `k`:**
   - **Before:** Miracle Sudoku took **304.6 ms** on `:pb` (`2,651` SAT vars, `6,536` clauses, `608` PB constraints, `1,392` conflicts, `8,055` decisions) because each of the 144 `(fd/!= (fd/abs (fd/- a b)) 1)` constraints allocated an auxiliary `:order` variable + PB constraints.
   - **Fix:** Added `rewrite-abs-const-rel` in `desugar-expr-node` for `FDRel` when either side is `FDAbs` and the other side folds to a constant `k` (handling all 6 relations `=`, `!=`, `<`, `<=`, `>`, `>=`, all signs of `k`, both top-level and guarded/reified contexts, while preserving partial-expression definedness guards).
   - **Impact on Miracle Sudoku (2 givens):**
     - Time: **304.6 ms → 58.3 ms** (**5.2× faster**)
     - Solver: **`:pb` → `:sat`** (`pb: 608 → 0`)
     - SAT vars: **2,651 → 711** (**3.7× fewer**, `aux-fd-vars: 144 → 0`)
     - Conflicts: **1,392 → 38** (**36× fewer**)
     - Decisions: **8,055 → 118** (**68× fewer**)

3. **Skyscrapers `reductions fd/max-of` works cleanly on `:sat`:**
   - The 3-line visibility encoding using `(reductions fd/max-of line)` and auto-promoted `fd/>` Booleans inside `fd/sum` compiled to **0 PB constraints** (`:solver :sat`) and solved 6×6 Skyscrapers in ~40 ms (48 conflicts).

---

## Batch 3 — Tier 3 (Automata, Tables, Counting & Dual Viewpoints)

All 6 Tier 3 puzzle namespaces passed (total suite: **38 tests, 109 assertions, 0 failures**).

| Instance | Time (ms) | Solver | SAT Vars | Clauses | Card | PB | Conflicts | Decisions | Encodings |
|----------|----------:|--------|---------:|--------:|-----:|---:|----------:|----------:|-----------|
| Nonogram 5×5 (mono) | 31.2 | `:sat` | 130 | 367 | 9 | 0 | 0 | 0 | `:direct 40, :const 45` |
| Nonogram 5×5 (2-color) | 21.7 | `:sat` | 147 | 386 | 11 | 0 | 0 | 0 | `:direct 45, :const 40` |
| Nonogram 10×10 (mono) | 78.6 | `:sat` | 1,431 | 4,004 | 122 | 0 | 0 | 0 | `:direct 280, :const 40` |
| Binairo 6×6 | 46.4 | `:pb` | 325 | 234 | 18 | 182 | 2 | 86 | `:direct+order 26, :const 10` |
| Binairo 8×8 (11 givens) | 64.9 | `:pb` | 1,024 | 614 | 31 | 612 | 9 | 348 | `:direct+order 53, :const 11` |
| Zebra (1962 classic) | 11.9 | `:pb` | 244 | 341 | 96 | 8 | 5 | 11 | `:direct 48, :const 2` |
| Einstein's Riddle | 10.8 | `:pb` | 246 | 342 | 96 | 12 | 0 | 1 | `:direct 48, :const 2` |
| Crossword 5×5 (30 words) | 19.1 | `:pb` | 356 | 422 | 19 | 130 | 3 | 78 | `:direct 20, :const 1` |
| Number Lock (3 digits) | 6.7 | `:sat` | 128 | 288 | 10 | 0 | 0 | 0 | `:order 8, :direct+order 8, :direct 5` |
| Mastermind 4×6 (dups) | 6.5 | `:pb` | 113 | 280 | 13 | 4 | 0 | 0 | `:direct 4, :order 6, :direct+order 7` |
| Magic Seq `n=15` (redundant) | 29.3 | `:pb` | 1,110 | 5,355 | 15 | 4 | 18 | 51 | `:direct 15` |
| Magic Seq `n=15` (bare) | 27.2 | `:sat` | 1,110 | 5,355 | 15 | 0 | 83 | 212 | `:direct 15` |

### `rolling-stones` 2.0 Optimization Findings & Implemented Fixes (Tier 3)

1. **[FIXED in `rolling-stones/src/rolling_stones/fd.clj`] Polarity-aware `try-two-direct-vars-reify!` fast path for reified `=` / `!=`:**
   - **Before:** Top-level `post-fd-rel!` had `try-two-direct-vars-post!`, but `reify-fd-rel!` lacked a direct-var fast path and fell back to 2 PB constraints per reified `=` or `!=`. That caused Binairo 8×8 to emit `612` PB constraints (`1,024` SAT vars), Crossword 5×5 to emit `130` PB (`356` SAT vars), and Zebra/Einstein to emit `8–12` PB.
   - **Fix:** Added `try-two-direct-vars-reify!` in `fd.clj` (pure polarity-aware ternary clauses over direct literals, 0 PB constraints, 0 extra aux vars beyond the reification literal).
   - **Impact:**
     - **Binairo 6×6:** `:pb` → **`:sat`**, PB `182 → 0`, SAT vars `325 → 143` (**2.3× fewer**)
     - **Binairo 8×8:** `:pb` → **`:sat`**, PB `612 → 0`, SAT vars `1,024 → 412` (**2.5× fewer**)
     - **Zebra (1962 classic):** `:pb` → **`:sat`**, PB `8 → 0`, conflicts `5 → 3`, decisions `11 → 7`
     - **Einstein's Riddle:** `:pb` → **`:sat`**, PB `12 → 0`, solved with **0 conflicts and 0 decisions** (pure unit propagation)
     - **Crossword 5×5:** `:pb` → **`:sat`**, PB `130 → 0`, SAT vars `356 → 226`

2. **`fd/regular` is rock-solid and fast:**
   - All three Nonogram instances (5×5 mono, 5×5 2-color, 10×10 mono) solved with **0 conflicts, 0 decisions, 0 PB constraints** on pure `:sat`.

3. **Magic Sequence implied constraints:**
   - Adding `sum(x) = n` and `sum(i*x_i) = n` cut conflicts on `n = 15` by **4.6×** (`83 → 18` conflicts, `212 → 51` decisions).

---

## Batch 4 — Tier 4 (Loops, Paths, Trees & Connectivity)

All 11 Tier 4 graph puzzle namespaces passed (total suite: **53 tests, 152 assertions, 0 failures**).

| Instance | Time (ms) | Solver | SAT Vars | Clauses | Card | PB | Conflicts | Decisions |
|----------|----------:|--------|---------:|--------:|-----:|---:|----------:|----------:|
| Slitherlink 5×5 (`fd/hcp`) | 97.7 | `:pb` | 2,038 | 6,128 | 74 | 34 | 333 | 1,602 |
| Masyu 5×5 (`fd/hcp`) | 38.6 | `:pb` | 1,137 | 3,151 | 46 | 23 | 41 | 368 |
| Yajilin 6×6 (`fd/hcp`) | 28.6 | `:pb` | 1,022 | 2,707 | 65 | 10 | 23 | 132 |
| Flow Free 5×5 (`:level`) | 43.5 | `:sat` | 719 | 2,287 | 65 | 0 | 0 | 51 |
| Flow Free 5×5 (`:acyclic`) | 42.9 | `:sat` | 910 | 3,322 | 65 | 0 | 0 | 74 |
| Flow Free 5×5 (`:multi-path`) | 81.2 | `:pb` | 4,345 | 14,109 | 132 | 97 | 5 | 747 |
| Flow Free 7×7 (`:level + no-2x2`) | 104.0 | `:sat` | 2,605 | 9,412 | 133 | 0 | 0 | 100 |
| Flow Free 7×7 (`:acyclic + no-2x2`) | 103.8 | `:sat` | 3,080 | 12,662 | 133 | 0 | 0 | 143 |
| Flow Free 7×7 (`:multi-path + no-2x2`) | 314.5 | `:pb` | 20,483 | 77,290 | 366 | 303 | 24 | 4,614 |
| Hidato 5×5 (`:step`) | 69.3 | `:sat` | 350 | 457 | 28 | 0 | 3 | 12 |
| Hidato 5×5 (`:path`) | 35.9 | `:sat` | 1,249 | 6,773 | 62 | 0 | 15 | 103 |
| Knight's Tour 6×6 (`:hcp`) | 30.5 | `:sat` | 1,116 | 3,734 | 32 | 0 | 282 | 1,217 |
| Knight's Tour 6×6 (`:circuit`) | 76.9 | `:sat` | 1,528 | 10,757 | 68 | 0 | 311 | 1,084 |
| Knight's Tour 8×8 (`:hcp`) | 316.4 | `:sat` | 3,026 | 13,040 | 60 | 0 | 3,559 | 24,516 |
| Knight's Tour 8×8 (`:circuit`) | 410.6 | `:sat` | 4,588 | 42,053 | 124 | 0 | 1,152 | 5,584 |
| Hitori 5×5 (`fd/connected`) | 20.7 | `:sat` | 1,691 | 5,274 | 33 | 0 | 72 | 384 |
| Nurikabe 5×5 (`fd/connected`) | 30.5 | `:sat` | 1,974 | 5,956 | 63 | 0 | 8 | 494 |
| Bridges 7×7 (`fd/connected`) | 4.9 | `:sat` | 237 | 549 | 10 | 0 | 4 | 74 |
| Slant 4×4 (`fd/acyclic`) | 11.8 | `:sat` | 849 | 2,522 | 31 | 0 | 0 | 81 |
| Pipes 4×4 (`fd/tree`) | 8.5 | `:sat` | 435 | 1,253 | 1 | 0 | 30 | 150 |
| Pipes 5×5 (`fd/tree`) | 18.1 | `:sat` | 938 | 3,062 | 1 | 0 | 36 | 237 |

### `rolling-stones` 2.0 Optimization Findings & Implemented Fixes (Tier 4)

1. **[FIXED in `rolling-stones/src/rolling_stones/fd.clj`] Pure-SAT encoding of non-spanning `fd/hcp` and `fd/path` degree-2 & nontriviality constraints:**
   - **Before:** Non-spanning `fd/hcp` and `fd/path` posted `(IMP b (at-least 2 lits))` (in `emit-sum-eq-2bool`) and `(IFF nt (at-least 2 nvars))` (in `:hcp` nontriviality), which lowered to weighted PB constraints (`coeff = 2`) and forced Sat4j-PB on Slitherlink (`34` PB), Masyu (`23` PB), Yajilin (`10` PB), and Flow Free `:multi-path` (`97` / `303` PB).
   - **Fix:** Added `emit-imp-at-least-2` (`k` pure clauses for `k <= 5`, unweighted duplicated-guard `at-least 2` for `k > 5`) and `emit-iff-at-least-2` (linear prefix-OR chain for reverse direction) in `fd.clj`.
   - **Impact:**
     - **Slitherlink 5×5:** `:pb` (`34` PB, `333` conflicts) → **`:sat`** (`0` PB, **`58` conflicts** — **5.7× fewer conflicts**)
     - **Masyu 5×5:** `:pb` (`23` PB, `41` conflicts) → **`:sat`** (`0` PB, **`22` conflicts**)
     - **Yajilin 6×6:** `:pb` (`10` PB, `23` conflicts) → **`:sat`** (`0` PB, **`17` conflicts**)
     - **Flow Free `:multi-path` (5×5 & 7×7):** `:pb` (`97` / `303` PB) → **`:sat`** (`0` PB)
   - Also updated `rolling-stones/README.md` to remove Numberlink / Flow Free from `fd/path`'s "Good for:" list (keeping Hidato, where spanning directed `fd/path` outperformed `:step` 2×).

2. **Flow Free three-way comparison confirms the community finding — AND highlights `fd/acyclic`:**
   - Directed-flow + integer-level DAG (`:level`) and directed-flow + `fd/acyclic` (`:acyclic`) **both** solved 7×7 Flow Free in **104 ms with 0 conflicts and 0 PB constraints** (`2.6K–3.1K` SAT vars), beating `:multi-path` (`314 ms`, `20.5K` SAT vars) by **3×** (and `8×` fewer vars).
   - Also reinforced our Batch 1 `:project` observation: in `:level`, enumerating `fd/solutions` directly enumerates redundant topological `[:lvl p]` assignments for the same board, whereas blocking only on `[:x p k]` (projected enumeration) makes uniqueness checks instantaneous.

3. **Graph-init ergonomics note (`^:node` metadata on 2-element vector nodes):**
   - When passing standalone `[r c]` coordinate vectors alongside edges to `fd/hcp` / `fd/connected`, Ubergraph-style parsing treats any 2-element vector `[r c]` without `^:node` metadata as an edge `r -> c`. Tagging isolated `[r c]` nodes with `(with-meta p {:node true})` works cleanly (and Sat4j's collision error message caught it immediately).

---

## Batch 5 — Tier 5 (2D Packing, Symmetry Breaking, Parity & Bit-Vectors)

All 4 Tier 5 puzzle namespaces passed (total suite: **64 tests, 198 assertions, 0 failures**).

| Instance | Time (ms) | Solver | SAT Vars | Clauses | Card | PB | Conflicts | Decisions |
|----------|----------:|--------|---------:|--------:|-----:|---:|----------:|----------:|
| Shikaku 5×5 (`fd/diffn`) | 49.6 | `:pb` | 328 | 377 | 47 | 86 | 0 | 50 |
| Shikaku 7×7 (`fd/diffn`) | 86.8 | `:pb` | 952 | 1,050 | 98 | 230 | 75 | 1,161 |
| Map Coloring (Australia min=3) | 14.8 | `:sat` | 154 | 417 | 7 | 0 | 0 | 6 |
| Map Coloring (Planar K4 min=4) | 9.5 | `:sat` | 113 | 303 | 6 | 0 | 0 | 5 |
| Lights Out 5×5 (all-on min=15) | 10.7 | `:pb` | 80 | 270 | 0 | 0 | 54 | 59 |
| Lights Out 5×5 (sample min=3) | 9.9 | `:pb` | 80 | 270 | 0 | 0 | 46 | 54 |
| BV Invert 16-bit Mixer | 100.0 | `:sat` | 364 | 2,157 | 0 | 0 | 546 | 644 |
| BV Weak-Hash Collision (any) | 96.9 | `:sat` | 774 | 4,216 | 0 | 0 | 953 | 1,254 |
| BV Weak-Hash Collision (`:minimize :x`) | 114.9 | `:pb` | 774 | 4,216 | 0 | 0 | 1,630 | 2,653 |
| BV Crack XorShift16 (3 low bytes) | 72.0 | `:sat` | 4,830 | 19,281 | 0 | 0 | 38 | 224 |

### `rolling-stones` 2.0 Optimization Findings (Tier 5)

1. **[FIXED in `rolling-stones/src/rolling_stones/fd.clj` & `pb.clj`] Pure-SAT 2-var & small-domain 3-var unit order inequalities + zero-Tseitin `IGuardedDirect`:**
   - **Before:** Shikaku 5×5 emitted **86 PB constraints** and Shikaku 7×7 emitted **230 PB constraints** (`:solver :pb`, `75` conflicts, `1,161` decisions) because:
     1. `extract-two-order-diff` only matched opposite signs (`x - y <= k`), not same-sign sums (`x + y <= k` / `x + y >= k`), and `FDDiffn` / `FDDisjunctive` / `FDCumulative` did not tag variable sizes/durations with `:order`.
     2. 3-variable separation `(<= (+ xi dxi) xj)` in variable-size `diffn`/`disjunctive` fell back to reified PB constraints.
   - **Fix:**
     - Tagged `:dxs`/`:dys` (`FDDiffn`) and `:durations` (`FDDisjunctive`/`FDCumulative`) as `:order` in `collect-usage-tags`.
     - Generalized 2-var order inequalities (`emit-guarded-order-2var-le!`) to all four sign combinations (`±x ± y <= k` and `=`), iterating over the smaller domain.
     - Added small-domain 3-var monotone order-splitting (`emit-guarded-order-3var-le!`, guarded by `order-3var-split-limit = 16`, `order-3var-clause-limit = 160`) for both top-level and reified `a1*v1 + a2*v2 + a3*v3 + k <= 0`.
     - Added `pb/IGuardedDirect` (`try-post-guarded!`) so guarded `(IMP p rel)` / `(OR p rel)` posts 2-var and 3-var order inequalities directly with **0 Tseitin aux vars and 0 PB constraints**.
   - **Impact:**
     - **Shikaku 5×5:** `:pb` (`86` PB) → **`:sat`** (`0` PB, `0` conflicts, decisions `50 → 46`)
     - **Shikaku 7×7:** `:pb` (`230` PB, `75` conflicts, `1,161` decisions, `86.8 ms`) → **`:sat`** (`0` PB, **`30` conflicts** — **2.5× fewer**, **`310` decisions** — **3.7× fewer**, `69.2 ms`)
     - **Bonus win on Flow Free 5×5 (`:level`):** zero-Tseitin `IGuardedDirect` eliminated `54` aux vars (`719 → 665` SAT vars) and cut decisions **4.2×** (`51 → 12`).

2. **`fd/nvalue` + `fd/value-precede-chain` + `rolling-stones.bv` are spotless:**
   - Map Coloring minimized chromatic numbers on pure `:sat` with **0 conflicts and 0 PB**, and `fd/value-precede-chain` cleanly reduced Australia's 18 raw 3-colorings to 3 canonical ones (`3! = 6×`).
   - All `rolling-stones.bv` circuits (16-bit bit-mixer inversion, weak-hash collision + `:minimize :x`, and cracking XorShift16 from 3 truncated low bytes) compiled to pure bit-blasted CNF (`0 PB`) and solved in `72–115 ms`.

---

## Batch 6 — Classic CP/OR Benchmarks & Standard File Formats

All 4 format parsers (DIMACS `.col`, TSPLIB `.tsp`, OR-Library JSSP, PSPLIB `.sm`) and all 8 CP/OR benchmarks passed (complete repository suite: **78 tests, 300 assertions, 0 failures, 0 errors** in ~19 s).

| Benchmark | Time (ms) | Solver | SAT Vars | Clauses | Card | PB | Conflicts | Decisions | Proven Optimal |
|-----------|----------:|--------|---------:|--------:|-----:|---:|----------:|----------:|----------------|
| DIMACS `myciel3.col` (11v, 20e) | 105.9 | `:sat` | 98 | 244 | 10 | 0 | 9 | 26 | $\chi = 4$ |
| DIMACS `myciel4.col` (23v, 71e) | 62.5 | `:sat` | 272 | 803 | 22 | 0 | 75 | 135 | $\chi = 5$ |
| DIMACS `queen5_5.col` (25v, 160e) | 59.0 | `:sat` | 334 | 1,033 | 21 | 0 | 3 | 9 | $\chi = 5$ |
| TSPLIB `fri8_explicit.tsp` (`:hcp`) | 178.3 | `:pb` | 295 | 490 | 8 | 1 | 1,739 | 2,884 | `98` |
| TSPLIB `fri8_explicit.tsp` (`:circuit`) | 135.2 | `:pb` | 363 | 1,066 | 32 | 1 | 1,611 | 2,508 | `98` |
| TSPLIB `gr10_euc.tsp` (`:hcp`) | 884.1 | `:pb` | 325 | 728 | 10 | 1 | 29,165 | 38,358 | `241` |
| TSPLIB `gr10_euc.tsp` (`:circuit`) | 68.0 | `:pb` | 416 | 1,876 | 40 | 1 | 630 | 993 | `241` |
| OR-Library JSSP `ft06` (6×6) | 119.8 | `:sat` | 2,242 | 13,119 | 2 | 0 | 64 | 276 | makespan `55` |
| PSPLIB RCPSP `j10_sample.sm` | 39.6 | `:pb` | 201 | 309 | 0 | 46 | 10 | 24 | makespan `23` |
| Nurse Rostering (6 nurses × 7 days) | 92.4 | `:pb` | 1,211 | 3,089 | 112 | 1 | 121 | 235 | penalty `7` |
| Golomb Ruler `G(5)` (CSPLib #6) | 20.5 | `:pb` | 175 | 366 | 28 | 10 | 17 | 29 | length `11` |
| Golomb Ruler `G(6)` (CSPLib #6) | 31.1 | `:pb` | 315 | 560 | 40 | 18 | 185 | 224 | length `17` |
| Golomb Ruler `G(7)` (CSPLib #6) | 304.8 | `:pb` | 562 | 688 | 55 | 30 | 2,992 | 3,881 | length `25` |
| BIBD Fano `(7,7,3,3,1)` (`fd/lex<=`) | 41.4 | `:sat` | 464 | 1,061 | 35 | 0 | 7 | 59 | feasible |
| BIBD `AG(2,3)` `(9,12,4,3,1)` (`fd/lex<=`) | 90.6 | `:sat` | 1,256 | 2,923 | 57 | 0 | 26 | 200 | feasible |
| BIBD `AG(2,3)` `(9,12,4,3,1)` (no lex) | 69.4 | `:sat` | 972 | 2,160 | 57 | 0 | 81 | 235 | feasible |
| 2D Strip Packing (fixed, 8 boxes) | 193.4 | `:sat` | 2,068 | 3,485 | 200 | 0 | 1,804 | 13,795 | height `7` |
| 2D Strip Packing (rotatable, 8 boxes) | 141.9 | `:sat` | 2,392 | 5,215 | 228 | 0 | 1,287 | 19,991 | height `6` (0 waste!) |
| 2D 0-1 Knapsack (`rolling-stones.fd`) | 11.4 | `:pb` | 105 | 94 | 0 | 3 | 288 | 362 | value `55` |
| 2D 0-1 Knapsack (`rolling-stones.pb`) | 4.2 | `:pb` | 10 | 0 | 0 | 2 | 100 | — | value `55` |

### Observations & Potential `rolling-stones` 2.0 Polish (Batch 6)

1. **Standout `rolling-stones` 2.0 performance highlights:**
   - **JSSP `ft06`:** Proved the classic Fisher & Thompson (1963) optimal makespan of `55` in **119.8 ms** on **pure `:sat` (`0` PB constraints, `64` conflicts)**!
   - **2D Strip Packing (rotatable):** Directly validated our Batch 5 `fd/diffn` 3-var order optimization — proved the zero-waste optimal height `6` (`10×6 = 60` exact area fit, beating fixed-orientation `7`) in **141.9 ms** on **pure `:sat` (`0` PB constraints)**!
   - **TSP viewpoint comparison:** On `gr10_euc.tsp`, `:circuit` + `fd/nth` (**68 ms, 630 conflicts**) beat `:hcp` + `fd/scalar-product` (**884 ms, 29,165 conflicts**) by **13×** (46× fewer conflicts) because per-city outgoing cost variables give tighter propagation.
   - **Direct `rolling-stones.pb` vs. `fd` on 0-1 Knapsack:** Direct `pb/<=` + `pb/solve-symbolic-pb` cut SAT vars **10.5×** (`105 → 10`) and conflicts **2.9×** (`288 → 100`).
2. **[FIXED in `rolling-stones/src/rolling_stones/pb.clj` & `pb.md`] Weighted map `{lit weight}` support in `rolling-stones.pb`:**
   - **Before:** `pb/<=`, `pb/>=`, `pb/=` only accepted `[[coeff lit] ...]`, and `parse-objective-opt` treated any map passed to `:minimize`/`:maximize` as `{:terms [...] :offset n}`, so passing a `core`-style weighted map `{var weight}` silently optimized `0`.
   - **Fix:** Updated `pb/<=`, `pb/>=`, `pb/=` and `parse-objective-opt` to accept weighted maps `{lit weight}` consistently with `rolling-stones.core` (while preserving `[[coeff lit] ...]` and `{:terms ... :offset n}`, validating integer weights, and handling edge cases like a variable literally named `:terms`). Updated `pb.clj` docstrings, `pb.md`, and `packing.clj`'s `knapsack-pb`.





