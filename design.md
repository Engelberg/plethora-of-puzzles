# `plethora-of-puzzles` — Design Document

## 1. Vision & Inspiration

`plethora-of-puzzles` is a companion example repository and modeling cookbook for [`rolling-stones`](https://github.com/Engelberg/rolling-stones) (v2.0), demonstrating how to declaratively model and solve a wide spectrum of logic puzzles, combinatorial problems, and classic CP/OR benchmarks in idiomatic Clojure.

The repository draws inspiration from two sources:

- **[Ar-Kareem/puzzle_solver](https://github.com/Ar-Kareem/puzzle_solver)** — a curated gallery of classical pencil-and-paper logic puzzles showing why SAT/CP-SAT encodings crush naive backtracking while remaining concise and readable.
- **[Håkan Kjellerstrand's Picat page](https://web.archive.org/web/20251228113350/https://www.hakank.org/picat/)** — an encyclopedic collection of declarative CP, SAT, and bitvector (`bv`) models covering recreational puzzles, CSPLib benchmarks, scheduling, routing, and cryptanalysis.

Where generic CP-SAT tutorials often require verbose manual encodings for connectivity, loops, paths, or regular patterns, `rolling-stones` v2.0 provides pure Clojure symbolic variables, regex-compiled automata (`fd/regular`), Ubergraph-style subgraph globals (`fd/hcp`, `fd/path`, `fd/connected`, `fd/tree`, `fd/acyclic`), scheduling/packing globals (`fd/disjunctive`, `fd/cumulative`, `fd/diffn`), symmetry-breaking constraints (`fd/lex<=`, `fd/value-precede-chain`), Pseudo-Boolean optimization (`pb`), and fixed-width bitvectors (`bv`). `plethora-of-puzzles` is designed to showcase **every layer of the library** through clear, self-contained, well-tested models.

---

## 2. Design Principles & Namespace Conventions

### Data-First Clojure Inputs
Following the style established in `rolling-stones`'s `sudoku.clj`, every solver primarily consumes **readable, idiomatic Clojure data** (quoted 2D vectors such as `'[[- - 1 ...] ...]`, edge vectors, cage maps, or simple domain maps):

```clojure
(def sample-puzzle
  '[[- - -   - - -   - - -]
    [- - -   - - 3   - 8 5]
    ...])
```

This keeps puzzle definitions immediately legible right in Clojure source and avoids drowning educational constraint models in string-parsing boilerplate.

### Separating Base Rules from Instance Constraints
Whenever feasible, each model should draw a clear structural line between:

1. **Base rules** (`base-model` — either a `def` for fixed-size puzzles like 9×9 Sudoku, or a function parameterized only by board dimensions such as `(base-model rows cols)`): the universal constraints that apply to *every* instance of that puzzle type.
2. **Instance-specific constraints** (e.g., `clue-constraints` / `hint-constraints` combined inside `puzzle->model`): the constraints derived from a particular puzzle's givens, clues, walls, or regions.

Following `rolling-stones`'s `sudoku.clj` pattern:

```clojure
(def base-model
  "Universal board constraints, independent of any specific puzzle instance."
  ...)

(defn puzzle->model [puzzle]
  (concat base-model (clue-constraints puzzle)))
```

This separation makes the educational intent immediately obvious ("here are the rules of the game; here is how a specific puzzle is plugged in") and makes composing variants—such as layering Killer cages or Miracle Sudoku constraints on top of `base-model`—effortless.

### Thin, Isolated Parsers for Standard Formats
- **CP/OR benchmarks** consume widely used standard file formats (**DIMACS `.col`**, **TSPLIB `.tsp`**, **OR-Library / Taillard JSSP**, **PSPLIB `.sm`**) via small, dedicated parser namespaces under `plethora-of-puzzles.formats.*`.
- **Optional text parsers** for logic puzzles (e.g., `.non` for Nonograms or compact ASCII grids) may also live in `formats.*` when they are concise and useful, without cluttering the core modeling namespaces.

### Uniform Per-Namespace API
Each puzzle or benchmark namespace follows a predictable, lightweight structure:

1. **Header docstring** summarizing the rules, the input and decoded-output representations (with explanation whenever non-obvious), and the key `rolling-stones` modeling techniques illustrated.
2. **Separated `base-model` and `puzzle->model` / `instance->model` functions** returning pure collections of declarative `rolling-stones` constraints. Keeping universal rules separate from instance clues and returning pure constraint data allows callers to:
   - read the universal rules of a puzzle in isolation from instance data,
   - compose puzzle variants (e.g., adding Killer or Miracle constraints on top of base Sudoku),
   - inspect compiled clause/variable/encoding counts with `fd/stats` or `bv/stats`,
   - experiment with solver options (`:timeout`, `:strategy`, `:opt-strategy`, `:graph-encoding`, `:solver-fn`).
3. **`solve` and `solutions`** entry points accepting an optional solver `opts` map and returning clean decoded Clojure values (e.g., solved 2D board, edge set, schedule map) with solver metadata preserved where helpful.
4. **Alternative encodings / viewpoints** (for select showcase problems such as TSP, Hidato, Flow Free, or BIBD), letting readers compare model formulations directly using `fd/stats` and conflict/timing metrics.
5. **Concise `format-solution`** helper plus a concrete **`sample-puzzle`** and **`(comment ...)` REPL showcase** at the bottom of the file showing an exact sample input alongside its decoded output from `solution->board` (and formatted display), so each `.clj` file is completely self-contained to read.

### Verification & Testing Standards
- **Logic puzzles:** Tests verify both **correctness** (against expected solutions and/or an independent rule checker) and **uniqueness** (`(= 1 (count (solutions puzzle)))`) on well-posed instances.
- **Optimization & CP/OR benchmarks:** Tests verify feasibility of every constraint on the decoded solution and check **proven optimality** (`(:optimal? (meta sol))` and exact known optimal objective value) on small-to-medium benchmark instances.

---

## 3. Project Setup & Repository Layout

- **Build tool:** Leiningen (`project.clj`), matching `rolling-stones`.
- **Clojure version:** `1.12.8`
- **Primary dependency:** `[rolling-stones "2.0.0"]`
- **License:** Eclipse Public License 1.0 (matching `rolling-stones`).

```text
plethora-of-puzzles/
├── project.clj
├── README.md                           ; Visual index + feature-to-example cross-reference
├── design.md                           ; This design document
├── resources/
│   └── benchmarks/                     ; Compact standard-format benchmark instances
│       ├── dimacs/                     ;   .col graph coloring files
│       ├── tsplib/                     ;   .tsp instances
│       ├── jssp/                       ;   OR-Library / Taillard job-shop files
│       └── psplib/                     ;   .sm RCPSP instances
├── src/plethora_of_puzzles/
│   ├── puzzles/                        ; 30 logic & pencil puzzles (one namespace per puzzle)
│   │   ├── minesweeper.clj
│   │   ├── light_up.clj
│   │   ├── star_battle.clj
│   │   ├── ...
│   │   └── bv_crypto.clj
│   ├── benchmarks/                     ; 8 classic CP/OR benchmarks
│   │   ├── graph_coloring.clj
│   │   ├── tsp.clj
│   │   ├── job_shop.clj
│   │   ├── rcpsp.clj
│   │   ├── nurse_rostering.clj
│   │   ├── golomb_ruler.clj
│   │   ├── bibd.clj
│   │   └── packing.clj
│   └── formats/                        ; Thin, isolated standard-format parsers
│       ├── dimacs.clj
│       ├── tsplib.clj
│       ├── jssp.clj
│       └── psplib.clj
└── test/plethora_of_puzzles/
    ├── puzzles/                        ; Puzzle correctness & uniqueness tests
    ├── benchmarks/                     ; Feasibility & optimal-value tests
    └── formats/                        ; Parser unit tests
```

---

## 4. Part I — Logic & Pencil Puzzles (30 Types)

Organized into five pedagogical tiers, progressing from pure propositional SAT to finite-domain arithmetic, automata, graph globals, 2D packing, optimization, and bitvectors.

### Tier 1: Pure Boolean Logic & Cardinality (`rolling-stones.core`)
*No integer domains required—demonstrates symbolic Clojure variable keys (e.g., `[:cell r c]`), propositional connectives, and Sat4j's native cardinality and weighted constraints.*

| # | Puzzle | Source Inspiration | Key Modeling Techniques & `rolling-stones` Features |
|---|--------|--------------------|-----------------------------------------------------|
| 1 | **Minesweeper** | Both | `exactly` over 8-neighbors; using `solutions` to verify uniqueness and deduce forced safe/mine cells. |
| 2 | **Light Up (Akari)** | `puzzle_solver` | Line-of-sight illumination (`OR` over visible rays), non-attacking maximal runs (`at-most 1`), numbered walls (`exactly`). |
| 3 | **Star Battle** | `puzzle_solver` / `hakank` | `exactly k` per row, column, and irregular region; `at-most 1` over every 2×2 block for non-touching stars. |
| 4 | **Tents (Tents & Trees)** | `puzzle_solver` | Bipartite matching via directional/edge Booleans pairing each tree with an adjacent tent; row/col `exactly`; 2×2 `at-most 1`. |
| 5 | **Dominosa** | Both | Textbook Exact Cover: every grid cell covered by `exactly 1` domino placement, every pip-pair placed `exactly 1` time. |
| 6 | **Kakurasu** | `puzzle_solver` | **Weighted `exactly` maps** (`{[:c r 1] 1, [:c r 2] 2, ...}`), bridging pure Boolean SAT into Pseudo-Boolean constraints. |

### Tier 2: Classic Finite-Domain, `all-different`, Arithmetic & Reification (`rolling-stones.fd`)
*Introduces integer domains, arithmetic operators, reifiable relations inside Boolean connectives, and composable constraint models.*

| # | Puzzle | Source Inspiration | Key Modeling Techniques & `rolling-stones` Features |
|---|--------|--------------------|-----------------------------------------------------|
| 7 | **Sudoku (Classic, Killer & Miracle)** | Both | Model composability: base `fd/all-different` extended with Killer cages (`fd/sum` + `fd/all-different`) and Miracle constraints (anti-knight, anti-king, non-consecutive `fd/abs`). |
| 8 | **KenKen (Keen)** | `puzzle_solver` | Latin square + nonlinear/reified arithmetic cages (`fd/+`, `fd/*`, `OR` for order-independent subtraction and exact division). |
| 9 | **Futoshiki (Unequal)** | Both | Latin square + inequality chains (`fd/<`), naturally exercising `:order` encoding. |
| 10 | **Kakuro** | Both | Intersecting cross-sum runs (`fd/all-different` + `fd/sum`). |
| 11 | **Cryptarithmetic (`SEND+MORE=MONEY` & `SEND+MOST=MONEY`)** | `hakank` | Place-value `fd/scalar-product` + `fd/all-different`, plus `:maximize` with `fd/solutions` to enumerate all tied optimal solutions. |
| 12 | **Skyscrapers (Towers)** | Both | Visibility counting via running prefix maxima (`fd/max-of`) and reified `fd/>` comparisons. |
| 13 | **ABC View (Easy as ABC)** | `puzzle_solver` | `fd/all-different-except-0` combined with first-non-zero edge visibility clues (`COND` / `IMP`). |

### Tier 3: Automata, Tables, Counting & Dual Viewpoints
*Showcases high-level sequence, lookup, and counting globals that turn tricky logical structures into concise expressions.*

| # | Puzzle | Source Inspiration | Key Modeling Techniques & `rolling-stones` Features |
|---|--------|--------------------|-----------------------------------------------------|
| 14 | **Nonograms (Monochrome & Colored)** | Both | Flagship showcase for `fd/regular` + `fd/string->automaton` (compiling row/column clues directly into regex DFAs, for both binary and multi-color grids). |
| 15 | **Binairo / Takuzu (Unruly)** | Both | `fd/sliding-sum` (no three identical in a row), balanced counts, and pairwise distinct rows/columns (`OR` of `fd/!=`). |
| 16 | **Zebra / Einstein's Riddle** | `hakank` | Classic logic grid modeling: parallel `fd/all-different` attribute arrays, `fd/abs` adjacency, and `fd/assignment` dual viewpoints. |
| 17 | **Crossword Fill** | `hakank` | Extensional `fd/table-in` over integer-encoded word dictionaries with letter-intersection equalities. |
| 18 | **Mastermind / Number Lock & Magic Sequence** | `hakank` | Self-referential `fd/count` (`x[i] = count(x, i)`) and `fd/cardinality` + exact/misplaced digit clues. |

### Tier 4: Loops, Paths, Trees & Connectivity
*The centerpiece tier—demonstrating how `rolling-stones`'s Ubergraph-style subgraph globals (`fd/hcp`, `fd/path`, `fd/connected`, `fd/tree`, `fd/acyclic`) and `fd/circuit` dramatically simplify classic Nikoli / Simon Tatham puzzles.*

| # | Puzzle | Source Inspiration | Key Modeling Techniques & `rolling-stones` Features |
|---|--------|--------------------|-----------------------------------------------------|
| 19 | **Slitherlink (Fences)** | Both | Single closed loop (`fd/hcp`) on the corner-vertex grid graph + one `exactly` per numbered cell. |
| 20 | **Masyu (Pearl)** | `puzzle_solver` | `fd/hcp` + local geometric straight/turn rules (`IMP`, `AND`, `OR`) on white and black pearls. |
| 21 | **Yajilin** | `puzzle_solver` | Shaded cells (no adjacent shaded), arrow ray counts (`exactly`), and `fd/hcp` over the *unshaded* subgraph (linking `hcp` node variables to `(! [:shaded r c])`). |
| 22 | **Numberlink / Flow Free** | Both + community benchmark | Side-by-side comparison of two viewpoints: (1) **Directed flow + integer-level DAG** — `[:x p k]` color `exactly 1`, directed `[:d p q]` flow degrees (`0`/`1`), color propagation along edges, anti-parallel exclusion `(OR (! (d p q)) (! (d q p)))`, strictly increasing integer levels `(IMP (d p q) (fd/< (lvl p) (lvl q)))` to forbid detached cycles, plus optional Flow Free no-2×2 same-color block pruning; and (2) **Multi-`fd/path`** with custom `:node-var-fn` / `:edge-var-fn` (plus benchmarking `fd/acyclic {:directed true}` vs. explicit `lvl`). |
| 23 | **Hidato (Hidoku) & Knight's Tour** | Both | Side-by-side comparison of graph viewpoints (`fd/path {:spanning true}` / `fd/circuit`) vs. step-index modeling (`fd/all-different` + neighbor `OR`). |
| 24 | **Hitori (Singles)** | `puzzle_solver` | Row/column duplicate elimination (`at-most 1`), no adjacent shaded cells, and `fd/connected` over unshaded cells. |
| 25 | **Nurikabe** | Both | `fd/connected` for the black sea, no 2×2 sea squares (`at-most 3`), plus multiple fixed-size connected white islands (`fd/connected` or `fd/tree` with custom var fns). |
| 26 | **Hashiwokakero (Bridges)** | Both | Island degree sums, non-crossing edges (`at-most 1`), single/double bridges (`:multigraph true` or 0/1/2 bridge counts), and `fd/connected {:spanning true}`. |
| 27 | **Slant (Gokigen Naname)** *(+ Pipes/Net companion)* | `puzzle_solver` | Corner-vertex degree clues (`exactly`) + `fd/acyclic` on diagonal edges (with **Pipes / Net** as a natural companion for `fd/tree {:spanning true}`). |

### Tier 5: 2D Packing, Symmetry Breaking, Optimization & Bitvectors
*Completes coverage of `fd` packing/symmetry/optimization and brings in `rolling-stones.bv`.*

| # | Puzzle | Source Inspiration | Key Modeling Techniques & `rolling-stones` Features |
|---|--------|--------------------|-----------------------------------------------------|
| 28 | **Shikaku (Rectangles)** | `puzzle_solver` | Grid partitioning into clue-sized rectangles modeled directly with `fd/diffn` + `fd/*` (width × height = clue area). |
| 29 | **Map Coloring** | `puzzle_solver` ("Map") / `hakank` | Planar region coloring with `fd/!=`, `fd/nvalue`, `:minimize`, and `fd/value-precede-chain` symmetry breaking. |
| 30 | **Lights Out (Flip) & Bit-Mixer / LCG Inversion** | `puzzle_solver` ("Flip") / `hakank` BV | Lights Out via `XOR` + `:minimize` (minimum button presses); inverting a small XorShift / LCG / weak hash mixer via `rolling-stones.bv` (`bv/xor`, `bv/shr`, `bv/rol`, `bv/+`, `bv/*`). |

---

## 5. Part II — Classic CP/OR Benchmarks (8 Problems)

These benchmarks illustrate operations-research and combinatorial-optimization modeling, standard external file formats, symmetry breaking, and solver tuning (`fd/stats`, `:opt-strategy`, `:graph-encoding`, `:solver-fn`).

| # | Benchmark | Standard Format | Key Modeling Techniques & `rolling-stones` Features |
|---|-----------|-----------------|-----------------------------------------------------|
| 1 | **Graph Coloring (Chromatic Number)** | **DIMACS `.col`** (`e u v` edges) | `fd/!=`, `fd/nvalue`, `fd/value-precede-chain`, `:minimize` chromatic number; benchmarks like `myciel4`, `queen6_6`. |
| 2 | **Traveling Salesman Problem (TSP)** | **TSPLIB `.tsp`** (`EUC_2D` & `EXPLICIT`) | Compares two classic models side by side: successor variables (`fd/circuit` + `fd/nth`) vs. edge variables (`fd/hcp {:spanning true}` + `fd/scalar-product`). |
| 3 | **Job-Shop Scheduling (JSSP)** | **OR-Library / Taillard** (`ft06`, `la01`, ...) | `fd/disjunctive` per machine + job precedence `fd/<=` + `:minimize` makespan (`fd/max-of`). |
| 4 | **Resource-Constrained Project Scheduling (RCPSP)** | **PSPLIB `.sm`** | `fd/cumulative` over renewable resources + precedence DAG + `:minimize` makespan. |
| 5 | **Nurse / Shift Rostering** | Clojure data (inspired by `hakank`) | Combines `fd/regular` (valid shift patterns), `fd/cardinality` (daily coverage quotas), `fd/sliding-sum` (rolling workload caps), and `:minimize` soft-preference cost. |
| 6 | **Golomb Ruler** *(CSPLib #6)* | Parameterized `(n)` | `fd/increasing-strict` + `fd/all-different` on pairwise differences + mirror symmetry breaking + `:minimize` ruler length. |
| 7 | **BIBD & Social Golfer** *(CSPLib #28 / #10)* | Parameterized `(v b r k λ)` | 2D binary matrix modeling showcasing dramatic search reduction via `fd/lex<=` / `fd/lex<` row and column symmetry breaking. |
| 8 | **2D Strip Packing & Multi-Dimensional Knapsack** | Clojure data / standard OR instances | `fd/diffn` with `:minimize` bounding height (cutting-stock style), plus 0-1 / integer Knapsack demonstrating `fd/scalar-product` and `rolling-stones.pb`. |

---

## 6. `rolling-stones` API Coverage Matrix

| Namespace / Feature | Showcased In |
|---------------------|--------------|
| `core`: Symbolic CNF/Formulas (`AND`, `OR`, `XOR`, `IMP`, `IFF`, `COND`, `!`) | Minesweeper, Light Up, Lights Out, Masyu, ABC View |
| `core`: `exactly`, `at-least`, `at-most` (unweighted & weighted) | Minesweeper, Light Up, Star Battle, Tents, Dominosa, Kakurasu |
| `core` / `fd`: `solutions` (uniqueness & tied optima) | All logic puzzles, `SEND+MOST=MONEY` |
| `fd/all-different`, `fd/all-different-except-0` | Sudoku, KenKen, Futoshiki, Kakuro, Cryptarithmetic, ABC View, Golomb Ruler |
| `fd/+`, `fd/-`, `fd/*`, `fd/sum`, `fd/scalar-product`, `fd/abs`, `fd/max-of` | Killer/Miracle Sudoku, KenKen, Kakuro, Cryptarithmetic, Skyscrapers, Zebra, JSSP, Knapsack |
| `fd/count`, `fd/cardinality`, `fd/nvalue`, `fd/sliding-sum` | Magic Sequence, Mastermind, Binairo, Nurse Rostering, Map/Graph Coloring |
| `fd/element`, `fd/nth`, `fd/assignment`, `fd/table-in`, `fd/member` | Zebra, Crossword Fill, TSP (`circuit` + `nth`) |
| `fd/increasing-strict`, `fd/lex<=`, `fd/lex<`, `fd/value-precede-chain` | Golomb Ruler, BIBD / Social Golfer, Map & Graph Coloring |
| `fd/disjunctive`, `fd/cumulative`, `fd/diffn` | Job-Shop Scheduling, RCPSP, Shikaku, 2D Strip Packing |
| `fd/regular`, `fd/string->automaton` | Nonograms (mono & colored), Nurse Rostering |
| `fd/connected`, `fd/acyclic`, `fd/tree`, `fd/path`, `fd/hcp` | Hitori, Nurikabe, Hashiwokakero, Slant, Pipes, Numberlink, Hidato, Slitherlink, Masyu, Yajilin, TSP |
| `fd/circuit`, `fd/subcircuit` | Knight's Tour / Hidato, TSP |
| `fd/solve` `:minimize` / `:maximize` & `fd/stats` | `SEND+MOST=MONEY`, Lights Out, Map Coloring, all CP/OR benchmarks |
| `rolling-stones.bv` (`bv/xor`, `bv/shr`, `bv/rol`, `bv/+`, `bv/*`) | Bit-Mixer / LCG / XorShift Inversion |
| `rolling-stones.pb` (weighted PB & custom `:solver-fn`) | Multi-Dimensional Knapsack, benchmark tuning comparisons |

---

## 7. Phased Implementation Plan

1. **Batch 1 — Project Scaffold & Tier 1 (Pure Boolean SAT):**
   `project.clj`, initial `README.md`, and the 6 pure-SAT puzzles (Minesweeper, Light Up, Star Battle, Tents, Dominosa, Kakurasu) with tests.
2. **Batch 2 — Tier 2 (Classic FD & Arithmetic):**
   Sudoku (Classic + Killer + Miracle), KenKen, Futoshiki, Kakuro, Cryptarithmetic, Skyscrapers, ABC View.
3. **Batch 3 — Tier 3 (Automata, Tables, Counting & Dual Viewpoints):**
   Nonograms (mono & colored), Binairo, Zebra / Einstein, Crossword Fill, Mastermind & Magic Sequence.
4. **Batch 4 — Tier 4 (Loops, Paths, Trees & Connectivity):**
   Slitherlink, Masyu, Yajilin, Numberlink / Flow Free (directed-level DAG vs. multi-`fd/path`), Hidato & Knight's Tour, Hitori, Nurikabe, Hashiwokakero, Slant (+ Pipes).
5. **Batch 5 — Tier 5 (Packing, Coloring & Bitvectors):**
   Shikaku, Map Coloring, Lights Out, Bit-Mixer / LCG Inversion (`rolling-stones.bv`).
6. **Batch 6 — Classic CP/OR Benchmarks, Standard Formats & Final `README.md`:**
   DIMACS / TSPLIB / JSSP / PSPLIB parsers, sample benchmark files under `resources/benchmarks/`, all 8 CP/OR benchmark namespaces with tests, and a complete top-level `README.md` index linking every `rolling-stones` concept to its example code.
