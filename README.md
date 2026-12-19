# Plethora of Puzzles

A Clojure gallery of **36 logic puzzles** (across 5 pedagogical tiers) and **8 classic CP/OR benchmarks** (with standard external file-format parsers) demonstrating declarative modeling with [**rolling-stones**](https://github.com/Engelberg/rolling-stones) (v2.0).

Inspired by [Ar-Kareem/puzzle_solver](https://github.com/Ar-Kareem/puzzle_solver) and [Håkan Kjellerstrand's Picat models](https://web.archive.org/web/20251228113350/https://www.hakank.org/picat/).

- Blueprint & roadmap: [design.md](design.md)
- Benchmark tables & `rolling-stones` 2.0 optimization log: [findings.md](findings.md)

## Modeling Style

Every namespace follows the same data-first Clojure structure:

- **Readable Clojure data inputs** — quoted 2D grids (like `'[[- - 1 ...] ...]`), region grids, or small maps with no string-parsing clutter (standard CP/OR file formats live isolated under `plethora-of-puzzles.formats.*`).
- **Separated base rules and instance clues** — `base-model` defines the universal rules of the puzzle; `puzzle->model` layers the specific instance clues on top.
- **Pure declarative models** — `puzzle->model` returns a plain sequence of `rolling-stones` constraints you can inspect, compose, or pass to `solve` / `solutions`.
- **Verified tests** — logic puzzles assert both exact rule validity and solution uniqueness (`(= 1 (count (solutions ...)))`); CP/OR benchmarks assert feasibility and proven optimal objectives.

## Running Tests

```bash
lein test
```

*(83 tests, 328 assertions across 45 test namespaces.)*

---

## Part I — Logic Puzzles (5 Tiers, 36 Namespaces)

### Tier 1 — Pure Boolean Logic & Cardinality (`rolling-stones.core`)

| Puzzle | Namespace | Modeling Highlights |
|--------|-----------|---------------------|
| **Minesweeper** | [minesweeper.clj](src/plethora_of_puzzles/puzzles/minesweeper.clj) | `exactly` over neighboring cells and `backbone-symbolic-formula` to identify forced mines and safe cells |
| **Light Up (Akari)** | [light_up.clj](src/plethora_of_puzzles/puzzles/light_up.clj) | Line-of-sight illumination (`OR`), non-attacking maximal runs (`at-most 1`), numbered walls (`exactly`) |
| **Star Battle** | [star_battle.clj](src/plethora_of_puzzles/puzzles/star_battle.clj) | `exactly k` over rows, columns, and arbitrary regions; `at-most 1` over 2×2 blocks |
| **Tents (Tents & Trees)** | [tents.clj](src/plethora_of_puzzles/puzzles/tents.clj) | Bipartite matching via directional tree-to-tent Booleans, row/col `exactly`, 2×2 `at-most 1` |
| **Dominosa** | [dominosa.clj](src/plethora_of_puzzles/puzzles/dominosa.clj) | Classic Exact Cover: every cell covered by `exactly 1` domino, every pip-pair placed `exactly 1` time |
| **Battleships (Bimaru)** | [battleships.clj](src/plethora_of_puzzles/puzzles/battleships.clj) | Placement-halo Exact Cover: `exactly` per ship length and row/col, `IFF` cell coverage, and 8-neighbor halo `IMP` clauses forbidding overlap and contact |
| **Aquarium** | [aquarium.clj](src/plethora_of_puzzles/puzzles/aquarium.clj) | Zero-aux-var water physics: horizontal tank-level `IFF`, downward gravity `IMP`, and row/column `exactly` counts |
| **Kakurasu** | [kakurasu.clj](src/plethora_of_puzzles/puzzles/kakurasu.clj) | Weighted `exactly` maps bridging pure SAT into Pseudo-Boolean constraints |

### Tier 2 — Classic Finite-Domain, `all-different`, Arithmetic & Reification (`rolling-stones.fd`)

| Puzzle | Namespace | Modeling Highlights |
|--------|-----------|---------------------|
| **Sudoku (Classic, Killer & Miracle)** | [sudoku.clj](src/plethora_of_puzzles/puzzles/sudoku.clj) | Pure-data model composability: layering Killer cages (`fd/sum`) and Miracle chess/non-consecutive (`fd/abs`) onto `base-model` |
| **KenKen (Keen)** | [kenken.clj](src/plethora_of_puzzles/puzzles/kenken.clj) | Latin square + nonlinear `fd/*` and reified `OR` over `fd/=` for subtraction and exact division |
| **Futoshiki (Unequal)** | [futoshiki.clj](src/plethora_of_puzzles/puzzles/futoshiki.clj) | Latin square + `fd/<` inequality chains exercising automatic `:order` + `:direct` encoding |
| **Kakuro** | [kakuro.clj](src/plethora_of_puzzles/puzzles/kakuro.clj) | Maximal white-run `fd/all-different` (`base-model`) separated from down/across `fd/sum` clues |
| **Cryptarithmetic** | [cryptarithmetic.clj](src/plethora_of_puzzles/puzzles/cryptarithmetic.clj) | `fd/scalar-product` place-value equations (`SEND+MORE=MONEY`) + `:maximize` enumerating tied optima (`SEND+MOST=MONEY`) |
| **Skyscrapers (Towers)** | [skyscrapers.clj](src/plethora_of_puzzles/puzzles/skyscrapers.clj) | Visibility counting via running prefix maxima (`reductions fd/max-of`) and auto-promoted `fd/>` Booleans |
| **ABC View (Easy as ABC)** | [abc_view.clj](src/plethora_of_puzzles/puzzles/abc_view.clj) | `fd/all-different-except-0` + `fd/count` of zeros + first-non-zero edge visibility clues |

### Tier 3 — Automata, Tables, Counting & Dual Viewpoints (`rolling-stones.fd`)

| Puzzle | Namespace | Modeling Highlights |
|--------|-----------|---------------------|
| **Nonograms (Mono & Colored)** | [nonograms.clj](src/plethora_of_puzzles/puzzles/nonograms.clj) | Flagship `fd/regular` + `fd/string->automaton` compiling row/column clues directly into DFAs |
| **Binairo / Takuzu (Unruly)** | [binairo.clj](src/plethora_of_puzzles/puzzles/binairo.clj) | `fd/sliding-sum 1 2 3`, `fd/count` balance, and pairwise distinct rows/columns |
| **Zebra / Einstein's Riddle** | [zebra.clj](src/plethora_of_puzzles/puzzles/zebra.clj) | Parallel `fd/all-different` logic grids + opt-in `fd/assignment` dual viewpoints (`race-ages-puzzle` with `fd/nth`) |
| **Crossword Fill** | [crossword.clj](src/plethora_of_puzzles/puzzles/crossword.clj) | Extensional `fd/table-in` over integer-encoded word dictionaries + distinct-slot constraints |
| **Mastermind / Number Lock** | [mastermind.clj](src/plethora_of_puzzles/puzzles/mastermind.clj) | `fd/cardinality` color multiplicities + `fd/min-of` + auto-promoted `fd/=` Booleans (supports duplicate colors) |
| **Magic Sequence** | [magic_sequence.clj](src/plethora_of_puzzles/puzzles/magic_sequence.clj) | Self-referential `fd/count` (CSPLib #19) + implied `fd/sum` / `fd/scalar-product` redundant invariants |

### Tier 4 — Loops, Paths, Trees & Connectivity (`fd/hcp`, `fd/path`, `fd/connected`, `fd/tree`, `fd/acyclic`, `fd/circuit`)

| Puzzle | Namespace | Modeling Highlights |
|--------|-----------|---------------------|
| **Slitherlink (Fences)** | [slitherlink.clj](src/plethora_of_puzzles/puzzles/slitherlink.clj) | Single closed loop via `fd/hcp` on the `(R+1)×(C+1)` corner lattice + `exactly` per numbered cell |
| **Masyu (Pearl)** | [masyu.clj](src/plethora_of_puzzles/puzzles/masyu.clj) | `fd/hcp` on cell centers + local geometric straight/turn rules on white and black pearls |
| **Yajilin** | [yajilin.clj](src/plethora_of_puzzles/puzzles/yajilin.clj) | Links `fd/hcp` node vars to shading via `(IFF cell (! shaded))` + arrow-ray `exactly` clues |
| **Flow Free / Numberlink** | [flow_free.clj](src/plethora_of_puzzles/puzzles/flow_free.clj) | Compares 3 viewpoints side by side: directed-flow + integer-level DAG (`:level`), `fd/acyclic` (`:acyclic`), and multi-`fd/path` (`:multi-path`) |
| **Hidato (Hidoku)** | [hidato.clj](src/plethora_of_puzzles/puzzles/hidato.clj) | Compares step-index (`fd/all-different` + 8-neighbor `IMP`/`OR`) vs. directed spanning `fd/path` |
| **Knight's Tour** | [knights_tour.clj](src/plethora_of_puzzles/puzzles/knights_tour.clj) | Compares `fd/hcp {:spanning true}` vs. sparse-domain `fd/circuit` on 6×6 and 8×8 chessboards |
| **Hitori (Singles)** | [hitori.clj](src/plethora_of_puzzles/puzzles/hitori.clj) | Row/col duplicate `at-most 1`, non-adjacent shading `OR`, and induced-edge `fd/connected` |
| **Nurikabe** | [nurikabe.clj](src/plethora_of_puzzles/puzzles/nurikabe.clj) | Sea `fd/connected` + 2×2 `at-most 3` + bounded-radius per-island `fd/connected` + linear 3-lit island separation |
| **Hashiwokakero (Bridges)** | [bridges.clj](src/plethora_of_puzzles/puzzles/bridges.clj) | `fd/connected {:spanning true}` + order-encoded `[:b1 e]`/`[:b2 e]` bridge counts + non-crossing exclusions |
| **Slant (Gokigen Naname)** | [slant.clj](src/plethora_of_puzzles/puzzles/slant.clj) | Per-cell `(XOR \\ /)` + vertex degree `exactly` + `fd/acyclic {:spanning true}` |
| **Pipes (Net / Network)** | [pipes.clj](src/plethora_of_puzzles/puzzles/pipes.clj) | Rotatable pipe tile constraints + `fd/tree {:spanning true}` |

### Tier 5 — 2D Packing, Symmetry Breaking, Parity & Bit-Vectors (`fd/diffn`, `fd/nvalue`, `fd/value-precede-chain`, `XOR`, `rolling-stones.bv`)

| Puzzle | Namespace | Modeling Highlights |
|--------|-----------|---------------------|
| **Shikaku (Rectangles)** | [shikaku.clj](src/plethora_of_puzzles/puzzles/shikaku.clj) | Flagship 2D non-overlapping packing via `fd/diffn` + factor-pair `fd/table-in` |
| **Map Coloring** | [map_coloring.clj](src/plethora_of_puzzles/puzzles/map_coloring.clj) | `fd/nvalue` + `:minimize` chromatic number + `fd/value-precede-chain` breaking all `k!` color symmetries |
| **Lights Out (Flip)** | [lights_out.clj](src/plethora_of_puzzles/puzzles/lights_out.clj) | GF(2) `XOR` neighborhood parity equations + `:minimize` finding optimal presses across the nullspace |
| **Bitwise & Crypto Puzzles** | [bv_crypto.clj](src/plethora_of_puzzles/puzzles/bv_crypto.clj) | `rolling-stones.bv`: 16-bit bit-mixer inversion, weak-hash collisions (`:minimize :x`), and cracking truncated XorShift16 |

---

## Part II — Classic CP/OR Benchmarks (8 Problems + 4 Standard-Format Parsers)

| Benchmark | Namespace | Standard Format / Resource | Modeling Highlights |
|-----------|-----------|----------------------------|---------------------|
| **Graph Coloring (Chromatic Number)** | [graph_coloring.clj](src/plethora_of_puzzles/benchmarks/graph_coloring.clj) | DIMACS `.col` ([dimacs.clj](src/plethora_of_puzzles/formats/dimacs.clj), `myciel3`, `myciel4`, `queen5_5`) | `fd/nvalue` + `fd/value-precede-chain` + greedy clique pinning + `:minimize` |
| **Traveling Salesman Problem (TSP)** | [tsp.clj](src/plethora_of_puzzles/benchmarks/tsp.clj) | TSPLIB `.tsp` ([tsplib.clj](src/plethora_of_puzzles/formats/tsplib.clj), `EUC_2D` & `EXPLICIT`) | Compares `:circuit` (`fd/circuit` + `fd/nth`) vs. `:hcp` (`fd/hcp {:spanning true}` + `fd/scalar-product`) |
| **Job-Shop Scheduling (JSSP)** | [job_shop.clj](src/plethora_of_puzzles/benchmarks/job_shop.clj) | OR-Library ([jssp.clj](src/plethora_of_puzzles/formats/jssp.clj), Fisher & Thompson `ft06`) | `fd/disjunctive` per machine + job precedence + `fd/max-of` makespan `:minimize` (proves `55` on pure `:sat`!) |
| **RCPSP** | [rcpsp.clj](src/plethora_of_puzzles/benchmarks/rcpsp.clj) | PSPLIB `.sm` ([psplib.clj](src/plethora_of_puzzles/formats/psplib.clj), `j10_sample.sm`) | `fd/cumulative` across multiple renewable resources + precedence DAG + makespan `:minimize` |
| **Nurse / Shift Rostering** | [nurse_rostering.clj](src/plethora_of_puzzles/benchmarks/nurse_rostering.clj) | Clojure data spec | Combines `fd/regular` (shift transition DFA), `fd/cardinality` (daily coverage), `fd/sliding-sum` (rolling caps), `fd/member` + `:minimize` |
| **Golomb Ruler** *(CSPLib #6)* | [golomb_ruler.clj](src/plethora_of_puzzles/benchmarks/golomb_ruler.clj) | Parameterized `n` (`G(4)..G(7)`) | `fd/increasing-strict` + `fd/all-different` pairwise diffs + mirror symmetry breaking + triangular bounds + `:minimize` |
| **BIBD** *(CSPLib #28)* | [bibd.clj](src/plethora_of_puzzles/benchmarks/bibd.clj) | Parameterized `(v, b, r, k, λ)` (Fano, `AG(2,3)`) | 2D binary incidence matrix + double-lex (`fd/lex<=`) row & column symmetry breaking |
| **2D Strip Packing & MD Knapsack** | [packing.clj](src/plethora_of_puzzles/benchmarks/packing.clj) | Clojure data specs | Fixed & 90°-rotatable 2D strip packing (`fd/diffn` + `:minimize` height); multi-dimensional 0-1 Knapsack comparing `fd/scalar-product` vs. direct `rolling-stones.pb` (`pb/<=` + `:maximize`) |

---

## `rolling-stones` 2.0 Feature-to-Example Index

| `rolling-stones` Feature | Where to See It |
|--------------------------|-----------------|
| `core`: `AND`, `OR`, `XOR`, `IMP`, `IFF`, `COND`, `!` | [light_up.clj](src/plethora_of_puzzles/puzzles/light_up.clj), [aquarium.clj](src/plethora_of_puzzles/puzzles/aquarium.clj), [battleships.clj](src/plethora_of_puzzles/puzzles/battleships.clj), [lights_out.clj](src/plethora_of_puzzles/puzzles/lights_out.clj), [masyu.clj](src/plethora_of_puzzles/puzzles/masyu.clj), [slant.clj](src/plethora_of_puzzles/puzzles/slant.clj) |
| `core`: `exactly`, `at-most`, `at-least` (unweighted & weighted) | [minesweeper.clj](src/plethora_of_puzzles/puzzles/minesweeper.clj), [star_battle.clj](src/plethora_of_puzzles/puzzles/star_battle.clj), [tents.clj](src/plethora_of_puzzles/puzzles/tents.clj), [dominosa.clj](src/plethora_of_puzzles/puzzles/dominosa.clj), [battleships.clj](src/plethora_of_puzzles/puzzles/battleships.clj), [aquarium.clj](src/plethora_of_puzzles/puzzles/aquarium.clj), [kakurasu.clj](src/plethora_of_puzzles/puzzles/kakurasu.clj) |
| `core/backbone-symbolic-formula` (forced assignments) | [`deduce-cells` in minesweeper.clj](src/plethora_of_puzzles/puzzles/minesweeper.clj#L127) |
| `fd/all-different`, `fd/all-different-except-0` | [sudoku.clj](src/plethora_of_puzzles/puzzles/sudoku.clj), [kenken.clj](src/plethora_of_puzzles/puzzles/kenken.clj), [futoshiki.clj](src/plethora_of_puzzles/puzzles/futoshiki.clj), [kakuro.clj](src/plethora_of_puzzles/puzzles/kakuro.clj), [abc_view.clj](src/plethora_of_puzzles/puzzles/abc_view.clj), [golomb_ruler.clj](src/plethora_of_puzzles/benchmarks/golomb_ruler.clj) |
| `fd/+`, `fd/-`, `fd/*`, `fd/sum`, `fd/scalar-product`, `fd/abs`, `fd/max-of`, `fd/min-of` | [sudoku.clj](src/plethora_of_puzzles/puzzles/sudoku.clj), [kenken.clj](src/plethora_of_puzzles/puzzles/kenken.clj), [cryptarithmetic.clj](src/plethora_of_puzzles/puzzles/cryptarithmetic.clj), [skyscrapers.clj](src/plethora_of_puzzles/puzzles/skyscrapers.clj), [mastermind.clj](src/plethora_of_puzzles/puzzles/mastermind.clj), [job_shop.clj](src/plethora_of_puzzles/benchmarks/job_shop.clj) |
| `fd/count`, `fd/cardinality`, `fd/nvalue`, `fd/sliding-sum` | [magic_sequence.clj](src/plethora_of_puzzles/puzzles/magic_sequence.clj), [mastermind.clj](src/plethora_of_puzzles/puzzles/mastermind.clj), [binairo.clj](src/plethora_of_puzzles/puzzles/binairo.clj), [map_coloring.clj](src/plethora_of_puzzles/puzzles/map_coloring.clj), [nurse_rostering.clj](src/plethora_of_puzzles/benchmarks/nurse_rostering.clj) |
| `fd/nth`, `fd/assignment`, `fd/table-in`, `fd/member` | [zebra.clj](src/plethora_of_puzzles/puzzles/zebra.clj), [crossword.clj](src/plethora_of_puzzles/puzzles/crossword.clj), [shikaku.clj](src/plethora_of_puzzles/puzzles/shikaku.clj), [tsp.clj](src/plethora_of_puzzles/benchmarks/tsp.clj), [nurse_rostering.clj](src/plethora_of_puzzles/benchmarks/nurse_rostering.clj) |
| `fd/regular`, `fd/string->automaton` | [nonograms.clj](src/plethora_of_puzzles/puzzles/nonograms.clj), [nurse_rostering.clj](src/plethora_of_puzzles/benchmarks/nurse_rostering.clj) |
| `fd/increasing-strict`, `fd/lex<=`, `fd/value-precede-chain` | [golomb_ruler.clj](src/plethora_of_puzzles/benchmarks/golomb_ruler.clj), [bibd.clj](src/plethora_of_puzzles/benchmarks/bibd.clj), [map_coloring.clj](src/plethora_of_puzzles/puzzles/map_coloring.clj), [graph_coloring.clj](src/plethora_of_puzzles/benchmarks/graph_coloring.clj) |
| `fd/disjunctive`, `fd/cumulative`, `fd/diffn` | [job_shop.clj](src/plethora_of_puzzles/benchmarks/job_shop.clj), [rcpsp.clj](src/plethora_of_puzzles/benchmarks/rcpsp.clj), [shikaku.clj](src/plethora_of_puzzles/puzzles/shikaku.clj), [packing.clj](src/plethora_of_puzzles/benchmarks/packing.clj) |
| `fd/hcp`, `fd/path`, `fd/circuit`, `fd/connected`, `fd/acyclic`, `fd/tree` | [slitherlink.clj](src/plethora_of_puzzles/puzzles/slitherlink.clj), [masyu.clj](src/plethora_of_puzzles/puzzles/masyu.clj), [yajilin.clj](src/plethora_of_puzzles/puzzles/yajilin.clj), [flow_free.clj](src/plethora_of_puzzles/puzzles/flow_free.clj), [hidato.clj](src/plethora_of_puzzles/puzzles/hidato.clj), [knights_tour.clj](src/plethora_of_puzzles/puzzles/knights_tour.clj), [hitori.clj](src/plethora_of_puzzles/puzzles/hitori.clj), [nurikabe.clj](src/plethora_of_puzzles/puzzles/nurikabe.clj), [bridges.clj](src/plethora_of_puzzles/puzzles/bridges.clj), [slant.clj](src/plethora_of_puzzles/puzzles/slant.clj), [pipes.clj](src/plethora_of_puzzles/puzzles/pipes.clj), [tsp.clj](src/plethora_of_puzzles/benchmarks/tsp.clj) |
| `rolling-stones.bv` (`bv/xor`, `bv/shl`, `bv/shr`, `bv/rol`, `bv/slice`, `bv/+`, `bv/*`, `:minimize`) | [bv_crypto.clj](src/plethora_of_puzzles/puzzles/bv_crypto.clj) |
| `rolling-stones.pb` (`pb/<=`, `pb/solve-symbolic-pb`, `:maximize`) | [packing.clj](src/plethora_of_puzzles/benchmarks/packing.clj) |

## License

Copyright © 2026 Mark Engelberg

Distributed under the Eclipse Public License either version 1.0 or (at your option) any later version.
