(ns plethora-of-puzzles.puzzles.slitherlink
  "Slitherlink (Fences / Loop the Loop) modeled with `fd/hcp`.

  Rules:
  - Given an R x C grid of cells, some marked with digits `0..3`:
    1. Draw a single non-intersecting closed loop along the edges of the
       `(R+1) x (C+1)` grid of corner dots.
    2. Each numbered cell `k` must have exactly `k` of its 4 surrounding grid edges
       included in the loop.

  Input representation (`board`):
    An R x C quoted 2D vector where integers `0..3` are cell clues and `-` is blank.

  Decoded output (`solution->edges` / `solve`):
    A set of canonical undirected corner-vertex edges `#{[[r1 c1] [r2 c2]] ...}`
    forming the single closed loop (vertex coords range over `0..R` and `0..C`).
    `format-solution` renders the loop with `+`, `-`, `|` around the clue digits.

  Example (5x5):
    Input:                         Rendered loop (`format-solution`):
      '[[- - - - -]                  +   +   +   +   +   +
        [0 - 1 - -]
        [- 1 - 2 2]                  +   +   +   +   +   +
        [0 - - 2 -]                    0       1
        [- - - 2 -]]                 +   +   +---+---+   +
                                           1 |     2 | 2
                                     +   +   +---+   +---+
                                       0         | 2     |
                                     +   +   +   +---+   +
                                                   2 |   |
                                     +   +   +   +   +---+

  Modeling highlights:
  - `base-model` is literally two constraints: `(fd/hcp (corner-grid-edges rows cols))`
    plus `(at-least 1 ...)` to forbid the empty loop!
  - `clue-constraints` adds one `(exactly clue cell-edges)` per numbered cell.
  - Because `fd/hcp` handles single-cycle enforcement (and automatically switches
    to incremental lazy subtour elimination on large grids), Slitherlink requires
    zero manual degree or reachability boilerplate."
  (:require [clojure.string :as str]
            [rolling-stones.core :refer [at-least exactly]]
            [rolling-stones.fd :as fd]))

(defn- dimensions [board]
  [(count board) (count (first board))])

(defn corner-grid-edges
  "All undirected grid edges on the `(rows+1) x (cols+1)` corner lattice,
   each in canonical order `[[r1 c1] [r2 c2]]`."
  [rows cols]
  (vec
    (concat
      ;; Horizontal edges
      (for [r (range (inc rows))
            c (range cols)]
        [[r c] [r (inc c)]])
      ;; Vertical edges
      (for [r (range rows)
            c (range (inc cols))]
        [[r c] [(inc r) c]]))))

(defn- cell-edges
  "The 4 canonical corner-lattice edges bounding cell `(r, c)`."
  [r c]
  [[[r c] [r (inc c)]]                 ; top
   [[(inc r) c] [(inc r) (inc c)]]     ; bottom
   [[r c] [(inc r) c]]                 ; left
   [[r (inc c)] [(inc r) (inc c)]]])   ; right

;; ---------------------------------------------------------------------------
;; Model construction: single closed loop (`base-model`) vs. cell edge clues
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal Slitherlink rule on a `rows` x `cols` board: select a single non-empty
   closed cycle along the `(rows+1) x (cols+1)` corner lattice."
  [rows cols]
  (let [edges (corner-grid-edges rows cols)
        loop-c (fd/hcp edges)]
    [loop-c
     (at-least 1 (fd/edge-vars loop-c))]))

(defn clue-constraints
  "Instance-specific cell clues: each numbered cell has exactly `k` loop edges."
  [board]
  (let [[rows cols] (dimensions board)]
    (for [r (range rows)
          c (range cols)
          :let [clue (get-in board [r c])]
          :when (integer? clue)]
      (exactly clue (cell-edges r c)))))

(defn puzzle->model
  "Build the full declarative rolling-stones model for a Slitherlink board."
  [board]
  (let [[rows cols] (dimensions board)]
    (concat (base-model rows cols)
            (clue-constraints board))))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->edges
  "Decode a rolling-stones FD solution map into the set of selected loop edges."
  [sol]
  (when sol
    (with-meta
      (set (:edges (fd/subgraph sol)))
      (meta sol))))

(defn solve
  "Solve a Slitherlink board, returning the set of loop edges or nil."
  [board & [opts]]
  (solution->edges (fd/solve (puzzle->model board) opts)))

(defn solutions
  "Return a lazy sequence of all valid Slitherlink loop edge sets."
  [board & [opts]]
  (map solution->edges (fd/solutions (puzzle->model board) opts)))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a Slitherlink board and solved loop edge set as ASCII art."
  [board edges]
  (when edges
    (let [[rows cols] (dimensions board)
          h-line (fn [r]
                   (str (apply str
                               (for [c (range cols)]
                                 (str "+" (if (contains? edges [[r c] [r (inc c)]]) "---" "   "))))
                        "+"))
          v-line (fn [r]
                   (str (apply str
                               (for [c (range cols)]
                                 (let [clue (get-in board [r c])]
                                   (str (if (contains? edges [[r c] [(inc r) c]]) "|" " ")
                                        " " (if (integer? clue) clue " ") " "))))
                        (if (contains? edges [[r cols] [(inc r) cols]]) "|" " ")))]
      (str/join "\n"
                (concat (interleave (map h-line (range rows))
                                    (map v-line (range rows)))
                        [(h-line rows)])))))

;; ---------------------------------------------------------------------------
;; Sample instance & REPL walkthrough
;; ---------------------------------------------------------------------------

(def sample-puzzle
  '[[- - - - -]
    [0 - 1 - -]
    [- 1 - 2 2]
    [0 - - 2 -]
    [- - - 2 -]])

(comment
  (println (format-solution sample-puzzle (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1 (unique)
  )
