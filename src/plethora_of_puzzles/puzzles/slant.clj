(ns plethora-of-puzzles.puzzles.slant
  "Slant (Gokigen Naname) modeled directly with `fd/acyclic`.

  Rules:
  - An R x C grid of cells has an `(R+1) x (C+1)` lattice of corner vertices, some
    marked with digits `0..4`.
  - In every cell, draw either a backslash (`\\`) or a forward slash (`/`) connecting
    opposite corners of that cell.
  - Every numbered corner vertex `k` must have exactly `k` diagonal segments meeting it.
  - The drawn diagonal segments must contain **no closed loops** anywhere.

  Input representation (`vertex-clues`):
    An `(R+1) x (C+1)` quoted 2D vector of corner-vertex clues (`0..4` or `-` for blank).

  Decoded output (`solution->board` / `solve`):
    An `R x C` 2D vector of strings `\"\\\\\"` or `\"/\"` (representing `\\` and `/` in each cell).

  Example (4x4 cells, 5x5 corner clues):
    Input:                         Solved output (`format-solution`):
      '[[- - 1 - 1]                  / \\ \\ /
        [- 1 - - 1]                  / / \\ /
        [1 - - 2 1]                  / / \\ /
        [1 - 1 - -]                  / / / /
        [1 1 - 1 -]]

  Modeling highlights:
  - One of the purest showcases for **`fd/acyclic`**: `base-model` declares all
    `2*R*C` candidate diagonal edges on the `(R+1) x (C+1)` vertex lattice, posts
    `(XOR backslash slash)` in every cell, and enforces `(fd/acyclic all-diags)`!
  - `clue-constraints` adds one `(exactly k incident-diags)` per numbered corner."
  (:require [clojure.string :as str]
            [rolling-stones.core :refer [XOR exactly]]
            [rolling-stones.fd :as fd]))

(defn- cell-dims [vertex-clues]
  [(dec (count vertex-clues)) (dec (count (first vertex-clues)))])

(defn- backslash-edge [r c]
  [[r c] [(inc r) (inc c)]])

(defn- slash-edge [r c]
  ;; Canonical order: [r (inc c)] < [(inc r) c]
  [[r (inc c)] [(inc r) c]])

(defn- all-diagonal-edges [rows cols]
  (vec
    (mapcat (fn [[r c]] [(backslash-edge r c) (slash-edge r c)])
            (for [r (range rows) c (range cols)] [r c]))))

;; ---------------------------------------------------------------------------
;; Model construction: base XOR + `fd/acyclic` rules vs. vertex degree clues
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal Slant rules on a `rows` x `cols` cell grid (independent of vertex clues):
   1. Every cell contains either `\\` or `/` (`XOR`).
   2. The chosen diagonal edges contain no cycles (`fd/acyclic {:spanning true}` —
      `:spanning true` pins all corner vertex variables so degree-0 corners never
      generate duplicate solutions in `fd/solutions`)."
  [rows cols]
  (let [diags (all-diagonal-edges rows cols)]
    (concat
      [(fd/acyclic diags {:spanning true})]
      (for [r (range rows)
            c (range cols)]
        (XOR (backslash-edge r c) (slash-edge r c))))))

(defn clue-constraints
  "Instance-specific corner-vertex degree clues (`0..4`)."
  [vertex-clues]
  (let [[rows cols] (cell-dims vertex-clues)
        diags       (all-diagonal-edges rows cols)
        by-vertex   (reduce (fn [m [u v :as e]]
                              (-> m (update u (fnil conj []) e)
                                    (update v (fnil conj []) e)))
                            {}
                            diags)]
    (for [vr (range (inc rows))
          vc (range (inc cols))
          :let [clue (get-in vertex-clues [vr vc])]
          :when (integer? clue)]
      (exactly clue (get by-vertex [vr vc] [])))))

(defn puzzle->model
  "Build the full declarative rolling-stones model for a Slant puzzle."
  [vertex-clues]
  (let [[rows cols] (cell-dims vertex-clues)]
    (concat (base-model rows cols)
            (clue-constraints vertex-clues))))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->board
  "Decode a rolling-stones FD solution map into an `R x C` 2D vector of `\"\\\\\"` and `\"/\"`."
  [vertex-clues sol]
  (when sol
    (let [[rows cols] (cell-dims vertex-clues)
          edges (set (:edges (fd/subgraph sol)))]
      (with-meta
        (mapv (fn [r]
                (mapv (fn [c]
                        (if (contains? edges (backslash-edge r c)) "\\" "/"))
                      (range cols)))
              (range rows))
        (meta sol)))))

(defn solve
  "Solve a Slant puzzle, returning an R x C 2D vector of `\"\\\\\"` / `\"/\"` or nil."
  [vertex-clues & [opts]]
  (solution->board vertex-clues (fd/solve (puzzle->model vertex-clues) opts)))

(defn solutions
  "Return a lazy sequence of all valid Slant solutions."
  [vertex-clues & [opts]]
  (map #(solution->board vertex-clues %) (fd/solutions (puzzle->model vertex-clues) opts)))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a decoded Slant grid as ASCII text."
  [solved-board]
  (when solved-board
    (str/join "\n" (map #(str/join " " %) solved-board))))

;; ---------------------------------------------------------------------------
;; Sample instance & REPL walkthrough
;; ---------------------------------------------------------------------------

;; 4x4 cell grid (5x5 corner vertex clues, unique solution)
(def sample-puzzle
  '[[- - 1 - 1]
    [- 1 - - 1]
    [1 - - 2 1]
    [1 - 1 - -]
    [1 1 - 1 -]])

(comment
  (println (format-solution (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1 (unique)
  )
