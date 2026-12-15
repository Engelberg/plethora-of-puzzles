(ns plethora-of-puzzles.puzzles.hidato
  "Hidato (Hidoku) modeled with `rolling-stones.fd` — comparing Step-Index vs. `fd/path`.

  Rules:
  - Fill every playable cell on an R x C grid (excluding optional `X` holes) with
    the consecutive integers `1..N` (where `N` is the number of playable cells).
  - Consecutive integers `k` and `k+1` must occupy cells that touch horizontally,
    vertically, or diagonally (King's move / 8-neighborhood).
  - Given clues pin specific cells to specific integers (including `1` and `N`).

  Input representation (`board`):
    An R x C quoted 2D vector where:
    - integers `1..N` = given path numbers
    - `-`             = playable blank cell
    - `X`             = optional hole / non-playable cell

  Decoded output (`solution->board` / `solve`):
    An R x C 2D vector with every playable cell filled with its step number `1..N`
    and `X` holes preserved.

  Example (5x5):
    Input:                          Solved output:
      '[[1  25 -  23 -]               [[1  25 24 23 22]
        [2  -  -  -  21]               [2   4 18 19 21]
        [-  3  -  17 -]                [5   3 11 17 20]
        [-  6  -  12 16]               [7   6 10 12 16]
        [8  -  -  -  -]]               [8   9 13 14 15]]

  Modeling highlights — Two Comparable Viewpoints:
  1. **Step-index model (`step->model`, default):**
     - Each playable cell `p` gets an FD variable `[:step p]` in `1..N`, with
       `fd/all-different` across all playable cells.
     - For every playable cell `p` and value `v` in `1..(N-1)`,
       `(IMP (fd/= [:step p] v) (OR (fd/= [:step q1] (inc v)) ...))`
       over `p`'s 8-neighbors `q`.
  2. **Hamiltonian-path model (`path->model`):**
     - Uses `(fd/path king-edges start end {:spanning true})` + directed orientation
       via `[:step p]` increasing by `+1` along active edges (or `:directed true`!)."
  (:require [clojure.string :as str]
            [rolling-stones.core :refer [OR IMP]]
            [rolling-stones.fd :as fd]))

(defn- hole? [cell]
  (= cell 'X))

(defn- dimensions [board]
  [(count board) (count (first board))])

(defn- playable-cells [board]
  (let [[rows cols] (dimensions board)]
    (vec (for [r (range rows) c (range cols)
               :when (not (hole? (get-in board [r c])))]
           [r c]))))

(defn- neighbors8 [cell-set [r c]]
  (for [dr [-1 0 1] dc [-1 0 1]
        :when (not (and (zero? dr) (zero? dc)))
        :let [p [(+ r dr) (+ c dc)]]
        :when (contains? cell-set p)]
    p))

;; ---------------------------------------------------------------------------
;; Viewpoint 1: Step-Index Model (all-different + 8-neighbor successor)
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal Hidato step-index rules on the playable geometry of `board` (ignoring clues):
   every playable cell takes a unique step in `1..N`, and step `v` (< N) must be
   adjacent to step `v + 1`."
  [board]
  (let [cells    (playable-cells board)
        cell-set (set cells)
        n        (count cells)
        vars     (mapv (fn [p] [:step p]) cells)]
    (concat
      [(fd/in-all vars 1 n)
       (fd/all-different vars)]
      (for [p cells
            :let [nbrs (neighbors8 cell-set p)]
            v (range 1 n)]
        (IMP (fd/= [:step p] v)
             (apply OR (map (fn [q] (fd/= [:step q] (inc v))) nbrs)))))))

(defn clue-constraints
  "Instance-specific constraints pinning given integer cells in `board`."
  [board]
  (for [p (playable-cells board)
        :let [v (get-in board p)]
        :when (integer? v)]
    (fd/= [:step p] v)))

(defn step->model
  "Full declarative step-index model for a Hidato board."
  [board]
  (concat (base-model board)
          (clue-constraints board)))

;; ---------------------------------------------------------------------------
;; Viewpoint 2: Directed Hamiltonian `fd/path` + Step Propagation
;; ---------------------------------------------------------------------------

(defn path->model
  "Alternative Hidato model using a directed spanning `fd/path` on the King's-move
   graph, channeled to step numbers `[:step p]` via `(IMP [p q] (fd/= [:step q] (fd/+ [:step p] 1)))`."
  [board]
  (let [cells    (playable-cells board)
        cell-set (set cells)
        n        (count cells)
        vars     (mapv (fn [p] [:step p]) cells)
        dir-edges (vec (for [p cells q (neighbors8 cell-set p)] [p q]))
        start    (or (some #(when (= 1 (get-in board %)) %) cells) cells)
        end      (or (some #(when (= n (get-in board %)) %) cells) cells)]
    (concat
      [(fd/in-all vars 1 n)
       (fd/path dir-edges start end {:directed true :spanning true})]
      (for [[p q] dir-edges]
        (IMP [p q] (fd/= [:step q] (fd/+ [:step p] 1))))
      (clue-constraints board))))

(defn puzzle->model
  "Build the declarative rolling-stones model for a Hidato board.
   Pass `{:formulation :step | :path}` (defaults to `:step`)."
  [board & [{:keys [formulation] :or {formulation :step}}]]
  (case formulation
    :step (step->model board)
    :path (path->model board)))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->board
  "Decode a rolling-stones FD solution map into an R x C 2D vector of integers `1..N`
   (preserving `X` holes)."
  [board sol]
  (when sol
    (let [[rows cols] (dimensions board)]
      (with-meta
        (mapv (fn [r]
                (mapv (fn [c]
                        (if (hole? (get-in board [r c]))
                          'X
                          (sol [:step [r c]])))
                      (range cols)))
              (range rows))
        (meta sol)))))

(defn solve
  "Solve a Hidato board, returning a decoded 2D vector of integers or nil."
  [board & [opts]]
  (solution->board board
                   (fd/solve (puzzle->model board opts) (dissoc opts :formulation))))

(defn solutions
  "Return a lazy sequence of all valid Hidato boards."
  [board & [opts]]
  (let [solver-opts (dissoc opts :formulation)]
    (distinct (map #(solution->board board %)
                   (fd/solutions (puzzle->model board opts) solver-opts)))))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a decoded Hidato grid with aligned number columns."
  [solved-board]
  (when solved-board
    (let [max-n (apply max (filter integer? (apply concat solved-board)))
          width (count (str max-n))]
      (str/join "\n"
                (for [row solved-board]
                  (str/join " "
                            (map (fn [v]
                                   (format (str "%" width "s")
                                           (if (hole? v) "." (str v))))
                                 row)))))))

;; ---------------------------------------------------------------------------
;; Sample instance & REPL walkthrough
;; ---------------------------------------------------------------------------

(def sample-puzzle
  '[[1  25 -  23 -]
    [2  -  -  -  21]
    [-  3  -  17 -]
    [-  6  -  12 16]
    [8  -  -  -  -]])

(comment
  (println (format-solution (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1 (unique)
  )
