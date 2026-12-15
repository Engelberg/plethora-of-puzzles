(ns plethora-of-puzzles.puzzles.hitori
  "Hitori (Singles) modeled with `fd/connected` and cardinality constraints.

  Rules:
  - Given an R x C grid of integers, shade (`X`) a subset of cells so that:
    1. **No duplicates:** No row or column contains the same number more than once
       among its unshaded (white) cells.
    2. **No adjacent shaded cells:** No two shaded cells share an orthogonal edge.
    3. **Connectivity:** All unshaded (white) cells form a single orthogonally
       connected region.

  Input representation (`board`):
    An R x C quoted 2D vector of integers.

  Decoded output (`solution->board` / `solve`):
    An R x C 2D vector where shaded cells become `X` and unshaded cells retain
    their original integer.

  Example (5x5):
    Input:                     Solved output:
      '[[2 2 1 5 3]              '[[X 2 X 5 3]
        [2 3 1 4 5]                [2 3 1 4 X]
        [1 1 1 3 5]                [X 1 X 3 5]
        [1 3 5 4 2]                [1 X 5 X 2]
        [5 4 3 2 1]]               [5 4 3 2 1]]

  Modeling highlights:
  - `base-model` enforces non-adjacent shading and single-component white connectivity
    via `(fd/connected grid-edges)` — completely independent of the board's numbers!
  - Induced-edge channeling `(IFF [u v] (AND u v))` fixes every edge variable uniquely
    from its endpoint node variables, preventing `fd/solutions` from enumerating
    multiple spanning trees for the same shaded/unshaded board."
  (:require [clojure.string :as str]
            [rolling-stones.core :refer [! AND OR IFF at-most]]
            [rolling-stones.fd :as fd]))

(defn- dimensions [board]
  [(count board) (count (first board))])

(defn- grid-edges [rows cols]
  (vec
    (concat
      (for [r (range rows) c (range (dec cols))] [[r c] [r (inc c)]])
      (for [r (range (dec rows)) c (range cols)] [[r c] [(inc r) c]]))))

;; ---------------------------------------------------------------------------
;; Model construction: base connectivity & shading rules vs. duplicate clues
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal Hitori rules on a `rows` x `cols` grid (independent of grid numbers):
   1. Unshaded cells (`[r c]` = true means white/unshaded) form a single connected
      induced subgraph (`fd/connected`).
   2. No two shaded (false) cells are orthogonally adjacent (`(OR u v)` for every edge)."
  [rows cols]
  (let [edges (grid-edges rows cols)
        conn  (fd/connected edges)]
    (concat
      [conn]
      ;; No two adjacent cells can both be shaded (i.e., at least one of every edge is white)
      (for [[u v] edges]
        (OR u v))
      ;; Induced-subgraph edges: edge [u v] is selected iff both endpoints are white
      ;; (eliminates duplicate spanning-tree solutions in `fd/solutions`!)
      (for [[u v] edges]
        (IFF [u v] (AND u v))))))

(defn duplicate-constraints
  "Instance-specific constraints: for every value appearing multiple times in the
   same row or column, at most one occurrence may remain unshaded (white)."
  [board]
  (let [[rows cols] (dimensions board)]
    (concat
      ;; Row duplicates
      (for [r (range rows)
            [_ cells] (group-by (fn [c] (get-in board [r c])) (range cols))
            :when (> (count cells) 1)]
        (at-most 1 (map (fn [c] [r c]) cells)))
      ;; Column duplicates
      (for [c (range cols)
            [_ cells] (group-by (fn [r] (get-in board [r c])) (range rows))
            :when (> (count cells) 1)]
        (at-most 1 (map (fn [r] [r c]) cells))))))

(defn puzzle->model
  "Build the full declarative rolling-stones model for a Hitori board."
  [board]
  (let [[rows cols] (dimensions board)]
    (concat (base-model rows cols)
            (duplicate-constraints board))))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->board
  "Decode a rolling-stones FD solution map into an R x C 2D vector where shaded
   cells are `X` and unshaded cells keep their original digits."
  [board sol]
  (when sol
    (let [[rows cols] (dimensions board)
          white-nodes (:nodes (fd/subgraph sol))]
      (with-meta
        (mapv (fn [r]
                (mapv (fn [c]
                        (if (contains? white-nodes [r c])
                          (get-in board [r c])
                          'X))
                      (range cols)))
              (range rows))
        (meta sol)))))

(defn solve
  "Solve a Hitori board, returning a decoded 2D vector or nil if unsatisfiable."
  [board & [opts]]
  (solution->board board (fd/solve (puzzle->model board) opts)))

(defn solutions
  "Return a lazy sequence of all valid Hitori solutions."
  [board & [opts]]
  (map #(solution->board board %) (fd/solutions (puzzle->model board) opts)))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a decoded Hitori board as ASCII text (shaded cells shown as `#`)."
  [solved-board]
  (when solved-board
    (str/join "\n"
              (for [row solved-board]
                (str/join " " (map #(if (= % 'X) "#" (str %)) row))))))

;; ---------------------------------------------------------------------------
;; Sample instance & REPL walkthrough
;; ---------------------------------------------------------------------------

;; Classic 5x5 Hitori puzzle (unique solution)
(def sample-puzzle
  '[[2 2 1 5 3]
    [2 3 1 4 5]
    [1 1 1 3 5]
    [1 3 5 4 2]
    [5 4 3 2 1]])

(comment
  (solve sample-puzzle)
  ;; => [[X 2 X 5 3]
  ;;     [2 3 1 4 X]
  ;;     [X 1 X 3 5]
  ;;     [1 X 5 X 2]
  ;;     [5 4 3 2 1]]

  (println (format-solution (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1 (unique)
  )
