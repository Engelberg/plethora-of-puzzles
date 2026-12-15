(ns plethora-of-puzzles.puzzles.dominosa
  "Dominosa modeled as a pure Boolean Exact Cover SAT problem using `rolling-stones.core`.

  Rules:
  - Given an (N+1) x (N+2) grid of integers from 0..N, partition the grid into
    non-overlapping 1x2 / 2x1 dominoes so that every unordered pip-pair {a, b}
    (0 <= a <= b <= N) appears exactly once.

  Input representation (`board`):
    A 2D vector of integers `0..N` of shape `(N+1) x (N+2)`.

  Decoded output (`solution->dominoes` / `solve`):
    A set of placed domino edges `#{[[r1 c1] [r2 c2]] ...}`, where each edge is a
    canonical pair of adjacent `[row col]` coordinates (`[r1 c1] < [r2 c2]`) covered
    by one domino. `format-solution` renders those pairings visually with `-` and `|`.

  Example (N = 3, 4x5 board, 10 dominoes):
    Input:
      '[[2 2 3 0 3]
        [0 1 0 0 1]
        [2 0 3 3 1]
        [2 1 3 1 2]]

    Solved output (`solve` returns a set of 10 adjacent coordinate pairs):
      #{[[0 0] [1 0]] [[0 1] [0 2]] [[0 3] [0 4]] [[1 1] [2 1]] [[1 2] [1 3]]
        [[1 4] [2 4]] [[2 0] [3 0]] [[2 2] [2 3]] [[3 1] [3 2]] [[3 3] [3 4]]}

    Rendered via `format-solution`:
      2 2-3 0-3
      |
      0 1 0-0 1
        |     |
      2 0 3-3 1
      |
      2 1-3 1-2

  Modeling highlights:
  - Textbook Exact Cover in ~20 lines of `exactly 1` constraints.
  - Variable `[:domino [r1 c1] [r2 c2]]` (with [r1 c1] < [r2 c2]) is true iff a
    domino covers those two adjacent cells.
  - Clean split between `base-model` (pure geometric domino tiling of a rows x cols
    rectangle, independent of grid digits) and `pip-pair-constraints` (every pip
    pair occurs exactly once)."
  (:require [clojure.string :as str]
            [rolling-stones.core :as sat :refer [exactly]]))

(defn- dimensions [board]
  [(count board) (count (first board))])

(defn- all-edges
  "All unordered adjacent cell pairs `[[r1 c1] [r2 c2]]` (canonical order) on a rows x cols grid."
  [rows cols]
  (concat
    ;; Horizontal candidate dominoes
    (for [r (range rows)
          c (range (dec cols))]
      [[r c] [r (inc c)]])
    ;; Vertical candidate dominoes
    (for [r (range (dec rows))
          c (range cols)]
      [[r c] [(inc r) c]])))

(defn- incident-edges [rows cols r c]
  (for [[dr dc] [[-1 0] [1 0] [0 -1] [0 1]]
        :let [nr (+ r dr)
              nc (+ c dc)]
        :when (and (<= 0 nr (dec rows))
                   (<= 0 nc (dec cols)))]
    (if (neg? (compare [r c] [nr nc]))
      [[r c] [nr nc]]
      [[nr nc] [r c]])))

;; ---------------------------------------------------------------------------
;; Model construction: base domino-tiling rules vs. instance pip pairs
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal geometric tiling rule for a `rows` x `cols` grid: every cell is
   covered by exactly one domino, regardless of the digits in the grid."
  [rows cols]
  (for [r (range rows)
        c (range cols)]
    (exactly 1 (map (fn [edge] [:domino edge])
                    (incident-edges rows cols r c)))))

(defn pip-pair-constraints
  "Instance-specific constraints: each unordered pip pair `[a b]` (a <= b) must
   be covered by exactly one placed domino."
  [board]
  (let [[rows cols] (dimensions board)
        max-pip (apply max (apply concat board))
        all-pairs (for [a (range (inc max-pip))
                        b (range a (inc max-pip))]
                    [a b])
        edges-by-pair (group-by (fn [[p1 p2]]
                                  (let [v1 (get-in board p1)
                                        v2 (get-in board p2)]
                                    (if (<= v1 v2) [v1 v2] [v2 v1])))
                                (all-edges rows cols))]
    (for [pair all-pairs]
      (exactly 1 (map (fn [edge] [:domino edge])
                      (get edges-by-pair pair []))))))

(defn puzzle->model
  "Build the full declarative rolling-stones model for a Dominosa board."
  [board]
  (let [[rows cols] (dimensions board)]
    (concat (base-model rows cols)
            (pip-pair-constraints board))))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->dominoes
  "Decode a rolling-stones solution into the set of placed domino edges
   `#{[[r1 c1] [r2 c2]] ...}`."
  [sol]
  (when sol
    (with-meta
      (into #{}
            (keep (fn [v]
                    (when (and (vector? v) (= :domino (first v)))
                      (second v))))
            (sat/true-symbolic-variables sol))
      (meta sol))))

(defn solve
  "Solve a Dominosa board, returning the set of placed domino edges or nil."
  [board & [opts]]
  (solution->dominoes (sat/solve-symbolic-formula (puzzle->model board) opts)))

(defn solutions
  "Return a lazy sequence of all valid Dominosa solutions (sets of domino edges)."
  [board & [opts]]
  (map solution->dominoes (sat/solutions-symbolic-formula (puzzle->model board) opts)))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a Dominosa solution as ASCII art showing horizontal `-` and vertical `|`
   links between paired cells."
  [board dominoes]
  (when dominoes
    (let [[rows cols] (dimensions board)
          digit-lines (for [r (range rows)]
                        (apply str
                               (for [c (range cols)]
                                 (str (get-in board [r c])
                                      (when (< c (dec cols))
                                        (if (contains? dominoes [[r c] [r (inc c)]]) "-" " "))))))
          vlink-lines (for [r (range (dec rows))]
                        (apply str
                               (for [c (range cols)]
                                 (str (if (contains? dominoes [[r c] [(inc r) c]]) "|" " ")
                                      (when (< c (dec cols)) " ")))))]
      (str/join "\n" (concat (interleave digit-lines vlink-lines)
                             [(last digit-lines)])))))

;; ---------------------------------------------------------------------------
;; Sample instance & REPL walkthrough
;; ---------------------------------------------------------------------------

(def sample-puzzle
  '[[2 2 3 0 3]
    [0 1 0 0 1]
    [2 0 3 3 1]
    [2 1 3 1 2]])

(comment
  (solve sample-puzzle)
  ;; => #{[[0 0] [1 0]] [[0 1] [0 2]] [[0 3] [0 4]] [[1 1] [2 1]] [[1 2] [1 3]]
  ;;      [[1 4] [2 4]] [[2 0] [3 0]] [[2 2] [2 3]] [[3 1] [3 2]] [[3 3] [3 4]]}

  (println (format-solution sample-puzzle (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1 (unique)
  )
