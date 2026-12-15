(ns plethora-of-puzzles.puzzles.star-battle
  "Star Battle modeled as a pure Boolean SAT problem using `rolling-stones.core`.

  Rules:
  - Given an N x N grid partitioned into N irregular regions and a star count `k`
    (typically k = 1 for smaller boards, k = 2 for 9x9 / 10x10 boards):
    1. Each row contains exactly `k` stars.
    2. Each column contains exactly `k` stars.
    3. Each region contains exactly `k` stars.
    4. No two stars may touch horizontally, vertically, or diagonally.

  Input representation:
    - `region-grid` : a 2D vector where cells sharing the same symbol/value belong
                      to the same region (e.g., `a`, `b`, `c`, `d`, `e` for 5 regions).
    - `k`           : positive integer star count per row/column/region (defaults to 1).

  Decoded output (`solution->board` / `solve`):
    A 2D vector of the same dimensions with `*` for each placed star and `.` for
    empty cells.

  Example (k = 1):
    Input (`region-grid`):          Solved output:
      '[[c c c e e]                   '[[. . . . *]
        [c c c c a]                     [. . * . .]
        [d b c a a]                     [* . . . .]
        [d b a a a]                     [. . . * .]
        [b b a a a]]                    [. * . . .]]

  Modeling highlights:
  - Clean separation between `base-model` (row, column, and 2x2 non-adjacency rules
    depending only on board size and `k`) and `region-constraints` (the instance's
    irregular region partition).
  - Non-adjacency is encoded as `(at-most 1 block)` on every 2x2 sub-square, which is
    both more compact and stronger under unit propagation than pairwise exclusions."
  (:require [clojure.string :as str]
            [rolling-stones.core :as sat :refer [at-most exactly]]))

;; ---------------------------------------------------------------------------
;; Model construction: base grid rules vs. instance region partition
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal Star Battle rules for a `rows` x `cols` grid with `k` stars per row/col,
   independent of how regions are drawn."
  [rows cols k]
  (concat
    ;; Exactly k stars in every row
    (for [r (range rows)]
      (exactly k (for [c (range cols)] [:star r c])))
    ;; Exactly k stars in every column
    (for [c (range cols)]
      (exactly k (for [r (range rows)] [:star r c])))
    ;; No two stars touch orthogonally or diagonally: every 2x2 block has at most 1 star
    (for [r (range (dec rows))
          c (range (dec cols))]
      (at-most 1 [[:star r c]
                  [:star r (inc c)]
                  [:star (inc r) c]
                  [:star (inc r) (inc c)]]))))

(defn region-constraints
  "Instance-specific constraints: every region in `region-grid` must contain exactly `k` stars."
  [region-grid k]
  (let [rows (count region-grid)
        cols (count (first region-grid))
        by-region (group-by (fn [[r c]] (get-in region-grid [r c]))
                            (for [r (range rows)
                                  c (range cols)]
                              [r c]))]
    (for [[_ cells] by-region]
      (exactly k (map (fn [[r c]] [:star r c]) cells)))))

(defn puzzle->model
  "Build the full declarative rolling-stones model for a Star Battle puzzle."
  [region-grid & [k]]
  (let [k    (or k 1)
        rows (count region-grid)
        cols (count (first region-grid))]
    (concat (base-model rows cols k)
            (region-constraints region-grid k))))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->board
  "Decode a rolling-stones solution into a 2D vector of `*` (star) and `.` (empty)."
  [region-grid sol]
  (when sol
    (let [rows  (count region-grid)
          cols  (count (first region-grid))
          stars (sat/true-symbolic-variables sol)]
      (with-meta
        (mapv (fn [r]
                (mapv (fn [c]
                        (if (contains? stars [:star r c]) '* '.))
                      (range cols)))
              (range rows))
        (meta sol)))))

(defn solve
  "Solve a Star Battle puzzle, returning a 2D vector of `*` and `.` or nil."
  [region-grid & [k opts]]
  (solution->board region-grid
                   (sat/solve-symbolic-formula (puzzle->model region-grid k) opts)))

(defn solutions
  "Return a lazy sequence of all valid Star Battle solutions."
  [region-grid & [k opts]]
  (map #(solution->board region-grid %)
       (sat/solutions-symbolic-formula (puzzle->model region-grid k) opts)))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a decoded Star Battle solution as ASCII text."
  [solved-board]
  (when solved-board
    (str/join "\n"
              (for [row solved-board]
                (str/join " " (map str row))))))

;; ---------------------------------------------------------------------------
;; Sample instance & REPL walkthrough
;; ---------------------------------------------------------------------------

(def sample-puzzle
  '[[c c c e e]
    [c c c c a]
    [d b c a a]
    [d b a a a]
    [b b a a a]])

(comment
  (solve sample-puzzle 1)
  ;; => [[. . . . *]
  ;;     [. . * . .]
  ;;     [* . . . .]
  ;;     [. . . * .]
  ;;     [. * . . .]]

  (println (format-solution (solve sample-puzzle 1)))
  (count (solutions sample-puzzle 1)) ; => 1 (unique)
  )
