(ns plethora-of-puzzles.puzzles.tents
  "Tents (Tents & Trees) modeled as a pure Boolean SAT problem using `rolling-stones.core`.

  Rules:
  - A grid contains trees (`T`) and empty grass cells (`-`), with optional row and
    column tent-count clues.
  - Place tents on empty grass cells such that:
    1. Each tree is paired 1-to-1 with an orthogonally adjacent tent (and each tent
       is paired with an orthogonally adjacent tree).
    2. No two tents touch horizontally, vertically, or diagonally.
    3. Every given row/column clue equals the exact number of tents in that row/column.

  Input representation (map):
    {:grid ...  ; 2D vector of `T` (tree) and `-` (empty grass cell)
     :rows ...  ; vector of exact tent counts per row (nil or `-` if unconstrained)
     :cols ...} ; vector of exact tent counts per column (nil or `-` if unconstrained)

  Decoded output (`solution->board` / `solve`):
    A 2D vector of the same dimensions as `:grid`, with `T` (tree), `A` (tent),
    and `.` (empty grass).

  Example:
    Input:                                   Solved output:
      {:grid '[[T - - - - T]                   '[[T A . . A T]
               [- - - T - -]                     [. . . T . .]
               [- T - - - T]                     [A T . A . T]
               [- - - - - -]                     [. . . . . A]
               [- - T - T -]                     [. A T . T .]
               [- - - - - -]]                    [. . . . A .]]
       :rows [2 0 2 1 1 1]
       :cols [1 2 0 1 2 1]}

  Modeling highlights:
  - Demonstrates pure-SAT bipartite matching: variables `[:pair [tr tc] [r c]]`
    encode the 1-to-1 pairing between each tree and an adjacent grass cell, channeled
    into `[:tent r c]` via `IFF` + `OR` + `at-most 1`.
  - Base grid rule (`base-model`): no two tents touch in any 2x2 block."
  (:require [clojure.string :as str]
            [rolling-stones.core :as sat :refer [! OR IFF at-most exactly]]))

(defn- tree? [cell]
  (= cell 'T))

(defn- dimensions [grid]
  [(count grid) (count (first grid))])

(defn- orthogonal-neighbors [rows cols r c]
  (for [[dr dc] [[-1 0] [1 0] [0 -1] [0 1]]
        :let [nr (+ r dr)
              nc (+ c dc)]
        :when (and (<= 0 nr (dec rows))
                   (<= 0 nc (dec cols)))]
    [nr nc]))

;; ---------------------------------------------------------------------------
;; Model construction: base rules vs. instance trees and counts
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal Tents rule for a `rows` x `cols` grid: no two tents may touch
   orthogonally or diagonally (at most 1 tent in every 2x2 sub-square)."
  [rows cols]
  (for [r (range (dec rows))
        c (range (dec cols))]
    (at-most 1 [[:tent r c]
                [:tent r (inc c)]
                [:tent (inc r) c]
                [:tent (inc r) (inc c)]])))

(defn matching-constraints
  "Instance-specific tree-to-tent 1-to-1 bipartite matching constraints for `grid`."
  [grid]
  (let [[rows cols] (dimensions grid)
        trees (for [r (range rows)
                    c (range cols)
                    :when (tree? (get-in grid [r c]))]
                [r c])
        grass (for [r (range rows)
                    c (range cols)
                    :when (not (tree? (get-in grid [r c])))]
                [r c])]
    (concat
      ;; No tent can be placed on a tree cell
      (for [[tr tc] trees]
        (! [:tent tr tc]))
      ;; Each tree must be paired with exactly 1 orthogonally adjacent grass cell
      (for [[tr tc] trees
            :let [adj-grass (filter (fn [[nr nc]] (not (tree? (get-in grid [nr nc]))))
                                    (orthogonal-neighbors rows cols tr tc))]]
        (exactly 1 (map (fn [pos] [:pair [tr tc] pos]) adj-grass)))
      ;; Each grass cell is a tent iff it is paired with (at most one, hence exactly one) adjacent tree
      (mapcat
        (fn [[r c]]
          (let [adj-trees (filter (fn [[nr nc]] (tree? (get-in grid [nr nc])))
                                  (orthogonal-neighbors rows cols r c))
                pair-vars (map (fn [t] [:pair t [r c]]) adj-trees)]
            (if (empty? pair-vars)
              [(! [:tent r c])]
              [(at-most 1 pair-vars)
               (IFF [:tent r c] (apply OR pair-vars))])))
        grass))))

(defn count-constraints
  "Instance-specific row and column tent-count clues."
  [rows cols row-counts col-counts]
  (concat
    (for [r (range rows)
          :let [cnt (nth row-counts r nil)]
          :when (integer? cnt)]
      (exactly cnt (for [c (range cols)] [:tent r c])))
    (for [c (range cols)
          :let [cnt (nth col-counts c nil)]
          :when (integer? cnt)]
      (exactly cnt (for [r (range rows)] [:tent r c])))))

(defn puzzle->model
  "Build the full declarative rolling-stones model for a Tents puzzle map
   `{:grid ... :rows ... :cols ...}`."
  [{:keys [grid rows cols]}]
  (let [[n-rows n-cols] (dimensions grid)]
    (concat (base-model n-rows n-cols)
            (matching-constraints grid)
            (count-constraints n-rows n-cols rows cols))))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->board
  "Decode a rolling-stones solution into a 2D vector with `T` (tree), `A` (tent),
   and `.` (empty grass)."
  [grid sol]
  (when sol
    (let [[rows cols] (dimensions grid)
          trues (sat/true-symbolic-variables sol)]
      (with-meta
        (mapv (fn [r]
                (mapv (fn [c]
                        (cond
                          (tree? (get-in grid [r c])) 'T
                          (contains? trues [:tent r c]) 'A
                          :else '.))
                      (range cols)))
              (range rows))
        (meta sol)))))

(defn solve
  "Solve a Tents puzzle, returning a decoded 2D board or nil if unsatisfiable."
  [puzzle & [opts]]
  (solution->board (:grid puzzle)
                   (sat/solve-symbolic-formula (puzzle->model puzzle) opts)))

(defn solutions
  "Return a lazy sequence of all distinct valid tent placements.
   Deduplicates solutions that share identical tent positions but differ only in
   which symmetric tree-to-tent pairing was chosen."
  [puzzle & [opts]]
  (distinct (map #(solution->board (:grid puzzle) %)
                 (sat/solutions-symbolic-formula (puzzle->model puzzle) opts))))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a decoded Tents board as ASCII text."
  [solved-board]
  (when solved-board
    (str/join "\n"
              (for [row solved-board]
                (str/join " " (map str row))))))

;; ---------------------------------------------------------------------------
;; Sample instance & REPL walkthrough
;; ---------------------------------------------------------------------------

(def sample-puzzle
  {:grid '[[T - - - - T]
           [- - - T - -]
           [- T - - - T]
           [- - - - - -]
           [- - T - T -]
           [- - - - - -]]
   :rows [2 0 2 1 1 1]
   :cols [1 2 0 1 2 1]})

(comment
  (solve sample-puzzle)
  ;; => [[T A . . A T]
  ;;     [. . . T . .]
  ;;     [A T . A . T]
  ;;     [. . . . . A]
  ;;     [. A T . T .]
  ;;     [. . . . A .]]

  (println (format-solution (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1 (unique)
  )
