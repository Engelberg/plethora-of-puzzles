(ns plethora-of-puzzles.puzzles.minesweeper
  "Minesweeper modeled as a pure Boolean SAT problem using `rolling-stones.core`.

  Rules:
  - A grid contains hidden mines and revealed safe cells marked with digits 0..8.
  - Each revealed digit equals the exact number of mines in its up to 8 neighboring cells.
  - Optionally, the total number of mines on the board may be specified.

  Input representation (`board`):
    A 2D vector of rows where each cell is either:
    - an integer `0..8` : revealed safe cell giving the exact count of mines
                          in its up to 8 surrounding neighbors
    - `-` (symbol)      : unrevealed cell (could be a mine or safe)
    Optionally, `puzzle->model` and `solve` accept a second argument `total-mines`
    constraining the global number of mines on the board.

  Decoded output (`solution->board` / `solve`):
    A 2D vector of the same dimensions where revealed digits are preserved and
    each `-` is replaced by `*` (mine) or `.` (safe).

  Example:
    Input:                         Solved output:
      '[[2 - 1 1 - 2]                '[[2 * 1 1 * 2]
        [- 3 - - 2 -]                  [* 3 . . 2 *]
        [1 - - 2 - 1]                  [1 . * 2 . 1]
        [1 - 2 - 2 1]                  [1 . 2 * 2 1]
        [- 2 - 2 - 2]                  [* 2 . 2 * 2]
        [2 - 1 1 2 -]]                 [2 * 1 1 2 *]]

  Modeling highlights:
  - Variable `[:mine r c]` is true iff cell (r, c) contains a mine.
  - Native Sat4j cardinality constraints (`exactly`) encode every clue directly.
  - Demonstrates using `solutions-symbolic-formula` to check puzzle uniqueness
    and to deduce guaranteed mines / guaranteed safe cells on partial boards."
  (:require [clojure.string :as str]
            [rolling-stones.core :as sat :refer [! exactly]]))

(defn- dimensions [board]
  [(count board) (count (first board))])

(defn- in-bounds? [rows cols r c]
  (and (<= 0 r (dec rows))
       (<= 0 c (dec cols))))

(defn- neighbors8 [rows cols r c]
  (for [dr [-1 0 1]
        dc [-1 0 1]
        :when (not (and (zero? dr) (zero? dc)))
        :let [nr (+ r dr)
              nc (+ c dc)]
        :when (in-bounds? rows cols nr nc)]
    [nr nc]))

;; ---------------------------------------------------------------------------
;; Model construction: base rules vs. instance clues
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal board constraints: revealed clue cells can never contain mines."
  [board]
  (let [[rows cols] (dimensions board)]
    (for [r (range rows)
          c (range cols)
          :when (integer? (get-in board [r c]))]
      (! [:mine r c]))))

(defn clue-constraints
  "Instance-specific constraints: each revealed digit n requires exactly n mines
   among its 8 neighbors, plus an optional total-mine count."
  [board & [total-mines]]
  (let [[rows cols] (dimensions board)
        clue-cs (for [r (range rows)
                      c (range cols)
                      :let [clue (get-in board [r c])]
                      :when (integer? clue)]
                  (exactly clue (map (fn [[nr nc]] [:mine nr nc])
                                     (neighbors8 rows cols r c))))
        total-c (when (some? total-mines)
                  [(exactly total-mines
                            (for [r (range rows)
                                  c (range cols)]
                              [:mine r c]))])]
    (concat clue-cs total-c)))

(defn puzzle->model
  "Build the full declarative rolling-stones constraint model for a Minesweeper board.
   Optionally accepts `total-mines` when the global mine count is known."
  [board & [total-mines]]
  (concat (base-model board)
          (clue-constraints board total-mines)))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->board
  "Decode a rolling-stones solution into a 2D vector where unrevealed cells become
   `*` (mine) or `.` (safe), while revealed clue digits are preserved."
  [board sol]
  (when sol
    (let [[rows cols] (dimensions board)
          mines (sat/true-symbolic-variables sol)]
      (with-meta
        (mapv (fn [r]
                (mapv (fn [c]
                        (let [v (get-in board [r c])]
                          (cond
                            (integer? v) v
                            (contains? mines [:mine r c]) '*
                            :else '.)))
                      (range cols)))
              (range rows))
        (meta sol)))))

(defn solve
  "Solve a Minesweeper board, returning a decoded board or nil if unsatisfiable."
  [board & [total-mines opts]]
  (solution->board board
                   (sat/solve-symbolic-formula (puzzle->model board total-mines) opts)))

(defn solutions
  "Return a lazy sequence of all valid Minesweeper boards consistent with the clues."
  [board & [total-mines opts]]
  (map #(solution->board board %)
       (sat/solutions-symbolic-formula (puzzle->model board total-mines) opts)))

(defn deduce-cells
  "For a partially-revealed Minesweeper board, use refutation probing to find every
   unknown cell that is logically forced to be a mine or forced to be safe across
   all valid completions. Returns `{:mines #{[r c] ...} :safe #{[r c] ...}}`, or
   nil if the board itself is inconsistent."
  [board & [total-mines]]
  (let [model (vec (puzzle->model board total-mines))]
    (when (sat/solve-symbolic-formula model)
      (let [[rows cols] (dimensions board)
            unknowns (for [r (range rows)
                           c (range cols)
                           :when (not (integer? (get-in board [r c])))]
                       [r c])]
        (reduce (fn [acc [r c]]
                  (cond
                    ;; If assuming NO mine is UNSAT, this cell MUST be a mine
                    (nil? (sat/solve-symbolic-formula (conj model (! [:mine r c]))))
                    (update acc :mines conj [r c])

                    ;; If assuming a mine is UNSAT, this cell MUST be safe
                    (nil? (sat/solve-symbolic-formula (conj model [:mine r c])))
                    (update acc :safe conj [r c])

                    :else acc))
                {:mines #{} :safe #{}}
                unknowns)))))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a decoded Minesweeper board as a human-readable ASCII string."
  [solved-board]
  (when solved-board
    (str/join "\n"
              (for [row solved-board]
                (str/join " " (map str row))))))

;; ---------------------------------------------------------------------------
;; Sample instance & REPL walkthrough
;; ---------------------------------------------------------------------------

(def sample-puzzle
  '[[2 - 1 1 - 2]
    [- 3 - - 2 -]
    [1 - - 2 - 1]
    [1 - 2 - 2 1]
    [- 2 - 2 - 2]
    [2 - 1 1 2 -]])

(comment
  (solve sample-puzzle)
  ;; => [[2 * 1 1 * 2]
  ;;     [* 3 . . 2 *]
  ;;     [1 . * 2 . 1]
  ;;     [1 . 2 * 2 1]
  ;;     [* 2 . 2 * 2]
  ;;     [2 * 1 1 2 *]]

  (println (format-solution (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1 (unique)
  (deduce-cells '[[- - -] [1 2 1] [0 0 0]]) ; => {:mines #{[0 0] [0 2]}, :safe #{[0 1]}}
  )
