(ns plethora-of-puzzles.puzzles.kakurasu
  "Kakurasu modeled with weighted cardinality (Pseudo-Boolean) constraints in `rolling-stones.core`.

  Rules:
  - Given an R x C grid, rows have weights 1..R (top to bottom) and columns have
    weights 1..C (left to right).
  - Shade a subset of cells so that:
    1. In each row r, the sum of column weights (c + 1) of shaded cells equals `(rows r)`.
    2. In each column c, the sum of row weights (r + 1) of shaded cells equals `(cols c)`.

  Input representation (map):
    {:rows [r0 r1 ...]   ; target weighted sum for each row 0..(R-1) (nil or `-` if omitted)
     :cols [c0 c1 ...]}  ; target weighted sum for each col 0..(C-1) (nil or `-` if omitted)
    The board dimensions are inferred from `(count :rows)` x `(count :cols)`.
    Row `r` carries weight `(inc r)` in column sums; column `c` carries weight
    `(inc c)` in row sums.

  Decoded output (`solution->board` / `solve`):
    A 2D vector of shape R x C with `X` for shaded cells and `.` for unshaded cells.

  Example (5x5):
    Input:
      {:rows [7 4 9 6 4]
       :cols [6 4 5 8 5]}

    Solved output (`solve`):            Rendered via `format-solution`:
      '[[. X . . X]                          1  2  3  4  5
        [X . X . .]                      1  .  X  .  .  X | 7
        [. X X X .]                      2  X  .  X  .  . | 4
        [X . . . X]                      3  .  X  X  X  . | 9
        [. . . X .]]                     4  X  .  .  .  X | 6
                                         5  .  .  .  X  . | 4
                                            6  4  5  8  5

  Modeling highlights:
  - Bridges pure Boolean SAT into Pseudo-Boolean constraints using `rolling-stones.core`'s
    weighted `exactly` maps: `(exactly target {[:shade r 0] 1, [:shade r 1] 2, ...})`.
  - Under the hood, Sat4j automatically dispatches to its native Pseudo-Boolean
    engine (`:solver :pb` in `(meta sol)`), requiring zero integer FD variables."
  (:require [clojure.string :as str]
            [rolling-stones.core :as sat :refer [exactly]]))

;; ---------------------------------------------------------------------------
;; Model construction
;; ---------------------------------------------------------------------------

(defn row-constraints
  "Weighted `exactly` constraint for each constrained row."
  [row-targets n-cols]
  (for [r (range (count row-targets))
        :let [target (nth row-targets r)]
        :when (integer? target)]
    (exactly target
             (into {}
                   (for [c (range n-cols)]
                     [[:shade r c] (inc c)])))))

(defn col-constraints
  "Weighted `exactly` constraint for each constrained column."
  [col-targets n-rows]
  (for [c (range (count col-targets))
        :let [target (nth col-targets c)]
        :when (integer? target)]
    (exactly target
             (into {}
                   (for [r (range n-rows)]
                     [[:shade r c] (inc r)])))))

(defn puzzle->model
  "Build the declarative rolling-stones model for a Kakurasu puzzle
   `{:rows [...] :cols [...]}`."
  [{:keys [rows cols]}]
  (concat (row-constraints rows (count cols))
          (col-constraints cols (count rows))))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->board
  "Decode a rolling-stones solution into a 2D vector of `X` (shaded) and `.` (unshaded)."
  [n-rows n-cols sol]
  (when sol
    (let [shaded (sat/true-symbolic-variables sol)]
      (with-meta
        (mapv (fn [r]
                (mapv (fn [c]
                        (if (contains? shaded [:shade r c]) 'X '.))
                      (range n-cols)))
              (range n-rows))
        (meta sol)))))

(defn solve
  "Solve a Kakurasu puzzle, returning a decoded 2D vector of `X` and `.` or nil."
  [puzzle & [opts]]
  (solution->board (count (:rows puzzle))
                   (count (:cols puzzle))
                   (sat/solve-symbolic-formula (puzzle->model puzzle) opts)))

(defn solutions
  "Return a lazy sequence of all valid Kakurasu solutions."
  [puzzle & [opts]]
  (let [n-rows (count (:rows puzzle))
        n-cols (count (:cols puzzle))]
    (map #(solution->board n-rows n-cols %)
         (sat/solutions-symbolic-formula (puzzle->model puzzle) opts))))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a Kakurasu solution with column/row weights and targets."
  [{:keys [rows cols]} solved-board]
  (when solved-board
    (let [n-cols (count cols)
          header (str "   " (str/join " " (map #(format "%2d" (inc %)) (range n-cols))))
          body   (for [[r row] (map-indexed vector solved-board)]
                   (str (format "%2d " (inc r))
                        (str/join " " (map #(format "%2s" (str %)) row))
                        " | " (nth rows r)))
          footer (str "   " (str/join " " (map #(format "%2s" (str %)) cols)))]
      (str/join "\n" (concat [header] body [footer])))))

;; ---------------------------------------------------------------------------
;; Sample instance & REPL walkthrough
;; ---------------------------------------------------------------------------

(def sample-puzzle
  {:rows [7 4 9 6 4]
   :cols [6 4 5 8 5]})

(comment
  (solve sample-puzzle)
  ;; => [[. X . . X]
  ;;     [X . X . .]
  ;;     [. X X X .]
  ;;     [X . . . X]
  ;;     [. . . X .]]

  (println (format-solution sample-puzzle (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1 (unique)
  )
