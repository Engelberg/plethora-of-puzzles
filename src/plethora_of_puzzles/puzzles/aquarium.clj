(ns plethora-of-puzzles.puzzles.aquarium
  "Aquarium modeled as a pure Boolean SAT problem using `rolling-stones.core`.

  Rules:
  - An R x C grid is partitioned into irregular aquarium tanks (regions), with row
    and column water-count clues.
  - Each cell is either filled with water (`W`) or empty (`.`), obeying water physics:
    1. **Level surface:** Within any single tank, every cell in the same row must
       have the same state (either all filled or all empty).
    2. **Gravity:** Within any single tank, if a row is filled with water, every
       row below it in that same tank must also be filled with water.
    3. **Counts:** Every given row/column clue equals the exact number of water
       cells in that row/column.

  Input representation (`puzzle` map):
    {:regions ... ; R x C quoted 2D vector of tank IDs (e.g. symbols `a`, `b`, `c`, ...)
     :rows    ... ; length-R vector of exact water counts per row (nil or `-` if omitted)
     :cols    ... ; length-C vector of exact water counts per column (nil or `-` if omitted)}

  Decoded output (`solution->board` / `solve`):
    An R x C 2D vector of `W` (water) and `.` (empty). `format-solution` renders the
    tank walls with `~` for water.

  Example (6x6):
    Input:                              Solved output (`solution->board`):
      {:regions '[[a a b b c c]           '[[W W . . . .]
                  [a d b b c c]             [W . . . . .]
                  [a d d e e c]             [W . . W W .]
                  [f d d e g g]             [. W W W . .]
                  [f f h h g g]             [W W . . . .]
                  [f f h h h g]]            [W W . . . W]]
       :rows [2 1 3 3 2 3]
       :cols [5 4 1 2 1 1]}

  Modeling highlights:
  - Uses **zero auxiliary variables** — only one Boolean `[:water r c]` per cell!
  - Tank physics (`base-model`) compiles to pure binary clauses: `IFF` across cells in
    the same tank row, and `IMP` downward between consecutive rows of each tank.
  - Row and column totals (`clue-constraints`) use native Sat4j `exactly` cardinality
    constraints, keeping the entire model **100% pure `:sat`** (`0` PB constraints)."
  (:require [clojure.string :as str]
            [rolling-stones.core :as sat :refer [IMP IFF exactly]]))

(defn- dimensions [regions]
  [(count regions) (count (first regions))])

(defn- clue-int? [x]
  (integer? x))

;; ---------------------------------------------------------------------------
;; Model construction: tank water physics (`base-model`) vs. row/col counts
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal Aquarium water-physics rules for a `regions` tank layout (independent
   of row/column clues):
   1. Same-row cells in the same tank share the exact same water state (`IFF`).
   2. Gravity: within each tank, if row `r1` is filled, the next lower row `r2` in
      that tank must also be filled (`IMP`)."
  [regions]
  (let [[rows cols] (dimensions regions)
        by-tank (group-by (fn [[r c]] (get-in regions [r c]))
                          (for [r (range rows)
                                c (range cols)]
                            [r c]))]
    (mapcat
      (fn [[_ tank-cells]]
        (let [rows-in-tank (sort-by key (group-by first tank-cells))
              ;; One representative cell per row of this tank
              row-reps (mapv (fn [[_ cs]] (first cs)) rows-in-tank)]
          (concat
            ;; 1. Horizontal uniformity within each row of the tank
            (for [[_ [rep & more]] rows-in-tank
                  cell more]
              (IFF [:water (first rep) (second rep)]
                   [:water (first cell) (second cell)]))
            ;; 2. Gravity: upper row full => lower row full
            (for [[upper lower] (partition 2 1 row-reps)]
              (IMP [:water (first upper) (second upper)]
                   [:water (first lower) (second lower)])))))
      by-tank)))

(defn clue-constraints
  "Instance-specific row and column water-count clues (`exactly`)."
  [rows-clues cols-clues]
  (let [rows (count rows-clues)
        cols (count cols-clues)]
    (concat
      (for [r (range rows)
            :let [k (nth rows-clues r)]
            :when (clue-int? k)]
        (exactly k (for [c (range cols)] [:water r c])))
      (for [c (range cols)
            :let [k (nth cols-clues c)]
            :when (clue-int? k)]
        (exactly k (for [r (range rows)] [:water r c]))))))

(defn puzzle->model
  "Build the full declarative rolling-stones Boolean model for an Aquarium puzzle."
  [{:keys [regions rows cols]}]
  (concat (base-model regions)
          (clue-constraints rows cols)))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->board
  "Decode a rolling-stones Boolean solution into an R x C 2D vector of `W` (water) and `.`."
  [{:keys [regions]} sol]
  (when sol
    (let [[rows cols] (dimensions regions)
          filled (sat/true-symbolic-variables sol)]
      (with-meta
        (mapv (fn [r]
                (mapv (fn [c] (if (contains? filled [:water r c]) 'W '.))
                      (range cols)))
              (range rows))
        (meta sol)))))

(defn solve
  "Solve an Aquarium puzzle, returning a 2D vector of `W`/`.` or nil."
  [puzzle & [opts]]
  (solution->board puzzle (sat/solve-symbolic-formula (puzzle->model puzzle) opts)))

(defn solutions
  "Return a lazy sequence of all valid Aquarium boards."
  [puzzle & [opts]]
  (map #(solution->board puzzle %)
       (sat/solutions-symbolic-formula (puzzle->model puzzle) opts)))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a solved Aquarium board with ASCII tank walls (`+`, `-`, `|`) and `~` for water."
  [{:keys [regions]} solved-board]
  (when solved-board
    (let [[rows cols] (dimensions regions)
          h-wall? (fn [r c]
                    (or (zero? r) (= r rows)
                        (not= (get-in regions [(dec r) c])
                              (get-in regions [r c]))))
          v-wall? (fn [r c]
                    (or (zero? c) (= c cols)
                        (not= (get-in regions [r (dec c)])
                              (get-in regions [r c]))))
          h-line  (fn [r]
                    (str (apply str
                                (for [c (range cols)]
                                  (str "+" (if (h-wall? r c) "---" "   "))))
                         "+"))
          v-line  (fn [r]
                    (str (apply str
                                (for [c (range cols)]
                                  (let [w? (= 'W (get-in solved-board [r c]))]
                                    (str (if (v-wall? r c) "|" " ")
                                         (if w? " ~ " "   ")))))
                         "|"))]
      (str/join "\n"
                (concat (interleave (map h-line (range rows))
                                    (map v-line (range rows)))
                        [(h-line rows)])))))

;; ---------------------------------------------------------------------------
;; Sample instance & REPL walkthrough
;; ---------------------------------------------------------------------------

(def sample-puzzle
  "Unique 6x6 Aquarium puzzle."
  {:regions '[[a a b b c c]
              [a d b b c c]
              [a d d e e c]
              [f d d e g g]
              [f f h h g g]
              [f f h h h g]]
   :rows [2 1 3 3 2 3]
   :cols [5 4 1 2 1 1]})

(comment
  (println (format-solution sample-puzzle (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1 (unique)
  )
