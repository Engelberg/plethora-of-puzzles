(ns plethora-of-puzzles.puzzles.light-up
  "Light Up (Akari) modeled as a pure Boolean SAT problem using `rolling-stones.core`.

  Rules:
  - A grid consists of white cells (`-`) and black wall cells (`X` or digits `0..4`).
  - Place light bulbs in some subset of white cells such that:
    1. Every white cell is illuminated (either holds a bulb or sees one orthogonally
       along an unbroken horizontal/vertical corridor of white cells).
    2. No two light bulbs can see each other along an unbroken white corridor.
    3. Every numbered wall (`0..4`) has that exact number of orthogonally adjacent bulbs.

  Input representation (`board`):
    A 2D vector of rows where each cell is one of:
    - `-` (symbol) : white cell (may hold a bulb, must be illuminated)
    - `X` (symbol) : unnumbered black wall (blocks light, no adjacency clue)
    - `0..4`       : numbered black wall (blocks light, requires exactly that many
                     orthogonally adjacent bulbs)

  Decoded output (`solution->board` / `solve`):
    A 2D vector of the same dimensions where wall cells (`X` and `0..4`) are
    preserved, and each white cell `-` becomes `L` (light bulb) or `.` (lit empty cell).

  Example:
    Input:                          Solved output:
      '[[- - - - 2 - -]               '[[. . L . 2 L .]
        [- 1 - - - - -]                 [. 1 . . L . .]
        [- - - 0 - X -]                 [. L . 0 . X .]
        [- - 0 X 1 - -]                 [. . 0 X 1 . L]
        [- X - 1 - - -]                 [. X . 1 L . .]
        [- - - - - 0 -]                 [. . L . . 0 .]
        [- - 2 - - - -]]                [L . 2 L . . .]]

  Modeling highlights:
  - Variable `[:bulb r c]` is true iff white cell (r, c) contains a light bulb.
  - Maximal horizontal and vertical white runs let us express 'no two bulbs see each
    other' with one compact `(at-most 1 run)` per segment instead of quadratic pairwise
    clauses, while illumination of each cell is a single `OR` over its row and column runs."
  (:require [clojure.string :as str]
            [rolling-stones.core :as sat :refer [OR at-most exactly]]))

(defn- white? [cell]
  (= cell '-))

(defn- dimensions [board]
  [(count board) (count (first board))])

(defn- maximal-runs
  "Partition a sequence of `[r c]` coordinates into maximal contiguous runs of white cells."
  [board coords]
  (->> coords
       (partition-by (fn [[r c]] (white? (get-in board [r c]))))
       (filter (fn [seg] (white? (get-in board (first seg)))))))

(defn- all-runs
  "Return `{:horiz [...] :vert [...] :by-cell {[r c] set-of-visible-coords}}`
   for the white corridors of `board`."
  [board]
  (let [[rows cols] (dimensions board)
        horiz (mapcat (fn [r] (maximal-runs board (for [c (range cols)] [r c])))
                      (range rows))
        vert  (mapcat (fn [c] (maximal-runs board (for [r (range rows)] [r c])))
                      (range cols))
        index-runs (fn [runs]
                     (into {}
                           (for [run runs
                                 cell run]
                             [cell run])))
        h-map (index-runs horiz)
        v-map (index-runs vert)
        by-cell (into {}
                      (for [r (range rows)
                            c (range cols)
                            :when (white? (get-in board [r c]))
                            :let [pos [r c]]]
                        [pos (distinct (concat (h-map pos) (v-map pos)))]))]
    {:horiz horiz :vert vert :by-cell by-cell}))

(defn- orthogonal-white-neighbors [board r c]
  (let [[rows cols] (dimensions board)]
    (for [[dr dc] [[-1 0] [1 0] [0 -1] [0 1]]
          :let [nr (+ r dr)
                nc (+ c dc)]
          :when (and (<= 0 nr (dec rows))
                     (<= 0 nc (dec cols))
                     (white? (get-in board [nr nc])))]
      [nr nc])))

;; ---------------------------------------------------------------------------
;; Model construction: base room rules vs. numbered wall clues
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal Light Up rules for the white-cell layout of `board` (ignoring wall numbers):
   1. Every white cell must be illuminated by at least one visible bulb.
   2. No two bulbs may share an unbroken horizontal or vertical corridor."
  [board]
  (let [{:keys [horiz vert by-cell]} (all-runs board)
        illumination (for [[_ visible] by-cell]
                       (apply OR (map (fn [[r c]] [:bulb r c]) visible)))
        no-glare     (for [run (concat horiz vert)
                           :when (> (count run) 1)]
                       (at-most 1 (map (fn [[r c]] [:bulb r c]) run)))]
    (concat illumination no-glare)))

(defn wall-clue-constraints
  "Instance-specific constraints: each numbered wall cell (`0..4`) must have
   exactly that many orthogonally adjacent bulbs."
  [board]
  (let [[rows cols] (dimensions board)]
    (for [r (range rows)
          c (range cols)
          :let [v (get-in board [r c])]
          :when (integer? v)]
      (exactly v (map (fn [[nr nc]] [:bulb nr nc])
                      (orthogonal-white-neighbors board r c))))))

(defn puzzle->model
  "Build the full declarative rolling-stones model for a Light Up puzzle."
  [board]
  (concat (base-model board)
          (wall-clue-constraints board)))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->board
  "Decode a rolling-stones solution into a 2D vector where light bulbs are marked `L`,
   unlit-bulb white cells are `.`, and walls retain their original symbol/digit."
  [board sol]
  (when sol
    (let [[rows cols] (dimensions board)
          bulbs (sat/true-symbolic-variables sol)]
      (with-meta
        (mapv (fn [r]
                (mapv (fn [c]
                        (let [v (get-in board [r c])]
                          (cond
                            (not (white? v)) v
                            (contains? bulbs [:bulb r c]) 'L
                            :else '.)))
                      (range cols)))
              (range rows))
        (meta sol)))))

(defn solve
  "Solve a Light Up board, returning a decoded 2D vector or nil if unsatisfiable."
  [board & [opts]]
  (solution->board board (sat/solve-symbolic-formula (puzzle->model board) opts)))

(defn solutions
  "Return a lazy sequence of all valid Light Up solutions."
  [board & [opts]]
  (map #(solution->board board %)
       (sat/solutions-symbolic-formula (puzzle->model board) opts)))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a decoded Light Up board as ASCII text."
  [solved-board]
  (when solved-board
    (str/join "\n"
              (for [row solved-board]
                (str/join " " (map str row))))))

;; ---------------------------------------------------------------------------
;; Sample instance & REPL walkthrough
;; ---------------------------------------------------------------------------

(def sample-puzzle
  '[[- - - - 2 - -]
    [- 1 - - - - -]
    [- - - 0 - X -]
    [- - 0 X 1 - -]
    [- X - 1 - - -]
    [- - - - - 0 -]
    [- - 2 - - - -]])

(comment
  (solve sample-puzzle)
  ;; => [[. . L . 2 L .]
  ;;     [. 1 . . L . .]
  ;;     [. L . 0 . X .]
  ;;     [. . 0 X 1 . L]
  ;;     [. X . 1 L . .]
  ;;     [. . L . . 0 .]
  ;;     [L . 2 L . . .]]

  (println (format-solution (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1 (unique)
  )
