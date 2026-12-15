(ns plethora-of-puzzles.puzzles.lights-out
  "Lights Out (Flip) modeled with Boolean `XOR` parity chains and `:minimize` optimization.

  Rules:
  - Given an R x C grid of lights (`1` = on, `0` = off), pressing cell `(r, c)`
    toggles the light at `(r, c)` and its up to 4 orthogonally adjacent neighbors.
  - Because pressing the same cell twice cancels out and press order does not matter,
    each cell is simply pressed `0` or `1` time (`[:press r c]`).
  - Goal: turn **all** lights off (`0`), minimizing the total number of button presses!

  Input representation (`board`):
    An R x C quoted 2D vector of `0` (off) and `1` (on).

  Decoded output (`solution->board` / `solve`):
    An R x C 2D vector where `P` marks a pressed cell and `.` marks an unpressed cell
    (with `:objective` in `meta` equal to the minimum number of presses when optimizing).

  Example (5x5 all-lights-on classic Lights Out):
    Input:                     Minimum-press solution (15 presses):
      [[1 1 1 1 1]               '[[. . . P P]
       [1 1 1 1 1]                 [P P . P P]
       [1 1 1 1 1]                 [P P P . .]
       [1 1 1 1 1]                 [. P P P .]
       [1 1 1 1 1]]                [P . P P .]]  ; (4 tied 15-press solutions exist!)

  Modeling highlights:
  - Every cell `(r, c)` yields one GF(2) parity equation using `rolling-stones.core/XOR`:
    `(reduce XOR closed-neighborhood-presses)` must hold iff cell `(r, c)` starts ON (`1`),
    and its negation must hold iff cell `(r, c)` starts OFF (`0`).
  - Optimizing with `{:minimize all-press-vars}` automatically finds a provably
    minimum-press solution (especially interesting on 5x5 Lights Out, which has a
    2-dimensional GF(2) nullspace giving 4 distinct valid press patterns per solvable board!)."
  (:require [clojure.string :as str]
            [rolling-stones.core :as sat :refer [! XOR]]))

(defn- dimensions [board]
  [(count board) (count (first board))])

(defn- closed-neighbors
  "Cell `[r c]` together with its up to 4 orthogonally adjacent neighbors."
  [rows cols r c]
  (for [[dr dc] [[0 0] [-1 0] [1 0] [0 -1] [0 1]]
        :let [nr (+ r dr) nc (+ c dc)]
        :when (and (<= 0 nr (dec rows))
                   (<= 0 nc (dec cols)))]
    [nr nc]))

;; ---------------------------------------------------------------------------
;; Model construction: GF(2) XOR parity equations
;; ---------------------------------------------------------------------------

(defn puzzle->model
  "Build the declarative rolling-stones Boolean XOR model for a Lights Out `board`."
  [board]
  (let [[rows cols] (dimensions board)]
    (for [r (range rows)
          c (range cols)
          :let [parity (reduce XOR (map (fn [[nr nc]] [:press nr nc])
                                        (closed-neighbors rows cols r c)))
                lit?   (= 1 (get-in board [r c]))]]
      (if lit? parity (! parity)))))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->board
  "Decode a rolling-stones Boolean solution into an R x C 2D vector of `P` (press) and `.`."
  [board sol]
  (when sol
    (let [[rows cols] (dimensions board)
          pressed (sat/true-symbolic-variables sol)]
      (with-meta
        (mapv (fn [r]
                (mapv (fn [c]
                        (if (contains? pressed [:press r c]) 'P '.))
                      (range cols)))
              (range rows))
        (meta sol)))))

(defn solve
  "Find a valid Lights Out solution (any press set). Pass `{:minimize-presses? true}`
   or call `solve-minimal` to minimize the number of button presses."
  [board & [opts]]
  (let [[rows cols] (dimensions board)
        min?        (:minimize-presses? opts)
        solver-opts (cond-> (dissoc opts :minimize-presses?)
                      min? (assoc :minimize (for [r (range rows) c (range cols)] [:press r c])))]
    (solution->board board (sat/solve-symbolic-formula (puzzle->model board) solver-opts))))

(defn solve-minimal
  "Find a provably minimum-press solution for a Lights Out `board`."
  [board & [opts]]
  (solve board (assoc opts :minimize-presses? true)))

(defn solutions
  "Return a lazy sequence of all valid Lights Out press boards (or all tied
   minimum-press boards when `{:minimize-presses? true}` is passed)."
  [board & [opts]]
  (let [[rows cols] (dimensions board)
        min?        (:minimize-presses? opts)
        solver-opts (cond-> (dissoc opts :minimize-presses?)
                      min? (assoc :minimize (for [r (range rows) c (range cols)] [:press r c])))]
    (map #(solution->board board %)
         (sat/solutions-symbolic-formula (puzzle->model board) solver-opts))))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a decoded Lights Out press board as ASCII text."
  [solved-board]
  (when solved-board
    (str/join "\n"
              (for [row solved-board]
                (str/join " " (map str row))))))

;; ---------------------------------------------------------------------------
;; Sample instances & REPL walkthrough
;; ---------------------------------------------------------------------------

;; Classic 5x5 all-lights-on puzzle (has 4 valid solutions; minimum is 15 presses!)
(def all-on-5x5
  (vec (repeat 5 (vec (repeat 5 1)))))

;; 5x5 puzzle with a sparse 3-press optimal solution (4 valid solutions: 3, 11, 11, 19 presses)
(def sample-5x5
  [[1 1 0 0 0]
   [1 0 1 0 0]
   [0 1 1 1 0]
   [0 0 1 0 1]
   [0 0 0 1 1]])

;; Unsolvable 5x5 board (lies outside the column space of the 5x5 toggle matrix over GF(2))
(def unsolvable-5x5
  [[1 0 0 0 0]
   [0 0 0 0 0]
   [0 0 0 0 0]
   [0 0 0 0 0]
   [0 0 0 0 0]])

(comment
  (count (solutions all-on-5x5)) ; => 4 (2D GF(2) nullspace on 5x5!)
  (let [sol (solve-minimal all-on-5x5)]
    (println "Min presses:" (:objective (meta sol))) ; => 15
    (println (format-solution sol)))

  (let [sol (solve-minimal sample-5x5)]
    (println "Min presses:" (:objective (meta sol))) ; => 3
    (println (format-solution sol)))
  )
