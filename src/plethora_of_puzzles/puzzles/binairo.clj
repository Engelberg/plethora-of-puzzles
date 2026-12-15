(ns plethora-of-puzzles.puzzles.binairo
  "Binairo (Takuzu / Unruly / Binary Puzzle) modeled with `rolling-stones.fd`.

  Rules (on an even R x C grid):
  1. Fill every cell with `0` or `1`.
  2. No three consecutive cells in any row or column may have the same value
     (no `0 0 0` and no `1 1 1`).
  3. Every row contains an equal number of `0`s and `1`s (`C / 2` of each),
     and every column contains an equal number of `0`s and `1`s (`R / 2` of each).
  4. All rows are pairwise distinct, and all columns are pairwise distinct.
     (Note: Simon Tatham's 'Unruly' omits rule 4; pass `{:unique-lines? false}`
      to model that variant.)

  Input representation (`board`):
    An even R x C quoted 2D vector containing `0`, `1`, or `-` (blank).

  Decoded output (`solution->board` / `solve`):
    An R x C 2D vector of `0`s and `1`s.

  Example (6x6):
    Input:                         Solved output:
      '[[- 0 - 0 0 -]                [[1 0 1 0 0 1]
        [- - - - - 0]                 [0 1 0 1 1 0]
        [- - 0 - 1 -]                 [1 0 0 1 1 0]
        [- - - 0 0 -]                 [0 1 1 0 0 1]
        [- - 1 - - -]                 [0 1 1 0 1 0]
        [- 0 - - - -]]                [1 0 0 1 0 1]]

  Modeling highlights:
  - Separates all four universal rules into `base-model` (`fd/sliding-sum 1 2 3`
    for no-three-in-a-row, `fd/count` for row/column balance, and `OR` of `fd/!=`
    for pairwise distinct lines) from `clue-constraints` (given 0/1 cells)."
  (:require [clojure.string :as str]
            [rolling-stones.core :refer [OR]]
            [rolling-stones.fd :as fd]))

(defn- dimensions [board]
  [(count board) (count (first board))])

;; ---------------------------------------------------------------------------
;; Model construction: universal Binairo rules vs. given cell clues
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal Binairo rules for an even `rows` x `cols` grid, independent of givens.
   Pass `{:unique-lines? false}` for the 'Unruly' variant without row/col uniqueness."
  ([rows cols] (base-model rows cols nil))
  ([rows cols {:keys [unique-lines?] :or {unique-lines? true}}]
   (when (or (odd? rows) (odd? cols))
     (throw (ex-info "Binairo requires even board dimensions" {:rows rows :cols cols})))
   (let [half-cols (quot cols 2)
         half-rows (quot rows 2)]
     (concat
       [(fd/in-all (for [r (range rows) c (range cols)] [:cell r c]) 0 1)]
       ;; Equal 0s and 1s in every row and column
       (for [r (range rows)]
         (fd/count (for [c (range cols)] [:cell r c]) 1 half-cols))
       (for [c (range cols)]
         (fd/count (for [r (range rows)] [:cell r c]) 1 half-rows))
       ;; No 000 or 111 anywhere: every window of 3 sums to 1 or 2
       (for [r (range rows)]
         (fd/sliding-sum 1 2 3 (for [c (range cols)] [:cell r c])))
       (for [c (range cols)]
         (fd/sliding-sum 1 2 3 (for [r (range rows)] [:cell r c])))
       ;; No two identical rows or columns
       (when unique-lines?
         (concat
           (for [r1 (range rows)
                 r2 (range (inc r1) rows)]
             (apply OR (for [c (range cols)]
                         (fd/!= [:cell r1 c] [:cell r2 c]))))
           (for [c1 (range cols)
                 c2 (range (inc c1) cols)]
             (apply OR (for [r (range rows)]
                         (fd/!= [:cell r c1] [:cell r c2]))))))))))

(defn clue-constraints
  "Instance-specific constraints pinning given `0` and `1` cells."
  [board]
  (let [[rows cols] (dimensions board)]
    (for [r (range rows)
          c (range cols)
          :let [v (get-in board [r c])]
          :when (integer? v)]
      (fd/= [:cell r c] v))))

(defn puzzle->model
  "Build the full declarative rolling-stones model for a Binairo board.
   Optional second map supports `{:unique-lines? false}` for the Unruly variant."
  [board & [model-opts]]
  (let [[rows cols] (dimensions board)]
    (concat (base-model rows cols model-opts)
            (clue-constraints board))))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->board
  "Decode a rolling-stones FD solution map into an R x C 2D vector of `0`s and `1`s."
  [board sol]
  (when sol
    (let [[rows cols] (dimensions board)]
      (with-meta
        (mapv (fn [r]
                (mapv (fn [c] (sol [:cell r c]))
                      (range cols)))
              (range rows))
        (meta sol)))))

(defn solve
  "Solve a Binairo board, returning an R x C 2D vector of 0s and 1s, or nil.
   Supports `{:unique-lines? false}` in `opts` for the Unruly variant."
  [board & [opts]]
  (solution->board board (fd/solve (puzzle->model board opts) (dissoc opts :unique-lines?))))

(defn solutions
  "Return a lazy sequence of all valid Binairo solutions."
  [board & [opts]]
  (let [solver-opts (dissoc opts :unique-lines?)]
    (map #(solution->board board %) (fd/solutions (puzzle->model board opts) solver-opts))))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a decoded Binairo board as ASCII text."
  [solved-board]
  (when solved-board
    (str/join "\n"
              (for [row solved-board]
                (str/join " " (map str row))))))

;; ---------------------------------------------------------------------------
;; Sample instance & REPL walkthrough
;; ---------------------------------------------------------------------------

(def sample-puzzle
  '[[- 0 - 0 0 -]
    [- - - - - 0]
    [- - 0 - 1 -]
    [- - - 0 0 -]
    [- - 1 - - -]
    [- 0 - - - -]])

(comment
  (solve sample-puzzle)
  ;; => [[1 0 1 0 0 1]
  ;;     [0 1 0 1 1 0]
  ;;     [1 0 0 1 1 0]
  ;;     [0 1 1 0 0 1]
  ;;     [0 1 1 0 1 0]
  ;;     [1 0 0 1 0 1]]

  (println (format-solution (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1 (unique)
  )
