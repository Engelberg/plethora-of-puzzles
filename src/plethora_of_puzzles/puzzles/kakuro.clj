(ns plethora-of-puzzles.puzzles.kakuro
  "Kakuro (Cross Sums) modeled with `rolling-stones.fd`.

  Rules:
  - Fill every white cell (`-`) with a digit 1..9.
  - Each clue cell gives the required sum of the maximal contiguous run of white
    cells immediately below it (down clue) and/or immediately to its right (across clue).
  - Within every contiguous horizontal or vertical run of white cells, all digits
    must be pairwise distinct (`fd/all-different`).

  Input representation (`board`):
    A quoted 2D vector where each cell is one of:
    - `-`            : white cell to be filled with 1..9
    - `X`            : solid black wall (no clues)
    - `[down across]`: black clue cell; each entry is either an integer target sum
                       or `-` if that direction has no clue (e.g., `[16 -]` = 16 down,
                       `[- 23]` = 23 across, `[16 23]` = 16 down & 23 across).

  Decoded output (`solution->board` / `solve`):
    A 2D vector of the same dimensions where every `-` white cell is replaced by its
    solved digit `1..9`, and wall/clue cells are preserved as-is.

  Example (5x5 board):
    Input:
      '[[X       [16 -]  [18 -]  X       X]
        [[- 17]  -       -       [24 -]  [22 -]]
        [[- 29]  -       -       -       -]
        [X       [- 17]  -       -       -]
        [X       X       [- 17]  -       -]]

    Solved output:
      '[[X       [16 -]  [18 -]  X       X]
        [[- 17]  9       8       [24 -]  [22 -]]
        [[- 29]  7       9       8       5]
        [X       [- 17]  1       7       9]
        [X       X       [- 17]  9       8]]

  Modeling highlights:
  - Separates `base-model` (1..9 domains and `fd/all-different` on every maximal
    horizontal/vertical white run, independent of the clue sums) from `sum-constraints`
    (`fd/sum` for each down/across clue)."
  (:require [clojure.string :as str]
            [rolling-stones.fd :as fd]))

(defn- white? [cell]
  (= cell '-))

(defn- dimensions [board]
  [(count board) (count (first board))])

(defn- white-run-from
  "Return the contiguous sequence of white-cell `[r c]` coordinates starting at
   `(r+dr, c+dc)` and stepping by `(dr, dc)` until a wall or board edge is reached."
  [board r c dr dc]
  (let [[rows cols] (dimensions board)]
    (->> (iterate (fn [[rr cc]] [(+ rr dr) (+ cc dc)]) [(+ r dr) (+ c dc)])
         (take-while (fn [[rr cc]]
                       (and (<= 0 rr (dec rows))
                            (<= 0 cc (dec cols))
                            (white? (get-in board [rr cc])))))
         vec)))

(defn- maximal-white-runs
  "All maximal contiguous horizontal and vertical runs of white cells on `board`."
  [board]
  (let [[rows cols] (dimensions board)
        extract (fn [coords]
                  (->> coords
                       (partition-by (fn [[r c]] (white? (get-in board [r c]))))
                       (filter (fn [seg] (white? (get-in board (first seg)))))))]
    (concat
      (mapcat (fn [r] (extract (for [c (range cols)] [r c]))) (range rows))
      (mapcat (fn [c] (extract (for [r (range rows)] [r c]))) (range cols)))))

;; ---------------------------------------------------------------------------
;; Model construction: base run-distinctness rules vs. instance sum clues
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal Kakuro rules for the white-cell geometry of `board` (ignoring sum values):
   every white cell takes a digit 1..9, and digits never repeat within any run."
  [board]
  (let [[rows cols] (dimensions board)
        white-vars (for [r (range rows)
                         c (range cols)
                         :when (white? (get-in board [r c]))]
                     [:cell r c])]
    (concat
      [(fd/in-all white-vars 1 9)]
      (for [run (maximal-white-runs board)
            :when (> (count run) 1)]
        (fd/all-different (map (fn [[r c]] [:cell r c]) run))))))

(defn sum-constraints
  "Instance-specific constraints: each down/across clue `[down across]` equals the
   sum of the white run immediately below / to the right of that clue cell."
  [board]
  (let [[rows cols] (dimensions board)]
    (mapcat
      (fn [[r c]]
        (let [cell (get-in board [r c])]
          (when (vector? cell)
            (let [[down-sum across-sum] cell]
              (concat
                (when (integer? down-sum)
                  (let [run (white-run-from board r c 1 0)]
                    [(fd/= (fd/sum (map (fn [[rr cc]] [:cell rr cc]) run)) down-sum)]))
                (when (integer? across-sum)
                  (let [run (white-run-from board r c 0 1)]
                    [(fd/= (fd/sum (map (fn [[rr cc]] [:cell rr cc]) run)) across-sum)])))))))
      (for [r (range rows) c (range cols)] [r c]))))

(defn puzzle->model
  "Build the full declarative rolling-stones model for a Kakuro board."
  [board]
  (concat (base-model board)
          (sum-constraints board)))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->board
  "Decode a rolling-stones FD solution map into a 2D vector where `-` white cells
   become solved digits `1..9` and wall/clue cells remain untouched."
  [board sol]
  (when sol
    (let [[rows cols] (dimensions board)]
      (with-meta
        (mapv (fn [r]
                (mapv (fn [c]
                        (let [v (get-in board [r c])]
                          (if (white? v)
                            (sol [:cell r c])
                            v)))
                      (range cols)))
              (range rows))
        (meta sol)))))

(defn solve
  "Solve a Kakuro board, returning a decoded 2D vector or nil if unsatisfiable."
  [board & [opts]]
  (solution->board board (fd/solve (puzzle->model board) opts)))

(defn solutions
  "Return a lazy sequence of all valid Kakuro solutions."
  [board & [opts]]
  (map #(solution->board board %) (fd/solutions (puzzle->model board) opts)))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a decoded Kakuro board as aligned ASCII text (walls shown as `#`)."
  [solved-board]
  (when solved-board
    (let [fmt-cell (fn [v]
                     (cond
                       (integer? v) (format "  %d  " v)
                       (vector? v)  (let [[d a] v]
                                      (format "%2s\\%2s"
                                              (if (integer? d) d "")
                                              (if (integer? a) a "")))
                       :else        " ### "))]
      (str/join "\n"
                (for [row solved-board]
                  (str/join " " (map fmt-cell row)))))))

;; ---------------------------------------------------------------------------
;; Sample instance & REPL walkthrough
;; ---------------------------------------------------------------------------

(def sample-puzzle
  '[[X       [16 -]  [18 -]  X       X]
    [[- 17]  -       -       [24 -]  [22 -]]
    [[- 29]  -       -       -       -]
    [X       [- 17]  -       -       -]
    [X       X       [- 17]  -       -]])

(comment
  (solve sample-puzzle)
  ;; => [[X      [16 -] [18 -] X      X]
  ;;     [[- 17] 9      8      [24 -] [22 -]]
  ;;     [[- 29] 7      9      8      5]
  ;;     [X      [- 17] 1      7      9]
  ;;     [X      X      [- 17] 9      8]]

  (println (format-solution (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1 (unique)
  )
