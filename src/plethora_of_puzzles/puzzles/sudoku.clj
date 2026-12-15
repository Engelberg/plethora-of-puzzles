(ns plethora-of-puzzles.puzzles.sudoku
  "Sudoku and variants (Classic, Killer Sudoku, and Miracle Sudoku) modeled with `rolling-stones.fd`.

  Rules:
  - Classic 9x9 Sudoku: fill every cell with 1..9 so every row, column, and 3x3 box
    contains all digits 1..9 (`fd/all-different`).
  - Killer Sudoku: adds cages `{:sum s :cells [[r c] ...]}` whose cells must contain
    distinct digits summing to `s`.
  - Miracle Sudoku: adds three global restrictions on top of classic Sudoku:
      1. Anti-knight: cells a chess knight's move apart cannot share a digit.
      2. Anti-king: diagonally adjacent cells cannot share a digit.
      3. Non-consecutive: orthogonally adjacent cells cannot contain consecutive digits
         (`|a - b| != 1`).
    Remarkably, a valid Miracle Sudoku can be uniquely solved from just two given digits!

  Input representation (`board`):
    A 9x9 quoted 2D vector where integers `1..9` are given clues and `-` is blank.
    - For Killer Sudoku: pass a map `{:board ... :cages [{:sum 15 :cells [[0 0] [0 1]]} ...]}`
      (`:board` may be omitted if there are no individual cell givens).
    - For Miracle Sudoku: same 9x9 `board` vector (often with only 2 givens).

  Decoded output (`solution->board` / `solve` / `solve-killer` / `solve-miracle`):
    A 9x9 2D vector of integers `1..9`.

  Example (Classic 9x9):
    Input:                                   Solved output:
      '[[- - -  - - -  - - -]                  [[9 8 7  6 5 4  3 2 1]
        [- - -  - - 3  - 8 5]                   [2 4 6  1 7 3  9 8 5]
        [- - 1  - 2 -  - - -]                   [3 5 1  9 2 8  7 4 6]
        [- - -  5 - 7  - - -]                   [1 2 8  5 3 7  6 9 4]
        [- - 4  - - -  1 - -]                   [6 3 4  8 9 2  1 5 7]
        [- 9 -  - - -  - - -]                   [7 9 5  4 6 1  8 3 2]
        [5 - -  - - -  - 7 3]                   [5 1 9  2 8 6  4 7 3]
        [- - 2  - 1 -  - - -]                   [4 7 2  3 1 9  5 6 8]
        [- - -  - 4 -  - - 9]]                  [8 6 3  7 4 5  2 1 9]]

  Modeling highlights:
  - Demonstrates pure-data **model composability**: `base-model` defines standard
    Sudoku once, and Killer cages or Miracle chess/adjacency constraints simply
    `concat` directly onto it."
  (:require [clojure.string :as str]
            [rolling-stones.fd :as fd]))

;; ---------------------------------------------------------------------------
;; Model construction: base Sudoku rules + composable variant layers
;; ---------------------------------------------------------------------------

(def base-model
  "Universal 9x9 Sudoku constraints, independent of any specific puzzle instance."
  (vec
    (concat
      [(fd/in-all (for [r (range 9) c (range 9)] [:cell r c]) 1 9)]
      ;; Rows
      (for [r (range 9)]
        (fd/all-different (for [c (range 9)] [:cell r c])))
      ;; Columns
      (for [c (range 9)]
        (fd/all-different (for [r (range 9)] [:cell r c])))
      ;; 3x3 boxes
      (for [br (range 0 9 3)
            bc (range 0 9 3)]
        (fd/all-different (for [dr (range 3)
                                dc (range 3)]
                            [:cell (+ br dr) (+ bc dc)]))))))

(defn clue-constraints
  "Instance-specific constraints pinning given integer cells in `board`."
  [board]
  (when board
    (for [r (range 9)
          c (range 9)
          :let [v (get-in board [r c])]
          :when (integer? v)]
      (fd/= [:cell r c] v))))

(defn killer-constraints
  "Killer Sudoku cage constraints: each cage `{:sum s :cells [[r c] ...]}` has
   all-different digits summing to `s`."
  [cages]
  (mapcat (fn [{:keys [sum cells]}]
            (let [vars (mapv (fn [[r c]] [:cell r c]) cells)]
              [(fd/all-different vars)
               (fd/= (fd/sum vars) sum)]))
          cages))

(def miracle-constraints
  "Universal Miracle Sudoku extra rules:
   - Anti-knight: no equal digits a knight's move apart.
   - Anti-king: no equal digits diagonally adjacent (orthogonal is already forbidden by rows/cols).
   - Non-consecutive: orthogonally adjacent cells differ by more than 1."
  (let [knight-deltas [[1 2] [1 -2] [2 1] [2 -1]]
        diag-deltas   [[1 1] [1 -1]]
        ortho-deltas  [[0 1] [1 0]]
        in-board?     (fn [r c] (and (<= 0 r 8) (<= 0 c 8)))]
    (vec
      (concat
        ;; Anti-knight
        (for [r (range 9) c (range 9)
              [dr dc] knight-deltas
              :let [nr (+ r dr) nc (+ c dc)]
              :when (in-board? nr nc)]
          (fd/!= [:cell r c] [:cell nr nc]))
        ;; Anti-king (diagonal neighbors)
        (for [r (range 9) c (range 9)
              [dr dc] diag-deltas
              :let [nr (+ r dr) nc (+ c dc)]
              :when (in-board? nr nc)]
          (fd/!= [:cell r c] [:cell nr nc]))
        ;; Orthogonal non-consecutive
        (for [r (range 9) c (range 9)
              [dr dc] ortho-deltas
              :let [nr (+ r dr) nc (+ c dc)]
              :when (in-board? nr nc)]
          (fd/!= (fd/abs (fd/- [:cell r c] [:cell nr nc])) 1))))))

(defn puzzle->model
  "Build the declarative model for a classic 9x9 Sudoku `board`."
  [board]
  (concat base-model (clue-constraints board)))

(defn killer->model
  "Build the declarative model for a Killer Sudoku `{:board ... :cages [...]}`."
  [{:keys [board cages]}]
  (concat base-model
          (clue-constraints board)
          (killer-constraints cages)))

(defn miracle->model
  "Build the declarative model for a Miracle Sudoku `board`."
  [board]
  (concat base-model
          miracle-constraints
          (clue-constraints board)))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->board
  "Decode a rolling-stones FD solution map into a 9x9 2D vector of integers."
  [sol]
  (when sol
    (with-meta
      (mapv (fn [r]
              (mapv (fn [c] (sol [:cell r c]))
                    (range 9)))
            (range 9))
      (meta sol))))

(defn solve
  "Solve a classic 9x9 Sudoku board."
  [board & [opts]]
  (solution->board (fd/solve (puzzle->model board) opts)))

(defn solutions
  "Return a lazy sequence of all solutions to a classic 9x9 Sudoku board."
  [board & [opts]]
  (map solution->board (fd/solutions (puzzle->model board) opts)))

(defn solve-killer
  "Solve a Killer Sudoku `{:board ... :cages [...]}`."
  [puzzle & [opts]]
  (solution->board (fd/solve (killer->model puzzle) opts)))

(defn solutions-killer
  "Return a lazy sequence of all solutions to a Killer Sudoku."
  [puzzle & [opts]]
  (map solution->board (fd/solutions (killer->model puzzle) opts)))

(defn solve-miracle
  "Solve a Miracle Sudoku board."
  [board & [opts]]
  (solution->board (fd/solve (miracle->model board) opts)))

(defn solutions-miracle
  "Return a lazy sequence of all solutions to a Miracle Sudoku board."
  [board & [opts]]
  (map solution->board (fd/solutions (miracle->model board) opts)))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a 9x9 Sudoku board with 3x3 box dividers."
  [board]
  (when board
    (let [fmt-row (fn [row]
                    (->> (partition 3 row)
                         (map #(str/join " " %))
                         (str/join " | ")))]
      (->> (partition 3 board)
           (map (fn [band] (str/join "\n" (map fmt-row band))))
           (str/join "\n------+-------+------\n")))))

;; ---------------------------------------------------------------------------
;; Sample instances & REPL walkthrough
;; ---------------------------------------------------------------------------

(def sample-puzzle
  '[[- - -   - - -   - - -]
    [- - -   - - 3   - 8 5]
    [- - 1   - 2 -   - - -]

    [- - -   5 - 7   - - -]
    [- - 4   - - -   1 - -]
    [- 9 -   - - -   - - -]

    [5 - -   - - -   - 7 3]
    [- - 2   - 1 -   - - -]
    [- - -   - 4 -   - - 9]])

;; Mitchell Lee's famous 2-clue Miracle Sudoku (uniquely solvable!)
(def sample-miracle-puzzle
  '[[- - -   - - -   - - -]
    [- - -   - - -   - - -]
    [- - -   - - -   - - -]

    [- - -   - - -   - - -]
    [- - 1   - - -   - - -]
    [- - -   - - -   2 - -]

    [- - -   - - -   - - -]
    [- - -   - - -   - - -]
    [- - -   - - -   - - -]])

(comment
  (println (format-solution (solve sample-puzzle)))
  (count (solutions sample-puzzle))         ; => 1 (unique)

  (println (format-solution (solve-miracle sample-miracle-puzzle)))
  (count (solutions-miracle sample-miracle-puzzle)) ; => 1 (unique!)
  )
