(ns plethora-of-puzzles.puzzles.futoshiki
  "Futoshiki (Unequal) modeled with `rolling-stones.fd`.

  Rules:
  - Fill an N x N grid with integers 1..N so each row and column forms a Latin square
    (each digit 1..N appears once per row and once per column).
  - Satisfy all given cell digits and all strict inequality clues (`a < b`) placed
    between adjacent cells.

  Input representation (map):
    {:grid  ...  ; N x N quoted 2D vector with digits 1..N or `-` for blank
     :less  ...} ; sequence of `[[r1 c1] [r2 c2]]` pairs asserting cell(r1,c1) < cell(r2,c2)
    (For convenience, `:greater` pairs `[[r1 c1] [r2 c2]]` asserting cell(r1,c1) > cell(r2,c2)
     are also accepted if preferred.)

  Decoded output (`solution->board` / `solve`):
    An N x N 2D vector of integers 1..N.

  Example (5x5):
    Input:                                   Solved output:
      {:grid '[[5 - - - 2]                     [[5 1 4 3 2]
               [- - - - -]                      [4 3 2 1 5]
               [- - - - -]                      [3 2 5 4 1]
               [- - - - -]                      [2 4 1 5 3]
               [- - - - 4]]                     [1 5 3 2 4]]
       :less [[[4 3] [4 4]] [[1 3] [0 3]]
              [[4 0] [4 1]] [[1 3] [1 2]]
              [[0 3] [0 2]] [[2 1] [2 0]]
              [[2 4] [2 3]] [[0 4] [1 4]]
              [[2 3] [3 3]] [[2 3] [2 2]]]}

  Modeling highlights:
  - Clean separation between Latin-square `base-model` and `clue-constraints`.
  - Inequality chains (`fd/<`) naturally trigger `rolling-stones.fd`'s automatic
    `:order` encoding alongside `:direct` encoding for `fd/all-different`, giving
    strong bounds propagation."
  (:require [clojure.string :as str]
            [rolling-stones.fd :as fd]))

;; ---------------------------------------------------------------------------
;; Model construction: Latin-square base rules vs. givens and inequalities
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal N x N Latin-square constraints: digits 1..N, distinct in every row and column."
  [n]
  (concat
    [(fd/in-all (for [r (range n) c (range n)] [:cell r c]) 1 n)]
    (for [r (range n)]
      (fd/all-different (for [c (range n)] [:cell r c])))
    (for [c (range n)]
      (fd/all-different (for [r (range n)] [:cell r c])))))

(defn clue-constraints
  "Instance-specific constraints: pinned cell digits plus `<` / `>` inequality pairs."
  [{:keys [grid less greater]}]
  (let [n (count grid)]
    (concat
      ;; Given digits
      (for [r (range n)
            c (range n)
            :let [v (get-in grid [r c])]
            :when (integer? v)]
        (fd/= [:cell r c] v))
      ;; Strict `<` clues: cell(p1) < cell(p2)
      (for [[[r1 c1] [r2 c2]] less]
        (fd/< [:cell r1 c1] [:cell r2 c2]))
      ;; Optional strict `>` clues: cell(p1) > cell(p2)
      (for [[[r1 c1] [r2 c2]] greater]
        (fd/> [:cell r1 c1] [:cell r2 c2])))))

(defn puzzle->model
  "Build the full declarative rolling-stones model for a Futoshiki puzzle map."
  [puzzle]
  (concat (base-model (count (:grid puzzle)))
          (clue-constraints puzzle)))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->board
  "Decode a rolling-stones FD solution map into an N x N 2D vector of integers."
  [n sol]
  (when sol
    (with-meta
      (mapv (fn [r]
              (mapv (fn [c] (sol [:cell r c]))
                    (range n)))
            (range n))
      (meta sol))))

(defn solve
  "Solve a Futoshiki puzzle, returning an N x N 2D vector of integers or nil."
  [puzzle & [opts]]
  (solution->board (count (:grid puzzle)) (fd/solve (puzzle->model puzzle) opts)))

(defn solutions
  "Return a lazy sequence of all valid Futoshiki solutions."
  [puzzle & [opts]]
  (let [n (count (:grid puzzle))]
    (map #(solution->board n %) (fd/solutions (puzzle->model puzzle) opts))))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a Futoshiki solution with `<`, `>`, `^`, `v` inequality markers between cells."
  [{:keys [less greater]} solved-board]
  (when solved-board
    (let [n (count solved-board)
          lt-pairs (into (set less) (map (fn [[a b]] [b a]) greater))
          h-sym (fn [r c]
                  (cond
                    (contains? lt-pairs [[r c] [r (inc c)]]) "<"
                    (contains? lt-pairs [[r (inc c)] [r c]]) ">"
                    :else " "))
          v-sym (fn [r c]
                  (cond
                    (contains? lt-pairs [[r c] [(inc r) c]]) "^"
                    (contains? lt-pairs [[(inc r) c] [r c]]) "v"
                    :else " "))
          row-lines (for [r (range n)]
                      (apply str
                             (for [c (range n)]
                               (str (get-in solved-board [r c])
                                    (when (< c (dec n)) (str " " (h-sym r c) " "))))))
          sep-lines (for [r (range (dec n))]
                      (apply str
                             (for [c (range n)]
                               (str (v-sym r c)
                                    (when (< c (dec n)) "   ")))))]
      (str/join "\n" (concat (interleave row-lines sep-lines)
                             [(last row-lines)])))))

;; ---------------------------------------------------------------------------
;; Sample instance & REPL walkthrough
;; ---------------------------------------------------------------------------

(def sample-puzzle
  {:grid '[[5 - - - 2]
           [- - - - -]
           [- - - - -]
           [- - - - -]
           [- - - - 4]]
   :less [[[4 3] [4 4]]
          [[1 3] [0 3]]
          [[4 0] [4 1]]
          [[1 3] [1 2]]
          [[0 3] [0 2]]
          [[2 1] [2 0]]
          [[2 4] [2 3]]
          [[0 4] [1 4]]
          [[2 3] [3 3]]
          [[2 3] [2 2]]]})

(comment
  (solve sample-puzzle)
  ;; => [[5 1 4 3 2]
  ;;     [4 3 2 1 5]
  ;;     [3 2 5 4 1]
  ;;     [2 4 1 5 3]
  ;;     [1 5 3 2 4]]

  (println (format-solution sample-puzzle (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1 (unique)
  )
