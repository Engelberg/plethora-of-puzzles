(ns plethora-of-puzzles.puzzles.kenken
  "KenKen (Keen / CalcuDoku) modeled with `rolling-stones.fd` and `rolling-stones.core`.

  Rules:
  - Fill an N x N grid with integers 1..N so each row and column forms a Latin square
    (every digit 1..N appears exactly once per row and column).
  - The grid is partitioned into cages, each with an arithmetic operation (`:+`, `:-`,
    `:*`, `:/`, or `:=` for a single-cell freebie) and a target integer:
      - `:=` : single cell equals target
      - `:+` : sum of cells in cage equals target
      - `:*` : product of cells in cage equals target
      - `:-` : (2-cell cage) difference of the two cells in either order equals target
      - `:/` : (2-cell cage) quotient of the larger cell by the smaller equals target
    (Note: digits MAY repeat inside a cage as long as they don't repeat in the same row/col.)

  Input representation (map):
    {:size  N
     :cages [{:op :+ :target 11 :cells [[0 0] [1 0]]}
             {:op :/ :target 2  :cells [[0 1] [0 2]]}
             ...]}

  Decoded output (`solution->board` / `solve`):
    An N x N 2D vector of integers 1..N.

  Example (4x4):
    Input:
      {:size 4
       :cages [{:op :+ :target 8  :cells [[0 0] [1 0] [0 1]]}
               {:op := :target 3  :cells [[0 2]]}
               {:op :* :target 4  :cells [[1 3] [0 3]]}
               {:op :* :target 12 :cells [[1 1] [2 1] [1 2]]}
               {:op := :target 2  :cells [[2 2]]}
               {:op := :target 3  :cells [[2 3]]}
               {:op :* :target 3  :cells [[3 0] [3 1] [2 0]]}
               {:op :+ :target 6  :cells [[3 3] [3 2]]}]}

    Solved output:
      [[4 2 3 1]
       [2 3 1 4]
       [1 4 2 3]
       [3 1 4 2]]

  Modeling highlights:
  - Separates universal Latin-square `base-model` from instance `cage-constraints`.
  - Demonstrates reified `OR` over FD equalities for order-independent subtraction
    and exact integer division (`a = t*b OR b = t*a`), plus nonlinear `fd/*`."
  (:require [clojure.string :as str]
            [rolling-stones.core :refer [OR]]
            [rolling-stones.fd :as fd]))

;; ---------------------------------------------------------------------------
;; Model construction: Latin-square base rules vs. arithmetic cages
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

(defn cage-constraint
  "Compile a single KenKen cage `{:op ... :target ... :cells [...]}` into a
   rolling-stones constraint."
  [{:keys [op target cells]}]
  (let [vars (mapv (fn [[r c]] [:cell r c]) cells)]
    (case op
      := (fd/= (first vars) target)
      :+ (fd/= (fd/sum vars) target)
      :* (fd/= (apply fd/* vars) target)
      :- (let [[a b] vars]
           (OR (fd/= (fd/- a b) target)
               (fd/= (fd/- b a) target)))
      :/ (let [[a b] vars]
           (OR (fd/= a (fd/* target b))
               (fd/= b (fd/* target a))))
      (throw (ex-info (str "Unsupported KenKen cage op: " op) {:op op :cells cells})))))

(defn cage-constraints
  "Instance-specific arithmetic cage constraints."
  [cages]
  (map cage-constraint cages))

(defn puzzle->model
  "Build the full declarative rolling-stones model for a KenKen puzzle `{:size N :cages [...]}`."
  [{:keys [size cages]}]
  (concat (base-model size)
          (cage-constraints cages)))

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
  "Solve a KenKen puzzle, returning an N x N 2D vector of digits or nil."
  [puzzle & [opts]]
  (solution->board (:size puzzle) (fd/solve (puzzle->model puzzle) opts)))

(defn solutions
  "Return a lazy sequence of all valid KenKen solutions."
  [puzzle & [opts]]
  (let [n (:size puzzle)]
    (map #(solution->board n %) (fd/solutions (puzzle->model puzzle) opts))))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a decoded KenKen grid as ASCII text."
  [solved-board]
  (when solved-board
    (str/join "\n"
              (for [row solved-board]
                (str/join " " (map str row))))))

;; ---------------------------------------------------------------------------
;; Sample instance & REPL walkthrough
;; ---------------------------------------------------------------------------

(def sample-puzzle
  {:size 4
   :cages [{:op :+ :target 8  :cells [[0 0] [1 0] [0 1]]}
           {:op := :target 3  :cells [[0 2]]}
           {:op :* :target 4  :cells [[1 3] [0 3]]}
           {:op :* :target 12 :cells [[1 1] [2 1] [1 2]]}
           {:op := :target 2  :cells [[2 2]]}
           {:op := :target 3  :cells [[2 3]]}
           {:op :* :target 3  :cells [[3 0] [3 1] [2 0]]}
           {:op :+ :target 6  :cells [[3 3] [3 2]]}]})

(comment
  (solve sample-puzzle)
  ;; => [[4 2 3 1]
  ;;     [2 3 1 4]
  ;;     [1 4 2 3]
  ;;     [3 1 4 2]]

  (println (format-solution (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1 (unique)
  )
