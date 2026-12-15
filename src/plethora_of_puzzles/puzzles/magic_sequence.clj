(ns plethora-of-puzzles.puzzles.magic-sequence
  "Magic Sequence (CSPLib #19) — a classic self-referential puzzle modeled with `fd/count`.

  Rules:
  - Find a sequence `x = [x_0 x_1 ... x_{n-1}]` of `n` integers in `0..(n-1)` such that
    for every index `i`, `x_i` equals the number of times `i` occurs in `x`.

  Input representation:
    A positive integer `n` (sequence length).

  Decoded output (`solution->seq` / `solve`):
    A vector of `n` integers `[x_0 ... x_{n-1}]`.

  Examples:
    n = 4  =>  [1 2 1 0] or [2 0 2 0]   (2 solutions)
    n = 5  =>  [2 1 2 0 0]              (unique!)
    n = 7  =>  [3 2 1 1 0 0 0]          (unique!)
    n = 10 =>  [6 2 1 0 0 0 1 0 0 0]    (unique!)

  Modeling highlights:
  - Core `base-model` is literally 3 lines using `fd/count` (or `fd/cardinality`).
  - Also demonstrates **implied (redundant) constraints** (`redundant-constraints`):
    every magic sequence satisfies `sum(x_i) = n` and `sum(i * x_i) = n` (`fd/scalar-product`),
    which dramatically cuts conflicts and solve time for larger `n`."
  (:require [clojure.string :as str]
            [rolling-stones.fd :as fd]))

;; ---------------------------------------------------------------------------
;; Model construction: core self-referential rules + optional redundant invariants
;; ---------------------------------------------------------------------------

(defn base-model
  "Core Magic Sequence definition for length `n`:
   each `[:x i]` in `0..(n-1)` equals the count of `i` across all `[:x 0]..[:x (n-1)]`."
  [n]
  (let [xs (mapv (fn [i] [:x i]) (range n))]
    (concat
      [(fd/in-all xs 0 (dec n))]
      (for [i (range n)]
        (fd/count xs i [:x i])))))

(defn redundant-constraints
  "Mathematically implied invariants for any Magic Sequence of length `n`:
   1. `sum_i x_i = n`       (total count of all elements equals sequence length)
   2. `sum_i (i * x_i) = n` (sum of all element values also equals `n`)"
  [n]
  (let [xs (mapv (fn [i] [:x i]) (range n))]
    [(fd/= (fd/sum xs) n)
     (fd/= (fd/scalar-product (range n) xs) n)]))

(defn puzzle->model
  "Build the declarative rolling-stones model for a Magic Sequence of length `n`.
   Pass `{:redundant? false}` to benchmark without the implied sum invariants."
  [n & [{:keys [redundant?] :or {redundant? true}}]]
  (concat (base-model n)
          (when redundant?
            (redundant-constraints n))))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->seq
  "Decode a rolling-stones FD solution map into `[x_0 ... x_{n-1}]`."
  [n sol]
  (when sol
    (with-meta
      (mapv (fn [i] (sol [:x i])) (range n))
      (meta sol))))

(defn solve
  "Find a Magic Sequence of length `n`, returning a vector or nil if none exists
   (e.g., n = 1, 2, 3, 6 have no magic sequences)."
  [n & [opts]]
  (solution->seq n (fd/solve (puzzle->model n opts) (dissoc opts :redundant?))))

(defn solutions
  "Return a lazy sequence of all Magic Sequences of length `n`."
  [n & [opts]]
  (let [solver-opts (dissoc opts :redundant?)]
    (map #(solution->seq n %) (fd/solutions (puzzle->model n opts) solver-opts))))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a Magic Sequence as space-separated integers."
  [xs]
  (when xs
    (str/join " " (map str xs))))

;; ---------------------------------------------------------------------------
;; Sample usage & REPL walkthrough
;; ---------------------------------------------------------------------------

(comment
  (solutions 4) ; => ([1 2 1 0] [2 0 2 0])
  (solve 5)     ; => [2 1 2 0 0]
  (solve 6)     ; => nil (unsatisfiable)
  (solve 10)    ; => [6 2 1 0 0 0 1 0 0 0]
  )
