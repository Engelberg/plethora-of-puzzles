(ns plethora-of-puzzles.benchmarks.bibd
  "Balanced Incomplete Block Design — BIBD(v, b, r, k, lambda) (CSPLib #28) showcasing
  2D matrix symmetry breaking with `fd/lex<=`.

  Definition:
  - Find a `v x b` binary (`0`/`1`) incidence matrix `M` such that:
    1. Every row sums to `r` (each of the `v` objects appears in `r` blocks).
    2. Every column sums to `k` (each of the `b` blocks contains `k` objects).
    3. Every pair of distinct rows `i < j` has inner product `lambda` (every pair of
       objects appears together in exactly `lambda` blocks).

  Input representation (`params`):
    `{:v v, :b b, :r r, :k k, :lambda l}` (e.g. `{:v 7 :b 7 :r 3 :k 3 :lambda 1}` for
    the Fano plane!).

  Decoded output (`solve`):
    A `v x b` 2D vector of `0` and `1` (plus `matrix->blocks` returning the `b` blocks
    as sorted sets of object indices).

  Modeling highlights:
  - Any permutation of the `v` rows AND any permutation of the `b` columns maps a valid
    BIBD to another valid BIBD (`v! * b!` symmetries!).
  - Flagship showcase for **`fd/lex<=`**: constraining consecutive rows and consecutive
    columns to be lexicographically ordered collapses the symmetric search space
    dramatically (compare `{:break-symmetry? true}` vs. `{:break-symmetry? false}`!)."
  (:require [clojure.string :as str]
            [rolling-stones.core :refer [AND IFF exactly]]
            [rolling-stones.fd :as fd]))

;; ---------------------------------------------------------------------------
;; Model construction: incidence rules + optional 2D `fd/lex<=` symmetry breaking
;; ---------------------------------------------------------------------------

(defn base-model
  "BIBD(v, b, r, k, lambda) incidence constraints (pure matrix rules without symmetry breaking)."
  [{:keys [v b r k lambda]}]
  (concat
    ;; Binary 0/1 FD matrix entries (so rows/columns plug directly into `fd/lex<=`)
    [(fd/in-all (for [i (range v) j (range b)] [:m i j]) 0 1)]
    ;; Row sums = r
    (for [i (range v)]
      (exactly r (for [j (range b)] (fd/= [:m i j] 1))))
    ;; Column sums = k
    (for [j (range b)]
      (exactly k (for [i (range v)] (fd/= [:m i j] 1))))
    ;; Pairwise row inner product = lambda (via auxiliary conjunction Booleans [:p i1 i2 j])
    (for [i1 (range v)
          i2 (range (inc i1) v)
          :let [prod-vars (for [j (range b)] [:p i1 i2 j])]]
      (concat
        (for [j (range b)]
          (IFF [:p i1 i2 j]
               (AND (fd/= [:m i1 j] 1)
                    (fd/= [:m i2 j] 1))))
        [(exactly lambda prod-vars)]))))

(defn symmetry-breaking-constraints
  "Double-lex symmetry breaking: order consecutive rows and consecutive columns via `fd/lex<=`."
  [{:keys [v b]}]
  (concat
    (for [i (range (dec v))]
      (fd/lex<= (mapv (fn [j] [:m i j]) (range b))
                (mapv (fn [j] [:m (inc i) j]) (range b))))
    (for [j (range (dec b))]
      (fd/lex<= (mapv (fn [i] [:m i j]) (range v))
                (mapv (fn [i] [:m i (inc j)]) (range v))))))

(defn- flatten-constraints [xs]
  (mapcat (fn [x] (if (sequential? x) (flatten-constraints x) [x])) xs))

(defn puzzle->model
  "Build the declarative rolling-stones BIBD model.
   Options:
   - `:break-symmetry?` (default true) — adds row & column `fd/lex<=` symmetry breaking."
  [params & [{:keys [break-symmetry?] :or {break-symmetry? true}}]]
  (concat (flatten-constraints (base-model params))
          (when break-symmetry?
            (symmetry-breaking-constraints params))))

;; ---------------------------------------------------------------------------
;; Solving, decoding & formatting
;; ---------------------------------------------------------------------------

(defn solution->matrix
  "Decode a rolling-stones BIBD solution into a `v x b` vector of `0`/`1`."
  [{:keys [v b]} sol]
  (when sol
    (with-meta
      (mapv (fn [i] (mapv (fn [j] (sol [:m i j])) (range b))) (range v))
      (meta sol))))

(defn matrix->blocks
  "Convert a `v x b` BIBD incidence matrix into the vector of `b` blocks (each a sorted set of objects)."
  [mat]
  (let [v (count mat)
        b (count (first mat))]
    (mapv (fn [j]
            (into (sorted-set) (for [i (range v) :when (= 1 (get-in mat [i j]))] i)))
          (range b))))

(defn solve
  "Find a valid BIBD incidence matrix or nil."
  [params & [opts]]
  (let [solver-opts (dissoc opts :break-symmetry?)]
    (solution->matrix params (fd/solve (puzzle->model params opts) solver-opts))))

(defn format-solution
  "Render a BIBD incidence matrix as ASCII rows."
  [mat]
  (when mat
    (str/join "\n" (map #(str/join " " %) mat))))

;; Classic CSPLib #28 instances
(def fano-plane   {:v 7 :b 7  :r 3 :k 3 :lambda 1}) ; Fano plane PG(2,2)
(def bibd-6-10    {:v 6 :b 10 :r 5 :k 3 :lambda 2})
(def bibd-7-14    {:v 7 :b 14 :r 6 :k 3 :lambda 2})
(def affine-9-12  {:v 9 :b 12 :r 4 :k 3 :lambda 1}) ; Affine plane AG(2,3)

(comment
  (let [m (solve fano-plane {:stats true})]
    (println (format-solution m))
    (println "Blocks:" (matrix->blocks m))
    (println "stats:" (meta m)))

  ;; Compare with vs. without double-lex symmetry breaking on AG(2,3):
  (meta (solve affine-9-12 {:break-symmetry? true  :stats true}))
  (meta (solve affine-9-12 {:break-symmetry? false :stats true}))
  )
