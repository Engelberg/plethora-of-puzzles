(ns plethora-of-puzzles.benchmarks.golomb-ruler
  "Optimal Golomb Ruler (CSPLib #6) modeled with `fd/increasing-strict`, `fd/all-different`,
  mirror symmetry breaking, and `:minimize`.

  Definition:
  - Place `n` integer marks `0 = m_0 < m_1 < ... < m_{n-1}` so that all `n*(n-1)/2`
    pairwise distances `m_j - m_i` (`i < j`) are **strictly distinct**.
  - Goal: minimize the ruler length `m_{n-1}`.

  Known optimal lengths:
    n=4 -> 6  ([0 1 4 6])
    n=5 -> 11 ([0 1 4 9 11] or [0 2 7 8 11])
    n=6 -> 17 ([0 1 4 10 12 17])
    n=7 -> 25 ([0 1 4 10 18 23 25])
    n=8 -> 34 ([0 1 4 9 15 22 32 34])

  Modeling highlights:
  - `fd/increasing-strict` enforces strict mark ordering.
  - Explicit difference variables `[:d i j] = m_j - m_i` with `fd/all-different`.
  - Classic **mirror symmetry breaking**: `(fd/< [:d 0 1] [:d (- n 2) (- n 1)])` eliminates
    the reversed ruler `L - m_{n-1}, ..., L - m_0`.
  - Tighter implied lower bounds on every difference `[:d i j] >= T(j - i)` (triangular
    sum `1 + 2 + ... + (j - i)`) prune invalid partial rulers immediately."
  (:require [rolling-stones.fd :as fd]))

;; Known upper bounds for small n (for tight default domains when caller omits :max-length)
(def ^:private known-upper-bounds
  {2 1, 3 3, 4 6, 5 11, 6 17, 7 25, 8 34, 9 44, 10 55})

(defn- triangular [k]
  (quot (* k (inc k)) 2))

(defn puzzle->model
  "Build the declarative rolling-stones Golomb Ruler model for `n` marks.
   Options:
   - `:max-length`      — upper bound on `m_{n-1}` (default: loose `n*(n-1)` or known bound + slack)
   - `:break-symmetry?` — break mirror reversal symmetry (default true)
   - `:redundant?`      — add triangular-number lower bounds on differences (default true)"
  [n & [{:keys [max-length break-symmetry? redundant?]
         :or   {break-symmetry? true redundant? true}}]]
  (let [ub    (or max-length
                  (if-let [k (known-upper-bounds n)]
                    (+ k 4)
                    (* n (dec n))))
        marks (mapv (fn [i] [:m i]) (range n))
        diffs (vec (for [i (range n) j (range (inc i) n)] [:d i j]))]
    (concat
      ;; Pin m_0 = 0 and declare mark domains
      [(fd/in [:m 0] 0 0)]
      (for [i (range 1 n)]
        (fd/in [:m i]
               (if redundant? (triangular i) i)
               (- ub (if redundant? (triangular (- (dec n) i)) (- (dec n) i)))))
      [(fd/increasing-strict marks)]
      ;; Pairwise difference variables [:d i j] = [:m j] - [:m i]
      (for [i (range n) j (range (inc i) n)
            :let [span (- j i)
                  lo   (if redundant? (triangular span) span)
                  hi   (- ub (if redundant? (+ (triangular i) (triangular (- (dec n) j))) 0))]]
        (fd/in [:d i j] lo hi))
      (for [i (range n) j (range (inc i) n)]
        (fd/= [:d i j] (fd/- [:m j] [:m i])))
      ;; All pairwise distances are distinct!
      [(fd/all-different diffs)]
      ;; Mirror symmetry breaking: first gap < last gap
      (when (and break-symmetry? (>= n 3))
        [(fd/< [:d 0 1] [:d (- n 2) (dec n)])]))))

(defn solution->marks
  "Decode a rolling-stones Golomb Ruler solution into the vector of marks `[0 m1 ...]`."
  [n sol]
  (when sol
    (with-meta
      (mapv (fn [i] (sol [:m i])) (range n))
      (meta sol))))

(defn solve
  "Find a provably optimal Golomb Ruler of `n` marks, returning `[0 m1 ... m_{n-1}]`."
  [n & [opts]]
  (let [solver-opts (assoc (dissoc opts :max-length :break-symmetry? :redundant?)
                           :minimize [:m (dec n)])]
    (solution->marks n (fd/solve (puzzle->model n opts) solver-opts))))

(comment
  (doseq [n [4 5 6 7]]
    (let [t0  (System/nanoTime)
          sol (solve n {:stats true})
          ms  (/ (- (System/nanoTime) t0) 1e6)]
      (printf "G(%d) = %2d  marks=%s  (%.1f ms, conflicts=%s)\n"
              n (peek sol) (pr-str sol) ms (:conflicts (meta sol)))))
  )
