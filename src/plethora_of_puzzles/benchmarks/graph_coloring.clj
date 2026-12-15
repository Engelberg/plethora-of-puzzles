(ns plethora-of-puzzles.benchmarks.graph-coloring
  "DIMACS Graph Coloring (Chromatic Number Optimization) using `fd/!=`, `fd/nvalue`,
  `fd/value-precede-chain`, and `:minimize`.

  Consumes standard DIMACS `.col` graphs parsed via `plethora-of-puzzles.formats.dimacs`
  (or any `{:nodes [...] :edges [[u v] ...]}` map).

  Input representation (`graph`):
    `{:nodes [1 2 ... n], :edges [[u v] ...]}` (e.g. from `dimacs/load-resource`).

  Decoded output (`minimize-colors` / `solve`):
    A map `{vertex color-int}` with `:objective` (= chromatic number) in metadata.

  Example (`myciel3.col` — 11 vertices, 20 edges, triangle-free):
    (let [g   (dimacs/load-resource \"benchmarks/dimacs/myciel3.col\")
          sol (minimize-colors g)]
      (:objective (meta sol))) ; => 4 (proven optimal!)

  Modeling highlights:
  - Uses a fast greedy coloring upper bound to tighten the color domain `1..ub`
    before handing off to `fd/solve`.
  - Breaks all `k!` color-permutation symmetries via `fd/value-precede-chain` (and
    optionally pins a greedy clique `c_1 = 1, c_2 = 2, ...` for even stronger pruning
    on dense graphs like `queen5_5.col`).
  - Minimizes `:num-colors` linked via `fd/nvalue`."
  (:require [plethora-of-puzzles.formats.dimacs :as dimacs]
            [rolling-stones.fd :as fd]))

(defn- adjacency-map [{:keys [nodes edges]}]
  (reduce (fn [adj [u v]]
            (-> adj (update u conj v) (update v conj u)))
          (into {} (map (fn [n] [n #{}]) nodes))
          edges))

(defn greedy-upper-bound
  "Fast greedy largest-first coloring returning a valid upper bound on the chromatic number."
  [graph]
  (let [adj   (adjacency-map graph)
        order (sort-by #(- (count (adj %))) (:nodes graph))]
    (let [coloring
          (reduce (fn [cols u]
                    (let [used (into #{} (keep cols) (adj u))
                          c    (first (remove used (iterate inc 1)))]
                      (assoc cols u c)))
                  {}
                  order)]
      (apply max 1 (vals coloring)))))

(defn greedy-clique
  "Find a small greedy maximal clique starting from the highest-degree vertex.
   Pinning a clique of size `m` to colors `1..m` gives instant lower-bound & symmetry pruning."
  [graph]
  (let [adj   (adjacency-map graph)
        order (sort-by #(- (count (adj %))) (:nodes graph))]
    (reduce (fn [clique u]
              (if (every? #(contains? (adj u) %) clique)
                (conj clique u)
                clique))
            []
            order)))

;; ---------------------------------------------------------------------------
;; Model construction: base coloring rules + symmetry breaking + optimization
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal k-coloring rules for `graph` with colors `1..max-colors`.
   Options:
   - `:break-symmetry?` (default true): adds `fd/value-precede-chain` (ordering
     vertices with a greedy clique first and pinning that clique to `1..|clique|`)."
  [graph max-colors & [{:keys [break-symmetry?] :or {break-symmetry? true}}]]
  (let [nodes       (:nodes graph)
        edges       (:edges graph)
        clique      (when break-symmetry? (greedy-clique graph))
        clique-set  (set clique)
        ordered     (if break-symmetry?
                      (into (vec clique) (remove clique-set nodes))
                      nodes)
        color-vars  (mapv (fn [v] [:c v]) ordered)]
    (concat
      [(fd/in-all color-vars 1 max-colors)]
      (for [[u v] edges]
        (fd/!= [:c u] [:c v]))
      (when break-symmetry?
        (concat
          ;; Pin clique vertices to 1..|clique| (exact lower bound + symmetry break)
          (map-indexed (fn [i v] (fd/= [:c v] (inc i))) clique)
          (when (> max-colors 1)
            [(fd/value-precede-chain (vec (range 1 (inc max-colors))) color-vars)]))))))

(defn minimize-model
  "Build the chromatic-number minimization model using `fd/nvalue`."
  [graph & [{:keys [max-colors break-symmetry?] :or {break-symmetry? true} :as opts}]]
  (let [ub         (or max-colors (greedy-upper-bound graph))
        lb         (if break-symmetry? (max 1 (count (greedy-clique graph))) 1)
        color-vars (mapv (fn [v] [:c v]) (:nodes graph))]
    (concat
      (base-model graph ub opts)
      [(fd/in :num-colors lb ub)
       (fd/nvalue color-vars :num-colors)])))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->coloring
  "Decode a rolling-stones FD solution map into `{vertex color-int}`."
  [graph sol]
  (when sol
    (with-meta
      (into (sorted-map) (map (fn [v] [v (sol [:c v])]) (:nodes graph)))
      (meta sol))))

(defn solve-k
  "Test k-colorability of `graph`, returning `{vertex color}` or nil."
  [graph k & [opts]]
  (let [solver-opts (dissoc opts :break-symmetry?)]
    (solution->coloring graph
                        (fd/solve (base-model graph k opts) solver-opts))))

(defn minimize-colors
  "Find a provably minimum-color coloring of `graph`.
   Returns `{vertex color}` with `:objective` = chromatic number in `meta`."
  [graph & [opts]]
  (let [solver-opts (assoc (dissoc opts :max-colors :break-symmetry?) :minimize :num-colors)]
    (solution->coloring graph
                        (fd/solve (minimize-model graph opts) solver-opts))))

(comment
  (def m3 (dimacs/load-resource "benchmarks/dimacs/myciel3.col"))
  (let [sol (minimize-colors m3 {:stats true})]
    (println "myciel3 chromatic number:" (:objective (meta sol)) "stats:" (meta sol)))

  (def q5 (dimacs/load-resource "benchmarks/dimacs/queen5_5.col"))
  (let [sol (minimize-colors q5 {:stats true})]
    (println "queen5_5 chromatic number:" (:objective (meta sol)) "stats:" (meta sol)))
  )
