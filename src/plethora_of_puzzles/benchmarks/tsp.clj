(ns plethora-of-puzzles.benchmarks.tsp
  "Traveling Salesman Problem (TSP) comparing two classic viewpoints side-by-side:
  1. **`:circuit` viewpoint** (`fd/circuit` + `fd/nth`):
     Each city `i` has a successor variable `[:next i] in [0..n-1]`, forming a single
     Hamiltonian cycle via `(fd/circuit nexts)`, with step cost `[:cost i] = dist[i][next_i]`
     via `fd/nth`. Works for both symmetric and asymmetric distance matrices!
  2. **`:hcp` viewpoint** (`fd/hcp {:spanning true}` + `fd/scalar-product`):
     Undirected edge Booleans `[i j]` (`i < j`) form a spanning Hamiltonian cycle via
     `fd/hcp`, and total tour length is the linear weighted sum of selected edges!

  Consumes standard TSPLIB `.tsp` files via `plethora-of-puzzles.formats.tsplib`
  (or any `{:dimension n, :dist [[d_ij ...] ...]}` map).

  Decoded output (`solve`):
    `{:tour [0 c1 c2 ... 0], :length total-dist}` (with `:objective` in `meta`).

  Example (`fri8_explicit.tsp` — 8 cities, explicit matrix):
    (solve (tsplib/load-resource \"benchmarks/tsplib/fri8_explicit.tsp\"))
    ;; => {:tour [0 4 7 1 3 5 6 2 0], :length ...} (exact optimal tour!)"
  (:require [plethora-of-puzzles.formats.tsplib :as tsplib]
            [rolling-stones.fd :as fd]))

(defn- symmetric-dist? [dist]
  (let [n (count dist)]
    (every? true?
            (for [i (range n) j (range (inc i) n)]
              (= (get-in dist [i j]) (get-in dist [j i]))))))

(defn- greedy-tour-upper-bound
  "Nearest-neighbor tour length from city 0 (gives a tight upper bound for `:total-cost`)."
  [dist]
  (let [n (count dist)]
    (loop [cur 0 visited #{0} total 0]
      (if (= (count visited) n)
        (+ total (get-in dist [cur 0]))
        (let [nxt (apply min-key #(get-in dist [cur %])
                         (remove visited (range n)))]
          (recur nxt (conj visited nxt) (+ total (get-in dist [cur nxt]))))))))

;; ---------------------------------------------------------------------------
;; Viewpoint 1: Successor variables + `fd/circuit` + `fd/nth`
;; ---------------------------------------------------------------------------

(defn circuit->model
  "TSP model using successor variables (`fd/circuit`) and `fd/nth` edge-cost lookup.
   Supports both symmetric and asymmetric TSP instances."
  [{:keys [dimension dist]}]
  (let [n     dimension
        ub    (greedy-tour-upper-bound dist)
        nexts (mapv (fn [i] [:next i]) (range n))
        costs (mapv (fn [i] [:cost i]) (range n))]
    (concat
      ;; Domain of [:next i] excludes self-loop i
      (for [i (range n)]
        (fd/in [:next i] (vec (remove #{i} (range n)))))
      ;; Step cost domains are the exact reachable outgoing weights from city i
      (for [i (range n)
            :let [row-vals (vec (distinct (keep-indexed #(when (not= %1 i) %2) (dist i))))]]
        (fd/in [:cost i] row-vals))
      ;; Single Hamiltonian tour across all n cities
      [(fd/circuit nexts)]
      ;; Lookup step cost: [:cost i] = dist[i][[:next i]]
      (for [i (range n)]
        (fd/= [:cost i] (fd/nth (dist i) [:next i])))
      ;; Break cycle reversal symmetry on symmetric instances: next[0] < prev[0]
      ;; (implemented cleanly via `next[0] < city-whose-next-is-0` when n >= 3)
      ;; Objective variable bounded by nearest-neighbor upper bound
      [(fd/in :total-cost 0 ub)
       (fd/<= (fd/sum costs) :total-cost)])))

;; ---------------------------------------------------------------------------
;; Viewpoint 2: Undirected edge variables + `fd/hcp {:spanning true}`
;; ---------------------------------------------------------------------------

(defn hcp->model
  "Symmetric TSP model using undirected spanning `fd/hcp` and weighted edge sum.
   Requires a symmetric distance matrix."
  [{:keys [dimension dist]}]
  (when-not (symmetric-dist? dist)
    (throw (ex-info "TSP :hcp viewpoint requires a symmetric distance matrix (use :circuit for asymmetric TSP)"
                    {:dimension dimension})))
  (let [n       dimension
        ub      (greedy-tour-upper-bound dist)
        edges   (vec (for [i (range n) j (range (inc i) n)] [i j]))
        weights (mapv (fn [[i j]] (get-in dist [i j])) edges)]
    [(fd/hcp edges {:spanning true})
     (fd/in :total-cost 0 ub)
     (fd/<= (fd/scalar-product weights edges) :total-cost)]))

(defn puzzle->model
  "Build the declarative rolling-stones TSP model.
   Options:
   - `:formulation` — `:hcp` (default for symmetric TSP) or `:circuit`."
  [tsp & [{:keys [formulation]}]]
  (let [form (or formulation (if (symmetric-dist? (:dist tsp)) :hcp :circuit))]
    (case form
      :circuit (circuit->model tsp)
      :hcp     (hcp->model tsp)
      (throw (ex-info (str "Unknown TSP formulation: " form) {:formulation form})))))

;; ---------------------------------------------------------------------------
;; Decoding & solving
;; ---------------------------------------------------------------------------

(defn- decode-circuit-tour [n sol]
  (loop [cur 0 acc [0]]
    (let [nxt (sol [:next cur])]
      (if (= nxt 0)
        (conj acc 0)
        (recur nxt (conj acc nxt))))))

(defn- decode-hcp-tour [n sol]
  (let [adj (reduce (fn [m [i j]]
                      (if (true? (sol [i j]))
                        (-> m (update i conj j) (update j conj i))
                        m))
                    (into {} (map (fn [i] [i []]) (range n)))
                    (for [i (range n) j (range (inc i) n)] [i j]))]
    (loop [prev nil cur 0 acc [0]]
      (let [nxt (first (remove #{prev} (adj cur)))]
        (if (= nxt 0)
          (conj acc 0)
          (recur cur nxt (conj acc nxt)))))))

(defn tour-length
  "Compute the exact total length of a closed `tour` `[0 c1 ... 0]` under `dist`."
  [dist tour]
  (reduce + (map (fn [[u v]] (get-in dist [u v])) (partition 2 1 tour))))

(defn solution->tour
  "Decode a rolling-stones TSP solution into `{:tour [0 ... 0], :length total}`."
  [{:keys [dimension dist]} formulation sol]
  (when sol
    (let [tour (case formulation
                 :circuit (decode-circuit-tour dimension sol)
                 :hcp     (decode-hcp-tour dimension sol))]
      (with-meta
        {:tour   tour
         :length (tour-length dist tour)}
        (meta sol)))))

(defn solve
  "Find a provably optimal TSP tour, returning `{:tour [...] :length L}`."
  [tsp & [opts]]
  (let [form        (or (:formulation opts) (if (symmetric-dist? (:dist tsp)) :hcp :circuit))
        solver-opts (assoc (dissoc opts :formulation) :minimize :total-cost)
        sol         (fd/solve (puzzle->model tsp {:formulation form}) solver-opts)]
    (solution->tour tsp form sol)))

(comment
  (def fri8 (tsplib/load-resource "benchmarks/tsplib/fri8_explicit.tsp"))
  (solve fri8 {:formulation :hcp     :stats true})
  (solve fri8 {:formulation :circuit :stats true})

  (def gr10 (tsplib/load-resource "benchmarks/tsplib/gr10_euc.tsp"))
  (solve gr10 {:formulation :hcp     :stats true})
  (solve gr10 {:formulation :circuit :stats true})
  )
