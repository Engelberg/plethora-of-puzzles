(ns plethora-of-puzzles.puzzles.map-coloring
  "Map / Graph Coloring modeled with `fd/nvalue`, `fd/value-precede-chain`, and `:minimize`.

  Rules:
  - Given a map of regions (either as a 2D region grid or an explicit `{:nodes :edges}`
    graph), assign each region an integer color `1..max-colors` such that no two
    adjacent regions share the same color.
  - Supports both k-coloring feasibility (`solve`) and **chromatic number minimization**
    (`minimize-colors`, using `fd/nvalue` + `:minimize`).

  Input representation:
    Either:
    1. A quoted 2D region grid (converted via `grid->graph`), e.g.:
         '[[a a b b]
           [a c b d]
           [c c d d]]
    2. An explicit graph map `{:nodes [:WA :NT ...] :edges [[:WA :NT] ...]}`
       (optional `:max-colors k`, defaults to `(count nodes)`).

  Decoded output (`solve` / `minimize-colors`):
    A map `{region-id color-int}` (with `:objective` = chromatic number in `meta`
    when minimizing), e.g. for Australia:
      {:WA 1, :NT 2, :SA 3, :Q 1, :NSW 2, :V 1, :T 2}

  Modeling highlights:
  - **`fd/value-precede-chain`**: breaks all `k!` color-relabeling symmetries by forcing
    color `1` to appear before `2`, `2` before `3`, etc. Compare `(count (solutions g))`
    with `{:break-symmetry? true}` vs. `{:break-symmetry? false}` to see symmetry
    reduction in action!
  - **`fd/nvalue` + `:minimize`**: cleanly minimizes the exact number of distinct colors used."
  (:require [clojure.string :as str]
            [rolling-stones.fd :as fd]))

(defn grid->graph
  "Extract `{:nodes [...] :edges [[u v] ...]}` from a 2D region grid (orthogonal adjacency)."
  [region-grid]
  (let [rows  (count region-grid)
        cols  (count (first region-grid))
        nodes (vec (distinct (apply concat region-grid)))
        edges (vec
                (distinct
                  (for [r (range rows)
                        c (range cols)
                        [dr dc] [[0 1] [1 0]]
                        :let [nr (+ r dr) nc (+ c dc)]
                        :when (and (< nr rows) (< nc cols))
                        :let [u (get-in region-grid [r c])
                              v (get-in region-grid [nr nc])]
                        :when (not= u v)]
                    (if (neg? (compare u v)) [u v] [v u]))))]
    {:nodes nodes :edges edges}))

(defn- normalize-input [graph-or-grid]
  (if (map? graph-or-grid)
    graph-or-grid
    (grid->graph graph-or-grid)))

;; ---------------------------------------------------------------------------
;; Model construction: coloring rules + optional value-precede symmetry breaking
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal graph-coloring constraints for `nodes` and `edges` with up to `max-colors`
   colors (1..max-colors).
   When `:break-symmetry? true` (default), adds `fd/value-precede-chain` to eliminate
   all `k!` color-relabeling permutations."
  [nodes edges max-colors & [{:keys [break-symmetry?] :or {break-symmetry? true}}]]
  (let [color-vars (mapv (fn [n] [:color n]) nodes)]
    (concat
      [(fd/in-all color-vars 1 max-colors)]
      (for [[u v] edges]
        (fd/!= [:color u] [:color v]))
      (when (and break-symmetry? (> max-colors 1))
        [(fd/value-precede-chain (vec (range 1 (inc max-colors))) color-vars)]))))

(defn puzzle->model
  "Build the declarative rolling-stones model for k-coloring a map/graph."
  [graph-or-grid & [{:keys [max-colors break-symmetry?] :or {break-symmetry? true}}]]
  (let [{:keys [nodes edges] :as g} (normalize-input graph-or-grid)
        k (or max-colors (:max-colors g) (count nodes))]
    (base-model nodes edges k {:break-symmetry? break-symmetry?})))

(defn minimize-model
  "Build the chromatic-number minimization model using `fd/nvalue`."
  [graph-or-grid & [{:keys [max-colors break-symmetry?] :or {break-symmetry? true}}]]
  (let [{:keys [nodes edges] :as g} (normalize-input graph-or-grid)
        k (or max-colors (:max-colors g) (count nodes))
        color-vars (mapv (fn [n] [:color n]) nodes)]
    (concat
      (base-model nodes edges k {:break-symmetry? break-symmetry?})
      [(fd/in :num-colors 1 k)
       (fd/nvalue color-vars :num-colors)])))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->coloring
  "Decode a rolling-stones FD solution map into `{region color-int}`."
  [graph-or-grid sol]
  (when sol
    (let [{:keys [nodes]} (normalize-input graph-or-grid)]
      (with-meta
        (into {} (map (fn [n] [n (sol [:color n])]) nodes))
        (meta sol)))))

(defn solve
  "Find a valid k-coloring of `graph-or-grid`, returning `{region color}` or nil."
  [graph-or-grid & [opts]]
  (let [solver-opts (dissoc opts :max-colors :break-symmetry?)]
    (solution->coloring graph-or-grid
                        (fd/solve (puzzle->model graph-or-grid opts) solver-opts))))

(defn solutions
  "Return a lazy sequence of valid k-colorings (canonical up to color relabeling
   when `:break-symmetry? true`, the default)."
  [graph-or-grid & [opts]]
  (let [solver-opts (dissoc opts :max-colors :break-symmetry?)]
    (map #(solution->coloring graph-or-grid %)
         (fd/solutions (puzzle->model graph-or-grid opts) solver-opts))))

(defn minimize-colors
  "Find a valid coloring using the minimum possible number of distinct colors
   (chromatic number). Returns `{region color}` with `:objective` = chromatic number in `meta`."
  [graph-or-grid & [opts]]
  (let [solver-opts (assoc (dissoc opts :max-colors :break-symmetry?) :minimize :num-colors)]
    (solution->coloring graph-or-grid
                        (fd/solve (minimize-model graph-or-grid opts) solver-opts))))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a coloring of a 2D region grid (showing color digits) or an adjacency graph."
  [graph-or-grid coloring]
  (when coloring
    (if (map? graph-or-grid)
      (str/join "\n"
                (for [[n c] (sort-by (comp str key) coloring)]
                  (format "%-6s -> color %d" (name n) c)))
      (str/join "\n"
                (for [row graph-or-grid]
                  (str/join " " (map #(str (coloring %)) row)))))))

;; ---------------------------------------------------------------------------
;; Classic Sample Instances
;; ---------------------------------------------------------------------------

(def australia
  "Classic 7-state Australia map (chromatic number = 3)."
  {:nodes [:WA :NT :SA :Q :NSW :V :T]
   :edges [[:WA :NT] [:WA :SA] [:NT :SA] [:NT :Q]
           [:SA :Q] [:SA :NSW] [:SA :V] [:Q :NSW] [:NSW :V]]})

;; Planar 4-chromatic map (contains a K4 clique among regions a, b, c, d!)
(def sample-planar-grid
  '[[a a a b b b]
    [a a d d b b]
    [a c d d b e]
    [c c c d b e]
    [c c c b b e]
    [f f c e e e]])

(comment
  (minimize-colors australia)
  ;; => {:WA 1, :NT 2, :SA 3, :Q 1, :NSW 2, :V 1, :T 2}  (:objective 3)

  ;; Compare canonical solutions with vs. without symmetry breaking (3! = 6x reduction!):
  (count (solutions australia {:max-colors 3 :break-symmetry? true}))  ; => 3
  (count (solutions australia {:max-colors 3 :break-symmetry? false})) ; => 18

  (minimize-colors sample-planar-grid)
  ;; => {a 1, b 2, d 3, c 4, e 1, f 1}  (:objective 4)
  (println (format-solution sample-planar-grid (minimize-colors sample-planar-grid)))
  )
