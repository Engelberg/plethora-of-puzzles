(ns plethora-of-puzzles.puzzles.flow-free
  "Flow Free / Numberlink modeled three ways in `rolling-stones.fd` for side-by-side comparison.

  Rules:
  - Given an R x C grid containing pairs of matching colored/labeled endpoints
    (e.g., two `R`s, two `B`s, two `G`s, ...), connect each matching pair with a
    simple orthogonal path so that no two paths cross or overlap.
  - In **Flow Free**, every cell on the grid must be covered by some path.
    (In general **Numberlink**, empty cells may remain unused.)

  Input representation (`board`):
    An R x C quoted 2D vector where `-` is an empty cell and any other symbol/integer
    (appearing exactly twice on the board) is a colored endpoint pair.

  Decoded output (`solution->board` / `solve`):
    An R x C 2D vector with every cell labeled by its path's color symbol (plus
    `:edges` in metadata when needed, or full `{:board ... :edges ...}` via `decode-solution`).

  Example (5x5 Flow Free):
    Input:                     Solved output:
      '[[R - - - G]              '[[R R R G G]
        [- B - - Y]                [B B R G Y]
        [- O R - -]                [B O R G Y]
        [- - - G -]                [B O O G Y]
        [- B O Y -]]               [B B O Y Y]]

  Modeling highlights — Three Comparable Formulations:
  1. **Directed flow + integer-level DAG (`flow-level->model`, default & fastest):**
     - `[:x p k]` assigns each cell `p` to `exactly 1` color `k`.
     - Directed flow edges `[:d p q]` enforce in-degree 0 at sources / 1 elsewhere,
       out-degree 0 at sinks / 1 elsewhere, color propagation along `[:d p q]`,
       and anti-parallel exclusion `(OR (! [:d p q]) (! [:d q p]))`.
     - Integer levels `[:lvl p]` strictly increase along every active flow edge
       `(IMP [:d p q] (fd/< [:lvl p] [:lvl q]))`, forbidding detached cycles!
     - Optional `:no-2x2? true` forbids monochrome 2x2 blocks (a property of standard
       Flow Free puzzles that heavily prunes search).
  2. **Directed flow + `fd/acyclic {:directed true}` (`flow-acyclic->model`):**
     - Same flow formulation, replacing manual `[:lvl p]` variables with `fd/acyclic`.
  3. **Multi-`fd/path` (`multi-path->model`):**
     - One `fd/path` per color using custom `:node-var-fn` / `:edge-var-fn`, plus
       `exactly 1` (Flow Free) or `at-most 1` (Numberlink) color per cell."
  (:require [clojure.string :as str]
            [rolling-stones.core :refer [! NOT OR IMP at-most exactly]]
            [rolling-stones.fd :as fd]))

(defn- dimensions [board]
  [(count board) (count (first board))])

(defn- parse-board
  "Extract grid cells, orthogonal neighbor fn, color list, endpoint map, and
   arbitrary canonical source/sink split per color pair."
  [board]
  (let [[rows cols] (dimensions board)
        cells (vec (for [r (range rows) c (range cols)] [r c]))
        nbrs  (fn [[r c]]
                (for [[dr dc] [[-1 0] [1 0] [0 -1] [0 1]]
                      :let [nr (+ r dr) nc (+ c dc)]
                      :when (and (<= 0 nr (dec rows))
                                 (<= 0 nc (dec cols)))]
                  [nr nc]))
        endpoints (reduce (fn [m p]
                            (let [v (get-in board p)]
                              (if (= v '-) m (update m v (fnil conj []) p))))
                          {}
                          cells)
        colors (vec (keys endpoints))
        src    (into #{} (map (comp first val)) endpoints)
        snk    (into #{} (map (comp second val)) endpoints)]
    {:rows rows :cols cols :cells cells :nbrs nbrs
     :colors colors :endpoints endpoints :src src :snk snk}))

;; ---------------------------------------------------------------------------
;; Shared base helpers
;; ---------------------------------------------------------------------------

(defn no-2x2-constraints
  "Optional Flow Free pruning rule: no 2x2 block of cells shares the same color."
  [rows cols colors]
  (for [r (range (dec rows))
        c (range (dec cols))
        k colors]
    (OR (! [:x [r c] k])
        (! [:x [r (inc c)] k])
        (! [:x [(inc r) c] k])
        (! [:x [(inc r) (inc c)] k]))))

(defn- directed-flow-core
  "Shared color-assignment, degree, color-propagation, and anti-parallel constraints
   for directed Flow Free models."
  [{:keys [rows cols cells nbrs colors endpoints src snk]} {:keys [no-2x2?]}]
  (concat
    ;; Every cell has exactly 1 color
    (for [p cells]
      (exactly 1 (map (fn [k] [:x p k]) colors)))
    ;; Pin endpoint colors
    (for [[k [p1 p2]] endpoints
          p [p1 p2]]
      [:x p k])
    ;; Active directed edge propagates color from p to q
    (for [p cells
          q (nbrs p)
          k colors]
      (OR (! [:d p q]) (! [:x p k]) [:x q k]))
    ;; In-degree (0 at sources, 1 elsewhere) and out-degree (0 at sinks, 1 elsewhere)
    (mapcat (fn [p]
              [(exactly (if (src p) 0 1) (map (fn [q] [:d q p]) (nbrs p)))
               (exactly (if (snk p) 0 1) (map (fn [q] [:d p q]) (nbrs p)))])
            cells)
    ;; Forbid 2-cycles (anti-parallel directed edges)
    (for [p cells
          q (nbrs p)
          :when (neg? (compare p q))]
      (OR (! [:d p q]) (! [:d q p])))
    ;; Optional no-2x2 monochrome block pruning
    (when no-2x2?
      (no-2x2-constraints rows cols colors))))

;; ---------------------------------------------------------------------------
;; Formulation 1: Directed Flow + Integer-Level DAG (community-tested fastest)
;; ---------------------------------------------------------------------------

(defn flow-level->model
  "Directed-flow + integer-level DAG model (forbids detached cycles via strictly
   increasing `[:lvl p]` along every active directed edge `[:d p q]`).
   Accepts optional `{:no-2x2? true}`."
  [board & [model-opts]]
  (let [{:keys [cells nbrs src] :as info} (parse-board board)
        n (count cells)]
    (concat
      (directed-flow-core info model-opts)
      ;; Integer levels: 0 at sources, 1..(N-1) elsewhere; strictly increasing along flow
      (for [p cells]
        (if (src p)
          (fd/in [:lvl p] 0 0)
          (fd/in [:lvl p] 1 (dec n))))
      (for [p cells
            q (nbrs p)]
        (IMP [:d p q] (fd/< [:lvl p] [:lvl q]))))))

;; ---------------------------------------------------------------------------
;; Formulation 2: Directed Flow + `fd/acyclic {:directed true}`
;; ---------------------------------------------------------------------------

(defn flow-acyclic->model
  "Directed-flow model using `rolling-stones.fd/acyclic` (`:directed true`) instead
   of explicit integer level variables."
  [board & [model-opts]]
  (let [{:keys [cells nbrs] :as info} (parse-board board)
        dir-edges (vec (for [p cells q (nbrs p)] [p q]))]
    (concat
      (directed-flow-core info model-opts)
      [(fd/acyclic dir-edges {:directed    true
                              :spanning    true
                              :node-var-fn (fn [p] [:node p])
                              :edge-var-fn (fn [[p q]] [:d p q])})])))

;; ---------------------------------------------------------------------------
;; Formulation 3: Multi-`fd/path` (one undirected `fd/path` per color)
;; ---------------------------------------------------------------------------

(defn multi-path->model
  "Declarative multi-subgraph model: one `fd/path` per color pair using custom
   `:node-var-fn` and `:edge-var-fn`.
   Supports `{:cover-all? true}` (Flow Free, default) or `{:cover-all? false}`
   (general Numberlink where empty cells are allowed), plus `{:no-2x2? true}`."
  [board & [{:keys [cover-all? no-2x2?] :or {cover-all? true}}]]
  (let [{:keys [rows cols cells nbrs colors endpoints]} (parse-board board)
        undir-edges (vec (for [p cells q (nbrs p) :when (neg? (compare p q))] [p q]))]
    (concat
      ;; One simple path per color from endpoint p1 to endpoint p2
      (for [[k [p1 p2]] endpoints]
        (fd/path undir-edges p1 p2
                 {:node-var-fn (fn [p] [:x p k])
                  :edge-var-fn (fn [e] [:e k e])}))
      ;; Every cell belongs to exactly 1 color (Flow Free) or at most 1 color (Numberlink)
      (for [p cells]
        (if cover-all?
          (exactly 1 (map (fn [k] [:x p k]) colors))
          (at-most 1 (map (fn [k] [:x p k]) colors))))
      (when no-2x2?
        (no-2x2-constraints rows cols colors)))))

(defn puzzle->model
  "Default Flow Free model (uses the fastest directed-flow + integer-level DAG formulation).
   Pass `{:formulation :level | :acyclic | :multi-path, :no-2x2? bool, :cover-all? bool}`."
  [board & [{:keys [formulation] :or {formulation :level} :as model-opts}]]
  (case formulation
    :level      (flow-level->model board model-opts)
    :acyclic    (flow-acyclic->model board model-opts)
    :multi-path (multi-path->model board model-opts)))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->board
  "Decode a rolling-stones FD solution map into an R x C 2D vector of color symbols
   (`.` for empty cells in non-covering Numberlink)."
  [board sol]
  (when sol
    (let [{:keys [rows cols colors]} (parse-board board)]
      (with-meta
        (mapv (fn [r]
                (mapv (fn [c]
                        (or (some #(when (true? (get sol [:x [r c] %])) %) colors)
                            '.))
                      (range cols)))
              (range rows))
        (meta sol)))))

(defn solve
  "Solve a Flow Free / Numberlink board, returning the decoded color grid or nil.
   Options map accepts both model options (`:formulation`, `:no-2x2?`, `:cover-all?`)
   and `rolling-stones.fd/solve` solver options."
  [board & [opts]]
  (let [solver-opts (dissoc opts :formulation :no-2x2? :cover-all?)]
    (solution->board board (fd/solve (puzzle->model board opts) solver-opts))))

(defn solutions
  "Return a lazy sequence of all distinct solved color grids.
   Blocks only on `[:x p k]` color assignments (projected enumeration) so auxiliary
   level variables (`[:lvl p]`) never produce duplicate topological orderings for
   the same board."
  [board & [opts]]
  (let [solver-opts (dissoc opts :formulation :no-2x2? :cover-all?)
        base-cs     (vec (puzzle->model board opts))
        {:keys [cells colors]} (parse-board board)]
    (letfn [(step [cs]
              (lazy-seq
                (when-let [sol (fd/solve cs solver-opts)]
                  (let [decoded (solution->board board sol)
                        block   (apply OR
                                       (for [p cells, k colors
                                             :when (true? (get sol [:x p k]))]
                                         (! [:x p k])))]
                    (cons decoded (step (conj cs block)))))))]
      (step base-cs))))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a decoded Flow Free color grid as ASCII text."
  [solved-board]
  (when solved-board
    (str/join "\n"
              (for [row solved-board]
                (str/join " " (map str row))))))

;; ---------------------------------------------------------------------------
;; Sample instance & REPL walkthrough
;; ---------------------------------------------------------------------------

;; Classic 5x5 Flow Free board (5 color pairs: R, G, B, Y, O)
(def sample-puzzle
  '[[R - - - G]
    [- B - - Y]
    [- O R - -]
    [- - - G -]
    [- B O Y -]])

(comment
  (solve sample-puzzle)
  (println (format-solution (solve sample-puzzle)))
  (solve sample-puzzle {:formulation :acyclic})
  (solve sample-puzzle {:formulation :multi-path})
  )
