(ns plethora-of-puzzles.puzzles.nurikabe
  "Nurikabe modeled with multiple `fd/connected` constraints (sea + bounded-radius islands).

  Rules:
  - Given an R x C grid where certain cells contain positive integers (island clues):
    1. Color every cell either **white** (belonging to an island) or **black** (sea).
    2. Each numbered cell `k` belongs to a distinct orthogonally connected white
       island of exact area `k` containing no other numbered cells.
    3. Every white cell belongs to exactly one numbered island (no unnumbered islands).
    4. Two different white islands may NOT touch orthogonally (they may touch diagonally).
    5. All black (sea) cells must form a **single** orthogonally connected region.
    6. No 2x2 block of cells may be entirely black (no 2x2 sea pools).

  Input representation (`board`):
    An R x C quoted 2D vector where positive integers are island size clues and `-` is blank.

  Decoded output (`solution->board` / `solve`):
    An R x C 2D vector where sea cells are `X`, numbered island cells keep their digit,
    and unnumbered island cells become `.`.

  Example (5x5):
    Input:                     Solved output:
      '[[2 - - - 2]              '[[2 . X . 2]
        [- - - - -]                [X X X X X]
        [- 3 - - -]                [. 3 . X .]  ; see `sample-puzzle` below
        [- - - - -]
        [2 - - 1 -]]

  Modeling highlights:
  - **Sea connectivity** (`base-model`): `(fd/connected grid-edges)` with induced
    edges `(IFF sea-edge (AND sea-u sea-v))` plus 2x2 `(at-most 3 ...)` pool avoidance.
  - **Per-island connectivity**: each island `id` (with clue `k` at root `p0`) gets
    its own `fd/connected` restricted to the Manhattan-distance-`< k` neighborhood
    around `p0` (dramatically shrinking each island's subgraph!), plus `(exactly k ...)`
    for exact area.
  - **Linear island separation**: for every grid edge `[p q]` and island `id`,
    `(OR (! [:island id p]) [:island id q] [:sea q])` forbids different islands from
    touching without quadratic `(#islands)^2` clauses!"
  (:require [clojure.string :as str]
            [rolling-stones.core :refer [! AND OR IFF at-most exactly]]
            [rolling-stones.fd :as fd]))

(defn- dimensions [board]
  [(count board) (count (first board))])

(defn- grid-edges [rows cols]
  (vec
    (concat
      (for [r (range rows) c (range (dec cols))] [[r c] [r (inc c)]])
      (for [r (range (dec rows)) c (range cols)] [[r c] [(inc r) c]]))))

(defn- manhattan [[r1 c1] [r2 c2]]
  (+ (Math/abs (- r1 r2)) (Math/abs (- c1 c2))))

;; ---------------------------------------------------------------------------
;; Model construction: sea rules (`base-model`) vs. island partition & clues
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal Nurikabe sea rules on a `rows` x `cols` grid (independent of island clues):
   1. All black sea cells `[:sea r c]` form a single connected induced subgraph (`fd/connected`).
   2. No 2x2 square is completely black (`at-most 3`)."
  [rows cols]
  (let [edges (grid-edges rows cols)
        sea-v (fn [[r c]] [:sea r c])
        sea-e (fn [e] [:sea-edge e])]
    (concat
      [(fd/connected edges {:node-var-fn sea-v :edge-var-fn sea-e})]
      ;; Induced sea edges (prevents duplicate spanning trees in `fd/solutions`)
      (for [[u v :as e] edges]
        (IFF (sea-e e) (AND (sea-v u) (sea-v v))))
      ;; No 2x2 black sea pools
      (for [r (range (dec rows))
            c (range (dec cols))]
        (at-most 3 [[:sea r c]
                    [:sea r (inc c)]
                    [:sea (inc r) c]
                    [:sea (inc r) (inc c)]])))))

(defn island-constraints
  "Instance-specific constraints for all numbered islands in `board`:
   - Each island `id` of size `k` rooted at `p0` is a connected induced subgraph
     within Manhattan distance `< k` of `p0` (and excludes all other clue roots).
   - Every cell belongs to `exactly 1` of `{:sea} U {reachable islands}`.
   - Different islands never share an orthogonal edge."
  [board]
  (let [[rows cols] (dimensions board)
        edges   (grid-edges rows cols)
        cells   (for [r (range rows) c (range cols)] [r c])
        islands (vec
                  (for [r (range rows) c (range cols)
                        :let [k (get-in board [r c])]
                        :when (integer? k)]
                    {:pos [r c] :size k}))
        roots   (into #{} (map :pos) islands)
        ;; Candidate cells reachable by each island id
        island-cands
        (mapv (fn [{:keys [pos size]}]
                (into #{}
                      (filter (fn [p]
                                (and (< (manhattan pos p) size)
                                     (or (= p pos) (not (contains? roots p))))))
                      cells))
              islands)]
    (concat
      ;; Per-island connectivity, exact size, root membership, and induced edges
      (mapcat
        (fn [id {:keys [pos size]}]
          (let [cands  (island-cands id)
                i-node (fn [p] [:island id p])
                i-edge (fn [e] [:island-edge id e])
                i-edges (vec (filter (fn [[u v]] (and (cands u) (cands v))) edges))]
            (if (= size 1)
              ;; Size-1 island is trivially just its root cell!
              [(i-node pos)]
              (concat
                [(fd/connected (concat (map #(with-meta % {:node true}) cands) i-edges)
                               {:spanning    #{pos}
                                :node-var-fn i-node
                                :edge-var-fn i-edge})
                 (exactly size (map i-node cands))]
                (for [[u v :as e] i-edges]
                  (IFF (i-edge e) (AND (i-node u) (i-node v))))))))
        (range (count islands))
        islands)
      ;; Every cell is either sea OR in exactly one island that can reach it
      (for [p cells
            :let [opts (cons [:sea (first p) (second p)]
                             (for [id (range (count islands))
                                   :when (contains? (island-cands id) p)]
                               [:island id p]))]]
        (exactly 1 opts))
      ;; No two different islands touch orthogonally:
      ;; if p is in island id, every neighbor q must be either in island id OR in the sea!
      (for [[u v] edges
            [p q] [[u v] [v u]]
            id (range (count islands))
            :when (contains? (island-cands id) p)]
        (if (contains? (island-cands id) q)
          (OR (! [:island id p]) [:island id q] [:sea (first q) (second q)])
          (OR (! [:island id p]) [:sea (first q) (second q)]))))))

(defn puzzle->model
  "Build the full declarative rolling-stones model for a Nurikabe board."
  [board]
  (let [[rows cols] (dimensions board)]
    (concat (base-model rows cols)
            (island-constraints board))))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->board
  "Decode a rolling-stones FD solution map into an R x C 2D vector with `X` for sea,
   original digits on clue cells, and `.` for unnumbered island cells."
  [board sol]
  (when sol
    (let [[rows cols] (dimensions board)]
      (with-meta
        (mapv (fn [r]
                (mapv (fn [c]
                        (let [v (get-in board [r c])]
                          (cond
                            (integer? v) v
                            (true? (sol [:sea r c])) 'X
                            :else '.)))
                      (range cols)))
              (range rows))
        (meta sol)))))

(defn solve
  "Solve a Nurikabe board, returning a decoded 2D vector or nil if unsatisfiable."
  [board & [opts]]
  (solution->board board (fd/solve (puzzle->model board) opts)))

(defn solutions
  "Return a lazy sequence of all valid Nurikabe boards."
  [board & [opts]]
  (map #(solution->board board %) (fd/solutions (puzzle->model board) opts)))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a decoded Nurikabe board as ASCII art (sea shown as `#`)."
  [solved-board]
  (when solved-board
    (str/join "\n"
              (for [row solved-board]
                (str/join " " (map #(if (= % 'X) "#" (str %)) row))))))

;; ---------------------------------------------------------------------------
;; Sample instance & REPL walkthrough
;; ---------------------------------------------------------------------------

(def sample-puzzle
  '[[2 - - - 2]
    [- - - - -]
    [- 3 - - -]
    [- - - - -]
    [2 - - 1 -]])

(comment
  (println (format-solution (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1 (unique)
  )
