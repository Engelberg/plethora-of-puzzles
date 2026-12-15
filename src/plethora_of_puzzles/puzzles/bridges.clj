(ns plethora-of-puzzles.puzzles.bridges
  "Hashiwokakero (Bridges) modeled with `fd/connected` and order-encoded 0/1/2 bridge Booleans.

  Rules:
  - Given a grid of islands marked with digits `1..8` and water cells (`-`):
    1. Connect islands with horizontal or vertical bridges (each candidate pair of
       mutually visible islands may have `0`, `1`, or `2` parallel bridges).
    2. Bridges may not cross other bridges or pass over other islands.
    3. The total number of bridges attached to each island equals its clue digit.
    4. All islands must be connected into a **single** connected component.

  Input representation (`board`):
    An R x C quoted 2D vector where integers `1..8` are islands and `-` is water.

  Decoded output (`solution->bridges` / `solve`):
    A map `{[[r1 c1] [r2 c2]] count}` from canonical island-pair edge to bridge count
    (`1` or `2`; absent edges have `0` bridges). `format-solution` renders `-`/`=`
    and `|`/`H` bridges between the island digits.

  Example (7x7):
    Input:                         Rendered (`format-solution`):
      '[[2 - - 3 - - 2]              2 - - 3 = = 2
        [- - - - - - -]              |
        [3 - 4 - - 2 -]              3 - 4 = = 2
        [- - - - - - -]              |   |
        [- - 3 - 4 - 2]              |   3 = 4 = 2
        [- - - - - - -]              |
        [2 - - 2 - - 1]]             2 - - 2 - - 1

    Decoded (`solution->bridges`):
      {[[0 0] [0 3]] 1, [[0 3] [0 6]] 2, [[0 0] [2 0]] 1,
       [[2 0] [2 2]] 1, [[2 2] [2 5]] 2, [[2 0] [6 0]] 1,
       [[2 2] [4 2]] 1, [[4 2] [4 4]] 2, [[4 4] [4 6]] 2,
       [[6 0] [6 3]] 1, [[6 3] [6 6]] 1}

  Modeling highlights:
  - Each candidate bridge line `e` uses two order-encoded Booleans:
      `[:b1 e]` = 'at least 1 bridge on `e`'
      `[:b2 e]` = '2 bridges on `e`'  (with `(IMP [:b2 e] [:b1 e])`)
  - `[:b1 e]` plugs directly into `(fd/connected candidate-edges {:spanning true :edge-var-fn ...})`!
  - Every island degree sum is simply `(exactly clue (mapcat #(vector [:b1 %] [:b2 %]) inc-edges))`
    — keeping the entire model **100% pure `:sat`** with **0 PB constraints**!"
  (:require [clojure.string :as str]
            [rolling-stones.core :refer [! OR IMP exactly]]
            [rolling-stones.fd :as fd]))

(defn- dimensions [board]
  [(count board) (count (first board))])

(defn- find-islands [board]
  (let [[rows cols] (dimensions board)]
    (vec (for [r (range rows) c (range cols)
               :let [v (get-in board [r c])]
               :when (integer? v)]
           [r c]))))

(defn candidate-edges
  "All canonical horizontal and vertical candidate bridge pairs `[[r1 c1] [r2 c2]]`
   connecting mutually visible islands (with only water between them)."
  [board]
  (let [[rows cols] (dimensions board)
        island? (fn [r c] (integer? (get-in board [r c])))
        ;; Look right from each island
        horiz (for [r (range rows) c (range cols)
                    :when (island? r c)
                    :let [c2 (first (filter #(island? r %) (range (inc c) cols)))]
                    :when c2]
                [[r c] [r c2]])
        ;; Look down from each island
        vert  (for [r (range rows) c (range cols)
                    :when (island? r c)
                    :let [r2 (first (filter #(island? % c) (range (inc r) rows)))]
                    :when r2]
                [[r c] [r2 c]])]
    (vec (concat horiz vert))))

(defn- crossing-pairs
  "All pairs `[h-edge v-edge]` of horizontal and vertical candidate bridges that strictly cross."
  [edges]
  (let [horiz (filter (fn [[[r1 _] [r2 _]]] (= r1 r2)) edges)
        vert  (filter (fn [[[_ c1] [_ c2]]] (= c1 c2)) edges)]
    (for [[[hr hc1] [_ hc2] :as he] horiz
          [[vr1 vc] [vr2 _] :as ve] vert
          :when (and (< hc1 vc hc2)
                     (< vr1 hr vr2))]
      [he ve])))

;; ---------------------------------------------------------------------------
;; Model construction: bridge graph connectivity & non-crossing vs. degree clues
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal Hashiwokakero topology rules for the island layout of `board`
   (independent of island clue numbers):
   1. All islands form a single connected component via `[:b1 e]` edges (`fd/connected {:spanning true}`).
   2. A double bridge `[:b2 e]` requires `[:b1 e]`.
   3. Crossing horizontal and vertical bridges cannot both be built."
  [board]
  (let [islands (find-islands board)
        edges   (candidate-edges board)]
    (concat
      [(fd/connected (concat (map #(with-meta % {:node true}) islands) edges)
                     {:spanning    true
                      :edge-var-fn (fn [e] [:b1 e])})]
      ;; Order encoding: 2nd bridge implies 1st bridge
      (for [e edges]
        (IMP [:b2 e] [:b1 e]))
      ;; Non-crossing bridges
      (for [[he ve] (crossing-pairs edges)]
        (OR (! [:b1 he]) (! [:b1 ve]))))))

(defn degree-constraints
  "Instance-specific island clue constraints: total incident bridges = island digit."
  [board]
  (let [islands (find-islands board)
        edges   (candidate-edges board)
        by-node (reduce (fn [m [u v :as e]]
                          (-> m (update u (fnil conj []) e)
                                (update v (fnil conj []) e)))
                        {}
                        edges)]
    (for [pos islands
          :let [clue (get-in board pos)
                inc-edges (get by-node pos [])]]
      (exactly clue (mapcat (fn [e] [[:b1 e] [:b2 e]]) inc-edges)))))

(defn puzzle->model
  "Build the full declarative rolling-stones model for a Hashiwokakero board."
  [board]
  (concat (base-model board)
          (degree-constraints board)))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->bridges
  "Decode a rolling-stones FD solution map into `{edge bridge-count}` for all active
   bridges (`1` or `2`)."
  [board sol]
  (when sol
    (let [edges (candidate-edges board)]
      (with-meta
        (into {}
              (keep (fn [e]
                      (when (true? (sol [:b1 e]))
                        [e (if (true? (sol [:b2 e])) 2 1)])))
              edges)
        (meta sol)))))

(defn solve
  "Solve a Hashiwokakero board, returning `{edge bridge-count}` or nil."
  [board & [opts]]
  (solution->bridges board (fd/solve (puzzle->model board) opts)))

(defn solutions
  "Return a lazy sequence of all valid Hashiwokakero bridge maps."
  [board & [opts]]
  (map #(solution->bridges board %) (fd/solutions (puzzle->model board) opts)))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a Hashiwokakero solution as ASCII art (`-`/`=` for 1/2 horizontal bridges,
   `|`/`H` for 1/2 vertical bridges)."
  [board bridges]
  (when bridges
    (let [[rows cols] (dimensions board)
          canvas (vec (for [r (range rows)]
                        (vec (for [c (range cols)]
                               (let [v (get-in board [r c])]
                                 (if (integer? v) (str v) " "))))))
          drawn  (reduce-kv
                   (fn [g [[r1 c1] [r2 c2]] cnt]
                     (if (= r1 r2)
                       (let [ch (if (= cnt 2) "=" "-")]
                         (reduce #(assoc-in %1 [r1 %2] ch) g (range (inc c1) c2)))
                       (let [ch (if (= cnt 2) "H" "|")]
                         (reduce #(assoc-in %1 [%2 c1] ch) g (range (inc r1) r2)))))
                   canvas
                   bridges)]
      (str/join "\n" (map #(str/join " " %) drawn)))))

;; ---------------------------------------------------------------------------
;; Sample instance & REPL walkthrough
;; ---------------------------------------------------------------------------

(def sample-puzzle
  '[[2 - - 3 - - 2]
    [- - - - - - -]
    [3 - 4 - - 2 -]
    [- - - - - - -]
    [- - 3 - 4 - 2]
    [- - - - - - -]
    [2 - - 2 - - 1]])

(comment
  (println (format-solution sample-puzzle (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1 (unique)
  )
