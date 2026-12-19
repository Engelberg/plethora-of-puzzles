(ns plethora-of-puzzles.puzzles.battleships
  "Solitaire Battleships (Bimaru) modeled as a pure Boolean SAT Exact-Cover problem
  using `rolling-stones.core`.

  Rules:
  - Place a given fleet of straight ships (e.g., `[4 3 3 2 2 2 1 1 1 1]` on a 10x10
    grid, or `[3 2 2 1 1 1]` on a 6x6 grid) horizontally or vertically on an R x C grid.
  - No two ships may touch horizontally, vertically, or diagonally.
  - Every given row/column clue equals the exact number of ship segments in that row/column.
  - Any pre-revealed water or ship-piece hints on the grid must be respected.

  Input representation (`puzzle` map):
    {:fleet [3 2 2 1 1 1] ; ship lengths to place (defaults to standard 10x10 fleet)
     :rows  [...]         ; length-R vector of ship-segment counts (nil or `-` if omitted)
     :cols  [...]         ; length-C vector of ship-segment counts (nil or `-` if omitted)
     :grid  ...}          ; optional R x C quoted 2D vector of given cell hints:
                          ;   `-` = unknown       `.` = water       `X` = any ship segment
                          ;   `O` = submarine     `M` = middle      `N`/`S`/`W`/`E` = ends

  Decoded output (`solution->board` / `solve`):
    An R x C 2D vector of ship-segment shape symbols (`O`, `N`, `S`, `W`, `E`, `M`)
    and `.` (water).

  Example (6x6, fleet [3 2 2 1 1 1], just 1 revealed hint):
    Input:                              Solved output (`solution->board`):
      {:fleet [3 2 2 1 1 1]               '[[O . . . . .]
       :rows  [1 1 1 3 0 4]                 [. . . . . O]
       :cols  [2 2 0 1 2 3]                 [. N . . . .]
       :grid  '[[- - - - - -]               [. S . . W E]
                [- - - - - -]               [. . . . . .]
                [- N - - - -]               [O . . W M E]]
                [- - - - - -]
                [- - - - - -]
                [- - - - - -]]}

  Modeling highlights:
  - **Clean placement-halo encoding (`base-model`):**
    - One Boolean `[:ship r c]` per cell, plus one placement Boolean `[:place L orient r c]`
      for each candidate ship placement fitting on the grid.
    - Each distinct ship length `L` with multiplicity `m` gets `(exactly m placements-of-L)`.
    - Every cell `[:ship r c]` is linked via `(IFF [:ship r c] (apply OR covering-placements))`.
    - Each placement implies `(! [:ship nr nc])` on every cell in its surrounding 8-neighbor
      halo — which enforces **both** non-overlapping AND non-touching in linear binary clauses!
  - Because ships cannot touch, the placement variables are uniquely determined by the
    occupied cells, so `solutions` enumerates distinct boards with zero duplicates."
  (:require [clojure.string :as str]
            [rolling-stones.core :as sat :refer [! OR IMP IFF exactly]]))

(def standard-fleet
  "Classic 10x10 Solitaire Battleships fleet (1x4, 2x3, 3x2, 4x1)."
  [4 3 3 2 2 2 1 1 1 1])

(defn- in-bounds? [rows cols r c]
  (and (<= 0 r (dec rows))
       (<= 0 c (dec cols))))

(defn- placement-cells
  "Ordered vector of `[r c]` cells occupied by a ship of length `len` and orientation
   `:sub`, `:h`, or `:v` anchored at `[r0 c0]`."
  [len orient r0 c0]
  (case orient
    :sub [[r0 c0]]
    :h   (mapv (fn [k] [r0 (+ c0 k)]) (range len))
    :v   (mapv (fn [k] [(+ r0 k) c0]) (range len))))

(defn- placement-shape-at
  "Piece symbol (`O`, `N`, `S`, `W`, `E`, `M`) contributed by `placement` at cell index `idx`."
  [len orient idx]
  (cond
    (= len 1)        'O
    (= orient :h)    (cond (zero? idx) 'W (= idx (dec len)) 'E :else 'M)
    (= orient :v)    (cond (zero? idx) 'N (= idx (dec len)) 'S :else 'M)))

(defn- placement-halo
  "All in-bounds cells orthogonally or diagonally adjacent to `cells` (excluding `cells` itself)."
  [rows cols cells]
  (let [cell-set (set cells)]
    (vec
      (distinct
        (for [[r c] cells
              dr [-1 0 1] dc [-1 0 1]
              :let [p [(+ r dr) (+ c dc)]]
              :when (and (in-bounds? rows cols (first p) (second p))
                         (not (contains? cell-set p)))]
          p)))))

(defn- candidate-placements
  "Generate all candidate ship placements for every distinct length present in `fleet`."
  [rows cols fleet]
  (let [distinct-lens (sort (distinct fleet))]
    (vec
      (for [len distinct-lens
            orient (if (= len 1) [:sub] [:h :v])
            r0 (range (if (= orient :v) (max 0 (inc (- rows len))) rows))
            c0 (range (if (= orient :h) (max 0 (inc (- cols len))) cols))
            :let [cells (placement-cells len orient r0 c0)]]
        {:var   [:place len orient r0 c0]
         :len   len
         :orient orient
         :cells cells
         :halo  (placement-halo rows cols cells)}))))

;; ---------------------------------------------------------------------------
;; Model construction: base fleet & halo rules vs. row/col counts & cell hints
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal Battleships rules for a `rows` x `cols` grid and `fleet` (independent
   of row/column clues and revealed cell hints):
   1. Exact fleet multiplicity per ship length (`exactly`).
   2. Cell occupancy `[:ship r c]` <=> some placement covers `[r c]`.
   3. Every placement forces its entire surrounding 8-neighbor halo to be water
      (simultaneously guaranteeing non-overlapping and non-touching!)."
  [rows cols fleet]
  (let [placements  (candidate-placements rows cols fleet)
        by-len      (group-by :len placements)
        fleet-freqs (frequencies fleet)
        covering    (reduce (fn [m p]
                              (reduce (fn [m2 cell] (update m2 cell (fnil conj []) (:var p)))
                                      m (:cells p)))
                            {}
                            placements)]
    (concat
      ;; 1. Exact ship count for each distinct length in the fleet
      (for [[len cnt] fleet-freqs]
        (exactly cnt (map :var (get by-len len []))))
      ;; 2. Every cell is occupied iff some placement covers it
      (for [r (range rows)
            c (range cols)
            :let [cov (get covering [r c] [])]]
        (if (seq cov)
          (IFF [:ship r c] (apply OR cov))
          (! [:ship r c])))
      ;; 3. Every placement forbids ships in its 8-neighbor halo
      (for [{:keys [var halo]} placements
            [nr nc] halo]
        (IMP var (! [:ship nr nc]))))))

(defn clue-constraints
  "Instance-specific row/column ship-segment counts and pre-revealed cell hints."
  [{:keys [fleet rows cols grid]}]
  (let [n-rows     (count rows)
        n-cols     (count cols)
        fleet      (or fleet standard-fleet)
        placements (candidate-placements n-rows n-cols fleet)
        ;; Index placements by [cell shape-symbol] for exact piece hints (O/N/S/W/E/M)
        by-cell-shape
        (reduce (fn [m {:keys [var len orient cells]}]
                  (reduce-kv (fn [m2 idx cell]
                               (update m2 [cell (placement-shape-at len orient idx)]
                                       (fnil conj []) var))
                             m cells))
                {}
                placements)]
    (concat
      ;; Row counts
      (for [r (range n-rows)
            :let [k (nth rows r)]
            :when (integer? k)]
        (exactly k (for [c (range n-cols)] [:ship r c])))
      ;; Column counts
      (for [c (range n-cols)
            :let [k (nth cols c)]
            :when (integer? k)]
        (exactly k (for [r (range n-rows)] [:ship r c])))
      ;; Optional cell hints
      (when grid
        (for [r (range n-rows)
              c (range n-cols)
              :let [h (get-in grid [r c])]
              :when (and (some? h) (not= h '-))]
          (case h
            . (! [:ship r c])
            X [:ship r c]
            (O N S W E M)
            (let [matching (get by-cell-shape [[r c] h] [])]
              (if (seq matching)
                (apply OR matching)
                false))
            (throw (ex-info (str "Unknown Battleships hint symbol: " h) {:hint h :pos [r c]}))))))))

(defn puzzle->model
  "Build the full declarative rolling-stones Boolean model for a Battleships puzzle."
  [{:keys [fleet rows cols] :as puzzle}]
  (let [n-rows (count rows)
        n-cols (count cols)
        fleet  (or fleet standard-fleet)]
    (concat (base-model n-rows n-cols fleet)
            (clue-constraints (assoc puzzle :fleet fleet)))))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn- cell-shape [ship-set r c]
  (if-not (contains? ship-set [r c])
    '.
    (let [n? (contains? ship-set [(dec r) c])
          s? (contains? ship-set [(inc r) c])
          w? (contains? ship-set [r (dec c)])
          e? (contains? ship-set [r (inc c)])]
      (cond
        (and (not n?) (not s?) (not w?) (not e?)) 'O
        (and s? (not n?)) 'N
        (and n? (not s?)) 'S
        (and e? (not w?)) 'W
        (and w? (not e?)) 'E
        :else 'M))))

(defn solution->board
  "Decode a rolling-stones Boolean solution into an R x C 2D vector of ship shapes
   (`O`, `N`, `S`, `W`, `E`, `M`) and `.` (water)."
  [{:keys [rows cols]} sol]
  (when sol
    (let [n-rows   (count rows)
          n-cols   (count cols)
          true-set (sat/true-symbolic-variables sol)
          ship-set (into #{}
                         (for [r (range n-rows) c (range n-cols)
                               :when (contains? true-set [:ship r c])]
                           [r c]))]
      (with-meta
        (mapv (fn [r]
                (mapv (fn [c] (cell-shape ship-set r c))
                      (range n-cols)))
              (range n-rows))
        (meta sol)))))

(defn solve
  "Solve a Battleships puzzle, returning a 2D board of ship shapes (`O N S W E M .`) or nil."
  [puzzle & [opts]]
  (solution->board puzzle (sat/solve-symbolic-formula (puzzle->model puzzle) opts)))

(defn solutions
  "Return a lazy sequence of all valid Battleships boards."
  [puzzle & [opts]]
  (map #(solution->board puzzle %)
       (sat/solutions-symbolic-formula (puzzle->model puzzle) opts)))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(def ^:private shape->glyph
  {'. "."
   'O "o"
   'N "^"
   'S "v"
   'W "<"
   'E ">"
   'M "#"})

(defn format-solution
  "Render a decoded Battleships board as ASCII text (`o`, `<`, `>`, `^`, `v`, `#`, `.`)."
  [solved-board]
  (when solved-board
    (str/join "\n"
              (for [row solved-board]
                (str/join " " (map #(get shape->glyph % (str %)) row))))))

;; ---------------------------------------------------------------------------
;; Sample instances & REPL walkthrough
;; ---------------------------------------------------------------------------

(def sample-puzzle
  "Unique 6x6 Battleships puzzle (fleet [3 2 2 1 1 1], only 1 cell hint)."
  {:fleet [3 2 2 1 1 1]
   :rows  [1 1 1 3 0 4]
   :cols  [2 2 0 1 2 3]
   :grid  '[[- - - - - -]
            [- - - - - -]
            [- N - - - -]
            [- - - - - -]
            [- - - - - -]
            [- - - - - -]]})

(def sample-10x10
  "Unique classic 10x10 Battleships puzzle (standard 10-ship fleet, only 3 cell hints)."
  {:fleet standard-fleet
   :rows  [1 1 0 3 0 4 1 6 0 4]
   :cols  [2 2 1 1 3 2 3 3 0 3]
   :grid  '[[N - - - - - - - - -]
            [- - - - - - - - - -]
            [- - - - - - - - - -]
            [- - - - - M - - - -]
            [- - - - - - - - - -]
            [- - - - W - - - - -]
            [- - - - - - - - - -]
            [- - - - - - - - - -]
            [- - - - - - - - - -]
            [- - - - - - - - - -]]})

(comment
  (println (format-solution (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1 (unique)

  (println (format-solution (solve sample-10x10)))
  (count (solutions sample-10x10))  ; => 1 (unique)
  )
