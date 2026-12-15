(ns plethora-of-puzzles.puzzles.yajilin
  "Yajilin modeled by combining `fd/hcp` with shaded-cell and arrow-ray constraints.

  Rules:
  - A grid contains blank cells (`-`) and clue cells `[count dir]` where `dir` is
    one of `:U`, `:D`, `:L`, `:R`.
  - Clue cells are neither shaded nor visited by the loop.
  - Every blank cell must be **either** shaded (`X`) **or** visited by a single
    non-intersecting closed loop (never both, never neither).
  - No two shaded cells may be orthogonally adjacent.
  - Each clue `[count dir]` gives the exact number of shaded cells in a straight
    line from that clue cell in direction `dir` to the edge of the board.

  Input representation (`board`):
    An R x C quoted 2D vector where `-` is a blank cell and `[n :U|:D|:L|:R]` is
    an arrow clue cell.

  Decoded output (`solution->result` / `solve`):
    `{:shaded #{[r c] ...}, :edges #{[[r1 c1] [r2 c2]] ...}}`
    giving the set of shaded coordinates and the set of loop edges.

  Example (6x6):
    Input:
      '[[-      -      [0 :L] -      -      -]
        [-      -      -      -      -      [0 :L]]
        [-      [0 :U] -      [0 :R] -      -]
        [-      -      [0 :L] -      [0 :D] -]
        [[0 :U] -      -      -      -      -]
        [-      -      -      [1 :L] -      -]]

    Rendered (`format-solution`):
       +-- +  0<   +-- +  ##
       |   |       |   |
       +   +-- +-- +   +  0<
       |               |
       +  0^  ##  0>   +-- +
       |                   |
       +-- +  0<  ##  0v   +
           |               |
      0^   +   +-- +-- +   +
           |   |       |   |
      ##   +-- +  1<   +-- +

  Modeling highlights:
  - Cleanly links `fd/hcp`'s node-inclusion variables to shading via
    `(IFF [r c] (! [:shaded r c]))` — every blank cell is either on the loop or shaded!
  - Uses `base-model` for the loop + non-adjacent-shading partition on the blank
    cells, separated cleanly from `arrow-clue-constraints`."
  (:require [clojure.string :as str]
            [rolling-stones.core :refer [! IFF at-least at-most exactly]]
            [rolling-stones.fd :as fd]))

(defn- clue? [cell]
  (vector? cell))

(defn- dimensions [board]
  [(count board) (count (first board))])

(defn- blank-grid-edges
  "All undirected orthogonal edges between adjacent blank (non-clue) cells."
  [board]
  (let [[rows cols] (dimensions board)
        blank? (fn [r c] (not (clue? (get-in board [r c]))))]
    (vec
      (concat
        (for [r (range rows) c (range (dec cols))
              :when (and (blank? r c) (blank? r (inc c)))]
          [[r c] [r (inc c)]])
        (for [r (range (dec rows)) c (range cols)
              :when (and (blank? r c) (blank? (inc r) c))]
          [[r c] [(inc r) c]])))))

(defn- ray-blank-cells
  "All blank cells strictly in direction `dir` from `(r, c)` to the edge of `board`."
  [board r c dir]
  (let [[rows cols] (dimensions board)
        [dr dc] (case dir :U [-1 0] :D [1 0] :L [0 -1] :R [0 1])]
    (->> (iterate (fn [[rr cc]] [(+ rr dr) (+ cc dc)]) [(+ r dr) (+ c dc)])
         (take-while (fn [[rr cc]]
                       (and (<= 0 rr (dec rows))
                            (<= 0 cc (dec cols)))))
         (filter (fn [[rr cc]] (not (clue? (get-in board [rr cc]))))))))

;; ---------------------------------------------------------------------------
;; Model construction: loop/shading partition (`base-model`) vs. arrow clues
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal Yajilin rules on the blank-cell topology of `board`:
   1. A single non-empty closed loop (`fd/hcp`) over blank cells.
   2. Every blank cell is either visited by the loop OR shaded (never both).
   3. No two shaded cells are orthogonally adjacent."
  [board]
  (let [[rows cols] (dimensions board)
        blanks (for [r (range rows) c (range cols)
                     :when (not (clue? (get-in board [r c])))]
                 [r c])
        edges  (blank-grid-edges board)
        ;; Tag standalone [r c] node coords with ^:node so Ubergraph-style parsing
        ;; does not treat a 2-element coordinate vector as an edge [r -> c].
        loop-c (fd/hcp (concat (map #(with-meta % {:node true}) blanks) edges))]
    (concat
      [loop-c
       (at-least 1 (fd/edge-vars loop-c))]
      ;; Each blank cell is visited by the loop iff it is NOT shaded
      (for [[r c] blanks]
        (IFF [r c] (! [:shaded r c])))
      ;; No two orthogonally adjacent blank cells are both shaded
      (for [[[r1 c1] [r2 c2]] edges]
        (at-most 1 [[:shaded r1 c1] [:shaded r2 c2]])))))

(defn arrow-clue-constraints
  "Instance-specific arrow-ray shading counts."
  [board]
  (let [[rows cols] (dimensions board)]
    (for [r (range rows)
          c (range cols)
          :let [cell (get-in board [r c])]
          :when (clue? cell)
          :let [[cnt dir] cell
                ray (ray-blank-cells board r c dir)]]
      (exactly cnt (map (fn [[rr cc]] [:shaded rr cc]) ray)))))

(defn puzzle->model
  "Build the full declarative rolling-stones model for a Yajilin board."
  [board]
  (concat (base-model board)
          (arrow-clue-constraints board)))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->result
  "Decode a rolling-stones FD solution map into `{:shaded #{...}, :edges #{...}}`."
  [sol]
  (when sol
    (let [shaded (into #{}
                       (keep (fn [[k v]]
                               (when (and (true? v) (vector? k) (= :shaded (first k)))
                                 [(second k) (nth k 2)])))
                       sol)]
      (with-meta
        {:shaded shaded
         :edges  (set (:edges (fd/subgraph sol)))}
        (meta sol)))))

(defn solve
  "Solve a Yajilin board, returning `{:shaded #{...} :edges #{...}}` or nil."
  [board & [opts]]
  (solution->result (fd/solve (puzzle->model board) opts)))

(defn solutions
  "Return a lazy sequence of all valid Yajilin solutions."
  [board & [opts]]
  (map solution->result (fd/solutions (puzzle->model board) opts)))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a decoded Yajilin solution showing clues, shaded `#`, and loop connectors."
  [board {:keys [shaded edges]}]
  (when edges
    (let [[rows cols] (dimensions board)
          dir-arrow {:U "^" :D "v" :L "<" :R ">"}
          cell-str  (fn [r c]
                      (let [v (get-in board [r c])]
                        (cond
                          (clue? v) (str (first v) (dir-arrow (second v)))
                          (contains? shaded [r c]) "##"
                          :else " +")))
          row-line  (fn [r]
                      (apply str
                             (for [c (range cols)]
                               (str (cell-str r c)
                                    (when (< c (dec cols))
                                      (if (contains? edges [[r c] [r (inc c)]]) "--" "  "))))))
          v-line    (fn [r]
                      (apply str
                             (for [c (range cols)]
                               (str (if (contains? edges [[r c] [(inc r) c]]) " |" "  ")
                                    (when (< c (dec cols)) "  ")))))]
      (str/join "\n"
                (concat (interleave (map row-line (range (dec rows)))
                                    (map v-line (range (dec rows))))
                        [(row-line (dec rows))])))))

;; ---------------------------------------------------------------------------
;; Sample instance & REPL walkthrough
;; ---------------------------------------------------------------------------

(def sample-puzzle
  '[[-      -      [0 :L] -      -      -]
    [-      -      -      -      -      [0 :L]]
    [-      [0 :U] -      [0 :R] -      -]
    [-      -      [0 :L] -      [0 :D] -]
    [[0 :U] -      -      -      -      -]
    [-      -      -      [1 :L] -      -]])

(comment
  (println (format-solution sample-puzzle (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1 (unique)
  )
