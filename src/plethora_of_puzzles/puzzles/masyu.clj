(ns plethora-of-puzzles.puzzles.masyu
  "Masyu (Pearl) modeled with `fd/hcp` and local geometric turn/straight rules.

  Rules:
  - Draw a single non-intersecting closed loop passing through cell centers on an
    R x C grid, visiting every white (`W`) and black (`B`) pearl:
    1. **White pearl (`W`):** the loop must pass **straight** through the pearl
       (either N-S or E-W), AND must make a 90-degree **turn** in at least one
       of the two cells immediately adjacent along that line.
    2. **Black pearl (`B`):** the loop must make a 90-degree **turn** on the pearl,
       AND must continue **straight** through both cells immediately adjacent along
       the two exiting arms.

  Input representation (`board`):
    An R x C quoted 2D vector with `W` (white pearl), `B` (black pearl), and `-` (empty).

  Decoded output (`solution->edges` / `solve`):
    A set of canonical undirected cell-center edges `#{[[r1 c1] [r2 c2]] ...}`
    forming the closed loop. `format-solution` renders the loop with `-` / `|`
    connecting the cells and pearls.

  Example (5x5):
    Input:                       Rendered loop (`format-solution`):
      '[[- - - - -]                +---+---+---+---+
        [- - B - W]                |               |
        [- - - - -]                +---+---B   .   W
        [W - - W -]                        |       |
        [- - - - -]]               +---+   +   +---+
                                   |   |   |   |
                                   W   +---+   W   .
                                   |           |
                                   +---+---+---+   .

  Modeling highlights:
  - `base-model` is simply `(fd/hcp (cell-grid-edges rows cols))` + non-empty loop.
  - Because `fd/hcp` enforces degree 2 on every visited cell and degree 0 on every
    unvisited cell, 'going straight at `(r, c)`' is cleanly `(OR (AND N S) (AND E W))`
    and 'turning at `(r, c)`' is `(AND (OR N S) (OR E W))`!"
  (:require [clojure.string :as str]
            [rolling-stones.core :refer [AND OR IMP at-least]]
            [rolling-stones.fd :as fd]))

(defn- dimensions [board]
  [(count board) (count (first board))])

(defn- in-bounds? [rows cols r c]
  (and (<= 0 r (dec rows))
       (<= 0 c (dec cols))))

(defn- edge-var
  "Canonical edge var between `(r, c)` and `(r+dr, c+dc)`, or `false` if either endpoint is off-board."
  [rows cols r c dr dc]
  (let [nr (+ r dr) nc (+ c dc)]
    (if (and (in-bounds? rows cols r c)
             (in-bounds? rows cols nr nc))
      (if (neg? (compare [r c] [nr nc]))
        [[r c] [nr nc]]
        [[nr nc] [r c]])
      false)))

(defn cell-grid-edges
  "All undirected orthogonal edges between adjacent cell centers on a `rows` x `cols` grid."
  [rows cols]
  (vec
    (concat
      (for [r (range rows) c (range (dec cols))] [[r c] [r (inc c)]])
      (for [r (range (dec rows)) c (range cols)] [[r c] [(inc r) c]]))))

(defn- straight-vertical? [rows cols r c]
  (AND (edge-var rows cols r c -1 0)
       (edge-var rows cols r c  1 0)))

(defn- straight-horizontal? [rows cols r c]
  (AND (edge-var rows cols r c 0 -1)
       (edge-var rows cols r c 0  1)))

(defn- turns-at?
  "True iff the loop visits `(r, c)` and makes a 90-degree turn there."
  [rows cols r c]
  (AND (OR (edge-var rows cols r c -1 0)
           (edge-var rows cols r c  1 0))
       (OR (edge-var rows cols r c 0 -1)
           (edge-var rows cols r c 0  1))))

;; ---------------------------------------------------------------------------
;; Model construction: single closed loop (`base-model`) vs. pearl constraints
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal Masyu rule: a single non-empty closed cycle through cell centers."
  [rows cols]
  (let [loop-c (fd/hcp (cell-grid-edges rows cols))]
    [loop-c
     (at-least 1 (fd/edge-vars loop-c))]))

(defn pearl-constraints
  "Instance-specific constraints for all white (`W`) and black (`B`) pearls."
  [board]
  (let [[rows cols] (dimensions board)]
    (mapcat
      (fn [[r c]]
        (case (get-in board [r c])
          W ;; Must go straight (N-S or E-W) AND turn in at least one adjacent cell along that axis
          [(OR (AND (straight-vertical? rows cols r c)
                    (OR (turns-at? rows cols (dec r) c)
                        (turns-at? rows cols (inc r) c)))
               (AND (straight-horizontal? rows cols r c)
                    (OR (turns-at? rows cols r (dec c))
                        (turns-at? rows cols r (inc c)))))]

          B ;; Must turn at (r, c), and any arm leaving (r, c) must continue straight one more step
          [(turns-at? rows cols r c)
           (IMP (edge-var rows cols r c -1 0) (edge-var rows cols (dec r) c -1 0))
           (IMP (edge-var rows cols r c  1 0) (edge-var rows cols (inc r) c  1 0))
           (IMP (edge-var rows cols r c 0 -1) (edge-var rows cols r (dec c) 0 -1))
           (IMP (edge-var rows cols r c 0  1) (edge-var rows cols r (inc c) 0  1))]

          nil))
      (for [r (range rows) c (range cols)] [r c]))))

(defn puzzle->model
  "Build the full declarative rolling-stones model for a Masyu board."
  [board]
  (let [[rows cols] (dimensions board)]
    (concat (base-model rows cols)
            (pearl-constraints board))))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->edges
  "Decode a rolling-stones FD solution map into the set of selected loop edges."
  [sol]
  (when sol
    (with-meta
      (set (:edges (fd/subgraph sol)))
      (meta sol))))

(defn solve
  "Solve a Masyu board, returning the set of loop edges or nil."
  [board & [opts]]
  (solution->edges (fd/solve (puzzle->model board) opts)))

(defn solutions
  "Return a lazy sequence of all valid Masyu loop edge sets."
  [board & [opts]]
  (map solution->edges (fd/solutions (puzzle->model board) opts)))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a Masyu board and solved loop as ASCII art."
  [board edges]
  (when edges
    (let [[rows cols] (dimensions board)
          visited (into #{} (mapcat identity) edges)
          cell-ch (fn [r c]
                    (let [v (get-in board [r c])]
                      (cond
                        (not= v '-) (str v)
                        (contains? visited [r c]) "+"
                        :else ".")))
          row-line (fn [r]
                     (apply str
                            (for [c (range cols)]
                              (str (cell-ch r c)
                                   (when (< c (dec cols))
                                     (if (contains? edges [[r c] [r (inc c)]]) "---" "   "))))))
          v-line   (fn [r]
                     (apply str
                            (for [c (range cols)]
                              (str (if (contains? edges [[r c] [(inc r) c]]) "|" " ")
                                   (when (< c (dec cols)) "   ")))))]
      (str/join "\n"
                (concat (interleave (map row-line (range (dec rows)))
                                    (map v-line (range (dec rows))))
                        [(row-line (dec rows))])))))

;; ---------------------------------------------------------------------------
;; Sample instance & REPL walkthrough
;; ---------------------------------------------------------------------------

(def sample-puzzle
  '[[- - - - -]
    [- - B - W]
    [- - - - -]
    [W - - W -]
    [- - - - -]])

(comment
  (println (format-solution sample-puzzle (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1 (unique)
  )
