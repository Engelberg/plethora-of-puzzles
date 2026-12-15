(ns plethora-of-puzzles.puzzles.shikaku
  "Shikaku (Rectangles) modeled directly with `fd/diffn` (2D non-overlapping rectangles).

  Rules:
  - Partition an R x C grid into axis-aligned, non-overlapping rectangles so that:
    1. Each rectangle contains **exactly one** numbered clue cell.
    2. The area (`width * height`) of each rectangle equals its clue number.
    3. Every cell on the grid is covered (guaranteed automatically when the clue
       numbers sum to `R * C` and all rectangles stay inside the grid without overlapping).

  Input representation (`board`):
    An R x C quoted 2D vector where positive integers are rectangle-area clues and
    `-` is blank.

  Decoded output (`solution->rects` / `solve`):
    A vector of solved rectangle maps `{:id i, :clue [r c], :area a, :x c0, :y r0, :w w, :h h}`,
    where `(x, y)` is the top-left corner `(col, row)` and `(w, h)` are width and height.
    `solution->board` / `format-solution` renders the partitioned grid with rectangle labels.

  Example (5x5):
    Input:                     Solved partition (`rects->board`):
      '[[3 - 3 - 2]              '[[A B B B C]
        [- 4 - - -]                [A D D E C]
        [- - - 4 -]                [A D D E G]
        [6 - - - -]                [F F F E G]
        [- - - - 3]]               [F F F E G]]

  Modeling highlights:
  - Flagship puzzle showcase for **`fd/diffn`**: `base-model` declares rectangle
    origin/size variables `[:x i]`, `[:y i]`, `[:w i]`, `[:h i]`, grid boundary
    constraints, and a single `(fd/diffn rects)`!
  - `clue-constraints` restricts each rectangle's `(w, h)` to valid factor pairs of
    its clue area via `fd/table-in` (or `fd/*`) and constrains the rectangle to
    contain its clue cell (`x <= c < x + w` and `y <= r < y + h`)."
  (:require [clojure.string :as str]
            [rolling-stones.fd :as fd]))

(defn- dimensions [board]
  [(count board) (count (first board))])

(defn- extract-clues [board]
  (let [[rows cols] (dimensions board)]
    (vec
      (for [r (range rows)
            c (range cols)
            :let [v (get-in board [r c])]
            :when (integer? v)]
        {:clue [r c] :area v}))))

(defn- factor-pairs
  "All `[w h]` integer factor pairs of `area` fitting inside a `rows` x `cols` grid."
  [area rows cols]
  (vec
    (for [w (range 1 (inc (min area cols)))
          :when (zero? (rem area w))
          :let [h (quot area w)]
          :when (<= 1 h rows)]
      [w h])))

;; ---------------------------------------------------------------------------
;; Model construction: base 2D non-overlapping packing vs. clue containment/area
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal Shikaku 2D packing rules for `n-rects` rectangles inside a `rows` x `cols`
   board (independent of clue locations and areas):
   - Every rectangle stays within `[0..cols) x [0..rows)`.
   - All rectangles are pairwise non-overlapping (`fd/diffn`)."
  [n-rects rows cols]
  (let [rects (mapv (fn [i] [[:x i] [:y i] [:w i] [:h i]]) (range n-rects))]
    (concat
      [(fd/in-all (for [i (range n-rects)] [:x i]) 0 (dec cols))
       (fd/in-all (for [i (range n-rects)] [:y i]) 0 (dec rows))
       (fd/in-all (for [i (range n-rects)] [:w i]) 1 cols)
       (fd/in-all (for [i (range n-rects)] [:h i]) 1 rows)
       (fd/diffn rects)]
      (for [i (range n-rects)]
        (fd/<= (fd/+ [:x i] [:w i]) cols))
      (for [i (range n-rects)]
        (fd/<= (fd/+ [:y i] [:h i]) rows)))))

(defn clue-constraints
  "Instance-specific constraints: each rectangle `i` has area `w * h = area`
   (tightly constrained via valid factor pairs) and contains its clue cell `[r c]`."
  [board]
  (let [[rows cols] (dimensions board)
        clues (extract-clues board)]
    (mapcat
      (fn [i {:keys [clue area]}]
        (let [[r c] clue
              pairs (factor-pairs area rows cols)]
          [(fd/table-in [[:w i] [:h i]] pairs)
           (fd/<= [:x i] c)
           (fd/< c (fd/+ [:x i] [:w i]))
           (fd/<= [:y i] r)
           (fd/< r (fd/+ [:y i] [:h i]))]))
      (range (count clues))
      clues)))

(defn puzzle->model
  "Build the full declarative rolling-stones model for a Shikaku board."
  [board]
  (let [[rows cols] (dimensions board)
        clues (extract-clues board)]
    (concat (base-model (count clues) rows cols)
            (clue-constraints board))))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->rects
  "Decode a rolling-stones FD solution map into a vector of rectangle maps."
  [board sol]
  (when sol
    (let [clues (extract-clues board)]
      (with-meta
        (mapv (fn [i {:keys [clue area]}]
                {:id   i
                 :clue clue
                 :area area
                 :x    (sol [:x i])
                 :y    (sol [:y i])
                 :w    (sol [:w i])
                 :h    (sol [:h i])})
              (range (count clues))
              clues)
        (meta sol)))))

(defn rects->board
  "Convert a solved vector of rectangles into an R x C 2D vector labeled by rectangle
   symbols (`A`, `B`, `C`, ...)."
  [board rects]
  (when rects
    (let [[rows cols] (dimensions board)
          label (fn [i] (symbol (str (char (+ (int \A) (mod i 26))))))]
      (reduce (fn [g {:keys [id x y w h]}]
                (let [sym (label id)]
                  (reduce (fn [g2 pos] (assoc-in g2 pos sym))
                          g
                          (for [r (range y (+ y h))
                                c (range x (+ x w))]
                            [r c]))))
              (vec (repeat rows (vec (repeat cols '.))))
              rects))))

(defn solve
  "Solve a Shikaku board, returning the vector of solved rectangles or nil."
  [board & [opts]]
  (solution->rects board (fd/solve (puzzle->model board) opts)))

(defn solutions
  "Return a lazy sequence of all valid Shikaku rectangle partitions."
  [board & [opts]]
  (map #(solution->rects board %) (fd/solutions (puzzle->model board) opts)))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a Shikaku partition as an ASCII box-drawn grid with clue digits inside."
  [board rects]
  (when rects
    (let [[rows cols] (dimensions board)
          owner (reduce (fn [m {:keys [id x y w h]}]
                          (reduce (fn [m2 pos] (assoc m2 pos id))
                                  m
                                  (for [r (range y (+ y h))
                                        c (range x (+ x w))]
                                    [r c])))
                        {}
                        rects)
          h-wall? (fn [r c]
                    (or (zero? r) (= r rows)
                        (not= (owner [(dec r) c]) (owner [r c]))))
          v-wall? (fn [r c]
                    (or (zero? c) (= c cols)
                        (not= (owner [r (dec c)]) (owner [r c]))))
          h-line  (fn [r]
                    (str (apply str
                                (for [c (range cols)]
                                  (str "+" (if (h-wall? r c) "---" "   "))))
                         "+"))
          v-line  (fn [r]
                    (str (apply str
                                (for [c (range cols)]
                                  (let [v (get-in board [r c])]
                                    (str (if (v-wall? r c) "|" " ")
                                         (if (integer? v) (format "%2d " v) "   ")))))
                         "|"))]
      (str/join "\n"
                (concat (interleave (map h-line (range rows))
                                    (map v-line (range rows)))
                        [(h-line rows)])))))

;; ---------------------------------------------------------------------------
;; Sample instance & REPL walkthrough
;; ---------------------------------------------------------------------------

(def sample-puzzle
  "Unique 5x5 Shikaku board."
  '[[3 - 3 - 2]
    [- 4 - - -]
    [- - - 4 -]
    [6 - - - -]
    [- - - - 3]])

(def sample-7x7
  "Unique 7x7 Shikaku board (10 rectangles)."
  '[[6 - - - - - 5]
    [- - - - - - -]
    [- - 6 - - 4 -]
    [4 - - 3 - - -]
    [- - 6 - - - -]
    [- - - - - - 8]
    [4 - - 3 - - -]])

(comment
  (println (format-solution sample-puzzle (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1
  (println (format-solution sample-7x7 (solve sample-7x7)))
  (count (solutions sample-7x7))    ; => 1
  )
