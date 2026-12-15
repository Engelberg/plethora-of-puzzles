(ns plethora-of-puzzles.puzzles.nonograms
  "Nonograms (Picross / Griddlers) — both Monochrome and Colored — modeled with `fd/regular`.

  Rules:
  - Fill an R x C grid where `0` is empty and `1..K` are colors (K = 1 for monochrome).
  - Each row and column clue lists the lengths (and, for colored puzzles, colors)
    of contiguous filled blocks in order along that line.
  - Adjacent blocks of the **same** color must be separated by at least one empty cell (`0+`).
  - Adjacent blocks of **different** colors may touch directly with zero or more empty cells (`0*`).

  Input representation (map):
    Monochrome:
      {:rows [[2] [1 1] [3] ...]   ; block lengths per row (`[]` = all empty)
       :cols [[1 1] [2] ...]}      ; block lengths per column
    Colored:
      {:colors '[R B]              ; ordered palette of color symbols (mapped to 1..K)
       :rows   [[[2 R] [1 B]] ...] ; `[length color]` pairs per row
       :cols   [...]}

  Decoded output (`solution->board` / `solve`):
    An R x C 2D vector where empty cells are `.`, monochrome filled cells are `X`,
    and colored filled cells hold their palette symbol (e.g., `R`, `B`).

  Example (5x5 monochrome heart-like cross):
    Input:                              Solved output:
      {:rows [[1 1] [5] [5] [3] [1]]      '[[. X . X .]
       :cols [[2] [4] [4] [4] [2]]}         [X X X X X]
                                            [X X X X X]
                                            [. X X X .]
                                            [. . X . .]]

  Modeling highlights:
  - Flagship showcase for `fd/regular` + `fd/string->automaton`: each clue compiles
    directly into a regular expression over integer cell values (e.g. `[2 1]` -> `\"0*1{2}0+1{1}0*\"`).
  - Colored Nonograms require only a 1-line tweak to the separator between consecutive
    blocks (`0+` for same color vs. `0*` for different colors)."
  (:require [clojure.string :as str]
            [rolling-stones.fd :as fd]))

(defn- sym-token
  "Format integer color code `c` for `fd/string->automaton` (`0`-`9` bare, `>=10` as `<n>`)."
  [c]
  (if (<= 0 c 9) (str c) (str "<" c ">")))

(defn- normalize-clue
  "Normalize a row/col clue into a sequence of `[length color-int]` pairs.
   Plain integers default to color 1 (monochrome)."
  [clue color->int]
  (mapv (fn [item]
          (if (integer? item)
            [item 1]
            (let [[len col] item]
              [len (if (integer? col) col (color->int col))])))
        clue))

(defn clue->regex
  "Compile a normalized Nonogram clue `[[len col] ...]` into a regex string for `fd/regular`."
  [norm-clue]
  (if (empty? norm-clue)
    "0*"
    (let [sb (StringBuilder. "0*")]
      (loop [xs norm-clue
             prev-col nil]
        (when-let [[len col] (first xs)]
          (when prev-col
            (.append sb (if (= prev-col col) "0+" "0*")))
          (.append sb (sym-token col))
          (.append sb (str "{" len "}"))
          (recur (next xs) col)))
      (.append sb "0*")
      (.toString sb))))

;; ---------------------------------------------------------------------------
;; Model construction: base domain rules vs. row/column regular-expression clues
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal Nonogram cell domains for an `n-rows` x `n-cols` board with `n-colors` colors."
  ([n-rows n-cols] (base-model n-rows n-cols 1))
  ([n-rows n-cols n-colors]
   [(fd/in-all (for [r (range n-rows) c (range n-cols)] [:cell r c]) 0 n-colors)]))

(defn clue-constraints
  "Instance-specific `fd/regular` constraints for every row and column clue."
  [{:keys [rows cols colors]}]
  (let [n-rows     (count rows)
        n-cols     (count cols)
        color->int (when colors
                     (into {} (map-indexed (fn [i sym] [sym (inc i)]) colors)))]
    (concat
      (for [r (range n-rows)]
        (let [pattern (clue->regex (normalize-clue (nth rows r) color->int))]
          (fd/regular (for [c (range n-cols)] [:cell r c]) pattern)))
      (for [c (range n-cols)]
        (let [pattern (clue->regex (normalize-clue (nth cols c) color->int))]
          (fd/regular (for [r (range n-rows)] [:cell r c]) pattern))))))

(defn puzzle->model
  "Build the full declarative rolling-stones model for a monochrome or colored Nonogram."
  [{:keys [rows cols colors] :as puzzle}]
  (let [n-colors (if colors (count colors) 1)]
    (concat (base-model (count rows) (count cols) n-colors)
            (clue-constraints puzzle))))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->board
  "Decode a rolling-stones FD solution map into an R x C 2D vector (`.` for empty,
   `X` for monochrome filled, or the palette color symbol for colored puzzles)."
  [{:keys [rows cols colors]} sol]
  (when sol
    (let [n-rows (count rows)
          n-cols (count cols)
          int->sym (if colors
                     (into {0 '.} (map-indexed (fn [i sym] [(inc i) sym]) colors))
                     {0 '. 1 'X})]
      (with-meta
        (mapv (fn [r]
                (mapv (fn [c] (int->sym (sol [:cell r c])))
                      (range n-cols)))
              (range n-rows))
        (meta sol)))))

(defn solve
  "Solve a Nonogram puzzle, returning a decoded 2D vector or nil if unsatisfiable."
  [puzzle & [opts]]
  (solution->board puzzle (fd/solve (puzzle->model puzzle) opts)))

(defn solutions
  "Return a lazy sequence of all valid Nonogram solutions."
  [puzzle & [opts]]
  (map #(solution->board puzzle %) (fd/solutions (puzzle->model puzzle) opts)))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a decoded Nonogram board as ASCII art."
  [solved-board]
  (when solved-board
    (str/join "\n"
              (for [row solved-board]
                (str/join " " (map str row))))))

;; ---------------------------------------------------------------------------
;; Sample instances & REPL walkthrough
;; ---------------------------------------------------------------------------

(def sample-puzzle
  {:rows [[1 1] [5] [5] [3] [1]]
   :cols [[2] [4] [4] [4] [2]]})

(def sample-colored-puzzle
  {:colors '[R B]
   :rows   '[[[2 R] [1 B]]
             [[1 R] [3 B]]
             [[1 B] [3 R]]
             [[1 R] [1 B] [1 R]]
             [[2 B] [1 R]]]
   :cols   '[[[2 R] [1 B]]
             [[1 R] [2 B] [1 B]]
             [[1 B] [3 R]]
             [[2 B] [1 R] [1 B]]
             [[2 R]]]})

(comment
  (solve sample-puzzle)
  ;; => [[. X . X .]
  ;;     [X X X X X]
  ;;     [X X X X X]
  ;;     [. X X X .]
  ;;     [. . X . .]]

  (println (format-solution (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1 (unique)
  )
