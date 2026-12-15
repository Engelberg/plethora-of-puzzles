(ns plethora-of-puzzles.puzzles.crossword
  "Crossword Fill modeled with extensional table constraints (`fd/table-in`).

  Rules:
  - Given a crossword grid of white letter cells (`-` or pre-filled letters `A..Z`)
    and black block cells (`#` represented as `X` in quoted Clojure vectors), plus a
    word list, fill every maximal horizontal (across) and vertical (down) run of
    length >= 2 with a valid word from the dictionary.
  - By default, all words used across the grid must be distinct (`:distinct-words? true`).

  Input representation (map):
    {:grid           '[[- - - X]    ; `-` = blank letter, `X` = black square,
                       [- X - -]    ; `A`..`Z` = optional pre-filled letter
                       [- - - -]
                       [X - - -]]
     :words          [\"CAT\" \"CAR\" \"ATE\" \"TEN\" ...]
     :distinct-words? true}         ; optional (default true)

  Decoded output (`solution->board` / `solve`):
    A 2D vector of the same dimensions with uppercase letter symbols (`A`..`Z`) in
    white cells and `X` in black squares.

  Example (5x5 symmetric mini-crossword with one pre-filled letter `R`):
    Input:
      {:grid  '[[- - - R -]
                [- X - X -]
                [- - - - -]
                [- X - X -]
                [- - - - -]]
       :words [\"STARE\" \"AGREE\" \"DESKS\" \"STAND\" \"ACRES\" \"EVENS\" ...]}

    Solved output:
      '[[S T A R E]
        [T X C X V]
        [A G R E E]
        [N X E X N]
        [D E S K S]]

  Modeling highlights:
  - Flagship showcase for `fd/table-in`: letters `A..Z` are mapped to integers `1..26`,
    each dictionary word becomes an integer tuple, and every across/down slot posts a
    single `(fd/table-in slot-vars allowed-tuples)` constraint.
  - Because `fd/table-in` projects column domains during preprocessing, impossible
    letters at slot intersections are pruned before search even begins."
  (:require [clojure.string :as str]
            [rolling-stones.core :refer [OR]]
            [rolling-stones.fd :as fd]))

(defn- black? [cell]
  (= cell 'X))

(defn- letter->int [ch]
  (let [c (Character/toUpperCase (char ch))]
    (inc (- (int c) (int \A)))))

(defn- int->letter-sym [n]
  (symbol (str (char (+ (int \A) (dec n))))))

(defn- word->tuple [w]
  (mapv letter->int w))

(defn- dimensions [grid]
  [(count grid) (count (first grid))])

(defn extract-slots
  "Extract all maximal horizontal (across) and vertical (down) runs of length >= 2
   from `grid`. Each slot is a vector of `[r c]` coordinates."
  [grid]
  (let [[rows cols] (dimensions grid)
        runs-along (fn [coords]
                     (->> coords
                          (partition-by (fn [[r c]] (black? (get-in grid [r c]))))
                          (remove (fn [seg] (black? (get-in grid (first seg)))))
                          (filter #(>= (count %) 2))
                          (map vec)))]
    (vec
      (concat
        (mapcat (fn [r] (runs-along (for [c (range cols)] [r c]))) (range rows))
        (mapcat (fn [c] (runs-along (for [r (range rows)] [r c]))) (range cols))))))

;; ---------------------------------------------------------------------------
;; Model construction: base letter domains & givens vs. dictionary table-in
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal Crossword cell domains for `grid`: every non-black cell takes a letter
   code in `1..26`, and any pre-filled letter symbols are pinned."
  [grid]
  (let [[rows cols] (dimensions grid)
        white-cells (for [r (range rows)
                          c (range cols)
                          :when (not (black? (get-in grid [r c])))]
                      [r c])]
    (concat
      [(fd/in-all (map (fn [[r c]] [:cell r c]) white-cells) 1 26)]
      (for [[r c] white-cells
            :let [v (get-in grid [r c])]
            :when (and (not= v '-) (not (black? v)))]
        (fd/= [:cell r c] (letter->int (first (name v))))))))

(defn dictionary-constraints
  "Instance-specific extensional `fd/table-in` constraints for every across/down slot,
   plus optional pairwise distinctness across slots of equal length."
  [grid words & [{:keys [distinct-words?] :or {distinct-words? true}}]]
  (let [slots       (extract-slots grid)
        by-len      (group-by count (distinct (map str/upper-case words)))
        table-cs    (for [slot slots
                          :let [vars   (mapv (fn [[r c]] [:cell r c]) slot)
                                tuples (mapv word->tuple (get by-len (count slot) []))]]
                      (fd/table-in vars tuples))
        distinct-cs (when distinct-words?
                      (for [[_ same-len-slots] (group-by count slots)
                            i (range (count same-len-slots))
                            j (range (inc i) (count same-len-slots))
                            :let [s1 (nth same-len-slots i)
                                  s2 (nth same-len-slots j)]]
                        (apply OR
                               (map (fn [[r1 c1] [r2 c2]]
                                      (fd/!= [:cell r1 c1] [:cell r2 c2]))
                                    s1 s2))))]
    (concat table-cs distinct-cs)))

(defn puzzle->model
  "Build the full declarative rolling-stones model for a Crossword Fill puzzle."
  [{:keys [grid words] :as puzzle}]
  (concat (base-model grid)
          (dictionary-constraints grid words puzzle)))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->board
  "Decode a rolling-stones FD solution map into a 2D vector of uppercase letter
   symbols and `X` black squares."
  [grid sol]
  (when sol
    (let [[rows cols] (dimensions grid)]
      (with-meta
        (mapv (fn [r]
                (mapv (fn [c]
                        (if (black? (get-in grid [r c]))
                          'X
                          (int->letter-sym (sol [:cell r c]))))
                      (range cols)))
              (range rows))
        (meta sol)))))

(defn solve
  "Solve a Crossword Fill puzzle, returning a decoded 2D vector or nil."
  [puzzle & [opts]]
  (solution->board (:grid puzzle) (fd/solve (puzzle->model puzzle) opts)))

(defn solutions
  "Return a lazy sequence of all valid Crossword Fill solutions."
  [puzzle & [opts]]
  (let [grid (:grid puzzle)]
    (map #(solution->board grid %) (fd/solutions (puzzle->model puzzle) opts))))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a filled Crossword grid as ASCII art (black squares shown as `#`)."
  [solved-board]
  (when solved-board
    (str/join "\n"
              (for [row solved-board]
                (str/join " " (map #(if (black? %) "#" (str %)) row))))))

;; ---------------------------------------------------------------------------
;; Sample instance & REPL walkthrough
;; ---------------------------------------------------------------------------

;; Classic 5x5 mini-crossword (6 intersecting 5-letter slots: 3 across, 3 down)
(def sample-puzzle
  {:grid  '[[- - - R -]
            [- X - X -]
            [- - - - -]
            [- X - X -]
            [- - - - -]]
   :words ["STARE" "AGREE" "DESKS" "STAND" "ACRES" "EVENS"
           "APPLE" "CRANE" "STONE" "BREAD" "WATER" "EARTH"
           "PLANT" "SMILE" "TIGER" "RIVER" "MUSIC" "FLAME"
           "CLOUD" "GRAPE" "PEARL" "BRAVE" "CHARM" "DELTA"
           "LEMON" "SWORD" "REBEL" "ALERT" "LATER" "STEAM"]})

(comment
  (solve sample-puzzle)
  ;; => [[S T A R E]
  ;;     [T X C X V]
  ;;     [A G R E E]
  ;;     [N X E X N]
  ;;     [D E S K S]]

  (println (format-solution (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1 (unique)
  )
