(ns plethora-of-puzzles.puzzles.abc-view
  "ABC View (Easy as ABC / End View) modeled with `rolling-stones.fd`.

  Rules:
  - Fill an N x N grid using a set of K distinct letters (e.g. `A`, `B`, `C`, encoded
    internally as `1..K`) and empty cells (encoded as `0`, with `N - K` empty cells
    per row and per column).
  - Every row and every column contains each of the K letters **exactly once** (and
    `0` repeats `N - K` times).
  - Edge clues along `:top`, `:bottom`, `:left`, and `:right` give the **first
    non-empty letter** seen when looking into that row or column from that edge.

  Input representation (map):
    {:size    N                 ; grid dimension N x N
     :letters '[A B C]          ; ordered sequence of K letter symbols (defaults to A..K)
     :top     '[A - B - -]      ; first visible letter from top edge (`-` or nil = no clue)
     :bottom  '[...]
     :left    '[...]
     :right   '[...]
     :grid    ...}              ; optional N x N quoted 2D vector of interior givens

  Decoded output (`solution->board` / `solve`):
    An N x N 2D vector where empty cells are `.` and filled cells hold their letter
    symbol (e.g., `A`, `B`, `C`).

  Example (5x5, letters A..C):
    Input:                               Solved output:
      {:size    5                          '[[B . . A C]
       :letters '[A B C]                     [C . . B A]
       :top     '[B A B A C]                 [. A B C .]
       :bottom  '[A C A C B]                 [A B C . .]
       :left    '[B C A A C]                 [. C A . B]]
       :right   '[C A C C B]}

  Modeling highlights:
  - Textbook showcase for `fd/all-different-except-0` paired with `fd/count` (enforcing
    exactly `N - K` zeros per row/column so all `K` letters appear once each).
  - First-non-zero edge visibility is cleanly expressed with `OR` + `AND` over only
    the first `N - K + 1` positions (since at most `N - K` cells can be empty before
    the first letter)."
  (:require [clojure.string :as str]
            [rolling-stones.core :refer [AND OR]]
            [rolling-stones.fd :as fd]))

(defn- letter->int-map [letters]
  (into {} (map-indexed (fn [i sym] [sym (inc i)]) letters)))

(defn- int->letter-map [letters]
  (into {0 '.} (map-indexed (fn [i sym] [(inc i) sym]) letters)))

;; ---------------------------------------------------------------------------
;; Model construction: base row/col rules vs. edge-view & interior clues
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal ABC View rules for an N x N board with K letters (1..K) and `N - K`
   empty cells (0) per row and column."
  [n k]
  (let [empties (- n k)]
    (concat
      [(fd/in-all (for [r (range n) c (range n)] [:cell r c]) 0 k)]
      ;; Each row has 1..K once and `empties` zeros
      (mapcat (fn [r]
                (let [row-vars (for [c (range n)] [:cell r c])]
                  [(fd/all-different-except-0 row-vars)
                   (fd/count row-vars 0 empties)]))
              (range n))
      ;; Each column has 1..K once and `empties` zeros
      (mapcat (fn [c]
                (let [col-vars (for [r (range n)] [:cell r c])]
                  [(fd/all-different-except-0 col-vars)
                   (fd/count col-vars 0 empties)]))
              (range n)))))

(defn first-visible-constraint
  "Constrain the first non-zero cell along `line` (of length n, with `empties` zeros)
   to equal integer `val`."
  [line empties val]
  (let [line (vec line)]
    (apply OR
           (for [i (range (inc empties))]
             (apply AND
                    (fd/= (line i) val)
                    (for [j (range i)]
                      (fd/= (line j) 0)))))))

(defn clue-constraints
  "Instance-specific edge visibility clues and optional interior cell givens."
  [{:keys [size letters top bottom left right grid]}]
  (let [n       size
        k       (count letters)
        empties (- n k)
        l->i    (letter->int-map letters)]
    (concat
      ;; Top edge (looking down col c)
      (for [c (range n)
            :let [v (l->i (nth top c nil))]
            :when v]
        (first-visible-constraint (for [r (range n)] [:cell r c]) empties v))
      ;; Bottom edge (looking up col c)
      (for [c (range n)
            :let [v (l->i (nth bottom c nil))]
            :when v]
        (first-visible-constraint (for [r (range (dec n) -1 -1)] [:cell r c]) empties v))
      ;; Left edge (looking right along row r)
      (for [r (range n)
            :let [v (l->i (nth left r nil))]
            :when v]
        (first-visible-constraint (for [c (range n)] [:cell r c]) empties v))
      ;; Right edge (looking left along row r)
      (for [r (range n)
            :let [v (l->i (nth right r nil))]
            :when v]
        (first-visible-constraint (for [c (range (dec n) -1 -1)] [:cell r c]) empties v))
      ;; Optional interior givens (`.` = forced empty, letter = forced letter)
      (when grid
        (for [r (range n)
              c (range n)
              :let [cell (get-in grid [r c])]
              :when (or (= cell '.) (contains? l->i cell))]
          (fd/= [:cell r c] (if (= cell '.) 0 (l->i cell))))))))

(defn puzzle->model
  "Build the full declarative rolling-stones model for an ABC View puzzle map."
  [{:keys [size letters] :as puzzle}]
  (concat (base-model size (count letters))
          (clue-constraints puzzle)))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->board
  "Decode a rolling-stones FD solution map into an N x N 2D vector of letter symbols
   and `.` for empty cells."
  [size letters sol]
  (when sol
    (let [i->l (int->letter-map letters)]
      (with-meta
        (mapv (fn [r]
                (mapv (fn [c] (i->l (sol [:cell r c])))
                      (range size)))
              (range size))
        (meta sol)))))

(defn solve
  "Solve an ABC View puzzle, returning an N x N 2D vector of letters/`.`, or nil."
  [puzzle & [opts]]
  (solution->board (:size puzzle)
                   (:letters puzzle)
                   (fd/solve (puzzle->model puzzle) opts)))

(defn solutions
  "Return a lazy sequence of all valid ABC View solutions."
  [puzzle & [opts]]
  (let [{:keys [size letters]} puzzle]
    (map #(solution->board size letters %)
         (fd/solutions (puzzle->model puzzle) opts))))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a decoded ABC View grid framed by its edge clues."
  [{:keys [top bottom left right]} solved-board]
  (when solved-board
    (let [n   (count solved-board)
          fmt (fn [v] (if (and (some? v) (not= v '-)) (str v) " "))
          top-line    (when top (str "    " (str/join " " (map fmt top))))
          sep-line    (str "  +-" (apply str (repeat (dec (* 2 n)) "-")) "-+")
          mid-lines   (for [r (range n)]
                        (str (fmt (nth left r nil))
                             " | "
                             (str/join " " (map str (nth solved-board r)))
                             " | "
                             (fmt (nth right r nil))))
          bottom-line (when bottom (str "    " (str/join " " (map fmt bottom))))]
      (str/join "\n" (remove nil? (concat [top-line sep-line] mid-lines [sep-line bottom-line]))))))

;; ---------------------------------------------------------------------------
;; Sample instance & REPL walkthrough
;; ---------------------------------------------------------------------------

(def sample-puzzle
  {:size    5
   :letters '[A B C]
   :top     '[B A B A C]
   :bottom  '[A C A C B]
   :left    '[B C A A C]
   :right   '[C A C C B]})

(comment
  (solve sample-puzzle)
  ;; => [[B . . A C]
  ;;     [C . . B A]
  ;;     [. A B C .]
  ;;     [A B C . .]
  ;;     [. C A . B]]

  (println (format-solution sample-puzzle (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1 (unique)
  )
