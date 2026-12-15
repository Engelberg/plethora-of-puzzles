(ns plethora-of-puzzles.puzzles.skyscrapers
  "Skyscrapers (Towers) modeled with `rolling-stones.fd`.

  Rules:
  - Fill an N x N grid with building heights 1..N so every row and column forms a
    Latin square (each height 1..N appears once per row and once per column).
  - Each clue along the top, bottom, left, or right edge specifies how many buildings
    are visible looking straight into that row/column from that side (taller buildings
    block all shorter buildings behind them).

  Input representation (map):
    {:top    [c0 c1 ...]   ; visibility clues looking down each column (nil or `-` if omitted)
     :bottom [c0 c1 ...]   ; visibility clues looking up each column
     :left   [r0 r1 ...]   ; visibility clues looking right along each row
     :right  [r0 r1 ...]   ; visibility clues looking left along each row
     :grid   ...}          ; optional N x N quoted 2D vector of interior givens (`-` = blank)
    At least one edge vector (or `:grid`) must be provided so grid size N can be inferred.

  Decoded output (`solution->board` / `solve`):
    An N x N 2D vector of integers `1..N`.

  Example (5x5):
    Input:                         Solved output:
      {:top    [1 2 4 3 2]            [[5 2 1 3 4]
       :bottom [4 2 1 2 2]             [4 5 3 2 1]
       :left   [1 2 4 3 3]             [1 3 2 4 5]
       :right  [2 4 1 2 2]}            [3 1 4 5 2]
                                       [2 4 5 1 3]]

  Modeling highlights:
  - Separates Latin-square `base-model` from `visibility-constraints`.
  - A building `line[i]` is visible from the front iff it strictly exceeds the
    running maximum of all preceding buildings:
      `(let [prev-maxes (butlast (reductions fd/max-of line))]
         (fd/= (fd/+ 1 (fd/sum (map fd/> (rest line) prev-maxes))) clue))`
    Because `fd/>` returns a reifiable Boolean that auto-promotes to `0/1` inside
    `fd/sum`, the entire visibility rule is expressed in three lines of Clojure."
  (:require [clojure.string :as str]
            [rolling-stones.fd :as fd]))

(defn- board-size [{:keys [top bottom left right grid]}]
  (or (some-> grid count)
      (some-> top count)
      (some-> bottom count)
      (some-> left count)
      (some-> right count)))

;; ---------------------------------------------------------------------------
;; Model construction: Latin-square base rules vs. visibility & interior clues
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal N x N Latin-square constraints for Skyscrapers: heights 1..N,
   distinct in every row and column."
  [n]
  (concat
    [(fd/in-all (for [r (range n) c (range n)] [:cell r c]) 1 n)]
    (for [r (range n)]
      (fd/all-different (for [c (range n)] [:cell r c])))
    (for [c (range n)]
      (fd/all-different (for [r (range n)] [:cell r c])))))

(defn visibility-constraint
  "Constrain the number of visible skyscrapers looking from the start of `line`
   (a sequence of FD cell variables) to equal `clue`."
  [line clue]
  (let [prev-maxes (butlast (reductions fd/max-of line))
        visible?   (map fd/> (rest line) prev-maxes)]
    (fd/= (fd/+ 1 (fd/sum visible?)) clue)))

(defn clue-constraints
  "Instance-specific edge visibility clues (`:top`, `:bottom`, `:left`, `:right`)
   and optional interior `:grid` givens."
  [{:keys [top bottom left right grid] :as puzzle}]
  (let [n (board-size puzzle)]
    (concat
      ;; Top clues (looking top -> bottom down column c)
      (for [c (range n)
            :let [clue (nth top c nil)]
            :when (integer? clue)]
        (visibility-constraint (for [r (range n)] [:cell r c]) clue))
      ;; Bottom clues (looking bottom -> top up column c)
      (for [c (range n)
            :let [clue (nth bottom c nil)]
            :when (integer? clue)]
        (visibility-constraint (for [r (range (dec n) -1 -1)] [:cell r c]) clue))
      ;; Left clues (looking left -> right across row r)
      (for [r (range n)
            :let [clue (nth left r nil)]
            :when (integer? clue)]
        (visibility-constraint (for [c (range n)] [:cell r c]) clue))
      ;; Right clues (looking right -> left across row r)
      (for [r (range n)
            :let [clue (nth right r nil)]
            :when (integer? clue)]
        (visibility-constraint (for [c (range (dec n) -1 -1)] [:cell r c]) clue))
      ;; Optional interior givens
      (when grid
        (for [r (range n)
              c (range n)
              :let [v (get-in grid [r c])]
              :when (integer? v)]
          (fd/= [:cell r c] v))))))

(defn puzzle->model
  "Build the full declarative rolling-stones model for a Skyscrapers puzzle."
  [puzzle]
  (concat (base-model (board-size puzzle))
          (clue-constraints puzzle)))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->board
  "Decode a rolling-stones FD solution map into an N x N 2D vector of heights."
  [n sol]
  (when sol
    (with-meta
      (mapv (fn [r]
              (mapv (fn [c] (sol [:cell r c]))
                    (range n)))
            (range n))
      (meta sol))))

(defn solve
  "Solve a Skyscrapers puzzle, returning an N x N 2D vector of integers or nil."
  [puzzle & [opts]]
  (solution->board (board-size puzzle) (fd/solve (puzzle->model puzzle) opts)))

(defn solutions
  "Return a lazy sequence of all valid Skyscrapers solutions."
  [puzzle & [opts]]
  (let [n (board-size puzzle)]
    (map #(solution->board n %) (fd/solutions (puzzle->model puzzle) opts))))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a Skyscrapers solution framed by its edge clues."
  [{:keys [top bottom left right]} solved-board]
  (when solved-board
    (let [n   (count solved-board)
          fmt (fn [v] (if (integer? v) (str v) " "))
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
  {:top    [1 2 4 3 2]
   :bottom [4 2 1 2 2]
   :left   [1 2 4 3 3]
   :right  [2 4 1 2 2]})

(comment
  (solve sample-puzzle)
  ;; => [[5 2 1 3 4]
  ;;     [4 5 3 2 1]
  ;;     [1 3 2 4 5]
  ;;     [3 1 4 5 2]
  ;;     [2 4 5 1 3]]

  (println (format-solution sample-puzzle (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1 (unique)
  )
