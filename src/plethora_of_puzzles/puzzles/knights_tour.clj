(ns plethora-of-puzzles.puzzles.knights-tour
  "Closed Knight's Tour modeled two ways in `rolling-stones.fd`: `fd/hcp` vs. `fd/circuit`.

  Rules:
  - Find a single closed tour of a chess knight on an `rows` x `cols` chessboard
    visiting every square **exactly once** and returning to the starting square.

  Input representation:
    `rows` and `cols` (e.g., `6 6` or `8 8`; closed knight's tours exist for all
    even `n >= 6` on `n x n` boards, as well as `5 x 6`, `6 x 8`, etc.).

  Decoded output (`solve`):
    An `rows` x `cols` 2D vector of visit step numbers `1..(rows*cols)` starting at
    `1` in square `[0 0]` (each consecutive step `k -> k+1`, and `N -> 1`, is a legal
    knight's move).

  Example (6x6 closed Knight's Tour):
    (solve 6 6) =>
      [[ 1 16  7 26  9 14]
       [ 6 25  2 15 20 27]
       ...]

  Modeling highlights — Two Comparable Global Constraints:
  1. **Graph edge model (`hcp->model`, default):**
     - `(fd/hcp (knight-edges rows cols) {:spanning true})` — a single line!
  2. **CP successor-variable model (`circuit->model`):**
     - One FD variable `[:succ i]` per square `i`, restricted to its legal knight-move
       neighbor indices via `(fd/in [:succ i] nbr-set)`, plus `(fd/circuit succ-vars)`!
     - Because each square has at most 8 legal knight moves, every successor variable
       has a tiny sparse domain of size 2..8."
  (:require [clojure.string :as str]
            [rolling-stones.fd :as fd]))

(def ^:private knight-deltas
  [[-2 -1] [-2 1] [-1 -2] [-1 2] [1 -2] [1 2] [2 -1] [2 1]])

(defn knight-neighbors
  "All legal knight-move target coordinates `[nr nc]` from `[r c]` on a `rows` x `cols` board."
  [rows cols [r c]]
  (for [[dr dc] knight-deltas
        :let [nr (+ r dr) nc (+ c dc)]
        :when (and (<= 0 nr (dec rows))
                   (<= 0 nc (dec cols)))]
    [nr nc]))

(defn knight-edges
  "All canonical undirected knight-move edges `[[r1 c1] [r2 c2]]` on a `rows` x `cols` board."
  [rows cols]
  (vec
    (for [r (range rows)
          c (range cols)
          :let [u [r c]]
          v (knight-neighbors rows cols u)
          :when (neg? (compare u v))]
      [u v])))

;; ---------------------------------------------------------------------------
;; Formulation 1: Undirected `fd/hcp {:spanning true}`
;; ---------------------------------------------------------------------------

(defn hcp->model
  "Graph-based closed Knight's Tour using `fd/hcp {:spanning true}`."
  [rows cols]
  [(fd/hcp (knight-edges rows cols) {:spanning true})])

;; ---------------------------------------------------------------------------
;; Formulation 2: Successor-variable `fd/circuit`
;; ---------------------------------------------------------------------------

(defn circuit->model
  "Classic CP successor-variable closed Knight's Tour using `fd/circuit`.
   Each square `idx = r*cols + c` has a sparse domain of its legal knight-move targets."
  [rows cols]
  (let [n (* rows cols)
        pos->idx (fn [[r c]] (+ (* r cols) c))
        succ-vars (mapv (fn [i] [:succ i]) (range n))]
    (conj
      (vec
        (for [r (range rows)
              c (range cols)
              :let [i    (pos->idx [r c])
                    nbrs (set (map pos->idx (knight-neighbors rows cols [r c])))]]
          (fd/in [:succ i] nbrs)))
      (fd/circuit succ-vars))))

(defn puzzle->model
  "Build the declarative rolling-stones model for a `rows` x `cols` closed Knight's Tour.
   Pass `{:formulation :hcp | :circuit}` (defaults to `:hcp`)."
  [rows cols & [{:keys [formulation] :or {formulation :hcp}}]]
  (case formulation
    :hcp     (hcp->model rows cols)
    :circuit (circuit->model rows cols)))

;; ---------------------------------------------------------------------------
;; Solving & decoding into a 1..N visit-order board
;; ---------------------------------------------------------------------------

(defn- edges->tour-board
  "Walk the single cycle of undirected `edges` starting at `[0 0]` to produce a 1..N grid."
  [rows cols edges]
  (let [adj (reduce (fn [m [u v]]
                      (-> m (update u (fnil conj []) v)
                            (update v (fnil conj []) u)))
                    {}
                    edges)
        n   (* rows cols)
        order (loop [cur [0 0] prev nil acc []]
                (if (= (count acc) n)
                  acc
                  (let [nxt (first (remove #{prev} (adj cur)))]
                    (recur nxt cur (conj acc cur)))))
        step-map (into {} (map-indexed (fn [i p] [p (inc i)]) order))]
    (mapv (fn [r] (mapv (fn [c] (step-map [r c])) (range cols))) (range rows))))

(defn- circuit->tour-board
  "Walk successor variables `[:succ 0..(N-1)]` starting at index 0 to produce a 1..N grid."
  [rows cols sol]
  (let [n (* rows cols)
        order (loop [cur 0 acc []]
                (if (= (count acc) n)
                  acc
                  (recur (sol [:succ cur]) (conj acc cur))))
        step-map (into {} (map-indexed (fn [i idx] [idx (inc i)]) order))]
    (mapv (fn [r] (mapv (fn [c] (step-map (+ (* r cols) c))) (range cols))) (range rows))))

(defn solution->board
  "Decode an `:hcp` or `:circuit` solution map into a `rows` x `cols` step-order grid."
  [rows cols formulation sol]
  (when sol
    (with-meta
      (case formulation
        :hcp     (edges->tour-board rows cols (:edges (fd/subgraph sol)))
        :circuit (circuit->tour-board rows cols sol))
      (meta sol))))

(defn solve
  "Find a closed Knight's Tour on a `rows` x `cols` board, returning a 1..N grid or nil."
  [rows cols & [opts]]
  (let [formulation (or (:formulation opts) :hcp)
        solver-opts (dissoc opts :formulation)]
    (solution->board rows cols formulation
                     (fd/solve (puzzle->model rows cols {:formulation formulation}) solver-opts))))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a Knight's Tour step-order board with aligned columns."
  [solved-board]
  (when solved-board
    (let [n     (* (count solved-board) (count (first solved-board)))
          width (count (str n))]
      (str/join "\n"
                (for [row solved-board]
                  (str/join " " (map #(format (str "%" width "d") %) row)))))))

;; ---------------------------------------------------------------------------
;; REPL walkthrough
;; ---------------------------------------------------------------------------

(comment
  (println (format-solution (solve 6 6)))
  (println (format-solution (solve 6 6 {:formulation :circuit})))
  (println (format-solution (solve 8 8)))
  )
