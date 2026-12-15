(ns plethora-of-puzzles.puzzles.pipes
  "Pipes (Net / Network) modeled directly with `fd/tree {:spanning true}`.

  Rules:
  - Each cell in an R x C grid contains a rotatable pipe tile of one of 5 shapes:
      - `:end`      (degree 1: 1 arm — N, E, S, or W)
      - `:straight` (degree 2 opposite: N-S or E-W)
      - `:corner`   (degree 2 bent: N-E, E-S, S-W, or W-N)
      - `:tee`      (degree 3: missing one of N, E, S, or W)
      - `:cross`    (degree 4: all four arms N, E, S, W)
  - Rotate the tiles in place (without moving them) so that:
    1. Every arm matches an arm of the adjacent tile (no loose ends pointing into a
       border or into a neighbor's wall).
    2. All cells are connected into a **single spanning tree** (connected and loop-free).

  Input representation (`tile-grid`):
    An R x C quoted 2D vector of tile keywords (`:end`, `:straight`, `:corner`, `:tee`, `:cross`)
    — or short symbols (`E`, `I`, `L`, `T`, `X` for end, straight, corner, tee, cross).

  Decoded output (`solution->board` / `solve`):
    An R x C 2D vector of direction sets (subsets of `#{:N :S :E :W}`) showing the
    exact active pipe arms of every cell, with `format-solution` rendering box-drawing
    pipe connections.

  Example (4x4):
    Input:                Rendered (`format-solution`):
      '[[E I T L]           ╶─┬┐
        [E T L E]           ╶┬┘╵
        [L X I E]           ┌┼─╴
        [E L I E]]          ╵└─╴

    Decoded (`solution->board`):
      [[#{:E}    #{:E :W}       #{:E :S :W} #{:S :W}]
       [#{:E}    #{:E :S :W}    #{:N :W}    #{:N}]
       [#{:E :S} #{:N :E :S :W} #{:E :W}    #{:W}]
       [#{:N}    #{:N :E}       #{:E :W}    #{:W}]]

  Modeling highlights:
  - Showcases **`fd/tree {:spanning true}`**: `base-model` enforces that the selected
    grid edges form a spanning tree covering every cell.
  - Because `fd/tree` already guarantees edge consistency between neighbors, each tile
    simply constrains its 4 incident grid edges to match one of its valid rotations
    (e.g., `:straight` => `(XOR (AND N S (! E) (! W)) (AND E W (! N) (! S)))`)!"
  (:require [clojure.string :as str]
            [rolling-stones.core :refer [! AND OR exactly]]
            [rolling-stones.fd :as fd]))

(defn- dimensions [tile-grid]
  [(count tile-grid) (count (first tile-grid))])

(defn- normalize-tile [t]
  (case t
    (:end E)      :end
    (:straight I) :straight
    (:corner L)   :corner
    (:tee T)      :tee
    (:cross X)    :cross
    (throw (ex-info (str "Unknown Pipes tile type: " t) {:tile t}))))

(defn- grid-edges [rows cols]
  (vec
    (concat
      (for [r (range rows) c (range (dec cols))] [[r c] [r (inc c)]])
      (for [r (range (dec rows)) c (range cols)] [[r c] [(inc r) c]]))))

(defn- incident-edge
  "Return the canonical edge var for the arm leaving `(r, c)` in direction `dir`,
   or `false` if that direction points off the board."
  [rows cols r c dir]
  (let [[dr dc] (case dir :N [-1 0] :S [1 0] :W [0 -1] :E [0 1])
        nr (+ r dr) nc (+ c dc)]
    (if (and (<= 0 nr (dec rows)) (<= 0 nc (dec cols)))
      (if (neg? (compare [r c] [nr nc]))
        [[r c] [nr nc]]
        [[nr nc] [r c]])
      false)))

(def ^:private tile-rotations
  {:end      [#{:N} #{:E} #{:S} #{:W}]
   :straight [#{:N :S} #{:E :W}]
   :corner   [#{:N :E} #{:E :S} #{:S :W} #{:W :N}]
   :tee      [#{:N :E :W} #{:N :E :S} #{:E :S :W} #{:S :W :N}]
   :cross    [#{:N :E :S :W}]})

;; ---------------------------------------------------------------------------
;; Model construction: spanning tree (`base-model`) vs. tile shape constraints
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal Pipes rule on a `rows` x `cols` board (independent of tile shapes):
   all cells are joined by a single spanning tree (`fd/tree {:spanning true}`)."
  [rows cols]
  [(fd/tree (grid-edges rows cols) {:spanning true})])

(defn tile-constraints
  "Instance-specific constraints forcing each cell's incident edges to match one
   valid rotation of its pipe tile."
  [tile-grid]
  (let [[rows cols] (dimensions tile-grid)
        dirs [:N :E :S :W]]
    (for [r (range rows)
          c (range cols)
          :let [shape (normalize-tile (get-in tile-grid [r c]))
                arm-map (into {} (map (fn [d] [d (incident-edge rows cols r c d)]) dirs))
                ;; Keep only rotations whose required arms are all on-board
                valid-rots (filter (fn [rot] (every? #(not (false? (arm-map %))) rot))
                                   (tile-rotations shape))]]
      (apply OR
             (for [rot valid-rots]
               (apply AND
                      (for [d dirs
                            :let [ev (arm-map d)]
                            :when (not (false? ev))]
                        (if (contains? rot d) ev (! ev)))))))))

(defn puzzle->model
  "Build the full declarative rolling-stones model for a Pipes tile grid."
  [tile-grid]
  (let [[rows cols] (dimensions tile-grid)]
    (concat (base-model rows cols)
            (tile-constraints tile-grid))))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->board
  "Decode a rolling-stones FD solution map into an R x C 2D vector of active
   arm direction sets (e.g., `#{:N :E}`)."
  [tile-grid sol]
  (when sol
    (let [[rows cols] (dimensions tile-grid)
          edges (set (:edges (fd/subgraph sol)))]
      (with-meta
        (mapv (fn [r]
                (mapv (fn [c]
                        (into #{}
                              (filter (fn [d]
                                        (let [ev (incident-edge rows cols r c d)]
                                          (and (not (false? ev)) (contains? edges ev)))))
                              [:N :E :S :W]))
                      (range cols)))
              (range rows))
        (meta sol)))))

(defn solve
  "Solve a Pipes puzzle, returning an R x C 2D vector of arm sets or nil."
  [tile-grid & [opts]]
  (solution->board tile-grid (fd/solve (puzzle->model tile-grid) opts)))

(defn solutions
  "Return a lazy sequence of all valid Pipes solutions."
  [tile-grid & [opts]]
  (map #(solution->board tile-grid %) (fd/solutions (puzzle->model tile-grid) opts)))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(def ^:private arms->glyph
  {#{:N}          "╵"
   #{:S}          "╷"
   #{:E}          "╶"
   #{:W}          "╴"
   #{:N :S}       "│"
   #{:E :W}       "─"
   #{:N :E}       "└"
   #{:E :S}       "┌"
   #{:S :W}       "┐"
   #{:W :N}       "┘"
   #{:N :E :S}    "├"
   #{:N :W :S}    "┤"
   #{:E :S :W}    "┬"
   #{:N :E :W}    "┴"
   #{:N :E :S :W} "┼"})

(defn format-solution
  "Render a decoded Pipes board using Unicode box-drawing characters."
  [solved-board]
  (when solved-board
    (str/join "\n"
              (for [row solved-board]
                (apply str (map #(get arms->glyph % "?") row))))))

;; ---------------------------------------------------------------------------
;; Sample instance & REPL walkthrough
;; ---------------------------------------------------------------------------

;; 4x4 Pipes board using compact tile symbols: E=end, I=straight, L=corner, T=tee, X=cross
(def sample-puzzle
  '[[E I T L]
    [E T L E]
    [L X I E]
    [E L I E]])

(comment
  (println (format-solution (solve sample-puzzle)))
  (count (solutions sample-puzzle)) ; => 1 (unique)
  )
