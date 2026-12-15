(ns plethora-of-puzzles.puzzles.zebra
  "Zebra Puzzle (Einstein's Riddle) and Logic Grid Puzzles modeled with `rolling-stones.fd`.

  Rules (classic Life International 1962 Zebra Puzzle):
  - Five houses in a row (positions 1..5, left to right) each have a distinct
    nationality, house color, beverage, cigarette brand, and pet.
  - Given 14 relational clues (same house, immediately right of, next to, fixed house),
    determine the complete assignment — including who drinks water and who owns the zebra.

  Input representation (`puzzle` map):
    {:positions       5
     :categories      {:nationality [:englishman :spaniard :ukrainian :norwegian :japanese]
                       :color       [:red :green :ivory :yellow :blue]
                       ...}
     :dual-viewpoint? false  ; optional: set true when clues reference `[:at category pos]`
     :clues           [(fd/= :englishman :red)
                       (fd/= :green (fd/+ :ivory 1))
                       (fd/= (fd/abs (fd/- :chesterfields :fox)) 1)
                       ...]}

  Decoded output (`solution->table` / `solve`):
    A vector of maps (ordered by position 1..N) showing every attribute at each slot:
      [{:position 1, :nationality :norwegian, :color :yellow, :drink :water,        :smoke :kools,         :pet :fox}
       {:position 2, :nationality :ukrainian, :color :blue,   :drink :tea,          :smoke :chesterfields, :pet :horse}
       {:position 3, :nationality :englishman,:color :red,    :drink :milk,         :smoke :old-gold,      :pet :snails}
       {:position 4, :nationality :spaniard,  :color :ivory,  :drink :orange-juice, :smoke :lucky-strike,  :pet :dog}
       {:position 5, :nationality :japanese,  :color :green,  :drink :coffee,       :smoke :parliaments,   :pet :zebra}]

  Modeling highlights:
  - **Single-viewpoint modeling (`base-model`, default):** For puzzles like classic
    Zebra and Einstein's Riddle where every clue relates items by their position,
    declaring each attribute value in `1..N` with `fd/all-different` per category is
    minimal and exact (25 FD vars, 0 PB constraints).
  - **When `fd/assignment` channeling actually helps (`{:dual-viewpoint? true}`):**
    If clues ALSO index by position — for example, 'the runner who finished 1st is
    younger than the runner who finished 4th' (`(fd/< (fd/nth ages [:at :runner 1] {:base 1}) ...)`) —
    channeling inverse variables `[:at category pos]` via `(fd/assignment items inv-vars {:base 1})`
    lets you express both item-indexed and position-indexed clues directly. See
    `race-ages-puzzle` below for a concrete example."
  (:require [clojure.string :as str]
            [rolling-stones.fd :as fd]))

;; ---------------------------------------------------------------------------
;; Model construction: single-viewpoint all-different vs. optional dual channeling
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal logic-grid constraints for `positions` slots and a `categories` map
   `{cat-key [item1 item2 ...]}`.
   - Default: each item variable lies in `1..positions` with `fd/all-different` per category.
   - With `{:dual-viewpoint? true}`: also declares inverse variables `[:at cat-key pos]`
     (1-based index into the category's item vector) channeled via `fd/assignment`."
  [positions categories & [{:keys [dual-viewpoint?]}]]
  (mapcat
    (fn [[cat items]]
      (if dual-viewpoint?
        (let [inv-vars (mapv (fn [pos] [:at cat pos]) (range 1 (inc positions)))]
          [(fd/in-all items 1 positions)
           (fd/in-all inv-vars 1 positions)
           (fd/assignment items inv-vars {:base 1})])
        [(fd/in-all items 1 positions)
         (fd/all-different items)]))
    categories))

(defn puzzle->model
  "Build the full declarative rolling-stones model for a logic-grid puzzle map."
  [{:keys [positions categories clues] :as puzzle}]
  (concat (base-model positions categories puzzle)
          clues))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->table
  "Decode a rolling-stones FD solution map into a vector of position maps ordered 1..N."
  [{:keys [positions categories]} sol]
  (when sol
    (let [pos->item (into {}
                          (for [[cat items] categories]
                            [cat (into {} (map (fn [item] [(sol item) item]) items))]))]
      (with-meta
        (mapv (fn [pos]
                (into {:position pos}
                      (for [cat (keys categories)]
                        [cat (get-in pos->item [cat pos])])))
              (range 1 (inc positions)))
        (meta sol)))))

(defn solve
  "Solve a logic-grid puzzle, returning a vector of per-position attribute maps or nil."
  [puzzle & [opts]]
  (solution->table puzzle (fd/solve (puzzle->model puzzle) opts)))

(defn solutions
  "Return a lazy sequence of all valid logic-grid solutions."
  [puzzle & [opts]]
  (map #(solution->table puzzle %) (fd/solutions (puzzle->model puzzle) opts)))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a decoded logic-grid table with aligned columns."
  [table]
  (when table
    (let [cols (into [:position] (remove #{:position} (keys (first table))))
          cell-str (fn [v] (if (keyword? v) (name v) (str v)))
          widths (mapv (fn [k]
                         (apply max (count (name k))
                                (map #(count (cell-str (get % k))) table)))
                       cols)
          fmt-row (fn [vals]
                    (str/join " | "
                              (map (fn [s w] (format (str "%-" w "s") s)) vals widths)))
          header (fmt-row (map name cols))
          rule   (str/join "-+-" (map #(apply str (repeat % "-")) widths))]
      (str/join "\n"
                (concat [header rule]
                        (map (fn [row] (fmt-row (map #(cell-str (get row %)) cols)))
                             table))))))

;; ---------------------------------------------------------------------------
;; Classic Sample Instances
;; ---------------------------------------------------------------------------

(def classic-zebra
  "The famous 1962 Life International Zebra Puzzle (Who drinks water? Who owns the zebra?)."
  {:positions 5
   :categories {:nationality [:englishman :spaniard :ukrainian :norwegian :japanese]
                :color       [:red :green :ivory :yellow :blue]
                :drink       [:coffee :tea :milk :orange-juice :water]
                :smoke       [:old-gold :kools :chesterfields :lucky-strike :parliaments]
                :pet         [:dog :snails :fox :horse :zebra]}
   :clues [(fd/= :englishman :red)
           (fd/= :spaniard :dog)
           (fd/= :coffee :green)
           (fd/= :ukrainian :tea)
           (fd/= :green (fd/+ :ivory 1))
           (fd/= :old-gold :snails)
           (fd/= :kools :yellow)
           (fd/= :milk 3)
           (fd/= :norwegian 1)
           (fd/= (fd/abs (fd/- :chesterfields :fox)) 1)
           (fd/= (fd/abs (fd/- :kools :horse)) 1)
           (fd/= :lucky-strike :orange-juice)
           (fd/= :japanese :parliaments)
           (fd/= (fd/abs (fd/- :norwegian :blue)) 1)]})

(def einsteins-riddle
  "Einstein's Riddle ('Who keeps the fish?')."
  {:positions 5
   :categories {:nationality [:brit :swede :dane :norwegian :german]
                :color       [:red :green :white :yellow :blue]
                :drink       [:tea :coffee :milk :beer :water]
                :smoke       [:pall-mall :dunhill :blends :bluemaster :prince]
                :pet         [:dogs :birds :cats :horses :fish]}
   :clues [(fd/= :brit :red)
           (fd/= :swede :dogs)
           (fd/= :dane :tea)
           (fd/= :white (fd/+ :green 1))
           (fd/= :green :coffee)
           (fd/= :pall-mall :birds)
           (fd/= :yellow :dunhill)
           (fd/= :milk 3)
           (fd/= :norwegian 1)
           (fd/= (fd/abs (fd/- :blends :cats)) 1)
           (fd/= (fd/abs (fd/- :horses :dunhill)) 1)
           (fd/= :bluemaster :beer)
           (fd/= :german :prince)
           (fd/= (fd/abs (fd/- :norwegian :blue)) 1)
           (fd/= (fd/abs (fd/- :blends :water)) 1)]})

(def race-ages-puzzle
  "A 4-runner race puzzle where clues genuinely need BOTH viewpoints (`fd/assignment`):
   - Runners' known ages (in order [:alice :bob :carol :dave]): [28 22 35 25].
   - Primary viewpoint (`:alice`, `:bob`, ...) gives each runner's finishing place 1..4.
   - Inverse viewpoint (`[:at :runner place]`) gives which runner (1..4) finished in `place`,
     letting position-indexed clues look up ages directly via `fd/nth`!"
  (let [ages [28 22 35 25]
        age-at (fn [place] (fd/nth ages [:at :runner place] {:base 1}))]
    {:positions       4
     :dual-viewpoint? true
     :categories      {:runner [:alice :bob :carol :dave]
                       :jersey [:red :blue :green :gold]}
     :clues [;; Primary viewpoint clues (item -> place)
             (fd/< :bob :alice)                        ; Bob finished ahead of Alice
             (fd/= :carol :green)                      ; Carol wore green
             (fd/= (fd/abs (fd/- :dave :red)) 1)       ; Dave finished adjacent to the red jersey
             (fd/= :gold 1)                            ; Gold jersey won 1st place
             ;; Inverse viewpoint clues (place -> runner -> age via fd/nth + fd/assignment!)
             (fd/< (age-at 1) (age-at 2))              ; 1st place is younger than 2nd place
             (fd/< (age-at 2) (age-at 3))              ; 2nd place is younger than 3rd place
             (fd/< (age-at 3) (age-at 4))]}))          ; Runners finished strictly youngest to oldest!

(comment
  (println (format-solution (solve classic-zebra)))
  (count (solutions classic-zebra))    ; => 1 (Norwegian drinks water, Japanese owns zebra)

  (println (format-solution (solve einsteins-riddle)))
  (count (solutions einsteins-riddle)) ; => 1 (German keeps the fish)

  (println (format-solution (solve race-ages-puzzle)))
  (count (solutions race-ages-puzzle)) ; => 1 (Bob 1st/gold, Dave 2nd/blue, Alice 3rd/red, Carol 4th/green)
  )
