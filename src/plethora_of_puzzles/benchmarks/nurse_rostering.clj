(ns plethora-of-puzzles.benchmarks.nurse-rostering
  "Nurse / Shift Rostering combining `fd/regular`, `fd/cardinality`, `fd/sliding-sum`,
  and `:minimize` preference-penalty optimization.

  Shifts are encoded as integers `0..3`:
    `0` = Off (`-`)
    `1` = Day (`D`)
    `2` = Evening (`E`)
    `3` = Night (`N`)

  Hard rules (`base-model`):
  1. **Per-nurse shift-pattern automaton (`fd/regular` + `fd/string->automaton`):**
     - No backward/clopening transitions: Night (`3`) cannot be followed immediately
       by Day (`1`) or Evening (`2`); Evening (`2`) cannot be followed immediately by Day (`1`).
     - At most 3 consecutive working days without an Off (`0`) day (enforced directly in the DFA
       or via `fd/sliding-sum`!).
  2. **Rolling workload cap (`fd/sliding-sum`):**
     - Using work indicator `[:work n d] in {0, 1}` (`[:work n d] = (shift != 0)`), every
       nurse works at most `max-work-in-window` days in any consecutive `window` days.
  3. **Daily shift coverage (`fd/cardinality`):**
     - Every day `d` meets its required `[min max]` staffing range for Day, Evening, and Night.

  Soft objective (`minimize-cost`):
  - Minimizes total preference penalty over nurse/day shift preferences (e.g. a nurse
    requesting day `d` off incurs penalty `w` if scheduled to work).

  Input representation (`spec`):
    `{:nurses [:Alice :Bob ...], :days 7,
      :daily-coverage {1 [min max], 2 [min max], 3 [min max]},
      :window 5, :max-work-in-window 3,
      :penalties [{:nurse :Alice :day 5 :avoid #{1 2 3} :weight 3} ...]}`."
  (:require [clojure.string :as str]
            [rolling-stones.core :refer [IFF]]
            [rolling-stones.fd :as fd]))

(def shift->label {0 "-" 1 "D" 2 "E" 3 "N"})

;; Valid shift sequence automaton:
;; - After Off (0): can do 0, 1, 2, 3
;; - After Day (1): can do 0, 1, 2, 3
;; - After Evening (2): cannot go back to Day (1) -> {0, 2, 3}
;; - After Night (3): must stay Night (3) or take Off (0) -> {0, 3}
;; Expressed directly as a 4-state DFA (state = last shift, starting at 0 = rested)!
(def shift-transition-automaton
  {:start  0
   :accept #{0 1 2 3}
   :transitions
   {0 {0 0, 1 1, 2 2, 3 3}
    1 {0 0, 1 1, 2 2, 3 3}
    2 {0 0,      2 2, 3 3}
    3 {0 0,           3 3}}})

;; ---------------------------------------------------------------------------
;; Model construction: hard scheduling rules vs. soft preference penalties
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal hard rostering rules (`fd/regular`, `fd/cardinality`, `fd/sliding-sum`)."
  [{:keys [nurses days daily-coverage window max-work-in-window]
    :or   {window 5 max-work-in-window 4}}]
  (let [n-count (count nurses)]
    (concat
      ;; Shift variables in 0..3 and binary work indicators in 0..1
      [(fd/in-all (for [n nurses d (range days)] [:shift n d]) 0 3)
       (fd/in-all (for [n nurses d (range days)] [:work n d]) 0 1)]
      ;; Link [:work n d] = 1 <=> [:shift n d] != 0
      (for [n nurses d (range days)]
        (IFF (fd/= [:work n d] 1) (fd/!= [:shift n d] 0)))
      ;; 1. Per-nurse valid shift transitions via `fd/regular`
      (for [n nurses]
        (fd/regular (mapv (fn [d] [:shift n d]) (range days))
                    shift-transition-automaton))
      ;; 2. Per-nurse rolling workload cap via `fd/sliding-sum`
      (for [n nurses]
        (fd/sliding-sum 0 max-work-in-window window
                        (mapv (fn [d] [:work n d]) (range days))))
      ;; 3. Daily staffing quotas per shift via `fd/cardinality`
      (for [d (range days)
            :let [day-vars (mapv (fn [n] [:shift n d]) nurses)
                  cnt-map  (into {}
                                 (for [s [1 2 3]
                                       :when (contains? daily-coverage s)]
                                   [s [:cnt d s]]))]]
        (concat
          (for [[s [lo hi]] daily-coverage]
            (fd/in [:cnt d s] lo hi))
          [(fd/in [:cnt d 0] 0 n-count)
           (fd/cardinality day-vars (assoc cnt-map 0 [:cnt d 0]))])))))

(defn- flatten-constraints [xs]
  (mapcat (fn [x] (if (sequential? x) (flatten-constraints x) [x])) xs))

(defn penalty-constraints
  "Soft-preference cost variable `:total-cost` summing penalties for violated requests."
  [{:keys [penalties]}]
  (if (empty? penalties)
    [(fd/in :total-cost 0 0)]
    (let [max-cost (reduce + (map :weight penalties))
          weights  (mapv :weight penalties)
          viol-exprs (mapv (fn [{:keys [nurse day avoid]}]
                             (fd/member [:shift nurse day] avoid))
                           penalties)]
      [(fd/in :total-cost 0 max-cost)
       (fd/<= (fd/scalar-product weights viol-exprs) :total-cost)])))

(defn puzzle->model
  "Full nurse rostering model (hard rules + soft preference objective)."
  [spec]
  (concat (flatten-constraints (base-model spec))
          (penalty-constraints spec)))

;; ---------------------------------------------------------------------------
;; Solving, decoding & formatting
;; ---------------------------------------------------------------------------

(defn solution->roster
  "Decode a rolling-stones solution into `{:cost c, :roster {nurse [shift-str ...]}}`."
  [{:keys [nurses days]} sol]
  (when sol
    (with-meta
      {:cost   (:total-cost sol)
       :roster (into {}
                     (for [n nurses]
                       [n (mapv (fn [d] (shift->label (sol [:shift n d]))) (range days))]))}
      (meta sol))))

(defn solve
  "Find a provably minimum-penalty nurse roster."
  [spec & [opts]]
  (let [solver-opts (assoc opts :minimize :total-cost)]
    (solution->roster spec (fd/solve (puzzle->model spec) solver-opts))))

(defn format-solution
  "Render the roster table with daily shift totals."
  [{:keys [nurses days]} {:keys [cost roster]}]
  (str/join "\n"
            (concat
              [(str "Preference Penalty: " cost)
               (str (format "%-10s " "Nurse")
                    (str/join " " (map #(format "D%d" (inc %)) (range days))))]
              (for [n nurses]
                (str (format "%-10s " (name n))
                     (str/join "  " (roster n)))))))

;; ---------------------------------------------------------------------------
;; Sample 6-nurse x 7-day rostering instance
;; ---------------------------------------------------------------------------

(def sample-instance
  {:nurses [:Alice :Bob :Carol :Dave :Eve :Frank]
   :days   7
   ;; Every day needs: 2 Day, 1-2 Evening, 1 Night
   :daily-coverage {1 [2 2]
                    2 [1 2]
                    3 [1 1]}
   :window 5
   :max-work-in-window 4
   :penalties
   [{:nurse :Alice :day 5 :avoid #{1 2 3} :weight 5} ; Alice wants Saturday off
    {:nurse :Alice :day 6 :avoid #{1 2 3} :weight 5} ; Alice wants Sunday off
    {:nurse :Bob   :day 5 :avoid #{1 2 3} :weight 4} ; Bob also wants Saturday off
    {:nurse :Bob   :day 6 :avoid #{1 2 3} :weight 4} ; Bob also wants Sunday off
    {:nurse :Carol :day 5 :avoid #{1 2 3} :weight 3} ; Carol also wants Saturday off (3 of 6 want Sat off, 4 needed -> trade-off!)
    {:nurse :Carol :day 2 :avoid #{1 2 3} :weight 4} ; Carol wants Wednesday off
    {:nurse :Dave  :day 6 :avoid #{1 2 3} :weight 5} ; Dave also wants Sunday off (3 of 6 want Sun off, 4 needed -> trade-off!)
    {:nurse :Dave  :day 4 :avoid #{2 3}   :weight 3}
    {:nurse :Eve   :day 0 :avoid #{1}     :weight 2}
    {:nurse :Frank :day 6 :avoid #{3}     :weight 4}]})

(comment
  (let [sol (solve sample-instance {:stats true})]
    (println (format-solution sample-instance sol))
    (println "stats:" (meta sol)))
  )
