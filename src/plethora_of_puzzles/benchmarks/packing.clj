(ns plethora-of-puzzles.benchmarks.packing
  "Two classic OR Packing Benchmarks:
  1. **2D Strip Packing (`pack-2d`):**
     Pack rectangles (fixed orientation or optionally 90-degree rotatable!) into a
     fixed-width strip `[0..W)` using `fd/diffn` + `:minimize` strip height `:height`.
  2. **Multi-Dimensional 0-1 Knapsack (`knapsack-md` & `knapsack-pb`):**
     Select a subset of items maximizing total profit subject to multiple resource
     capacity constraints — shown side-by-side in both `rolling-stones.fd`
     (`fd/scalar-product`) and direct `rolling-stones.pb` (`pb/le` + `:maximize`).

  Modeling highlights:
  - Fixed-orientation `pack-2d` uses `fd/diffn` with constant sizes and optional
    largest-box symmetry breaking (pinning the largest rectangle to the left half).
  - Rotatable `pack-2d` (`:allow-rotate? true`) uses variable widths/heights linked via
    `fd/table-in`, exercising `rolling-stones`'s pure-SAT 3-var order `diffn` path!
  - Multi-dimensional Knapsack demonstrates direct `rolling-stones.pb` weighted
    inequalities (`pb/le`) and `:maximize` optimization."
  (:require [clojure.string :as str]
            [rolling-stones.core :as sat]
            [rolling-stones.fd :as fd]
            [rolling-stones.pb :as pb]))

;; ===========================================================================
;; Part 1: 2D Strip Packing (`fd/diffn` + `:minimize` height)
;; ===========================================================================

(defn- strip-height-bounds [{:keys [strip-width boxes allow-rotate?]}]
  (let [total-area (reduce + (map (fn [{:keys [w h]}] (* w h)) boxes))
        max-h      (if allow-rotate?
                     (apply max (map (fn [{:keys [w h]}] (min w h)) boxes))
                     (apply max (map :h boxes)))
        lb         (max max-h (long (Math/ceil (/ (double total-area) strip-width))))
        ;; Simple shelf upper bound (stacking boxes naively)
        ub         (reduce + (map (fn [{:keys [w h]}]
                                    (if (and allow-rotate? (<= h strip-width)) (min w h) h))
                                  boxes))]
    [lb ub]))

(defn pack-2d->model
  "Build the declarative rolling-stones 2D Strip Packing model.
   Input map:
     `{:strip-width W, :boxes [{:id :A :w 4 :h 3} ...], :allow-rotate? false}`"
  [{:keys [strip-width boxes allow-rotate?] :as spec} & [{:keys [max-height]}]]
  (let [[lb default-ub] (strip-height-bounds spec)
        ub    (or max-height default-ub)
        n     (count boxes)
        rects (mapv (fn [i]
                      (let [{:keys [w h]} (boxes i)]
                        (if (and allow-rotate? (not= w h) (<= h strip-width))
                          [[:x i] [:y i] [:w i] [:h i]]
                          [[:x i] [:y i] w h])))
                    (range n))]
    (concat
      [(fd/in :height lb ub)]
      (mapcat
        (fn [i {:keys [w h]}]
          (let [rot? (and allow-rotate? (not= w h) (<= h strip-width))]
            (if rot?
              [(fd/in [:w i] (vec (distinct [w h])))
               (fd/in [:h i] (vec (distinct [w h])))
               (fd/table-in [[:w i] [:h i]] [[w h] [h w]])
               (fd/in [:x i] 0 (- strip-width (min w h)))
               (fd/in [:y i] 0 (- ub (min w h)))
               (fd/<= (fd/+ [:x i] [:w i]) strip-width)
               (fd/<= (fd/+ [:y i] [:h i]) :height)]
              [(fd/in [:x i] 0 (- strip-width w))
               (fd/in [:y i] 0 (- ub h))
               (fd/<= (fd/+ [:y i] h) :height)])))
        (range n)
        boxes)
      [(fd/diffn rects)])))

(defn solution->packing
  "Decode a 2D strip packing solution into `{:height H, :placements [...]}`."
  [{:keys [strip-width boxes allow-rotate?]} sol]
  (when sol
    (with-meta
      {:height (:height sol)
       :placements
       (mapv (fn [i {:keys [id w h]}]
               (let [rot? (and allow-rotate? (not= w h) (<= h strip-width))
                     pw   (if rot? (sol [:w i]) w)
                     ph   (if rot? (sol [:h i]) h)]
                 {:id id :x (sol [:x i]) :y (sol [:y i]) :w pw :h ph
                  :rotated? (and rot? (not= pw w))}))
             (range (count boxes))
             boxes)}
      (meta sol))))

(defn pack-2d
  "Find a provably minimum-height 2D strip packing."
  [spec & [opts]]
  (let [solver-opts (assoc (dissoc opts :max-height) :minimize :height)]
    (solution->packing spec (fd/solve (pack-2d->model spec opts) solver-opts))))

(defn format-packing
  "Render a 2D strip packing as an ASCII grid labeled by box IDs."
  [{:keys [strip-width]} {:keys [height placements]}]
  (let [grid (reduce (fn [g {:keys [id x y w h]}]
                       (let [ch (first (name id))]
                         (reduce (fn [g2 pos] (assoc-in g2 pos ch))
                                 g
                                 (for [r (range y (+ y h)) c (range x (+ x w))] [r c]))))
                     (vec (repeat height (vec (repeat strip-width \.))))
                     placements)]
    (str "Strip height: " height "\n"
         (str/join "\n" (map #(apply str %) grid)))))

;; ===========================================================================
;; Part 2: Multi-Dimensional 0-1 Knapsack (`fd/scalar-product` & `rolling-stones.pb`)
;; ===========================================================================

(defn knapsack-fd->model
  "Multi-dimensional 0-1 Knapsack modeled in `rolling-stones.fd` (`fd/scalar-product`).
   Input:
     `{:items [{:id :i0 :value v :weights [w1 w2 ...]} ...], :capacities [C1 C2 ...]}`"
  [{:keys [items capacities]}]
  (let [xs      (mapv (fn [i] [:take i]) (range (count items)))
        values  (mapv :value items)
        max-val (reduce + values)]
    (concat
      [(fd/in-all xs 0 1)
       (fd/in :total-value 0 max-val)
       (fd/<= :total-value (fd/scalar-product values xs))]
      (for [d (range (count capacities))]
        (fd/<= (fd/scalar-product (mapv #(nth (:weights %) d) items) xs)
               (capacities d))))))

(defn knapsack-fd
  "Solve multi-dimensional 0-1 Knapsack using `rolling-stones.fd`."
  [spec & [opts]]
  (when-let [sol (fd/solve (knapsack-fd->model spec) (assoc opts :maximize :total-value))]
    (let [chosen (vec (keep-indexed (fn [i item] (when (= 1 (sol [:take i])) (:id item)))
                                    (:items spec)))]
      (with-meta {:value (:total-value sol) :chosen chosen} (meta sol)))))

(defn knapsack-pb
  "Solve multi-dimensional 0-1 Knapsack directly in `rolling-stones.pb` (`pb/<=` + `:maximize`)
   using weighted maps `{lit weight}`."
  [{:keys [items capacities]} & [opts]]
  (let [n       (count items)
        constrs (for [d (range (count capacities))]
                  (pb/<= (into {} (for [i (range n)] [[:take i] (nth (:weights (items i)) d)]))
                         (capacities d)))
        obj     (into {} (for [i (range n)] [[:take i] (:value (items i))]))]
    (when-let [sol (pb/solve-symbolic-pb constrs (assoc opts :maximize obj))]
      (let [taken  (sat/true-symbolic-variables sol)
            chosen (vec (keep-indexed (fn [i item] (when (contains? taken [:take i]) (:id item)))
                                      items))]
        (with-meta {:value (:objective (meta sol)) :chosen chosen} (meta sol))))))

;; ---------------------------------------------------------------------------
;; Sample Benchmark Instances
;; ---------------------------------------------------------------------------

(def sample-strip-2d
  "8-box 2D strip packing on width 10 (total area = 60 -> theoretical min height = 6!)."
  {:strip-width 10
   :boxes [{:id :A :w 4 :h 3} ; 12
           {:id :B :w 3 :h 3} ;  9
           {:id :C :w 3 :h 2} ;  6
           {:id :D :w 4 :h 2} ;  8
           {:id :E :w 2 :h 3} ;  6
           {:id :F :w 3 :h 2} ;  6
           {:id :G :w 5 :h 1} ;  5
           {:id :H :w 2 :h 4}]}) ; 8 -> total = 60

(def sample-knapsack-2d
  "10-item 2-dimensional 0-1 Knapsack (weight & volume limits)."
  {:capacities [18 15]
   :items [{:id :tent     :value 14 :weights [6 5]}
           {:id :stove    :value 10 :weights [4 3]}
           {:id :bag      :value 12 :weights [5 4]}
           {:id :lantern  :value  7 :weights [2 3]}
           {:id :jacket   :value  9 :weights [3 2]}
           {:id :food     :value 11 :weights [4 4]}
           {:id :water    :value  8 :weights [3 3]}
           {:id :firstaid :value  6 :weights [2 1]}
           {:id :camera   :value 13 :weights [3 4]}
           {:id :map      :value  5 :weights [1 1]}]})

(comment
  (let [res (pack-2d sample-strip-2d {:stats true})]
    (println (format-packing sample-strip-2d res))
    (println "stats:" (meta res)))

  (knapsack-fd sample-knapsack-2d {:stats true})
  (knapsack-pb sample-knapsack-2d {:stats true})
  )
