(ns plethora-of-puzzles.benchmarks.rcpsp
  "Resource-Constrained Project Scheduling Problem (RCPSP) modeled with `fd/cumulative`
  and `:minimize`.

  Rules:
  - A project consists of activities `1..n` (with dummy source `1` and dummy sink `n`
    of duration 0), each with a fixed duration and per-period renewable resource demands.
  - Directed precedence edges `u -> v` require `start[u] + dur[u] <= start[v]`.
  - At every time unit `t`, the total demand of active activities for each renewable
    resource `r` cannot exceed `capacities[r]` (`fd/cumulative`).
  - Goal: minimize project makespan (`start[sink]`).

  Consumes standard PSPLIB `.sm` files via `plethora-of-puzzles.formats.psplib`.

  Decoded output (`solve`):
    `{:makespan T, :starts {job-id start-time ...}}` (with `:objective` = `T` in `meta`).

  Modeling highlights:
  - Flagship showcase for **`fd/cumulative`** across multiple renewable resources.
  - Tight earliest-start / latest-start time windows computed via forward/backward
    critical-path propagation and a fast serial schedule generation scheme (SSGS) upper bound."
  (:require [clojure.string :as str]
            [plethora-of-puzzles.formats.psplib :as psplib]
            [rolling-stones.fd :as fd]))

(defn- predecessors-map [jobs]
  (reduce (fn [m [u {:keys [successors]}]]
            (reduce (fn [m2 v] (update m2 v conj u)) m successors))
          (into {} (map (fn [j] [j []]) (keys jobs)))
          jobs))

(defn- topo-order [jobs]
  (let [preds (predecessors-map jobs)]
    (loop [rem (set (keys jobs)) done #{} acc []]
      (if (empty? rem)
        acc
        (let [ready (sort (filter #(every? done (preds %)) rem))
              u     (first ready)]
          (recur (disj rem u) (conj done u) (conj acc u)))))))

(defn critical-path-earliest-starts
  "Forward critical-path earliest start times (ignoring resource limits)."
  [{:keys [jobs]}]
  (let [preds (predecessors-map jobs)]
    (reduce (fn [est j]
              (let [e (reduce max 0 (map #(+ (est %) (:duration (jobs %))) (preds j)))]
                (assoc est j e)))
            {}
            (topo-order jobs))))

(defn greedy-makespan-bound
  "Serial Schedule Generation Scheme (SSGS) producing a valid resource-feasible makespan upper bound."
  [{:keys [capacities jobs]}]
  (let [preds (predecessors-map jobs)
        order (topo-order jobs)
        n-res (count capacities)]
    (let [{:keys [starts]}
          (reduce
            (fn [{:keys [starts usage]} j]
              (let [{:keys [duration demands]} (jobs j)
                    est (reduce max 0 (map #(+ (starts %) (:duration (jobs %))) (preds j)))]
                (if (zero? duration)
                  {:starts (assoc starts j est) :usage usage}
                  (let [t (first
                            (filter
                              (fn [t0]
                                (every?
                                  (fn [dt]
                                    (let [u (get usage (+ t0 dt) (vec (repeat n-res 0)))]
                                      (every? (fn [r] (<= (+ (u r) (demands r)) (capacities r)))
                                              (range n-res))))
                                  (range duration)))
                              (iterate inc est)))
                        usage' (reduce (fn [u dt]
                                         (let [cur (get u (+ t dt) (vec (repeat n-res 0)))]
                                           (assoc u (+ t dt) (mapv + cur demands))))
                                       usage
                                       (range duration))]
                    {:starts (assoc starts j t) :usage usage'}))))
            {:starts {} :usage {}}
            order)]
      (starts (last order)))))

;; ---------------------------------------------------------------------------
;; Model construction: precedence DAG + `fd/cumulative` per resource
;; ---------------------------------------------------------------------------

(defn puzzle->model
  "Build the declarative rolling-stones RCPSP model.
   Optional `:horizon` overrides the greedy SSGS makespan upper bound."
  [{:keys [capacities jobs] :as instance} & [{:keys [horizon]}]]
  (let [order (topo-order jobs)
        src   (first order)
        sink  (last order)
        ub    (or horizon (greedy-makespan-bound instance))
        est   (critical-path-earliest-starts instance)
        ;; Backward pass for latest start times given horizon `ub`
        lst   (reduce (fn [m j]
                        (let [{:keys [duration successors]} (jobs j)
                              lf (if (empty? successors)
                                   ub
                                   (reduce min (map m successors)))]
                          (assoc m j (- lf duration))))
                      {}
                      (reverse order))
        active-jobs (filter #(pos? (:duration (jobs %))) order)]
    (concat
      ;; Pin source at t = 0 and declare tight time-window domains
      [(fd/in [:s src] 0 0)]
      (for [j (rest order)]
        (fd/in [:s j] (est j) (lst j)))
      ;; Precedence DAG
      (for [u order
            v (:successors (jobs u))]
        (fd/<= (fd/+ [:s u] (:duration (jobs u))) [:s v]))
      ;; One `fd/cumulative` constraint per renewable resource
      (for [r (range (count capacities))
            :let [r-jobs (filter #(pos? (nth (:demands (jobs %)) r)) active-jobs)]
            :when (>= (count r-jobs) 2)]
        (fd/cumulative
          (mapv (fn [j] [:s j]) r-jobs)
          (mapv (fn [j] (:duration (jobs j))) r-jobs)
          (mapv (fn [j] (nth (:demands (jobs j)) r)) r-jobs)
          (capacities r))))))

;; ---------------------------------------------------------------------------
;; Solving, decoding & formatting
;; ---------------------------------------------------------------------------

(defn solution->schedule
  "Decode a rolling-stones RCPSP solution into `{:makespan T, :starts {job t}}`."
  [{:keys [jobs]} sol]
  (when sol
    (let [sink (last (topo-order jobs))]
      (with-meta
        {:makespan (sol [:s sink])
         :starts   (into (sorted-map) (map (fn [j] [j (sol [:s j])]) (keys jobs)))}
        (meta sol)))))

(defn solve
  "Find a provably minimum-makespan RCPSP schedule."
  [instance & [opts]]
  (let [sink        (last (topo-order (:jobs instance)))
        solver-opts (assoc (dissoc opts :horizon) :minimize [:s sink])]
    (solution->schedule instance
                        (fd/solve (puzzle->model instance opts) solver-opts))))

(defn format-solution
  "Render a readable activity schedule table."
  [{:keys [jobs]} {:keys [makespan starts]}]
  (str/join "\n"
            (cons (str "Makespan: " makespan)
                  (for [[j s] starts
                        :let [{:keys [duration demands]} (jobs j)]]
                    (format "Job %2d: [%2d .. %2d] (dur=%d, req=%s)"
                            j s (+ s duration) duration (pr-str demands))))))

(comment
  (def j10 (psplib/load-resource "benchmarks/psplib/j10_sample.sm"))
  (let [sol (solve j10 {:stats true})]
    (println (format-solution j10 sol))
    (println "stats:" (meta sol)))
  )
