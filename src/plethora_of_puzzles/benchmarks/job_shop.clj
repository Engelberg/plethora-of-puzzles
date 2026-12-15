(ns plethora-of-puzzles.benchmarks.job-shop
  "Job-Shop Scheduling Problem (JSSP) modeled with `fd/disjunctive`, `fd/max-of`, and `:minimize`.

  Rules:
  - There are `J` jobs and `M` machines. Each job `j` consists of an ordered sequence
    of operations `[(m_0, d_0), (m_1, d_1), ...]` that must execute sequentially
    without preemption.
  - Each machine can process at most one operation at a time (`fd/disjunctive`).
  - Goal: minimize the **makespan** (completion time of the last operation).

  Consumes standard OR-Library / Taillard files via `plethora-of-puzzles.formats.jssp`
  (including the famous Fisher & Thompson 1963 `ft06` 6x6 benchmark, proven optimal
  makespan = **55**).

  Input representation (`instance`):
    `{:num-jobs J, :num-machines M, :jobs [[{:machine m :duration d} ...] ...]}`.

  Decoded output (`solve`):
    `{:makespan T, :schedule [[{:machine m :start s :duration d :end e} ...] ...]}`
    (with `:objective` = `T` in `meta`).

  Modeling highlights:
  - Pure declarative `base-model`: one `fd/disjunctive` per machine + job-order
    precedence `fd/<=` + `(fd/= :makespan (fd/max-of job-ends))`.
  - Tight earliest-start / latest-start domain bounds (computed from job prefix/suffix
    durations and a fast greedy dispatch upper bound) dramatically shrink the SAT/FD
    encoding!"
  (:require [clojure.string :as str]
            [plethora-of-puzzles.formats.jssp :as jssp]
            [rolling-stones.fd :as fd]))

(defn greedy-makespan-bound
  "Fast greedy Earliest-Available-Time dispatch heuristic giving a valid makespan upper bound."
  [{:keys [num-jobs num-machines jobs]}]
  (loop [next-op (vec (repeat num-jobs 0))
         job-ready (vec (repeat num-jobs 0))
         mach-ready (vec (repeat num-machines 0))]
    (let [candidates (for [j (range num-jobs)
                           :let [k (next-op j)]
                           :when (< k (count (jobs j)))
                           :let [{:keys [machine duration]} (get-in jobs [j k])
                                 est (max (job-ready j) (mach-ready machine))]]
                       [est (+ est duration) j k machine duration])]
      (if (empty? candidates)
        (apply max 0 job-ready)
        (let [[est fin j k m _] (first (sort-by (juxt first second) candidates))]
          (recur (assoc next-op j (inc k))
                 (assoc job-ready j fin)
                 (assoc mach-ready m fin)))))))

(defn lower-bound
  "Trivial valid lower bound on makespan: max of job total durations and machine total loads."
  [{:keys [num-machines jobs]}]
  (let [job-sums  (map #(reduce + (map :duration %)) jobs)
        mach-sums (for [m (range num-machines)]
                    (reduce + (for [ops jobs {:keys [machine duration]} ops :when (= machine m)]
                                duration)))]
    (apply max 0 (concat job-sums mach-sums))))

;; ---------------------------------------------------------------------------
;; Model construction: disjunctive machines + job precedence + makespan
;; ---------------------------------------------------------------------------

(defn puzzle->model
  "Build the declarative rolling-stones JSSP model.
   Optional `:horizon` overrides the greedy makespan upper bound."
  [{:keys [num-jobs num-machines jobs] :as instance} & [{:keys [horizon]}]]
  (let [lb (lower-bound instance)
        ub (or horizon (greedy-makespan-bound instance))
        ;; Tight per-operation earliest/latest start bounds from job prefix/suffix sums
        op-domains
        (for [j (range num-jobs)
              :let [ops (jobs j)
                    durs (mapv :duration ops)
                    pref (vec (reductions + 0 durs))
                    tot  (peek pref)]
              k (range (count ops))
              :let [est (pref k)
                    lst (- ub (- tot est))]]
          (fd/in [:s j k] est lst))
        ;; Job precedence constraints: s[j,k] + d[j,k] <= s[j,k+1]
        prec-constraints
        (for [j (range num-jobs)
              :let [ops (jobs j)]
              k (range (dec (count ops)))]
          (fd/<= (fd/+ [:s j k] (:duration (ops k))) [:s j (inc k)]))
        ;; One `fd/disjunctive` per machine
        machine-constraints
        (for [m (range num-machines)
              :let [tasks (for [j (range num-jobs)
                                k (range (count (jobs j)))
                                :let [{:keys [machine duration]} (get-in jobs [j k])]
                                :when (= machine m)]
                            [[:s j k] duration])]
              :when (>= (count tasks) 2)]
          (fd/disjunctive (mapv first tasks) (mapv second tasks)))
        ;; Makespan = max completion time of every job's final operation
        job-ends
        (mapv (fn [j]
                (let [ops (jobs j)
                      k   (dec (count ops))]
                  (fd/+ [:s j k] (:duration (ops k)))))
              (range num-jobs))]
    (concat
      op-domains
      prec-constraints
      machine-constraints
      [(fd/in :makespan lb ub)
       (fd/= :makespan (fd/max-of job-ends))])))

;; ---------------------------------------------------------------------------
;; Solving, decoding & Gantt formatting
;; ---------------------------------------------------------------------------

(defn solution->schedule
  "Decode a rolling-stones JSSP solution into `{:makespan T, :schedule [...]}`."
  [{:keys [num-jobs jobs]} sol]
  (when sol
    (with-meta
      {:makespan (:makespan sol)
       :schedule (mapv (fn [j]
                         (mapv (fn [k {:keys [machine duration]}]
                                 (let [s (sol [:s j k])]
                                   {:machine machine :start s :duration duration :end (+ s duration)}))
                               (range)
                               (jobs j)))
                       (range num-jobs))}
      (meta sol))))

(defn solve
  "Find a provably minimum-makespan schedule for a JSSP `instance`."
  [instance & [opts]]
  (let [solver-opts (assoc (dissoc opts :horizon) :minimize :makespan)]
    (solution->schedule instance
                        (fd/solve (puzzle->model instance opts) solver-opts))))

(defn format-solution
  "Render a concise per-machine schedule summary."
  [{:keys [makespan schedule]}]
  (let [by-machine (group-by :machine
                             (for [j (range (count schedule))
                                   op (schedule j)]
                               (assoc op :job j)))]
    (str/join "\n"
              (cons (str "Makespan: " makespan)
                    (for [m (sort (keys by-machine))]
                      (str "M" m ": "
                           (str/join ", "
                                     (for [{:keys [job start end]} (sort-by :start (by-machine m))]
                                       (format "J%d[%d..%d]" job start end)))))))))

(comment
  (def ft06 (jssp/load-resource "benchmarks/jssp/ft06.txt"))
  (let [sol (solve ft06 {:stats true})]
    (println (format-solution sol))
    (println "stats:" (meta sol))) ; => Makespan: 55!
  )
