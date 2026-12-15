(ns plethora-of-puzzles.benchmarks.job-shop-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.formats.jssp :as jssp]
            [plethora-of-puzzles.benchmarks.job-shop :as job]))

(defn- valid-jssp-schedule? [{:keys [num-jobs num-machines jobs]} {:keys [makespan schedule]}]
  (and
    ;; Correct dimensions, non-negative starts, exact durations, job precedence
    (= num-jobs (count schedule))
    (every? true?
            (for [j (range num-jobs)
                  :let [ops (jobs j)
                        sch (schedule j)]]
              (and (= (count ops) (count sch))
                   (every? (fn [[o s]]
                             (and (= (:machine o) (:machine s))
                                  (= (:duration o) (:duration s))
                                  (= (:end s) (+ (:start s) (:duration s)))
                                  (<= 0 (:start s))
                                  (<= (:end s) makespan)))
                           (map vector ops sch))
                   (every? (fn [[a b]] (<= (:end a) (:start b)))
                           (partition 2 1 sch)))))
    ;; Machine non-overlap
    (let [by-m (group-by :machine (apply concat schedule))]
      (every? (fn [m]
                (let [sorted (sort-by :start (by-m m))]
                  (every? (fn [[a b]] (<= (:end a) (:start b)))
                          (partition 2 1 sorted))))
              (range num-machines)))
    ;; Exact makespan
    (= makespan (apply max (map :end (apply concat schedule))))))

(deftest jssp-ft06-optimal-test
  (testing "Fisher & Thompson ft06 proves the famous optimal makespan of 55"
    (let [ft06 (jssp/load-resource "benchmarks/jssp/ft06.txt")
          sol  (job/solve ft06)]
      (is (some? sol))
      (is (valid-jssp-schedule? ft06 sol))
      (is (= 55 (:makespan sol)))
      (is (= 55 (:objective (meta sol))))
      (is (string? (job/format-solution sol))))))
