(ns plethora-of-puzzles.benchmarks.rcpsp-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.formats.psplib :as psplib]
            [plethora-of-puzzles.benchmarks.rcpsp :as rcpsp]))

(defn- valid-rcpsp-schedule? [{:keys [capacities jobs]} {:keys [makespan starts]}]
  (and
    ;; Precedence constraints
    (every? true?
            (for [[u {:keys [duration successors]}] jobs
                  v successors]
              (<= (+ (starts u) duration) (starts v))))
    ;; Every job finishes by makespan
    (every? (fn [[j {:keys [duration]}]]
              (<= 0 (starts j) (- makespan duration)))
            jobs)
    ;; Cumulative resource capacity respected at every time unit t in [0..makespan)
    (every? true?
            (for [t (range makespan)
                  r (range (count capacities))]
              (let [usage (reduce +
                                  (for [[j {:keys [duration demands]}] jobs
                                        :when (and (pos? duration)
                                                   (<= (starts j) t)
                                                   (< t (+ (starts j) duration)))]
                                    (nth demands r)))]
                (<= usage (capacities r)))))))

(deftest rcpsp-j10-optimal-test
  (testing "PSPLIB j10_sample.sm proves optimal makespan 23 with valid precedence and cumulative usage"
    (let [j10 (psplib/load-resource "benchmarks/psplib/j10_sample.sm")
          sol (rcpsp/solve j10)]
      (is (some? sol))
      (is (valid-rcpsp-schedule? j10 sol))
      (is (= 23 (:makespan sol)))
      (is (= 23 (:objective (meta sol))))
      (is (string? (rcpsp/format-solution j10 sol))))))
