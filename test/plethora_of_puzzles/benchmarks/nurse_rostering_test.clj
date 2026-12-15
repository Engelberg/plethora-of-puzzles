(ns plethora-of-puzzles.benchmarks.nurse-rostering-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.benchmarks.nurse-rostering :as nr]))

(def ^:private label->shift {"-" 0 "D" 1 "E" 2 "N" 3})

(defn- valid-roster? [{:keys [nurses days daily-coverage window max-work-in-window penalties]}
                      {:keys [cost roster]}]
  (let [int-roster (into {} (map (fn [[n seq-lbl]] [n (mapv label->shift seq-lbl)]) roster))]
    (and
      ;; 1. Valid shift transitions (no E->D, no N->D, no N->E)
      (every? true?
              (for [n nurses
                    [s1 s2] (partition 2 1 (int-roster n))]
                (contains? (get-in nr/shift-transition-automaton [:transitions s1]) s2)))
      ;; 2. Rolling workload window cap
      (every? true?
              (for [n nurses
                    win (partition window 1 (int-roster n))]
                (<= (count (remove zero? win)) max-work-in-window)))
      ;; 3. Daily staffing coverage
      (every? true?
              (for [d (range days)
                    :let [freqs (frequencies (map #(nth (int-roster %) d) nurses))]
                    [s [lo hi]] daily-coverage]
                (<= lo (get freqs s 0) hi)))
      ;; 4. Exact penalty sum
      (= cost
         (reduce + 0
                 (for [{:keys [nurse day avoid weight]} penalties
                       :when (contains? avoid (nth (int-roster nurse) day))]
                   weight))))))

(deftest nurse-rostering-optimal-test
  (testing "6-nurse x 7-day rostering proves exact minimum preference penalty of 7"
    (let [sol (nr/solve nr/sample-instance)]
      (is (some? sol))
      (is (valid-roster? nr/sample-instance sol))
      (is (= 7 (:cost sol)))
      (is (= 7 (:objective (meta sol))))
      (is (string? (nr/format-solution nr/sample-instance sol))))))
