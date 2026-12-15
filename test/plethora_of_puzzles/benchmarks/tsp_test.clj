(ns plethora-of-puzzles.benchmarks.tsp-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.formats.tsplib :as tsplib]
            [plethora-of-puzzles.benchmarks.tsp :as tsp]))

(defn- valid-tour? [{:keys [dimension dist]} {:keys [tour length]}]
  (and (= (inc dimension) (count tour))
       (= 0 (first tour) (peek tour))
       (= (set (range dimension)) (set (pop tour)))
       (= length (tsp/tour-length dist tour))))

(deftest tsp-both-viewpoints-agree-test
  (testing "Both :hcp and :circuit viewpoints prove the same exact optimal tour length on fri8 and gr10"
    (doseq [[res expected-opt] [["benchmarks/tsplib/fri8_explicit.tsp" 98]
                                ["benchmarks/tsplib/gr10_euc.tsp" 241]]]
      (let [inst (tsplib/load-resource res)
            r-hcp (tsp/solve inst {:formulation :hcp})
            r-cir (tsp/solve inst {:formulation :circuit})]
        (is (valid-tour? inst r-hcp))
        (is (valid-tour? inst r-cir))
        (is (= expected-opt (:length r-hcp) (:length r-cir)))))))

(deftest asymmetric-tsp-circuit-test
  (testing ":circuit solves asymmetric distance matrices cleanly"
    (let [atsp {:dimension 4
                :dist [[0  1 10 10]
                       [10 0  2 10]
                       [10 10 0  3]
                       [4 10 10  0]]}
          res  (tsp/solve atsp)]
      (is (valid-tour? atsp res))
      (is (= 10 (:length res)))
      (is (= [0 1 2 3 0] (:tour res))))))
