(ns plethora-of-puzzles.puzzles.magic-sequence-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.magic-sequence :as mseq]))

(deftest magic-sequence-small-test
  (testing "Exact solution counts and values for small n"
    (is (nil? (mseq/solve 3)))
    (is (= #{[1 2 1 0] [2 0 2 0]} (set (mseq/solutions 4))))
    (is (= [[2 1 2 0 0]] (vec (mseq/solutions 5))))
    (is (nil? (mseq/solve 6)))
    (is (= [[3 2 1 1 0 0 0]] (vec (mseq/solutions 7))))))

(deftest magic-sequence-larger-test
  (testing "Larger Magic Sequences (n = 10, 15) solve uniquely with and without redundant constraints"
    (is (= [[6 2 1 0 0 0 1 0 0 0]] (vec (mseq/solutions 10))))
    (is (= [[6 2 1 0 0 0 1 0 0 0]] (vec (mseq/solutions 10 {:redundant? false}))))
    (is (= [11 2 1 0 0 0 0 0 0 0 0 1 0 0 0] (mseq/solve 15)))))
