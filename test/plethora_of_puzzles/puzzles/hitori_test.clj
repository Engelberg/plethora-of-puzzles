(ns plethora-of-puzzles.puzzles.hitori-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.hitori :as hit]))

(def expected-5x5
  '[[X 2 X 5 3]
    [2 3 1 4 X]
    [X 1 X 3 5]
    [1 X 5 X 2]
    [5 4 3 2 1]])

(deftest hitori-5x5-unique-test
  (testing "5x5 Hitori solves uniquely via fd/connected"
    (let [all-sols (doall (hit/solutions hit/sample-puzzle))]
      (is (= 1 (count all-sols)))
      (is (= expected-5x5 (first all-sols)))
      (is (= expected-5x5 (hit/solve hit/sample-puzzle))))))
