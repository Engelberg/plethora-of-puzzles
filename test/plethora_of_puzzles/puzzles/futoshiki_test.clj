(ns plethora-of-puzzles.puzzles.futoshiki-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.futoshiki :as fut]))

(def expected-5x5
  [[5 1 4 3 2]
   [4 3 2 1 5]
   [3 2 5 4 1]
   [2 4 1 5 3]
   [1 5 3 2 4]])

(deftest futoshiki-5x5-unique-test
  (testing "5x5 Futoshiki solves uniquely"
    (let [all-sols (doall (fut/solutions fut/sample-puzzle))]
      (is (= 1 (count all-sols)))
      (is (= expected-5x5 (first all-sols)))
      (is (= expected-5x5 (fut/solve fut/sample-puzzle))))))
