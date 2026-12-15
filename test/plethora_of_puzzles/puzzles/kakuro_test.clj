(ns plethora-of-puzzles.puzzles.kakuro-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.kakuro :as kak]))

(def expected-5x5
  '[[X       [16 -]  [18 -]  X       X]
    [[- 17]  9       8       [24 -]  [22 -]]
    [[- 29]  7       9       8       5]
    [X       [- 17]  1       7       9]
    [X       X       [- 17]  9       8]])

(deftest kakuro-5x5-unique-test
  (testing "5x5 Kakuro solves uniquely"
    (let [all-sols (doall (kak/solutions kak/sample-puzzle))]
      (is (= 1 (count all-sols)))
      (is (= expected-5x5 (first all-sols)))
      (is (= expected-5x5 (kak/solve kak/sample-puzzle))))))
