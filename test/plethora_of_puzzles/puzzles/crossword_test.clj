(ns plethora-of-puzzles.puzzles.crossword-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.crossword :as cw]))

(def expected-5x5
  '[[S T A R E]
    [T X C X V]
    [A G R E E]
    [N X E X N]
    [D E S K S]])

(deftest crossword-5x5-unique-test
  (testing "5x5 Crossword Fill solves uniquely via fd/table-in"
    (let [all-sols (doall (cw/solutions cw/sample-puzzle))]
      (is (= 1 (count all-sols)))
      (is (= expected-5x5 (first all-sols)))
      (is (= expected-5x5 (cw/solve cw/sample-puzzle))))))
