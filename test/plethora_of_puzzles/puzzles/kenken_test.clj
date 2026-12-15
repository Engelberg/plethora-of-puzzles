(ns plethora-of-puzzles.puzzles.kenken-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.kenken :as kk]))

(def expected-4x4
  [[4 2 3 1]
   [2 3 1 4]
   [1 4 2 3]
   [3 1 4 2]])

;; 6x6 KenKen exercising all five cage ops (:=, :+, :-, :*, :/)
(def sample-6x6
  {:size 6
   :cages [{:op :/ :target 2  :cells [[4 3] [3 3]]}
           {:op :+ :target 11 :cells [[2 2] [2 1] [2 3]]}
           {:op := :target 5  :cells [[0 0]]}
           {:op :+ :target 6  :cells [[1 0] [1 1] [0 1]]}
           {:op :+ :target 5  :cells [[2 5] [3 5]]}
           {:op :- :target 4  :cells [[5 4] [5 5]]}
           {:op :- :target 2  :cells [[0 5] [0 4]]}
           {:op :* :target 72 :cells [[3 4] [2 4] [4 4]]}
           {:op := :target 1  :cells [[4 2]]}
           {:op :- :target 2  :cells [[3 0] [3 1]]}
           {:op :* :target 18 :cells [[5 3] [5 2]]}
           {:op :+ :target 11 :cells [[4 1] [5 1] [4 0]]}
           {:op :- :target 4  :cells [[1 4] [1 3]]}
           {:op := :target 6  :cells [[1 5]]}
           {:op := :target 6  :cells [[0 3]]}
           {:op := :target 5  :cells [[4 5]]}
           {:op := :target 3  :cells [[0 2]]}
           {:op := :target 1  :cells [[2 0]]}
           {:op := :target 4  :cells [[5 0]]}
           {:op := :target 4  :cells [[1 2]]}
           {:op := :target 5  :cells [[3 2]]}]})

(def expected-6x6
  [[5 1 3 6 2 4]
   [2 3 4 5 1 6]
   [1 5 2 4 6 3]
   [6 4 5 1 3 2]
   [3 6 1 2 4 5]
   [4 2 6 3 5 1]])

(deftest kenken-4x4-unique-test
  (testing "4x4 KenKen solves uniquely"
    (let [all-sols (doall (kk/solutions kk/sample-puzzle))]
      (is (= 1 (count all-sols)))
      (is (= expected-4x4 (first all-sols)))
      (is (= expected-4x4 (kk/solve kk/sample-puzzle))))))

(deftest kenken-6x6-unique-test
  (testing "6x6 KenKen with +, -, *, /, = cages solves uniquely"
    (let [all-sols (doall (kk/solutions sample-6x6))]
      (is (= 1 (count all-sols)))
      (is (= expected-6x6 (first all-sols))))))
