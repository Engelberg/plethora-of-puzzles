(ns plethora-of-puzzles.puzzles.sudoku-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.sudoku :as sud]))

(def expected-classic
  [[9 8 7 6 5 4 3 2 1]
   [2 4 6 1 7 3 9 8 5]
   [3 5 1 9 2 8 7 4 6]
   [1 2 8 5 3 7 6 9 4]
   [6 3 4 8 9 2 1 5 7]
   [7 9 5 4 6 1 8 3 2]
   [5 1 9 2 8 6 4 7 3]
   [4 7 2 3 1 9 5 6 8]
   [8 6 3 7 4 5 2 1 9]])

(def expected-miracle
  [[4 8 3 7 2 6 1 5 9]
   [7 2 6 1 5 9 4 8 3]
   [1 5 9 4 8 3 7 2 6]
   [8 3 7 2 6 1 5 9 4]
   [2 6 1 5 9 4 8 3 7]
   [5 9 4 8 3 7 2 6 1]
   [3 7 2 6 1 5 9 4 8]
   [6 1 5 9 4 8 3 7 2]
   [9 4 8 3 7 2 6 1 5]])

;; Zero-given Killer Sudoku partitioned into 35 sum cages (same unique solution as expected-classic)
(def sample-killer
  {:cages [{:sum 17 :cells [[8 8] [7 8]]}
           {:sum 11 :cells [[7 6] [7 7]]}
           {:sum 3  :cells [[8 7] [8 6]]}
           {:sum 19 :cells [[7 1] [6 1] [8 1] [6 0]]}
           {:sum 19 :cells [[4 3] [5 3] [6 3] [3 3]]}
           {:sum 20 :cells [[2 2] [1 2] [1 1] [2 3]]}
           {:sum 17 :cells [[0 0] [0 1]]}
           {:sum 19 :cells [[2 8] [2 7] [3 7]]}
           {:sum 12 :cells [[1 0] [2 0] [3 0] [4 0]]}
           {:sum 9  :cells [[8 4] [8 5]]}
           {:sum 11 :cells [[2 5] [1 5]]}
           {:sum 5  :cells [[7 2] [8 2]]}
           {:sum 12 :cells [[6 7] [5 7] [5 8]]}
           {:sum 9  :cells [[7 4] [6 4]]}
           {:sum 10 :cells [[8 3] [7 3]]}
           {:sum 10 :cells [[0 6] [0 5] [0 7] [0 8]]}
           {:sum 7  :cells [[5 4] [5 5]]}
           {:sum 10 :cells [[3 4] [3 5]]}
           {:sum 15 :cells [[4 2] [3 2] [4 1]]}
           {:sum 10 :cells [[6 6] [6 5]]}
           {:sum 6  :cells [[4 7] [4 6]]}
           {:sum 12 :cells [[8 0] [7 0]]}
           {:sum 21 :cells [[5 2] [5 1] [5 0]]}
           {:sum 15 :cells [[1 4] [2 4] [0 4] [1 3]]}
           {:sum 11 :cells [[4 8] [3 8]]}
           {:sum 13 :cells [[1 8] [1 7]]}
           {:sum 13 :cells [[0 3] [0 2]]}
           {:sum 8  :cells [[5 6]]}
           {:sum 3  :cells [[6 8]]}
           {:sum 13 :cells [[3 6] [2 6]]}
           {:sum 11 :cells [[4 5] [4 4]]}
           {:sum 7  :cells [[3 1] [2 1]]}
           {:sum 9  :cells [[1 6]]}
           {:sum 9  :cells [[7 5]]}
           {:sum 9  :cells [[6 2]]}]})

(deftest classic-sudoku-unique-test
  (testing "Classic 9x9 Sudoku solves uniquely"
    (let [all-sols (doall (sud/solutions sud/sample-puzzle))]
      (is (= 1 (count all-sols)))
      (is (= expected-classic (first all-sols)))
      (is (= expected-classic (sud/solve sud/sample-puzzle))))))

(deftest killer-sudoku-unique-test
  (testing "Zero-given Killer Sudoku solves uniquely from cage sums alone"
    (let [all-sols (doall (sud/solutions-killer sample-killer))]
      (is (= 1 (count all-sols)))
      (is (= expected-classic (first all-sols))))))

(deftest miracle-sudoku-unique-test
  (testing "Mitchell Lee's 2-given Miracle Sudoku solves uniquely"
    (let [all-sols (doall (sud/solutions-miracle sud/sample-miracle-puzzle))]
      (is (= 1 (count all-sols)))
      (is (= expected-miracle (first all-sols))))))
