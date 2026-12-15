(ns plethora-of-puzzles.puzzles.skyscrapers-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.skyscrapers :as sky]))

(def expected-5x5
  [[5 2 1 3 4]
   [4 5 3 2 1]
   [1 3 2 4 5]
   [3 1 4 5 2]
   [2 4 5 1 3]])

(def sample-6x6
  {:top    [2 3 3 2 1 2]
   :bottom [2 1 3 3 5 2]
   :left   [2 4 3 1 4 2]
   :right  [2 3 3 3 1 4]})

(def expected-6x6
  [[4 3 1 2 6 5]
   [1 2 4 6 5 3]
   [3 5 6 1 4 2]
   [6 1 2 5 3 4]
   [2 4 5 3 1 6]
   [5 6 3 4 2 1]])

(deftest skyscrapers-5x5-unique-test
  (testing "5x5 Skyscrapers solves uniquely"
    (let [all-sols (doall (sky/solutions sky/sample-puzzle))]
      (is (= 1 (count all-sols)))
      (is (= expected-5x5 (first all-sols)))
      (is (= expected-5x5 (sky/solve sky/sample-puzzle))))))

(deftest skyscrapers-6x6-unique-test
  (testing "6x6 Skyscrapers solves uniquely"
    (let [all-sols (doall (sky/solutions sample-6x6))]
      (is (= 1 (count all-sols)))
      (is (= expected-6x6 (first all-sols))))))
