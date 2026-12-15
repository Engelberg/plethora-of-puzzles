(ns plethora-of-puzzles.puzzles.nonograms-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.nonograms :as nono]))

(def expected-5x5
  '[[. X . X .]
    [X X X X X]
    [X X X X X]
    [. X X X .]
    [. . X . .]])

(def expected-colored-5x5
  '[[R R . B .]
    [R B B B .]
    [. B R R R]
    [. . R B R]
    [B B R . .]])

(def sample-10x10
  {:rows [[4] [2 2] [1 1] [1 2 2 1] [1 2 2 1] [1 1] [1 1 1 1] [1 4 1] [1 1] [4]]
   :cols [[4] [1 1] [1 2 1 1] [2 2 1 1] [1 1 1] [1 1 1] [2 2 1 1] [1 2 1 1] [1 1] [4]]})

(def expected-10x10
  '[[. . . X X X X . . .]
    [. . X X . . X X . .]
    [. X . . . . . . X .]
    [X . X X . . X X . X]
    [X . X X . . X X . X]
    [X . . . . . . . . X]
    [X . X . . . . X . X]
    [. X . X X X X . X .]
    [. . X . . . . X . .]
    [. . . X X X X . . .]])

(deftest nonogram-5x5-unique-test
  (testing "5x5 monochrome Nonogram solves uniquely via fd/regular"
    (let [all-sols (doall (nono/solutions nono/sample-puzzle))]
      (is (= 1 (count all-sols)))
      (is (= expected-5x5 (first all-sols)))
      (is (= expected-5x5 (nono/solve nono/sample-puzzle))))))

(deftest nonogram-colored-5x5-unique-test
  (testing "5x5 2-color Nonogram (different-color blocks may touch) solves uniquely"
    (let [all-sols (doall (nono/solutions nono/sample-colored-puzzle))]
      (is (= 1 (count all-sols)))
      (is (= expected-colored-5x5 (first all-sols))))))

(deftest nonogram-10x10-unique-test
  (testing "10x10 monochrome Nonogram solves uniquely"
    (let [all-sols (doall (nono/solutions sample-10x10))]
      (is (= 1 (count all-sols)))
      (is (= expected-10x10 (first all-sols))))))
