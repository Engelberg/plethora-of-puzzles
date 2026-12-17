(ns plethora-of-puzzles.puzzles.minesweeper-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.minesweeper :as ms]))

(def sample-6x6
  '[[2 - 1 1 - 2]
    [- 3 - - 2 -]
    [1 - - 2 - 1]
    [1 - 2 - 2 1]
    [- 2 - 2 - 2]
    [2 - 1 1 2 -]])

(def expected-6x6
  '[[2 * 1 1 * 2]
    [* 3 . . 2 *]
    [1 . * 2 . 1]
    [1 . 2 * 2 1]
    [* 2 . 2 * 2]
    [2 * 1 1 2 *]])

(deftest minesweeper-6x6-unique-test
  (testing "6x6 Minesweeper board solves uniquely to the expected mine layout"
    (let [all-sols (doall (ms/solutions sample-6x6))]
      (is (= 1 (count all-sols)))
      (is (= expected-6x6 (first all-sols)))
      (is (= expected-6x6 (ms/solve sample-6x6)))
      (is (= :sat (:solver (meta (first all-sols))))))))

(deftest minesweeper-total-mines-test
  (testing "Global total-mines constraint disambiguates an otherwise underdetermined board"
    (let [board '[[1 -]
                  [- -]]]
      ;; Without total-mines, 3 placements satisfy the single '1' clue
      (is (= 3 (count (ms/solutions board))))
      ;; With total-mines = 1 and knowing all 3 unknowns neighbor (0,0), still 3;
      ;; with a 1x3 board [- 1 -] and total-mines = 1, 2 solutions; with total-mines = 2, unsat!
      (is (nil? (ms/solve '[[1 -] [- -]] 2))))))

(deftest minesweeper-deduction-test
  (testing "Classic 1-2-1 Minesweeper pattern forces mines at the ends and safe in the middle"
    (let [board '[[- - -]
                  [1 2 1]
                  [0 0 0]]
          deduced (ms/deduce-cells board)]
      (is (= #{[0 0] [0 2]} (:mines deduced)))
      (is (= #{[0 1]} (:safe deduced)))))
  (testing "Unconstrained cells stay unknown unless the total mine count forces them"
    (let [board '[[1 - - -]]]
      (is (= {:mines #{[0 1]} :safe #{}} (ms/deduce-cells board)))
      (is (= {:mines #{[0 1]} :safe #{[0 2] [0 3]}} (ms/deduce-cells board 1)))))
  (testing "A consistent board can have no forced cells"
    (is (= {:mines #{} :safe #{}} (ms/deduce-cells '[[- 1 -]]))))
  (testing "Inconsistent clues have no valid completion"
    (is (nil? (ms/deduce-cells '[[0 - 1]])))))
