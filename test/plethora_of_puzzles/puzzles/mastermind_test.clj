(ns plethora-of-puzzles.puzzles.mastermind-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.mastermind :as mm]))

(deftest number-lock-unique-test
  (testing "Classic 3-digit 'Crack the Code' Number Lock puzzle solves uniquely to [0 4 2]"
    (let [all-sols (doall (mm/solutions mm/sample-number-lock))]
      (is (= 1 (count all-sols)))
      (is (= [0 4 2] (first all-sols)))
      (is (= [0 4 2] (mm/solve mm/sample-number-lock))))))

(deftest mastermind-duplicates-unique-test
  (testing "4-peg, 6-color Mastermind with repeated color solves uniquely to [R B R G]"
    (let [all-sols (doall (mm/solutions mm/sample-mastermind))]
      (is (= 1 (count all-sols)))
      (is (= '[R B R G] (first all-sols)))
      (is (= '[R B R G] (mm/solve mm/sample-mastermind))))))
