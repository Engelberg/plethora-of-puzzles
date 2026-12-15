(ns plethora-of-puzzles.puzzles.hidato-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.hidato :as hid]))

(def expected-5x5
  [[1  25 24 23 22]
   [2   4 18 19 21]
   [5   3 11 17 20]
   [7   6 10 12 16]
   [8   9 13 14 15]])

(deftest hidato-5x5-both-viewpoints-test
  (testing "5x5 Hidato solves uniquely and both :step and :path formulations agree"
    (let [all-sols (doall (hid/solutions hid/sample-puzzle {:formulation :step}))
          s-path   (hid/solve hid/sample-puzzle {:formulation :path})]
      (is (= 1 (count all-sols)))
      (is (= expected-5x5 (first all-sols)))
      (is (= expected-5x5 s-path)))))
