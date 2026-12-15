(ns plethora-of-puzzles.puzzles.abc-view-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.abc-view :as abc]))

(def expected-5x5
  '[[B . . A C]
    [C . . B A]
    [. A B C .]
    [A B C . .]
    [. C A . B]])

(deftest abc-view-5x5-unique-test
  (testing "5x5 ABC View (letters A..C) solves uniquely"
    (let [all-sols (doall (abc/solutions abc/sample-puzzle))]
      (is (= 1 (count all-sols)))
      (is (= expected-5x5 (first all-sols)))
      (is (= expected-5x5 (abc/solve abc/sample-puzzle))))))
