(ns plethora-of-puzzles.puzzles.slant-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.slant :as sla]))

(def expected-4x4
  [["/" "\\" "\\" "/"]
   ["/" "/"  "\\" "/"]
   ["/" "/"  "\\" "/"]
   ["/" "/"  "/"  "/"]])

(deftest slant-4x4-unique-test
  (testing "4x4 Slant solves uniquely via fd/acyclic {:spanning true}"
    (let [all-sols (doall (sla/solutions sla/sample-puzzle))]
      (is (= 1 (count all-sols)))
      (is (= expected-4x4 (first all-sols)))
      (is (= expected-4x4 (sla/solve sla/sample-puzzle))))))
