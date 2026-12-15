(ns plethora-of-puzzles.puzzles.flow-free-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.flow-free :as ff]))

(def expected-5x5
  '[[R R R G G]
    [B B R G Y]
    [B O R G Y]
    [B O O G Y]
    [B B O Y Y]])

;; 7x7 Flow Free board (7 color pairs: R, G, B, Y, O, P, C)
(def sample-7x7
  '[[- - - - - - -]
    [- - Y - - B -]
    [- - O - - - G]
    [- - - R - - C]
    [- - - O - - -]
    [R - Y P G - -]
    [P - - - B - C]])

(deftest flow-free-5x5-all-three-formulations-test
  (testing "All three Flow Free formulations (:level, :acyclic, :multi-path) agree on the unique 5x5 solution"
    (let [s-level (ff/solve ff/sample-puzzle {:formulation :level})
          s-acyc  (ff/solve ff/sample-puzzle {:formulation :acyclic})
          s-path  (ff/solve ff/sample-puzzle {:formulation :multi-path})
          all-sols (doall (ff/solutions ff/sample-puzzle {:formulation :level}))]
      (is (= 1 (count all-sols)))
      (is (= expected-5x5 s-level))
      (is (= expected-5x5 s-acyc))
      (is (= expected-5x5 s-path)))))

(deftest flow-free-7x7-all-three-formulations-test
  (testing "7x7 Flow Free solves consistently across :level, :acyclic, and :multi-path (with :no-2x2?)"
    (let [s-level (ff/solve sample-7x7 {:formulation :level :no-2x2? true})
          s-acyc  (ff/solve sample-7x7 {:formulation :acyclic :no-2x2? true})
          s-path  (ff/solve sample-7x7 {:formulation :multi-path :no-2x2? true})]
      (is (some? s-level))
      (is (= s-level s-acyc))
      (is (= s-level s-path)))))
