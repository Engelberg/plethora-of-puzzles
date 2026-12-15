(ns plethora-of-puzzles.puzzles.binairo-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.binairo :as bin]))

(def expected-6x6
  [[1 0 1 0 0 1]
   [0 1 0 1 1 0]
   [1 0 0 1 1 0]
   [0 1 1 0 0 1]
   [0 1 1 0 1 0]
   [1 0 0 1 0 1]])

(def sample-8x8
  '[[0 - - - - - - -]
    [- - - - - - - -]
    [0 - - 1 1 - - -]
    [- - - - - - 0 -]
    [- - - - - - - -]
    [- - - 0 - - - 0]
    [- 1 - - - - - 1]
    [0 - - - 1 - - -]])

(def expected-8x8
  [[0 0 1 1 0 1 1 0]
   [1 0 1 0 0 1 0 1]
   [0 1 0 1 1 0 1 0]
   [1 0 1 0 1 0 0 1]
   [0 1 0 1 0 1 1 0]
   [1 0 1 0 0 1 1 0]
   [1 1 0 0 1 0 0 1]
   [0 1 0 1 1 0 0 1]])

(deftest binairo-6x6-unique-test
  (testing "6x6 Binairo solves uniquely"
    (let [all-sols (doall (bin/solutions bin/sample-puzzle))]
      (is (= 1 (count all-sols)))
      (is (= expected-6x6 (first all-sols)))
      (is (= expected-6x6 (bin/solve bin/sample-puzzle))))))

(deftest binairo-8x8-unique-test
  (testing "8x8 Binairo with only 11 givens solves uniquely"
    (let [all-sols (doall (bin/solutions sample-8x8))]
      (is (= 1 (count all-sols)))
      (is (= expected-8x8 (first all-sols))))))

(deftest unruly-variant-test
  (testing "Unruly variant ({:unique-lines? false}) accepts repeated rows/cols"
    ;; A 4x4 blank grid has fewer solutions with unique-lines? true than false
    (let [blank '[[- - - -] [- - - -] [- - - -] [- - - -]]
          n-binairo (count (bin/solutions blank))
          n-unruly  (count (bin/solutions blank {:unique-lines? false}))]
      (is (pos? n-binairo))
      (is (> n-unruly n-binairo)))))
