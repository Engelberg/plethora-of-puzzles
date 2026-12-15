(ns plethora-of-puzzles.puzzles.tents-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.tents :as tents]))

(def sample-6x6
  {:grid '[[T - - - - T]
           [- - - T - -]
           [- T - - - T]
           [- - - - - -]
           [- - T - T -]
           [- - - - - -]]
   :rows [2 0 2 1 1 1]
   :cols [1 2 0 1 2 1]})

(def expected-6x6
  '[[T A . . A T]
    [. . . T . .]
    [A T . A . T]
    [. . . . . A]
    [. A T . T .]
    [. . . . A .]])

(deftest tents-6x6-unique-test
  (testing "6x6 Tents puzzle solves uniquely to the expected tent placement"
    (let [all-sols (doall (tents/solutions sample-6x6))]
      (is (= 1 (count all-sols)))
      (is (= expected-6x6 (first all-sols)))
      (is (= expected-6x6 (tents/solve sample-6x6)))
      (is (= :sat (:solver (meta (first all-sols))))))))

(deftest tents-distinct-matchings-test
  (testing "Symmetric tree-tent cycle still yields a single distinct tent placement"
    ;; Four tents at corners (0,0),(0,2),(2,0),(2,2) and four trees at edge midpoints
    ;; admit two distinct bipartite matchings for the exact same tent board.
    (let [cycle-puzzle {:grid '[[- T -]
                                [T - T]
                                [- T -]]
                        :rows [2 0 2]
                        :cols [2 0 2]}
          all-sols (doall (tents/solutions cycle-puzzle))]
      (is (= 1 (count all-sols)))
      (is (= '[[A T A]
               [T . T]
               [A T A]]
             (first all-sols))))))
