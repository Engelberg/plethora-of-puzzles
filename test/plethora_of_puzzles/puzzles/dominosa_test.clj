(ns plethora-of-puzzles.puzzles.dominosa-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.dominosa :as dom]))

;; 4x5 (pips 0..3, 10 dominoes)
(def sample-4x5
  '[[2 2 3 0 3]
    [0 1 0 0 1]
    [2 0 3 3 1]
    [2 1 3 1 2]])

;; 6x7 (pips 0..5, 21 dominoes)
(def sample-6x7
  '[[0 4 2 0 1 5 5]
    [5 1 0 3 2 1 5]
    [5 4 4 2 5 0 3]
    [2 3 2 1 4 3 3]
    [1 1 2 0 0 2 4]
    [1 3 0 5 4 3 4]])

(defn- valid-dominosa?
  "Independent verifier for a Dominosa solution."
  [board dominoes]
  (let [rows (count board)
        cols (count (first board))
        max-pip (apply max (apply concat board))
        expected-cells (set (for [r (range rows) c (range cols)] [r c]))
        covered-cells (mapcat identity dominoes)
        expected-pairs (set (for [a (range (inc max-pip)) b (range a (inc max-pip))] [a b]))
        actual-pairs (map (fn [[p1 p2]]
                            (let [v1 (get-in board p1)
                                  v2 (get-in board p2)]
                              (if (<= v1 v2) [v1 v2] [v2 v1])))
                          dominoes)]
    (and (= (count covered-cells) (count expected-cells))
         (= (set covered-cells) expected-cells)
         (= (count actual-pairs) (count expected-pairs))
         (= (set actual-pairs) expected-pairs)
         (every? (fn [[[r1 c1] [r2 c2]]]
                   (= 1 (+ (Math/abs (- r1 r2)) (Math/abs (- c1 c2)))))
                 dominoes))))

(deftest dominosa-4x5-unique-test
  (testing "4x5 (0..3) Dominosa puzzle solves uniquely and covers every cell and pip pair"
    (let [all-sols (doall (dom/solutions sample-4x5))]
      (is (= 1 (count all-sols)))
      (is (valid-dominosa? sample-4x5 (first all-sols)))
      (is (= :sat (:solver (meta (first all-sols))))))))

(deftest dominosa-6x7-unique-test
  (testing "6x7 (0..5) Dominosa puzzle solves uniquely"
    (let [all-sols (doall (dom/solutions sample-6x7))]
      (is (= 1 (count all-sols)))
      (is (valid-dominosa? sample-6x7 (first all-sols)))
      (is (= :sat (:solver (meta (first all-sols))))))))
