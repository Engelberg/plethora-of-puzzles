(ns plethora-of-puzzles.puzzles.lights-out-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.lights-out :as lo]))

(defn- count-presses [press-board]
  (count (filter #{'P} (apply concat press-board))))

(defn- clears-all-lights? [board press-board]
  (let [rows (count board)
        cols (count (first board))]
    (every?
      (fn [[r c]]
        (let [toggles (count
                        (for [[dr dc] [[0 0] [-1 0] [1 0] [0 -1] [0 1]]
                              :let [nr (+ r dr) nc (+ c dc)]
                              :when (and (<= 0 nr (dec rows))
                                         (<= 0 nc (dec cols))
                                         (= 'P (get-in press-board [nr nc])))]
                          1))]
          (zero? (mod (+ (get-in board [r c]) toggles) 2))))
      (for [r (range rows) c (range cols)] [r c]))))

(deftest lights-out-all-on-5x5-test
  (testing "Classic 5x5 all-on board has 4 valid solutions, all with 15 presses"
    (let [all-sols (vec (lo/solutions lo/all-on-5x5))
          min-sol  (lo/solve-minimal lo/all-on-5x5)]
      (is (= 4 (count all-sols)))
      (is (every? #(clears-all-lights? lo/all-on-5x5 %) all-sols))
      (is (= 15 (:objective (meta min-sol))))
      (is (= 15 (count-presses min-sol)))
      (is (string? (lo/format-solution min-sol))))))

(deftest lights-out-minimize-presses-test
  (testing "sample-5x5 has 4 solutions (3, 11, 11, 19 presses) and solve-minimal proves 3"
    (let [all-sols (vec (lo/solutions lo/sample-5x5))
          min-sol  (lo/solve-minimal lo/sample-5x5)]
      (is (= 4 (count all-sols)))
      (is (= [3 11 11 19] (sort (map count-presses all-sols))))
      (is (clears-all-lights? lo/sample-5x5 min-sol))
      (is (= 3 (:objective (meta min-sol))))
      (is (= 3 (count-presses min-sol))))))

(deftest lights-out-unsolvable-test
  (testing "Single-lit-corner 5x5 board is provably unsolvable over GF(2)"
    (is (nil? (lo/solve lo/unsolvable-5x5)))
    (is (nil? (lo/solve-minimal lo/unsolvable-5x5)))))
