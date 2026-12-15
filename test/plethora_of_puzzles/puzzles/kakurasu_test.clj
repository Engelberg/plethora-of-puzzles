(ns plethora-of-puzzles.puzzles.kakurasu-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.kakurasu :as kak]))

(def sample-5x5
  {:rows [7 4 9 6 4]
   :cols [6 4 5 8 5]})

(def expected-5x5
  '[[. X . . X]
    [X . X . .]
    [. X X X .]
    [X . . . X]
    [. . . X .]])

(def sample-7x7
  {:rows [18 14 16 18 23 9 12]
   :cols [0 14 24 16 20 13 11]})

(defn- valid-kakurasu?
  [{:keys [rows cols]} solved]
  (let [n-rows (count rows)
        n-cols (count cols)
        shaded? (fn [r c] (= 'X (get-in solved [r c])))]
    (and
      (every? true?
              (for [r (range n-rows)
                    :let [target (nth rows r)]
                    :when (integer? target)]
                (= target (reduce + (for [c (range n-cols) :when (shaded? r c)] (inc c))))))
      (every? true?
              (for [c (range n-cols)
                    :let [target (nth cols c)]
                    :when (integer? target)]
                (= target (reduce + (for [r (range n-rows) :when (shaded? r c)] (inc r)))))))))

(deftest kakurasu-5x5-unique-test
  (testing "5x5 Kakurasu solves uniquely via weighted `exactly` (auto-dispatched to PB)"
    (let [all-sols (doall (kak/solutions sample-5x5))]
      (is (= 1 (count all-sols)))
      (is (= expected-5x5 (first all-sols)))
      (is (= expected-5x5 (kak/solve sample-5x5)))
      (is (= :pb (:solver (meta (first all-sols))))))))

(deftest kakurasu-7x7-unique-test
  (testing "7x7 Kakurasu puzzle solves uniquely via weighted `exactly`"
    (let [all-sols (doall (kak/solutions sample-7x7))]
      (is (= 1 (count all-sols)))
      (is (valid-kakurasu? sample-7x7 (first all-sols)))
      (is (= :pb (:solver (meta (first all-sols))))))))
