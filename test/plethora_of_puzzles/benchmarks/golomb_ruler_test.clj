(ns plethora-of-puzzles.benchmarks.golomb-ruler-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.benchmarks.golomb-ruler :as gr]))

(defn- valid-golomb? [n marks]
  (let [diffs (for [i (range n) j (range (inc i) n)]
                (- (marks j) (marks i)))]
    (and (= n (count marks))
         (= 0 (first marks))
         (apply < marks)
         (= (count diffs) (count (set diffs))))))

(deftest golomb-ruler-optimal-lengths-test
  (testing "Proves known CSPLib #6 optimal Golomb Ruler lengths for n = 4, 5, 6, 7"
    (doseq [[n expected-len] [[4 6] [5 11] [6 17] [7 25]]]
      (let [marks (gr/solve n)]
        (is (valid-golomb? n marks))
        (is (= expected-len (peek marks)))
        (is (= expected-len (:objective (meta marks))))))))
