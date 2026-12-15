(ns plethora-of-puzzles.puzzles.knights-tour-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.knights-tour :as kt]))

(defn- valid-closed-tour?
  "Independent verifier: visits every cell 1..N once, and every consecutive step
   (including N -> 1) is a legal knight's move."
  [rows cols board]
  (let [n (* rows cols)
        pos-by-step (into {}
                          (for [r (range rows) c (range cols)]
                            [(get-in board [r c]) [r c]]))]
    (and (= (set (keys pos-by-step)) (set (range 1 (inc n))))
         (every? (fn [step]
                   (let [[r1 c1] (pos-by-step step)
                         [r2 c2] (pos-by-step (if (= step n) 1 (inc step)))
                         dr (Math/abs (- r1 r2))
                         dc (Math/abs (- c1 c2))]
                     (= #{1 2} #{dr dc})))
                 (range 1 (inc n))))))

(deftest knights-tour-6x6-hcp-test
  (testing "6x6 closed Knight's Tour via fd/hcp {:spanning true}"
    (let [board (kt/solve 6 6 {:formulation :hcp})]
      (is (some? board))
      (is (valid-closed-tour? 6 6 board)))))

(deftest knights-tour-6x6-circuit-test
  (testing "6x6 closed Knight's Tour via fd/circuit"
    (let [board (kt/solve 6 6 {:formulation :circuit})]
      (is (some? board))
      (is (valid-closed-tour? 6 6 board)))))

(deftest knights-tour-8x8-hcp-test
  (testing "8x8 closed Knight's Tour via fd/hcp {:spanning true}"
    (let [board (kt/solve 8 8 {:formulation :hcp})]
      (is (some? board))
      (is (valid-closed-tour? 8 8 board)))))
