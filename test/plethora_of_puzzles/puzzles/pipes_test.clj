(ns plethora-of-puzzles.puzzles.pipes-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.pipes :as pip]))

(def sample-5x5
  '[[L E E E E]
    [T E T L I]
    [T I T E T]
    [T L T T T]
    [E E E E E]])

(defn- valid-pipes?
  [solved]
  (let [rows (count solved)
        cols (count (first solved))
        opp  {:N :S :S :N :E :W :W :E}
        delta {:N [-1 0] :S [1 0] :E [0 1] :W [0 -1]}
        ;; Build undirected edge set from matching arms
        edges (for [r (range rows) c (range cols)
                    d (get-in solved [r c])
                    :let [[dr dc] (delta d) nr (+ r dr) nc (+ c dc)]]
                [[r c] d [nr nc]])]
    (and
      ;; Every arm stays in bounds and matches neighbor's opposite arm
      (every? (fn [[_ d [nr nc]]]
                (and (<= 0 nr (dec rows))
                     (<= 0 nc (dec cols))
                     (contains? (get-in solved [nr nc]) (opp d))))
              edges)
      ;; Total undirected edges = R*C - 1 (tree edge count) and connected!
      (= (dec (* rows cols)) (quot (count edges) 2))
      (let [visited (loop [q [[0 0]] seen #{[0 0]}]
                      (if (empty? q)
                        seen
                        (let [[r c] (peek q)
                              nxt (for [d (get-in solved [r c])
                                        :let [[dr dc] (delta d) p [(+ r dr) (+ c dc)]]
                                        :when (not (contains? seen p))]
                                    p)]
                          (recur (into (pop q) nxt) (into seen nxt)))))]
        (= (count visited) (* rows cols))))))

(deftest pipes-4x4-unique-test
  (testing "4x4 Pipes solves uniquely to a valid spanning tree via fd/tree"
    (let [all-sols (doall (pip/solutions pip/sample-puzzle))]
      (is (= 1 (count all-sols)))
      (is (valid-pipes? (first all-sols)))
      (is (= (first all-sols) (pip/solve pip/sample-puzzle))))))

(deftest pipes-5x5-unique-test
  (testing "5x5 Pipes solves uniquely to a valid spanning tree via fd/tree"
    (let [all-sols (doall (pip/solutions sample-5x5))]
      (is (= 1 (count all-sols)))
      (is (valid-pipes? (first all-sols))))))
