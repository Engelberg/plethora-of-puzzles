(ns plethora-of-puzzles.puzzles.masyu-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.masyu :as ma]))

(defn- single-cycle? [edges]
  (let [adj (reduce (fn [m [u v]]
                      (-> m (update u (fnil conj []) v)
                            (update v (fnil conj []) u)))
                    {}
                    edges)
        verts (set (keys adj))]
    (and (seq edges)
         (every? #(= 2 (count (adj %))) verts)
         (let [visited (loop [q [(first verts)] seen #{(first verts)}]
                         (if (empty? q)
                           seen
                           (let [u (peek q)
                                 nxt (remove seen (adj u))]
                             (recur (into (pop q) nxt) (into seen nxt)))))]
           (= (count visited) (count verts))))))

(deftest masyu-5x5-unique-test
  (testing "5x5 Masyu solves uniquely to a single closed loop satisfying all pearl rules"
    (let [all-sols (doall (ma/solutions ma/sample-puzzle))]
      (is (= 1 (count all-sols)))
      (is (single-cycle? (first all-sols)))
      (is (= (first all-sols) (ma/solve ma/sample-puzzle))))))
