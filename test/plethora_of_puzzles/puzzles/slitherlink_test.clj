(ns plethora-of-puzzles.puzzles.slitherlink-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.slitherlink :as sl]))

(defn- valid-slitherlink?
  "Independent verifier: single non-empty closed cycle + every cell clue satisfied."
  [board edges]
  (let [rows (count board)
        cols (count (first board))
        adj  (reduce (fn [m [u v]]
                       (-> m (update u (fnil conj []) v)
                             (update v (fnil conj []) u)))
                     {}
                     edges)
        verts (set (keys adj))]
    (and
      (seq edges)
      ;; Every visited vertex has degree 2
      (every? #(= 2 (count (adj %))) verts)
      ;; Single connected component
      (let [visited (loop [q [(first verts)] seen #{(first verts)}]
                      (if (empty? q)
                        seen
                        (let [u (peek q)
                              nxt (remove seen (adj u))]
                          (recur (into (pop q) nxt) (into seen nxt)))))]
        (= (count visited) (count verts)))
      ;; Every numbered cell matches its exact edge count
      (every? true?
              (for [r (range rows) c (range cols)
                    :let [clue (get-in board [r c])]
                    :when (integer? clue)]
                (= clue (count (filter edges
                                       [[[r c] [r (inc c)]]
                                        [[(inc r) c] [(inc r) (inc c)]]
                                        [[r c] [(inc r) c]]
                                        [[r (inc c)] [(inc r) (inc c)]]]))))))))

(deftest slitherlink-5x5-unique-test
  (testing "5x5 Slitherlink solves uniquely via fd/hcp"
    (let [all-sols (doall (sl/solutions sl/sample-puzzle))]
      (is (= 1 (count all-sols)))
      (is (valid-slitherlink? sl/sample-puzzle (first all-sols)))
      (is (= (first all-sols) (sl/solve sl/sample-puzzle))))))
