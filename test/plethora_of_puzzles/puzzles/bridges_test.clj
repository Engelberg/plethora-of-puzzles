(ns plethora-of-puzzles.puzzles.bridges-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.bridges :as br]))

(defn- valid-bridges?
  [board bridges]
  (let [rows (count board)
        cols (count (first board))
        islands (set (for [r (range rows) c (range cols) :when (integer? (get-in board [r c]))] [r c]))
        adj (reduce-kv (fn [m [u v] cnt]
                         (-> m (update u (fnil conj []) [v cnt])
                               (update v (fnil conj []) [u cnt])))
                       {}
                       bridges)]
    (and
      ;; Every bridge count is 1 or 2
      (every? #{1 2} (vals bridges))
      ;; Every island degree matches its clue
      (every? (fn [pos]
                (= (get-in board pos)
                   (reduce + (map second (get adj pos [])))))
              islands)
      ;; All islands form a single connected component
      (let [visited (loop [q [(first islands)] seen #{(first islands)}]
                      (if (empty? q)
                        seen
                        (let [u (peek q)
                              nxt (remove seen (map first (get adj u [])))]
                          (recur (into (pop q) nxt) (into seen nxt)))))]
        (= visited islands)))))

(deftest bridges-7x7-unique-test
  (testing "7x7 Hashiwokakero (Bridges) solves uniquely via fd/connected {:spanning true}"
    (let [all-sols (doall (br/solutions br/sample-puzzle))]
      (is (= 1 (count all-sols)))
      (is (valid-bridges? br/sample-puzzle (first all-sols)))
      (is (= (first all-sols) (br/solve br/sample-puzzle)))
      (is (= :sat (:solver (meta (first all-sols))))))))
