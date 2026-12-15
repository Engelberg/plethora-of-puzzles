(ns plethora-of-puzzles.puzzles.yajilin-test
  (:require [clojure.set]
            [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.yajilin :as yaj]))

(defn- valid-yajilin?
  [board {:keys [shaded edges]}]
  (let [rows (count board)
        cols (count (first board))
        clue? (fn [r c] (vector? (get-in board [r c])))
        blanks (set (for [r (range rows) c (range cols) :when (not (clue? r c))] [r c]))
        adj (reduce (fn [m [u v]]
                      (-> m (update u (fnil conj []) v)
                            (update v (fnil conj []) u)))
                    {}
                    edges)
        loop-nodes (set (keys adj))]
    (and
      ;; Loop nodes and shaded cells partition all blank cells
      (empty? (clojure.set/intersection loop-nodes shaded))
      (= blanks (clojure.set/union loop-nodes shaded))
      ;; Single closed cycle
      (seq edges)
      (every? #(= 2 (count (adj %))) loop-nodes)
      (let [visited (loop [q [(first loop-nodes)] seen #{(first loop-nodes)}]
                      (if (empty? q)
                        seen
                        (let [u (peek q) nxt (remove seen (adj u))]
                          (recur (into (pop q) nxt) (into seen nxt)))))]
        (= (count visited) (count loop-nodes)))
      ;; No adjacent shaded cells
      (every? true?
              (for [[r c] shaded
                    [dr dc] [[0 1] [1 0]]]
                (not (contains? shaded [(+ r dr) (+ c dc)]))))
      ;; Arrow clue counts match
      (every? true?
              (for [r (range rows) c (range cols)
                    :let [v (get-in board [r c])]
                    :when (vector? v)
                    :let [[cnt dir] v
                          [dr dc] (case dir :U [-1 0] :D [1 0] :L [0 -1] :R [0 1])
                          ray (->> (iterate (fn [[rr cc]] [(+ rr dr) (+ cc dc)]) [(+ r dr) (+ c dc)])
                                   (take-while (fn [[rr cc]] (and (<= 0 rr (dec rows)) (<= 0 cc (dec cols))))))]]
                (= cnt (count (filter shaded ray))))))))

(deftest yajilin-6x6-unique-test
  (testing "6x6 Yajilin solves uniquely and satisfies loop, shading, and arrow rules"
    (let [all-sols (doall (yaj/solutions yaj/sample-puzzle))]
      (is (= 1 (count all-sols)))
      (is (valid-yajilin? yaj/sample-puzzle (first all-sols)))
      (is (= (first all-sols) (yaj/solve yaj/sample-puzzle))))))
