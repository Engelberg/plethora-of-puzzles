(ns plethora-of-puzzles.puzzles.battleships-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.battleships :as bs]))

(defn- extract-ships
  "Extract connected ship components from a decoded board and check straightness + no diagonal contact."
  [board]
  (let [rows (count board)
        cols (count (first board))
        ship-cells (into #{}
                         (for [r (range rows) c (range cols)
                               :when (not= '. (get-in board [r c]))]
                           [r c]))]
    (loop [rem ship-cells comps []]
      (if (empty? rem)
        comps
        (let [start (first rem)
              comp  (loop [q [start] vis #{start}]
                      (if (empty? q)
                        vis
                        (let [[r c] (first q)
                              ;; 8-neighborhood flood fill: any diagonal touch merges components
                              ;; and makes a non-straight component, failing validation!
                              nbrs (for [dr [-1 0 1] dc [-1 0 1]
                                         :when (not (and (zero? dr) (zero? dc)))
                                         :let [p [(+ r dr) (+ c dc)]]
                                         :when (and (contains? ship-cells p)
                                                    (not (contains? vis p)))]
                                     p)]
                          (recur (into (subvec q 1) nbrs) (into vis nbrs)))))]
          (recur (apply disj rem comp) (conj comps comp)))))))

(defn- straight-ship? [cells]
  (let [rs (map first cells)
        cs (map second cells)
        n  (count cells)]
    (or (= n 1)
        (and (apply = rs) (= (range (apply min cs) (inc (apply max cs))) (sort cs)))
        (and (apply = cs) (= (range (apply min rs) (inc (apply max rs))) (sort rs))))))

(defn- valid-battleships? [{:keys [fleet rows cols grid]} board]
  (let [fleet  (or fleet bs/standard-fleet)
        n-rows (count rows)
        n-cols (count cols)
        ships  (extract-ships board)]
    (and
      ;; Exact fleet sizes and straight non-touching ships
      (every? straight-ship? ships)
      (= (sort fleet) (sort (map count ships)))
      ;; Row counts
      (every? (fn [r]
                (let [k (nth rows r)]
                  (or (not (integer? k))
                      (= k (count (remove #{'.} (board r)))))))
              (range n-rows))
      ;; Column counts
      (every? (fn [c]
                (let [k (nth cols c)]
                  (or (not (integer? k))
                      (= k (count (remove #{'.} (map #(nth % c) board)))))))
              (range n-cols))
      ;; Cell hints respected
      (or (nil? grid)
          (every? true?
                  (for [r (range n-rows) c (range n-cols)
                        :let [h (get-in grid [r c])
                              v (get-in board [r c])]
                        :when (and (some? h) (not= h '-))]
                    (case h
                      . (= v '.)
                      X (not= v '.)
                      (= v h))))))))

(deftest battleships-6x6-unique-test
  (testing "6x6 Battleships solves cleanly on pure :sat with a unique solution"
    (let [sol  (bs/solve bs/sample-puzzle {:stats true})
          sols (vec (bs/solutions bs/sample-puzzle))]
      (is (some? sol))
      (is (valid-battleships? bs/sample-puzzle sol))
      (is (= 1 (count sols)))
      (is (= :sat (:solver (meta sol))))
      (is (zero? (:pb-constraints (meta sol))))
      (is (= '[[O . . . . .]
               [. . . . . O]
               [. N . . . .]
               [. S . . W E]
               [. . . . . .]
               [O . . W M E]]
             sol))
      (is (string? (bs/format-solution sol))))))

(deftest battleships-10x10-unique-test
  (testing "Classic 10x10 Battleships (standard 10-ship fleet, 3 hints) has a unique solution"
    (let [sol  (bs/solve bs/sample-10x10 {:stats true})
          sols (vec (bs/solutions bs/sample-10x10))]
      (is (some? sol))
      (is (valid-battleships? bs/sample-10x10 sol))
      (is (= 1 (count sols)))
      (is (= :sat (:solver (meta sol))))
      (is (zero? (:pb-constraints (meta sol)))))))

(deftest battleships-generic-X-hint-test
  (testing "Generic `X` (any ship segment) and `.` (water) hints work cleanly"
    (let [pz  (-> bs/sample-puzzle
                  (assoc-in [:grid 2 1] 'X)
                  (assoc-in [:grid 0 0] 'X)
                  (assoc-in [:grid 0 1] '.))
          sol (bs/solve pz)]
      (is (some? sol))
      (is (valid-battleships? pz sol)))))
