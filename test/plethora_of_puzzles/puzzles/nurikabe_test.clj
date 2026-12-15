(ns plethora-of-puzzles.puzzles.nurikabe-test
  (:require [clojure.set]
            [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.nurikabe :as nur]))

(defn- components
  "Return connected components of `cell-set` under 4-neighborhood."
  [cell-set]
  (loop [rem cell-set comps []]
    (if (empty? rem)
      comps
      (let [start (first rem)
            comp  (loop [q [start] seen #{start}]
                    (if (empty? q)
                      seen
                      (let [[r c] (peek q)
                            nbrs (for [[dr dc] [[-1 0] [1 0] [0 -1] [0 1]]
                                       :let [p [(+ r dr) (+ c dc)]]
                                       :when (and (contains? cell-set p) (not (contains? seen p)))]
                                   p)]
                        (recur (into (pop q) nbrs) (into seen nbrs)))))]
        (recur (clojure.set/difference rem comp) (conj comps comp))))))

(defn- valid-nurikabe?
  [board solved]
  (let [rows (count board)
        cols (count (first board))
        sea  (set (for [r (range rows) c (range cols) :when (= 'X (get-in solved [r c]))] [r c]))
        land (set (for [r (range rows) c (range cols) :when (not= 'X (get-in solved [r c]))] [r c]))
        sea-comps  (components sea)
        land-comps (components land)]
    (and
      ;; Single connected sea
      (= 1 (count sea-comps))
      ;; No 2x2 sea pool
      (every? true?
              (for [r (range (dec rows)) c (range (dec cols))]
                (not (every? sea [[r c] [r (inc c)] [(inc r) c] [(inc r) (inc c)]]))))
      ;; Every white component contains exactly one clue equal to its area
      (every? (fn [comp]
                (let [clues (keep #(let [v (get-in board %)] (when (integer? v) v)) comp)]
                  (and (= 1 (count clues))
                       (= (first clues) (count comp)))))
              land-comps))))

(deftest nurikabe-5x5-unique-test
  (testing "5x5 Nurikabe solves uniquely via multi-`fd/connected`"
    (let [all-sols (doall (nur/solutions nur/sample-puzzle))]
      (is (= 1 (count all-sols)))
      (is (valid-nurikabe? nur/sample-puzzle (first all-sols)))
      (is (= (first all-sols) (nur/solve nur/sample-puzzle))))))
