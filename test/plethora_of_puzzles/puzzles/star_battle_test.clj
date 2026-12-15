(ns plethora-of-puzzles.puzzles.star-battle-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.star-battle :as sb]))

(def sample-5x5
  '[[c c c e e]
    [c c c c a]
    [d b c a a]
    [d b a a a]
    [b b a a a]])

(def sample-8x8-2star
  '[[b b b h h h d d]
    [b b b h h h d d]
    [f f h h h d d d]
    [f f f h h d d g]
    [f f f e h g g g]
    [a a e e e e g g]
    [a a a e c c c c]
    [a a a e e c c c]])

(defn- valid-star-battle?
  "Independent verifier for a Star Battle solution."
  [region-grid k solved]
  (let [rows (count region-grid)
        cols (count (first region-grid))
        star? (fn [r c] (= '* (get-in solved [r c])))
        stars (for [r (range rows) c (range cols) :when (star? r c)] [r c])
        by-region (group-by (fn [[r c]] (get-in region-grid [r c]))
                            (for [r (range rows) c (range cols)] [r c]))]
    (and
      (every? #(= k (count (filter (fn [c] (star? % c)) (range cols)))) (range rows))
      (every? #(= k (count (filter (fn [r] (star? r %)) (range rows)))) (range cols))
      (every? (fn [[_ cells]] (= k (count (filter (fn [[r c]] (star? r c)) cells)))) by-region)
      (every? true?
              (for [[r1 c1] stars
                    [r2 c2] stars
                    :when (not= [r1 c1] [r2 c2])]
                (or (> (Math/abs (- r1 r2)) 1)
                    (> (Math/abs (- c1 c2)) 1)))))))

(deftest star-battle-5x5-unique-test
  (testing "5x5 1-star Star Battle puzzle solves uniquely"
    (let [all-sols (doall (sb/solutions sample-5x5 1))]
      (is (= 1 (count all-sols)))
      (is (valid-star-battle? sample-5x5 1 (first all-sols)))
      (is (= (first all-sols) (sb/solve sample-5x5 1)))
      (is (= :sat (:solver (meta (first all-sols))))))))

(deftest star-battle-8x8-2star-unique-test
  (testing "8x8 2-star Star Battle puzzle solves uniquely"
    (let [all-sols (doall (sb/solutions sample-8x8-2star 2))]
      (is (= 1 (count all-sols)))
      (is (valid-star-battle? sample-8x8-2star 2 (first all-sols)))
      (is (= :sat (:solver (meta (first all-sols))))))))
