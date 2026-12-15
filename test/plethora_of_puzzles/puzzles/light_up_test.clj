(ns plethora-of-puzzles.puzzles.light-up-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.light-up :as lu]))

(def sample-7x7
  '[[- - - - 2 - -]
    [- 1 - - - - -]
    [- - - 0 - X -]
    [- - 0 X 1 - -]
    [- X - 1 - - -]
    [- - - - - 0 -]
    [- - 2 - - - -]])

(defn- valid-light-up?
  "Independent rule verifier for a decoded Light Up board."
  [puzzle solved]
  (let [rows (count puzzle)
        cols (count (first puzzle))
        wall? (fn [r c] (not= '- (get-in puzzle [r c])))
        bulb? (fn [r c] (= 'L (get-in solved [r c])))]
    (and
      ;; Walls preserved
      (every? true?
              (for [r (range rows) c (range cols) :when (wall? r c)]
                (= (get-in puzzle [r c]) (get-in solved [r c]))))
      ;; Every white cell is illuminated and no two bulbs see each other
      (every? true?
              (for [r (range rows) c (range cols) :when (not (wall? r c))]
                (let [ray (fn [dr dc]
                            (->> (iterate (fn [[rr cc]] [(+ rr dr) (+ cc dc)]) [(+ r dr) (+ c dc)])
                                 (take-while (fn [[rr cc]]
                                               (and (<= 0 rr (dec rows))
                                                    (<= 0 cc (dec cols))
                                                    (not (wall? rr cc)))))))
                      visible (concat [[r c]] (ray -1 0) (ray 1 0) (ray 0 -1) (ray 0 1))
                      other-visible (rest visible)]
                  (and (some (fn [[rr cc]] (bulb? rr cc)) visible)
                       (or (not (bulb? r c))
                           (not-any? (fn [[rr cc]] (bulb? rr cc)) other-visible))))))
      ;; Numbered wall clues satisfied
      (every? true?
              (for [r (range rows) c (range cols)
                    :let [v (get-in puzzle [r c])]
                    :when (integer? v)]
                (= v (count (for [[dr dc] [[-1 0] [1 0] [0 -1] [0 1]]
                                  :let [nr (+ r dr) nc (+ c dc)]
                                  :when (and (<= 0 nr (dec rows))
                                             (<= 0 nc (dec cols))
                                             (bulb? nr nc))]
                              true))))))))

(deftest light-up-7x7-unique-test
  (testing "7x7 Light Up puzzle solves uniquely and passes rule verification"
    (let [all-sols (doall (lu/solutions sample-7x7))]
      (is (= 1 (count all-sols)))
      (is (valid-light-up? sample-7x7 (first all-sols)))
      (is (= (first all-sols) (lu/solve sample-7x7)))
      (is (= :sat (:solver (meta (first all-sols))))))))
