(ns plethora-of-puzzles.puzzles.aquarium-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.aquarium :as aq]))

(defn- valid-aquarium? [{:keys [regions rows cols]} board]
  (let [n-rows (count regions)
        n-cols (count (first regions))
        water? (fn [r c] (= 'W (get-in board [r c])))
        by-tank (group-by (fn [[r c]] (get-in regions [r c]))
                          (for [r (range n-rows) c (range n-cols)] [r c]))]
    (and
      ;; Row clues
      (every? (fn [r]
                (let [k (nth rows r)]
                  (or (not (integer? k))
                      (= k (count (filter #(water? r %) (range n-cols)))))))
              (range n-rows))
      ;; Column clues
      (every? (fn [c]
                (let [k (nth cols c)]
                  (or (not (integer? k))
                      (= k (count (filter #(water? % c) (range n-rows)))))))
              (range n-cols))
      ;; Tank level-surface & gravity physics
      (every? (fn [[_ cells]]
                (let [rows-in-tank (sort-by key (group-by first cells))
                      row-states   (map (fn [[_ cs]]
                                          (let [ws (map (fn [[r c]] (water? r c)) cs)]
                                            (if (apply = ws) (first ws) :invalid)))
                                        rows-in-tank)]
                  (and (not-any? #{:invalid} row-states)
                       ;; Once true (water), every lower row in the tank must also be true
                       (every? (fn [[upper lower]] (or (not upper) lower))
                               (partition 2 1 row-states)))))
              by-tank))))

(deftest aquarium-6x6-unique-test
  (testing "6x6 Aquarium solves cleanly on pure :sat with a unique valid board"
    (let [sol  (aq/solve aq/sample-puzzle {:stats true})
          sols (vec (aq/solutions aq/sample-puzzle))]
      (is (some? sol))
      (is (valid-aquarium? aq/sample-puzzle sol))
      (is (= 1 (count sols)))
      (is (= :sat (:solver (meta sol))))
      (is (zero? (:pb-constraints (meta sol))))
      (is (= '[[W W . . . .]
               [W . . . . .]
               [W . . W W .]
               [. W W W . .]
               [W W . . . .]
               [W W . . . W]]
             sol))
      (is (string? (aq/format-solution aq/sample-puzzle sol))))))

(deftest aquarium-u-shaped-tank-test
  (testing "U-shaped tank shares a single common water level across both arms"
    ;; Tank `u` wraps around tank `b` in a U-shape:
    ;;   u b u
    ;;   u b u
    ;;   u u u
    (let [pz {:regions '[[u b u]
                         [u b u]
                         [u u u]]
              :rows [0 3 3]
              :cols [2 2 2]}
          sol  (aq/solve pz)
          sols (vec (aq/solutions pz))]
      (is (= 1 (count sols)))
      (is (valid-aquarium? pz sol))
      (is (= '[[. . .]
               [W W W]
               [W W W]]
             sol)))))
