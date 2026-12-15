(ns plethora-of-puzzles.puzzles.map-coloring-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.map-coloring :as mc]))

(defn- valid-coloring? [graph coloring]
  (and (= (set (:nodes graph)) (set (keys coloring)))
       (every? (fn [[u v]] (not= (coloring u) (coloring v)))
               (:edges graph))))

(deftest australia-map-coloring-test
  (testing "Australia has chromatic number 3 and 3! = 6x symmetry reduction"
    (let [opt (mc/minimize-colors mc/australia)]
      (is (valid-coloring? mc/australia opt))
      (is (= 3 (:objective (meta opt))))
      (is (= 3 (count (set (vals opt)))))
      (is (nil? (mc/solve mc/australia {:max-colors 2})))
      ;; Value-precede-chain reduces 18 raw 3-colorings to 3 canonical 3-colorings
      (is (= 3  (count (mc/solutions mc/australia {:max-colors 3 :break-symmetry? true}))))
      (is (= 18 (count (mc/solutions mc/australia {:max-colors 3 :break-symmetry? false}))))
      (is (string? (mc/format-solution mc/australia opt))))))

(deftest planar-k4-grid-coloring-test
  (testing "Planar 6x6 grid with K4 clique has chromatic number 4"
    (let [g   (mc/grid->graph mc/sample-planar-grid)
          opt (mc/minimize-colors mc/sample-planar-grid)]
      (is (valid-coloring? g opt))
      (is (= 4 (:objective (meta opt))))
      (is (= 4 (count (set (vals opt)))))
      (is (nil? (mc/solve mc/sample-planar-grid {:max-colors 3})))
      (is (string? (mc/format-solution mc/sample-planar-grid opt))))))
