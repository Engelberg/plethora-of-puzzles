(ns plethora-of-puzzles.benchmarks.graph-coloring-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.formats.dimacs :as dimacs]
            [plethora-of-puzzles.benchmarks.graph-coloring :as gc]))

(defn- valid-coloring? [graph coloring]
  (and (= (set (:nodes graph)) (set (keys coloring)))
       (every? (fn [[u v]] (not= (coloring u) (coloring v)))
               (:edges graph))))

(deftest dimacs-chromatic-number-test
  (testing "Proves exact chromatic numbers on DIMACS myciel3 (4), myciel4 (5), and queen5_5 (5)"
    (doseq [[res expected-chi] [["benchmarks/dimacs/myciel3.col" 4]
                                ["benchmarks/dimacs/myciel4.col" 5]
                                ["benchmarks/dimacs/queen5_5.col" 5]]]
      (let [g   (dimacs/load-resource res)
            sol (gc/minimize-colors g)]
        (is (valid-coloring? g sol))
        (is (= expected-chi (:objective (meta sol))))
        (is (= expected-chi (count (set (vals sol)))))
        (is (nil? (gc/solve-k g (dec expected-chi))))))))
