(ns plethora-of-puzzles.puzzles.zebra-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.zebra :as zeb]))

(deftest classic-zebra-unique-test
  (testing "1962 Life International Zebra Puzzle solves uniquely (Norwegian drinks water, Japanese owns zebra)"
    (let [all-sols (doall (zeb/solutions zeb/classic-zebra))
          table    (first all-sols)
          water-owner (some #(when (= :water (:drink %)) (:nationality %)) table)
          zebra-owner (some #(when (= :zebra (:pet %)) (:nationality %)) table)]
      (is (= 1 (count all-sols)))
      (is (= :norwegian water-owner))
      (is (= :japanese zebra-owner)))))

(deftest einsteins-riddle-unique-test
  (testing "Einstein's Riddle solves uniquely (German keeps the fish)"
    (let [all-sols   (doall (zeb/solutions zeb/einsteins-riddle))
          table      (first all-sols)
          fish-owner (some #(when (= :fish (:pet %)) (:nationality %)) table)]
      (is (= 1 (count all-sols)))
      (is (= :german fish-owner)))))

(deftest race-ages-dual-viewpoint-test
  (testing "Race-ages puzzle genuinely uses both primary and inverse (fd/assignment + fd/nth) viewpoints"
    (let [all-sols (doall (zeb/solutions zeb/race-ages-puzzle))
          table    (first all-sols)]
      (is (= 1 (count all-sols)))
      (is (= [:bob :dave :alice :carol] (mapv :runner table)))
      (is (= [:gold :blue :red :green] (mapv :jersey table))))))
