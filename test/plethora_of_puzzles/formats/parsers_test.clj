(ns plethora-of-puzzles.formats.parsers-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.formats.dimacs :as dimacs]
            [plethora-of-puzzles.formats.tsplib :as tsplib]
            [plethora-of-puzzles.formats.jssp :as jssp]
            [plethora-of-puzzles.formats.psplib :as psplib]))

(deftest dimacs-parser-test
  (testing "Parses myciel3.col, myciel4.col, and queen5_5.col accurately"
    (let [m3 (dimacs/load-resource "benchmarks/dimacs/myciel3.col")
          m4 (dimacs/load-resource "benchmarks/dimacs/myciel4.col")
          q5 (dimacs/load-resource "benchmarks/dimacs/queen5_5.col")]
      (is (= 11 (:num-vertices m3)))
      (is (= 20 (count (:edges m3))))
      (is (= 23 (:num-vertices m4)))
      (is (= 71 (count (:edges m4))))
      (is (= 25 (:num-vertices q5)))
      (is (= 160 (count (:edges q5)))))))

(deftest tsplib-parser-test
  (testing "Parses EUC_2D, EXPLICIT FULL_MATRIX, and UPPER_ROW TSPLIB formats"
    (let [euc  (tsplib/load-resource "benchmarks/tsplib/gr10_euc.tsp")
          expl (tsplib/load-resource "benchmarks/tsplib/fri8_explicit.tsp")
          uprow (tsplib/parse-tsplib
                  "NAME: tiny\nTYPE: TSP\nDIMENSION: 3\nEDGE_WEIGHT_TYPE: EXPLICIT\nEDGE_WEIGHT_FORMAT: UPPER_ROW\nEDGE_WEIGHT_SECTION\n 5 9 4\nEOF")]
      (is (= 10 (:dimension euc)))
      (is (= :euc-2d (:edge-weight-type euc)))
      (is (= 0 (get-in euc [:dist 0 0])))
      (is (= (get-in euc [:dist 0 1]) (get-in euc [:dist 1 0])))
      (is (= 8 (:dimension expl)))
      (is (= :explicit (:edge-weight-type expl)))
      (is (= 12 (get-in expl [:dist 0 1])))
      (is (= [[0 5 9] [5 0 4] [9 4 0]] (:dist uprow))))))

(deftest jssp-parser-test
  (testing "Parses Fisher & Thompson ft06 OR-Library file"
    (let [ft06 (jssp/load-resource "benchmarks/jssp/ft06.txt")]
      (is (= 6 (:num-jobs ft06)))
      (is (= 6 (:num-machines ft06)))
      (is (= 6 (count (:jobs ft06))))
      (is (= {:machine 2 :duration 1} (get-in ft06 [:jobs 0 0])))
      (is (= {:machine 2 :duration 1} (get-in ft06 [:jobs 5 5]))))))

(deftest psplib-parser-test
  (testing "Parses PSPLIB .sm RCPSP file"
    (let [j10 (psplib/load-resource "benchmarks/psplib/j10_sample.sm")]
      (is (= 12 (:num-jobs j10)))
      (is (= [6 5] (:capacities j10)))
      (is (= [2 3 4] (get-in j10 [:jobs 1 :successors])))
      (is (= 4 (get-in j10 [:jobs 2 :duration])))
      (is (= [3 2] (get-in j10 [:jobs 2 :demands])))
      (is (= 0 (get-in j10 [:jobs 12 :duration]))))))
