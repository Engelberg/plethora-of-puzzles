(ns plethora-of-puzzles.puzzles.bv-crypto-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.bv-crypto :as bvc]))

(deftest invert-mixer-16bit-test
  (testing "16-bit bit-mixer circuit inverts forward-mix16 exactly"
    (doseq [x [0xCAFE 0x0000 0x1234 0xFFFF]]
      (let [digest (bvc/forward-mix16 x)
            res    (bvc/invert-mixer digest)]
        (is (= x (:x res)))))))

(deftest weak-hash-collision-test
  (testing "Finds colliding 16-bit inputs and minimizes x"
    (let [c1 (bvc/find-collision 0x42)
          c2 (bvc/find-collision 0x42 {:minimize :x})]
      (is (< (:x c1) (:y c1)))
      (is (= 0x42 (bvc/forward-weak-hash8 (:x c1)) (bvc/forward-weak-hash8 (:y c1))))
      (is (< (:x c2) (:y c2)))
      (is (= 0x42 (bvc/forward-weak-hash8 (:x c2)) (bvc/forward-weak-hash8 (:y c2))))
      (is (= (:x c2) (:objective (meta c2))))
      ;; Verify no smaller x has hash 0x42
      (is (not-any? #(= 0x42 (bvc/forward-weak-hash8 %)) (range (:x c2)))))))

(deftest crack-xorshift16-test
  (testing "Recovers unique 16-bit XorShift seed from 3 truncated low bytes"
    (let [seed 0xBEEF
          obs  (bvc/xorshift16-low-bytes seed 3)
          sols (vec (bvc/crack-xorshift16-solutions obs))]
      (is (= [{:seed seed}] sols)))))
