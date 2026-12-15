(ns plethora-of-puzzles.benchmarks.bibd-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.benchmarks.bibd :as bibd]))

(defn- valid-bibd? [{:keys [v b r k lambda]} mat]
  (and (= v (count mat))
       (every? #(= b (count %)) mat)
       (every? #(= r (reduce + %)) mat)
       (every? #(= k (reduce + (for [i (range v)] (get-in mat [i %])))) (range b))
       (every? true?
               (for [i1 (range v) i2 (range (inc i1) v)]
                 (= lambda
                    (reduce + (for [j (range b)]
                                (* (get-in mat [i1 j]) (get-in mat [i2 j])))))))))

(defn- lex-sorted-rows-and-cols? [mat]
  (let [v (count mat)
        b (count (first mat))
        cols (mapv (fn [j] (mapv #(get-in mat [% j]) (range v))) (range b))]
    (and (every? (fn [[a b]] (<= (compare a b) 0)) (partition 2 1 mat))
         (every? (fn [[a b]] (<= (compare a b) 0)) (partition 2 1 cols)))))

(deftest bibd-classic-instances-test
  (testing "Solves Fano plane (7,7,3,3,1) and AG(2,3) (9,12,4,3,1) with double-lex symmetry breaking"
    (doseq [params [bibd/fano-plane bibd/bibd-6-10 bibd/affine-9-12]]
      (let [mat (bibd/solve params {:break-symmetry? true})]
        (is (some? mat))
        (is (valid-bibd? params mat))
        (is (lex-sorted-rows-and-cols? mat))
        (is (= (:b params) (count (bibd/matrix->blocks mat))))
        (is (string? (bibd/format-solution mat)))))))
