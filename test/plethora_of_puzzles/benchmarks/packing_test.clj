(ns plethora-of-puzzles.benchmarks.packing-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.benchmarks.packing :as pack]))

(defn- valid-packing? [{:keys [strip-width boxes allow-rotate?]} {:keys [height placements]}]
  (and (= (count boxes) (count placements))
       (every? (fn [[box {:keys [x y w h]}]]
                 (and (<= 0 x) (<= (+ x w) strip-width)
                      (<= 0 y) (<= (+ y h) height)
                      (or (and (= w (:w box)) (= h (:h box)))
                          (and allow-rotate? (= w (:h box)) (= h (:w box))))))
               (map vector boxes placements))
       ;; Pairwise non-overlapping
       (every? true?
               (for [i (range (count placements))
                     j (range (inc i) (count placements))
                     :let [a (placements i) b (placements j)]]
                 (or (<= (+ (:x a) (:w a)) (:x b))
                     (<= (+ (:x b) (:w b)) (:x a))
                     (<= (+ (:y a) (:h a)) (:y b))
                     (<= (+ (:y b) (:h b)) (:y a)))))))

(deftest strip-packing-fixed-vs-rotatable-test
  (testing "Fixed orientation proves optimal height 7; 90-degree rotation proves zero-waste optimal height 6"
    (let [fixed (pack/pack-2d pack/sample-strip-2d)
          rot-spec (assoc pack/sample-strip-2d :allow-rotate? true)
          rot   (pack/pack-2d rot-spec)]
      (is (valid-packing? pack/sample-strip-2d fixed))
      (is (= 7 (:height fixed)))
      (is (= 7 (:objective (meta fixed))))
      (is (valid-packing? rot-spec rot))
      (is (= 6 (:height rot)))
      (is (= 6 (:objective (meta rot))))
      (is (string? (pack/format-packing rot-spec rot))))))

(deftest knapsack-2d-fd-and-pb-agree-test
  (testing "FD scalar-product and direct rolling-stones.pb prove identical optimal value 55"
    (let [r-fd (pack/knapsack-fd pack/sample-knapsack-2d)
          r-pb (pack/knapsack-pb pack/sample-knapsack-2d)
          by-id (into {} (map (juxt :id identity) (:items pack/sample-knapsack-2d)))]
      (is (= 55 (:value r-fd) (:value r-pb)))
      (doseq [res [r-fd r-pb]]
        (let [chosen-items (map by-id (:chosen res))]
          (is (= 55 (reduce + (map :value chosen-items))))
          (is (<= (reduce + (map #(nth (:weights %) 0) chosen-items)) 18))
          (is (<= (reduce + (map #(nth (:weights %) 1) chosen-items)) 15)))))))
