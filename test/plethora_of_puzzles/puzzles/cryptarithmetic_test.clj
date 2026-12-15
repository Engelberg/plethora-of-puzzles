(ns plethora-of-puzzles.puzzles.cryptarithmetic-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.cryptarithmetic :as cry]))

(deftest send-more-money-test
  (testing "Classic SEND + MORE = MONEY has a unique solution"
    (let [all-sols (doall (cry/solutions cry/send-more-money))]
      (is (= 1 (count all-sols)))
      (is (= {:S 9 :E 5 :N 6 :D 7 :M 1 :O 0 :R 8 :Y 2} (first all-sols)))
      (is (= 10652 (cry/word-value "MONEY" (first all-sols)))))))

(deftest send-most-money-optimal-test
  (testing "SEND + MOST = MONEY maximizes MONEY at 10876 with two tied optimal solutions"
    (let [opt-sols (doall (cry/maximize-sum-solutions cry/send-most-money))]
      (is (= 2 (count opt-sols)))
      (is (every? #(= 10876 (cry/word-value "MONEY" %)) opt-sols))
      (is (every? #(:optimal? (meta %)) opt-sols))
      (is (= #{{:S 9 :E 7 :N 8 :D 2 :M 1 :O 0 :T 4 :Y 6}
               {:S 9 :E 7 :N 8 :D 4 :M 1 :O 0 :T 2 :Y 6}}
             (set opt-sols))))))

(deftest cross-roads-danger-test
  (testing "CROSS + ROADS = DANGER (9 distinct letters) solves uniquely"
    (let [puzzle   {:addends ["CROSS" "ROADS"] :sum "DANGER"}
          all-sols (doall (cry/solutions puzzle))
          sol      (first all-sols)]
      (is (= 1 (count all-sols)))
      (is (= (+ (cry/word-value "CROSS" sol)
                (cry/word-value "ROADS" sol))
             (cry/word-value "DANGER" sol))))))
