(ns plethora-of-puzzles.puzzles.shikaku-test
  (:require [clojure.test :refer [deftest is testing]]
            [plethora-of-puzzles.puzzles.shikaku :as sh]))

(defn- valid-shikaku? [board rects]
  (let [rows (count board)
        cols (count (first board))
        cells (for [{:keys [x y w h]} rects
                    r (range y (+ y h))
                    c (range x (+ x w))]
                [r c])]
    (and
      ;; Every rectangle stays in bounds, has matching area, and contains its clue
      (every? (fn [{:keys [clue area x y w h]}]
                (let [[r c] clue]
                  (and (<= 0 x) (<= (+ x w) cols)
                       (<= 0 y) (<= (+ y h) rows)
                       (= (* w h) area)
                       (<= y r (dec (+ y h)))
                       (<= x c (dec (+ x w))))))
              rects)
      ;; Disjoint & exact full grid coverage
      (= (count cells) (* rows cols))
      (= (count (set cells)) (* rows cols)))))

(deftest shikaku-5x5-unique-test
  (testing "5x5 Shikaku solves cleanly and has a unique partition"
    (let [sol  (sh/solve sh/sample-puzzle)
          sols (vec (sh/solutions sh/sample-puzzle))]
      (is (some? sol))
      (is (valid-shikaku? sh/sample-puzzle sol))
      (is (= 1 (count sols)))
      (is (= '[[A B B B C]
               [A D D E C]
               [A D D E G]
               [F F F E G]
               [F F F E G]]
             (sh/rects->board sh/sample-puzzle sol)))
      (is (string? (sh/format-solution sh/sample-puzzle sol))))))

(deftest shikaku-7x7-unique-test
  (testing "7x7 Shikaku solves cleanly and has a unique partition"
    (let [sol  (sh/solve sh/sample-7x7)
          sols (vec (sh/solutions sh/sample-7x7))]
      (is (some? sol))
      (is (valid-shikaku? sh/sample-7x7 sol))
      (is (= 1 (count sols))))))
