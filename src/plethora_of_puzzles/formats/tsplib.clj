(ns plethora-of-puzzles.formats.tsplib
  "Thin parser for standard TSPLIB `.tsp` Traveling Salesman Problem files.

  Supports:
  - `EDGE_WEIGHT_TYPE: EUC_2D` (`NODE_COORD_SECTION` with TSPLIB95 nearest-integer Euclidean distance)
  - `EDGE_WEIGHT_TYPE: EXPLICIT` (`EDGE_WEIGHT_SECTION` with `FULL_MATRIX`, `UPPER_ROW`,
    `UPPER_DIAG_ROW`, or `LOWER_DIAG_ROW`)

  Returns:
    `{:name ..., :dimension n, :edge-weight-type ..., :coords [...], :dist [[d_ij ...] ...]}`
  where `:dist` is an `n x n` integer distance matrix (0-indexed)."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

(defn- euc-2d [[^double x1 ^double y1] [^double x2 ^double y2]]
  (long (Math/round (Math/hypot (- x1 x2) (- y1 y2)))))

(defn- build-explicit-matrix [n fmt nums]
  (let [mat (vec (repeat n (vec (repeat n 0))))]
    (case fmt
      "FULL_MATRIX"
      (mapv vec (partition n nums))

      "UPPER_ROW"
      (let [pairs (for [i (range n) j (range (inc i) n)] [i j])]
        (reduce (fn [m [[i j] w]] (-> m (assoc-in [i j] w) (assoc-in [j i] w)))
                mat (map vector pairs nums)))

      "UPPER_DIAG_ROW"
      (let [pairs (for [i (range n) j (range i n)] [i j])]
        (reduce (fn [m [[i j] w]] (-> m (assoc-in [i j] w) (assoc-in [j i] w)))
                mat (map vector pairs nums)))

      "LOWER_DIAG_ROW"
      (let [pairs (for [i (range n) j (range (inc i))] [i j])]
        (reduce (fn [m [[i j] w]] (-> m (assoc-in [i j] w) (assoc-in [j i] w)))
                mat (map vector pairs nums)))

      (throw (ex-info (str "Unsupported TSPLIB EDGE_WEIGHT_FORMAT: " fmt)
                      {:edge-weight-format fmt})))))

(defn parse-tsplib
  "Parse a TSPLIB `.tsp` string into `{:name :dimension :edge-weight-type :coords :dist}`."
  [s]
  (let [lines (map str/trim (str/split-lines s))
        {:keys [headers section-name data]}
        (reduce
          (fn [{:keys [headers section-name data] :as acc} line]
            (cond
              (or (str/blank? line) (= line "EOF")) acc
              (contains? #{"NODE_COORD_SECTION" "EDGE_WEIGHT_SECTION"} line)
              (assoc acc :section-name line)
              (contains? #{"DISPLAY_DATA_SECTION" "TOUR_SECTION"} line)
              (assoc acc :section-name :ignore)
              (= section-name :ignore) acc
              section-name (update acc :data conj line)
              (str/includes? line ":")
              (let [[k v] (str/split line #":" 2)]
                (assoc-in acc [:headers (str/trim k)] (str/trim v)))
              :else acc))
          {:headers {} :section-name nil :data []}
          lines)
        n    (Long/parseLong (get headers "DIMENSION"))
        ewt  (get headers "EDGE_WEIGHT_TYPE")
        name (get headers "NAME" "unnamed")]
    (case ewt
      "EUC_2D"
      (let [coords (->> data
                        (map (fn [line]
                               (let [[id x y] (str/split line #"\s+")]
                                 [(Long/parseLong id)
                                  [(Double/parseDouble x) (Double/parseDouble y)]])))
                        (sort-by first)
                        (mapv second))
            dist   (mapv (fn [i]
                           (mapv (fn [j]
                                   (if (= i j) 0 (euc-2d (coords i) (coords j))))
                                 (range n)))
                         (range n))]
        {:name name :dimension n :edge-weight-type :euc-2d :coords coords :dist dist})

      "EXPLICIT"
      (let [fmt  (get headers "EDGE_WEIGHT_FORMAT" "FULL_MATRIX")
            nums (mapv #(Long/parseLong %)
                       (mapcat #(str/split % #"\s+") data))]
        {:name name :dimension n :edge-weight-type :explicit
         :dist (build-explicit-matrix n fmt nums)})

      (throw (ex-info (str "Unsupported TSPLIB EDGE_WEIGHT_TYPE: " ewt)
                      {:edge-weight-type ewt})))))

(defn load-resource
  "Load and parse a TSPLIB `.tsp` file from classpath resources."
  [resource-path]
  (-> resource-path io/resource slurp parse-tsplib))
