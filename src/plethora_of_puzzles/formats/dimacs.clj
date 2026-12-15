(ns plethora-of-puzzles.formats.dimacs
  "Thin parser for standard DIMACS `.col` graph-coloring files.

  Format:
    c <comment>
    p edge <num-vertices> <num-edges>
    e <u> <v>        ; 1-based undirected edge

  Returns `{:num-vertices n, :nodes [1 .. n], :edges [[u v] ...]}`."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

(defn parse-dimacs
  "Parse a DIMACS `.col` string into `{:num-vertices n, :nodes [...], :edges [...]}`."
  [s]
  (let [lines  (str/split-lines s)
        header (some (fn [line]
                       (let [t (str/trim line)]
                         (when (str/starts-with? t "p ")
                           (let [[_ _ n _] (str/split t #"\s+")]
                             (Long/parseLong n)))))
                     lines)
        edges  (->> lines
                    (keep (fn [line]
                            (let [t (str/trim line)]
                              (when (str/starts-with? t "e ")
                                (let [[_ u v] (str/split t #"\s+")
                                      u (Long/parseLong u)
                                      v (Long/parseLong v)]
                                  (when (not= u v)
                                    (if (< u v) [u v] [v u])))))))
                    distinct
                    vec)
        n      (or header (apply max 0 (mapcat identity edges)))]
    {:num-vertices n
     :nodes        (vec (range 1 (inc n)))
     :edges        edges}))

(defn load-resource
  "Load and parse a DIMACS `.col` file from classpath resources (e.g. `benchmarks/dimacs/myciel3.col`)."
  [resource-path]
  (-> resource-path io/resource slurp parse-dimacs))
