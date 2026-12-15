(ns plethora-of-puzzles.formats.jssp
  "Thin parser for OR-Library / Taillard Job-Shop Scheduling (JSSP) files.

  Format:
    # optional comment lines
    <num-jobs> <num-machines>
    <m_00> <d_00> <m_01> <d_01> ...   ; Job 0 operations in order (0-indexed machines)
    ...

  Returns:
    `{:num-jobs J, :num-machines M, :jobs [[{:machine m :duration d} ...] ...]}`."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

(defn parse-jssp
  "Parse an OR-Library JSSP string into `{:num-jobs :num-machines :jobs}`."
  [s]
  (let [lines (->> (str/split-lines s)
                   (map str/trim)
                   (remove #(or (str/blank? %) (str/starts-with? % "#"))))
        [n-jobs n-machines] (mapv #(Long/parseLong %) (str/split (first lines) #"\s+"))
        jobs  (mapv (fn [line]
                      (->> (str/split line #"\s+")
                           (map #(Long/parseLong %))
                           (partition 2)
                           (mapv (fn [[m d]] {:machine m :duration d}))))
                    (take n-jobs (rest lines)))]
    {:num-jobs n-jobs :num-machines n-machines :jobs jobs}))

(defn load-resource
  "Load and parse an OR-Library JSSP file from classpath resources (e.g. `benchmarks/jssp/ft06.txt`)."
  [resource-path]
  (-> resource-path io/resource slurp parse-jssp))
