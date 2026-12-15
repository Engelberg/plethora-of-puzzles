(ns plethora-of-puzzles.formats.psplib
  "Thin parser for standard PSPLIB single-mode `.sm` RCPSP files (Kolisch & Sprecher).

  Parses the three canonical `.sm` sections:
  - `PRECEDENCE RELATIONS:` -> successor lists per 1-indexed job
  - `REQUESTS/DURATIONS:`   -> duration and renewable resource demands per job
  - `RESOURCEAVAILABILITIES:` -> capacity vector `[cap_R1 cap_R2 ...]`

  Returns:
    `{:num-jobs n, :capacities [c1 c2 ...],
      :jobs {1 {:duration d, :demands [r1 r2 ...], :successors [s1 ...]}, ...}}`."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

(defn- numeric-line? [line]
  (boolean (re-matches #"\d+(\s+\d+)*" line)))

(defn parse-psplib
  "Parse a PSPLIB `.sm` string into `{:num-jobs :capacities :jobs}`."
  [s]
  (let [lines (map str/trim (str/split-lines s))
        {:keys [prec reqs caps]}
        (reduce
          (fn [{:keys [section] :as acc} line]
            (cond
              (str/starts-with? line "PRECEDENCE RELATIONS:") (assoc acc :section :prec)
              (str/starts-with? line "REQUESTS/DURATIONS:")   (assoc acc :section :reqs)
              (str/starts-with? line "RESOURCEAVAILABILITIES:") (assoc acc :section :caps)
              (str/starts-with? line "***") (assoc acc :section nil)
              (not (numeric-line? line)) acc
              :else
              (let [nums (mapv #(Long/parseLong %) (str/split line #"\s+"))]
                (case section
                  :prec (let [[job _ n-succ & succs] nums]
                          (assoc-in acc [:prec job] (vec (take n-succ succs))))
                  :reqs (let [[job _ dur & demands] nums]
                          (assoc-in acc [:reqs job] {:duration dur :demands (vec demands)}))
                  :caps (assoc acc :caps nums)
                  acc))))
          {:section nil :prec {} :reqs {} :caps []}
          lines)
        job-ids (sort (keys reqs))
        jobs    (into (sorted-map)
                      (for [j job-ids]
                        [j (assoc (reqs j) :successors (get prec j []))]))]
    {:num-jobs   (count job-ids)
     :capacities caps
     :jobs       jobs}))

(defn load-resource
  "Load and parse a PSPLIB `.sm` file from classpath resources."
  [resource-path]
  (-> resource-path io/resource slurp parse-psplib))
