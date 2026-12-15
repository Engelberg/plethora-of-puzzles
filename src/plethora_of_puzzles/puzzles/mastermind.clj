(ns plethora-of-puzzles.puzzles.mastermind
  "Mastermind / Number Lock code-breaking puzzles modeled with `rolling-stones.fd`.

  Rules:
  - Deduce a secret code of length `L` over a palette of `K` symbols/digits (by default,
    duplicates ARE allowed; pass `{:distinct? true}` for 'Bulls and Cows' / Number Lock
    variants with all-distinct digits).
  - Each clue gives a guess vector together with:
      - `:exact`     (bulls / black pegs): positions matching both value and position.
      - `:misplaced` (cows  / white pegs): matching values in wrong positions (accounting
                     properly for multiplicities / repeated colors).

  Input representation (map):
    {:length    4
     :alphabet  [0 1 2 3 4 5 6 7 8 9]   ; or symbols like '[R G B Y O P]
     :distinct? false                    ; optional (default false)
     :clues     [{:guess [6 8 2] :exact 1 :misplaced 0}
                 {:guess [6 1 4] :exact 0 :misplaced 1}
                 ...]}

  Decoded output (`solution->code` / `solve`):
    A vector of length `L` containing elements from `:alphabet`, e.g. `[0 4 2]`.

  Example (classic 3-digit 'Crack the Code' Number Lock puzzle):
    Input:
      {:length   3
       :alphabet [0 1 2 3 4 5 6 7 8 9]
       :clues    [{:guess [6 8 2] :exact 1 :misplaced 0}
                  {:guess [6 1 4] :exact 0 :misplaced 1}
                  {:guess [2 0 6] :exact 0 :misplaced 2}
                  {:guess [7 3 8] :exact 0 :misplaced 0}
                  {:guess [7 8 0] :exact 0 :misplaced 1}]}

    Solved output:
      [0 4 2]

  Modeling highlights:
  - `base-model` introduces secret code variables `[:code i]` and per-value multiplicity
    variables `[:freq v]` linked globally via **`fd/cardinality`**.
  - Exact hits use auto-promoted `fd/=` Booleans inside `fd/sum`.
  - Total color matches (`exact + misplaced`) handle repeated colors cleanly via
    `(fd/sum (for [[v gc] guess-freqs] (fd/min-of [:freq v] gc)))`."
  (:require [clojure.string :as str]
            [rolling-stones.fd :as fd]))

;; ---------------------------------------------------------------------------
;; Model construction: base code & frequency channels vs. guess clues
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal Mastermind variables and `fd/cardinality` frequency channels for a code
   of length `length` over `k` integer symbols `0..(k-1)`.
   When `:distinct? true`, enforces `fd/all-different` on the secret code."
  [length k & [{:keys [distinct?]}]]
  (let [code-vars (mapv (fn [i] [:code i]) (range length))
        freq-vars (mapv (fn [v] [:freq v]) (range k))
        freq-map  (into {} (map-indexed (fn [v fv] [v fv]) freq-vars))]
    (concat
      [(fd/in-all code-vars 0 (dec k))
       (fd/in-all freq-vars 0 (if distinct? 1 length))
       (fd/cardinality code-vars freq-map {:closed true})]
      (when distinct?
        [(fd/all-different code-vars)]))))

(defn clue-constraint
  "Compile a single Mastermind clue `{:guess [...] :exact b :misplaced w}` (with
   guess values already mapped to `0..(k-1)`)."
  [length {:keys [guess exact misplaced]}]
  (let [code-vars   (mapv (fn [i] [:code i]) (range length))
        guess-freqs (frequencies guess)
        exact-sum   (fd/sum (map (fn [cv gv] (fd/= cv gv)) code-vars guess))
        total-sum   (fd/sum (for [[val gc] guess-freqs]
                              (fd/min-of [:freq val] gc)))]
    [(fd/= exact-sum exact)
     (fd/= total-sum (+ exact misplaced))]))

(defn clue-constraints
  "Instance-specific constraints for all Mastermind guess clues."
  [{:keys [length alphabet clues]}]
  (let [sym->int (into {} (map-indexed (fn [i s] [s i]) alphabet))]
    (mapcat (fn [{:keys [guess exact misplaced]}]
              (clue-constraint length
                               {:guess     (mapv sym->int guess)
                                :exact     exact
                                :misplaced misplaced}))
            clues)))

(defn puzzle->model
  "Build the full declarative rolling-stones model for a Mastermind puzzle map."
  [{:keys [length alphabet] :as puzzle}]
  (concat (base-model length (count alphabet) puzzle)
          (clue-constraints puzzle)))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn solution->code
  "Decode a rolling-stones FD solution map into a vector of `:alphabet` elements."
  [{:keys [length alphabet]} sol]
  (when sol
    (let [alpha (vec alphabet)]
      (with-meta
        (mapv (fn [i] (alpha (sol [:code i]))) (range length))
        (meta sol)))))

(defn solve
  "Solve a Mastermind puzzle, returning the decoded secret code vector or nil."
  [puzzle & [opts]]
  (solution->code puzzle (fd/solve (puzzle->model puzzle) opts)))

(defn solutions
  "Return a lazy sequence of all secret codes consistent with the clues."
  [puzzle & [opts]]
  (map #(solution->code puzzle %) (fd/solutions (puzzle->model puzzle) opts)))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a decoded secret code cleanly."
  [code]
  (when code
    (str/join " " (map str code))))

;; ---------------------------------------------------------------------------
;; Sample instances & REPL walkthrough
;; ---------------------------------------------------------------------------

;; Viral 3-digit 'Crack the Code' Number Lock puzzle (unique solution: [0 4 2])
(def sample-number-lock
  {:length   3
   :alphabet [0 1 2 3 4 5 6 7 8 9]
   :clues    [{:guess [6 8 2] :exact 1 :misplaced 0}
              {:guess [6 1 4] :exact 0 :misplaced 1}
              {:guess [2 0 6] :exact 0 :misplaced 2}
              {:guess [7 3 8] :exact 0 :misplaced 0}
              {:guess [7 8 0] :exact 0 :misplaced 1}]})

;; Classic 4-peg, 6-color Mastermind (duplicates allowed! Unique solution: [R B R G])
(def sample-mastermind
  {:length   4
   :alphabet '[R G B Y O P]
   :clues    [{:guess '[R G B Y] :exact 1 :misplaced 2}
              {:guess '[B R G O] :exact 0 :misplaced 3}
              {:guess '[R R B P] :exact 1 :misplaced 2}
              {:guess '[O P Y G] :exact 1 :misplaced 0}
              {:guess '[G B R R] :exact 2 :misplaced 2}]})

(comment
  (solve sample-number-lock)      ; => [0 4 2]
  (count (solutions sample-number-lock)) ; => 1

  (solve sample-mastermind)       ; => [R B R G]
  (count (solutions sample-mastermind))  ; => 1
  )
