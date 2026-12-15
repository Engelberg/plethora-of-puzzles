(ns plethora-of-puzzles.puzzles.cryptarithmetic
  "Cryptarithmetic (Alphametic) addition puzzles modeled with `rolling-stones.fd`.

  Rules:
  - Given addend words and a sum word (e.g. `SEND + MORE = MONEY`), assign a
    distinct digit `0..9` to each distinct letter so that the resulting base-10
    addition equation holds.
  - Multi-digit words may not have leading zeros (e.g., `S != 0`, `M != 0`).
  - Also supports optimization variants such as `SEND + MOST = MONEY`, where we
    maximize the value of `MONEY` and enumerate all tied optimal assignments.

  Input representation (map):
    {:addends [\"SEND\" \"MORE\"]
     :sum     \"MONEY\"}
    (Words may be strings or sequences of keywords/chars; letters are normalized
     to uppercase keywords like `:S`, `:E`, `:N`, `:D`.)

  Decoded output (`solve` / `solutions`):
    A map from letter keyword to solved digit `0..9`, e.g.:
      {:S 9, :E 5, :N 6, :D 7, :M 1, :O 0, :R 8, :Y 2}

  Example (`SEND + MORE = MONEY`):
    Input:  {:addends [\"SEND\" \"MORE\"] :sum \"MONEY\"}
    Output: {:S 9, :E 5, :N 6, :D 7, :M 1, :O 0, :R 8, :Y 2}
    Formatted:
        9567  (SEND)
      + 1085  (MORE)
      ------
       10652  (MONEY)

  Modeling highlights:
  - `base-model` declares all letter domains (`0..9`), `fd/all-different`, and
    non-zero leading-digit constraints; `equation-constraints` builds place-value
    sums via `fd/scalar-product`.
  - Demonstrates `:maximize` with `fd/solutions` on `SEND + MOST = MONEY` to find
    all tied optimal assignments."
  (:require [clojure.string :as str]
            [rolling-stones.fd :as fd]))

(defn- word->vars
  "Convert a word (string or seq of keywords/chars) into a vector of uppercase letter keywords."
  [word]
  (if (string? word)
    (mapv (fn [ch] (keyword (str/upper-case (str ch)))) word)
    (mapv (fn [x] (if (keyword? x) x (keyword (str/upper-case (str x))))) word)))

(defn word->expr
  "Return an `fd/scalar-product` place-value expression for `word` in base `base` (default 10)."
  ([word] (word->expr word 10))
  ([word base]
   (let [vars   (word->vars word)
         powers (vec (reverse (take (count vars) (iterate #(* base %) 1))))]
     (fd/scalar-product powers vars))))

;; ---------------------------------------------------------------------------
;; Model construction: base alphametic rules vs. addition equation
;; ---------------------------------------------------------------------------

(defn base-model
  "Universal cryptarithmetic rules for `words` in base `base` (default 10):
   every distinct letter lies in `0..(base-1)`, all letters are `fd/all-different`,
   and leading letters of multi-digit words are non-zero."
  ([words] (base-model words 10))
  ([words base]
   (let [var-seqs (map word->vars words)
         letters  (vec (distinct (apply concat var-seqs)))
         leaders  (distinct (keep (fn [vs] (when (> (count vs) 1) (first vs))) var-seqs))]
     (concat
       [(fd/in-all letters 0 (dec base))
        (fd/all-different letters)]
       (for [lead leaders]
         (fd/!= lead 0))))))

(defn equation-constraints
  "Instance-specific addition constraint: sum(addends) = sum-word."
  ([puzzle] (equation-constraints puzzle 10))
  ([{:keys [addends sum]} base]
   [(fd/= (fd/sum (map #(word->expr % base) addends))
          (word->expr sum base))]))

(defn puzzle->model
  "Build the full declarative rolling-stones model for a cryptarithmetic puzzle
   `{:addends [...] :sum ...}`."
  ([puzzle] (puzzle->model puzzle 10))
  ([{:keys [addends sum] :as puzzle} base]
   (concat (base-model (conj (vec addends) sum) base)
           (equation-constraints puzzle base))))

;; ---------------------------------------------------------------------------
;; Solving & decoding
;; ---------------------------------------------------------------------------

(defn word-value
  "Evaluate `word` under a solved `{:LETTER digit}` map in base `base` (default 10)."
  ([word sol] (word-value word sol 10))
  ([word sol base]
   (reduce (fn [acc v] (+ (* acc base) (sol v)))
           0
           (word->vars word))))

(defn solve
  "Solve a cryptarithmetic puzzle, returning a `{:LETTER digit}` map or nil."
  [puzzle & [opts]]
  (fd/solve (puzzle->model puzzle) opts))

(defn solutions
  "Return a lazy sequence of all valid `{:LETTER digit}` assignments (or all tied
   optimal assignments when `:minimize` / `:maximize` is passed in `opts`)."
  [puzzle & [opts]]
  (fd/solutions (puzzle->model puzzle) opts))

(defn maximize-sum-solutions
  "Find all solutions that maximize the numeric value of `:sum` (e.g., SEND+MOST=MONEY)."
  [puzzle & [opts]]
  (solutions puzzle (assoc opts :maximize (word->expr (:sum puzzle)))))

;; ---------------------------------------------------------------------------
;; Formatting
;; ---------------------------------------------------------------------------

(defn format-solution
  "Render a solved cryptarithmetic addition vertically."
  [{:keys [addends sum]} sol]
  (when sol
    (let [all-words (conj (vec addends) sum)
          width     (apply max (map count all-words))
          fmt-line  (fn [prefix w]
                      (format "%s %s  (%s)"
                              prefix
                              (format (str "%" width "d") (word-value w sol))
                              w))]
      (str/join
        "\n"
        (concat
          [(fmt-line " " (first addends))]
          (for [w (rest addends)] (fmt-line "+" w))
          [(str "  " (apply str (repeat width "-")))]
          [(fmt-line " " sum)])))))

;; ---------------------------------------------------------------------------
;; Sample instances & REPL walkthrough
;; ---------------------------------------------------------------------------

(def send-more-money
  {:addends ["SEND" "MORE"]
   :sum     "MONEY"})

;; Optimization variant: maximize MONEY (has multiple tied optimal solutions!)
(def send-most-money
  {:addends ["SEND" "MOST"]
   :sum     "MONEY"})

(comment
  (solve send-more-money)
  ;; => {:S 9, :E 5, :N 6, :D 7, :M 1, :O 0, :R 8, :Y 2}

  (println (format-solution send-more-money (solve send-more-money)))
  (count (solutions send-more-money)) ; => 1

  ;; All tied maximum-MONEY solutions for SEND + MOST = MONEY:
  (maximize-sum-solutions send-most-money)
  )
