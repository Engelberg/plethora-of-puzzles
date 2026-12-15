(ns plethora-of-puzzles.puzzles.bv-crypto
  "Bitwise, Hash-Inversion, Collision, and PRNG-Cracking Puzzles modeled with `rolling-stones.bv`.

  Inspired by Håkan Kjellerstrand's Picat `bv` models (`weak_hashes_bv.pi`,
  `lcg_crack_bv.pi`, `xorshift128_simplified_bv.pi`), this namespace showcases
  `rolling-stones.bv`'s fixed-width bit-blasted SAT circuits across three classic
  cryptanalysis / reverse-engineering puzzles:

  1. **Bit-Mixer / Toy Hash Inversion (`invert-mixer`):**
     Given a 16-bit (or 32-bit) output digest of a multi-step mixing pipeline built
     from XOR, bit-shifts, rotations, modular addition, and modular odd-constant
     multiplication, automatically recover the exact preimage `x`!
  2. **Weak-Hash Collision Search (`find-collision`):**
     Find two distinct 16-bit inputs `x < y` that hash to the same 8-bit folded digest
     (and optionally minimize `x` or `x XOR y` with `:minimize`!).
  3. **Cracking a Truncated XorShift16 PRNG (`crack-xorshift16`):**
     Recover the hidden internal 16-bit PRNG state solely from a short sequence of
     truncated low-byte (`bv/slice`) observations!

  Input / Output examples:
    (invert-mixer (forward-mix16 0xCAFE))           ; => {:x 51966} (= 0xCAFE)
    (find-collision 0x42 {:minimize :x})            ; => {:x 91, :y 32888, :hash 66}
    (crack-xorshift16 (xorshift16-low-bytes 0xBEEF 3)) ; => {:seed 48879} (= 0xBEEF)

  Modeling highlights:
  - Pure bit-blasted Tseitin CNF (`:solver :sat`, **0 PB constraints** for feasibility).
  - Demonstrates `bv/in`, `bv/xor`, `bv/shl`, `bv/shr`, `bv/rol`, `bv/slice`, `bv/bit`,
    modular `bv/+` and `bv/*`, unsigned comparisons, and `:minimize` optimization."
  (:require [rolling-stones.bv :as bv]))

;; ---------------------------------------------------------------------------
;; Puzzle 1: Multi-Step 16-Bit Bit-Mixer Inversion
;; ---------------------------------------------------------------------------

(defn forward-mix16
  "Reference Clojure implementation of a bijective 16-bit mixing function
   (similar to Murmur/SplitMix finalizers)."
  [x]
  (let [mask 0xFFFF
        t1   (bit-and (bit-xor x (unsigned-bit-shift-right x 7)) mask)
        t2   (bit-and (* t1 0x85EB) mask)
        t3   (bit-and (bit-xor t2 (unsigned-bit-shift-right t2 8)) mask)
        t4   (bit-and (+ t3 0x1337) mask)
        ;; Rotate left by 3 within 16 bits
        t5   (bit-and (bit-or (bit-shift-left t4 3)
                              (unsigned-bit-shift-right t4 13))
                      mask)]
    t5))

(defn mix16-expr
  "Symbolic `rolling-stones.bv` circuit mirroring `forward-mix16` verbatim."
  [x]
  (let [t1 (bv/xor x (bv/shr x 7))
        t2 (bv/* t1 0x85EB)
        t3 (bv/xor t2 (bv/shr t2 8))
        t4 (bv/+ t3 0x1337)]
    (bv/rol t4 3)))

(defn invert-mixer->model
  "Declarative `bv` model: find 16-bit `:x` such that `(mix16 :x) = target`."
  [target]
  [(bv/in :x 16)
   (bv/= (mix16-expr :x) target)])

(defn invert-mixer
  "Invert `forward-mix16` for a 16-bit `target` digest, returning the preimage integer."
  [target & [opts]]
  (when-let [sol (bv/solve (invert-mixer->model target) opts)]
    (with-meta {:x (:x sol)} (meta sol))))

;; ---------------------------------------------------------------------------
;; Puzzle 2: Finding Collisions in a Weak 16-bit -> 8-bit Folded Hash
;; ---------------------------------------------------------------------------

(defn weak-hash8-expr
  "A deliberately weak 16-bit -> 8-bit hash that XOR-folds high and low bytes
   after a shift-add-multiply step."
  [x]
  (let [mixed (bv/+ (bv/* (bv/xor x (bv/shr x 5)) 0x2B) 0x5A)
        hi    (bv/slice mixed 8 16)
        lo    (bv/slice mixed 0 8)]
    (bv/xor hi lo)))

(defn forward-weak-hash8
  "Reference Clojure implementation of `weak-hash8-expr`."
  [x]
  (let [mixed (bit-and (+ (* (bit-xor x (unsigned-bit-shift-right x 5)) 0x2B) 0x5A) 0xFFFF)
        hi    (unsigned-bit-shift-right mixed 8)
        lo    (bit-and mixed 0xFF)]
    (bit-xor hi lo)))

(defn collision->model
  "Declarative `bv` model: find two distinct 16-bit inputs `:x < :y` with the same
   8-bit weak hash (optionally pinned to a specific `target-hash`)."
  [& [target-hash]]
  (concat
    [(bv/in-all [:x :y] 16)
     (bv/< :x :y)
     (bv/= (weak-hash8-expr :x) (weak-hash8-expr :y))]
    (when (some? target-hash)
      [(bv/= (weak-hash8-expr :x) target-hash)])))

(defn find-collision
  "Find a colliding pair `{:x x :y y :hash h}` for `weak-hash8`."
  [& [target-hash opts]]
  (when-let [sol (bv/solve (collision->model target-hash) opts)]
    (with-meta
      {:x (:x sol) :y (:y sol) :hash (forward-weak-hash8 (:x sol))}
      (meta sol))))

;; ---------------------------------------------------------------------------
;; Puzzle 3: Cracking a Truncated 16-Bit XorShift PRNG from Low-Byte Outputs
;; ---------------------------------------------------------------------------

(defn xorshift16-step-clj
  "Reference 16-bit XorShift PRNG step (triple [7, 9, 8] — maximal period 65535)."
  [s]
  (let [m  0xFFFF
        s1 (bit-and (bit-xor s  (bit-shift-left s 7)) m)
        s2 (bit-and (bit-xor s1 (unsigned-bit-shift-right s1 9)) m)
        s3 (bit-and (bit-xor s2 (bit-shift-left s2 8)) m)]
    s3))

(defn xorshift16-step-bv
  "Symbolic `rolling-stones.bv` circuit for one XorShift16 step."
  [s]
  (let [s1 (bv/xor s  (bv/shl s 7))
        s2 (bv/xor s1 (bv/shr s1 9))]
    (bv/xor s2 (bv/shl s2 8))))

(defn xorshift16-low-bytes
  "Generate `n` observed low bytes (`state & 0xFF`) starting after `seed`."
  [seed n]
  (->> (iterate xorshift16-step-clj seed)
       rest
       (take n)
       (mapv #(bit-and % 0xFF))))

(defn crack-xorshift16->model
  "Given a sequence of observed low bytes `[b0 b1 ...]`, build a `bv` model
   recovering the initial 16-bit `:seed` (must be non-zero)."
  [observed-bytes]
  (let [states (iterate xorshift16-step-bv :seed)]
    (concat
      [(bv/in :seed 16)
       (bv/!= :seed 0)]
      (map (fn [st byte-val]
             (bv/= (bv/slice st 0 8) byte-val))
           (rest states)
           observed-bytes))))

(defn crack-xorshift16
  "Recover the hidden 16-bit `:seed` of XorShift16 from observed low bytes."
  [observed-bytes & [opts]]
  (bv/solve (crack-xorshift16->model observed-bytes) opts))

(defn crack-xorshift16-solutions
  "Return all 16-bit seeds consistent with the observed XorShift16 low bytes."
  [observed-bytes & [opts]]
  (bv/solutions (crack-xorshift16->model observed-bytes) opts))

;; ---------------------------------------------------------------------------
;; Sample usage & REPL walkthrough
;; ---------------------------------------------------------------------------

(comment
  ;; 1. Invert 16-bit bit-mixer:
  (def target (forward-mix16 0xCAFE))
  (invert-mixer target) ; => {:x 51966} (0xCAFE!)

  ;; 2. Find a weak-hash collision (and minimal x collision):
  (find-collision 0x42)
  (find-collision 0x42 {:minimize :x})

  ;; 3. Crack XorShift16 from just 3 low bytes:
  (def obs (xorshift16-low-bytes 0xBEEF 3))
  (crack-xorshift16-solutions obs) ; => ({:seed 48879}) (= 0xBEEF, unique!)
  )
