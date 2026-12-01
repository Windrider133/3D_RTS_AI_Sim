(ns sim.rng-test
  (:require [midje.sweet :refer [fact roughly]]
            [sim.rng :as rng]))

(fact "hash3 is deterministic for equal inputs"
  (rng/hash3 42 7 3) => (rng/hash3 42 7 3))

(fact "hash3 differs when any single input changes"
  (let [base (rng/hash3 42 7 3)]
    (rng/hash3 43 7 3) =not=> base
    (rng/hash3 42 8 3) =not=> base
    (rng/hash3 42 7 4) =not=> base))

(fact "hash3 is order sensitive in its arguments"
  (rng/hash3 1 2 3) =not=> (rng/hash3 3 2 1))

(fact "unit stays inside [0, 1) over many draws"
  (let [xs (map #(rng/unit 1 % 0) (range 5000))]
    (every? #(and (<= 0.0 %) (< % 1.0)) xs) => true))

(fact "noise stays inside [-1, 1) over many draws"
  (let [xs (map #(rng/noise 9 % 5) (range 5000))]
    (every? #(and (<= -1.0 %) (< % 1.0)) xs) => true))

(fact "noise has a mean close to zero over many draws"
  (let [xs (map #(rng/noise 123 % 1) (range 20000))]
    (/ (reduce + xs) (count xs)) => (roughly 0.0 0.02)))

(fact "noise spreads over the whole range, not a single value"
  (let [xs (map #(rng/noise 5 % 2) (range 2000))]
    (count (distinct xs)) => 2000
    (apply min xs) => (roughly -1.0 0.05)
    (apply max xs) => (roughly 1.0 0.05)))
