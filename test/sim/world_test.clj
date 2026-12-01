(ns sim.world-test
  (:require [midje.sweet :refer [fact roughly]]
            [sim.world :as world]))

(def roster
  {:a {:hp 100.0 :speed 2.0 :weapon {:range 10.0 :dps 10.0}}
   :b {:hp 100.0 :speed 2.0 :weapon {:range 10.0 :dps 10.0}}})

(def flat-matrix {:default 1.0 :overrides {}})

(defn- mk
  "Test world: noise off, small bounds, overridable options."
  [ships & {:as opts}]
  (world/new-world (merge {:roster roster :matrix flat-matrix :seed 1 :ships ships
                           :params {:noise-amp 0.0 :bounds [-100.0 100.0]}}
                          opts)))

(defn- ship [owner type pos & {:as more}] (merge {:owner owner :type type :pos pos} more))
(defn- hp-of [w i] (:hp (nth (world/ships w) i)))
(defn- pos-of [w i] (:pos (nth (world/ships w) i)))
(defn- hps [w] (vec (:hp w)))

;; ------------------------------------------------------------ new-world

(fact "new-world creates full-hp ships at their positions at tick 0"
  (let [w (mk [(ship 0 :a [1.0 2.0 3.0]) (ship 1 :b [9.0 8.0 7.0])])]
    (:tick w) => 0
    (:n w) => 2
    (map #(select-keys % [:owner :type :pos :hp]) (world/ships w))
    => [{:owner 0 :type :a :pos [1.0 2.0 3.0] :hp 100.0}
        {:owner 1 :type :b :pos [9.0 8.0 7.0] :hp 100.0}]))

(fact "new-world keeps the prior matrix as given and applies the perturbation only to the true one"
  (let [w (mk [(ship 0 :a [0.0 0.0 0.0])] :matrix-perturbation {:a {:b 2.0}})]
    (:prior-matrix w) => flat-matrix
    (:matrix-perturbation w) => {:a {:b 2.0}}))

;; ------------------------------------------------------------ step basics

(fact "step does not modify the input world"
  (let [w (mk [(ship 0 :a [0.0 0.0 0.0] :goal [50.0 0.0 0.0]) (ship 1 :b [90.0 0.0 0.0])])
        before-x (vec (:x w))
        before-tick (:tick w)]
    (world/step w)
    (vec (:x w)) => before-x
    (:tick w) => before-tick))

(fact "step increments the tick"
  (:tick (world/step (mk [(ship 0 :a [0.0 0.0 0.0])]))) => 1)

;; ------------------------------------------------------------ movement

(fact "a ship without enemies in range moves toward its goal by speed * dt"
  (let [w (mk [(ship 0 :a [0.0 0.0 0.0] :goal [50.0 0.0 0.0])])
        [x y z] (pos-of (world/step w) 0)]
    x => (roughly 1.0)  ;; speed 2.0 * dt 0.5
    y => (roughly 0.0)
    z => (roughly 0.0)))

(fact "a ship does not overshoot its goal"
  (let [w (mk [(ship 0 :a [0.0 0.0 0.0] :goal [0.4 0.0 0.0])])]
    (first (pos-of (world/step w) 0)) => (roughly 0.4)))

(fact "a ship without an explicit goal stays where it is"
  (pos-of (world/step (mk [(ship 0 :a [3.0 4.0 5.0])])) 0) => [3.0 4.0 5.0])

(fact "a ship with an enemy in range holds position"
  (let [w (mk [(ship 0 :a [0.0 0.0 0.0] :goal [50.0 0.0 0.0]) (ship 1 :b [5.0 0.0 0.0])])]
    (pos-of (world/step w) 0) => [0.0 0.0 0.0]))

(fact "two friendly ships closer than the separation radius are pushed apart"
  (let [w (mk [(ship 0 :a [0.0 0.0 0.0] :goal [0.0 0.0 0.0])
               (ship 0 :a [1.0 0.0 0.0] :goal [1.0 0.0 0.0])])
        s (world/step w)]
    (first (pos-of s 0)) => (roughly -0.3)
    (first (pos-of s 1)) => (roughly 1.3)))

;; ------------------------------------------------------------ combat

(fact "an enemy in range takes shot damage (dps / rate * multiplier) on the first tick"
  (let [w (mk [(ship 0 :a [0.0 0.0 0.0]) (ship 1 :b [5.0 0.0 0.0])])
        s (world/step w)]
    (hp-of s 1) => (roughly 90.0)))

(fact "an enemy out of range takes no damage"
  (let [w (mk [(ship 0 :a [0.0 0.0 0.0]) (ship 1 :b [50.0 0.0 0.0])])]
    (hp-of (world/step w) 1) => 100.0))

(fact "a ship never damages a friendly ship"
  (let [w (mk [(ship 0 :a [0.0 0.0 0.0]) (ship 0 :a [5.0 0.0 0.0])])
        s (world/step w)]
    (hps s) => [100.0 100.0]))

(fact "damage is scaled by the attacker/target multiplier"
  (let [w (mk [(ship 0 :a [0.0 0.0 0.0]) (ship 1 :b [5.0 0.0 0.0])]
              :matrix {:default 1.0 :overrides {:a {:b 1.5}}})
        s (world/step w)]
    (hp-of s 1) => (roughly 85.0)
    (hp-of s 0) => (roughly 90.0)))

(fact "the true matrix uses the perturbation while the prior stays untouched"
  (let [w (mk [(ship 0 :a [0.0 0.0 0.0]) (ship 1 :b [5.0 0.0 0.0])]
              :matrix-perturbation {:a {:b 0.5}})]
    (hp-of (world/step w) 1) => (roughly 95.0)
    (:prior-matrix w) => flat-matrix))

(fact "a weapon fires once per 1/rate seconds (ticks 0, 2, 4 for rate 1 and dt 0.5)"
  (let [w (mk [(ship 0 :a [0.0 0.0 0.0]) (ship 1 :b [5.0 0.0 0.0])])
        hp-after (fn [k] (hp-of (world/run w k) 1))]
    (hp-after 1) => (roughly 90.0)
    (hp-after 2) => (roughly 90.0)
    (hp-after 3) => (roughly 80.0)
    (hp-after 4) => (roughly 80.0)
    (hp-after 5) => (roughly 70.0)))

(fact "a higher rate splits dps into smaller, more frequent shots"
  (let [roster (assoc-in roster [:a :weapon :rate] 2.0)
        w (mk [(ship 0 :a [0.0 0.0 0.0]) (ship 1 :b [5.0 0.0 0.0])] :roster roster)]
    (hp-of (world/step w) 1) => (roughly 95.0)
    (hp-of (world/run w 2) 1) => (roughly 90.0)))

(fact "a ship prefers the target with the highest multiplier even if it is farther"
  (let [roster (assoc roster :c (:b roster))
        w (mk [(ship 0 :a [0.0 0.0 0.0]) (ship 1 :b [3.0 0.0 0.0]) (ship 1 :c [8.0 0.0 0.0])]
              :roster roster
              :matrix {:default 1.0 :overrides {:a {:c 1.5}}})
        s (world/step w)]
    (hp-of s 1) => 100.0
    (hp-of s 2) => (roughly 85.0)))

(fact "among equal multipliers a ship picks the nearest target"
  (let [w (mk [(ship 0 :a [0.0 0.0 0.0]) (ship 1 :b [8.0 0.0 0.0]) (ship 1 :b [3.0 0.0 0.0])])
        s (world/step w)]
    (hp-of s 1) => 100.0
    (hp-of s 2) => (roughly 90.0)))

(fact "damage is simultaneous: two identical ships kill each other on the same tick"
  (let [roster (assoc-in roster [:a :hp] 10.0)
        w (mk [(ship 0 :a [0.0 0.0 0.0]) (ship 1 :a [5.0 0.0 0.0])] :roster roster)
        s (world/step w)]
    (map :alive? (world/ships s)) => [false false]
    (world/winner s) => nil))

(fact "a dead ship neither fires nor moves"
  (let [roster (assoc-in roster [:a :hp] 5.0)
        w (mk [(ship 0 :a [0.0 0.0 0.0]) (ship 1 :b [5.0 0.0 0.0] :goal [50.0 0.0 0.0])] :roster roster)
        s1 (world/step w)
        s2 (world/step s1)]
    (:alive? (first (world/ships s1))) => false
    (hp-of s2 1) => (hp-of s1 1)
    (pos-of s2 0) => (pos-of s1 0)))

(fact "a target that dies is replaced by a new target on a following tick"
  (let [roster (assoc-in roster [:b :hp] 5.0)
        w (mk [(ship 0 :a [0.0 0.0 0.0]) (ship 1 :b [3.0 0.0 0.0]) (ship 1 :b [4.0 0.0 0.0])]
              :roster roster)
        s (world/run w 3)]
    (world/alive? s 1) => false
    (world/alive? s 2) => false))

;; ------------------------------------------------------------ queries

(fact "winner is the side with living ships when the other side is gone"
  (let [w (mk [(ship 0 :a [0.0 0.0 0.0]) (ship 1 :b [50.0 0.0 0.0])])]
    (world/winner w) => nil
    (world/winner (world/run (mk [(ship 0 :a [0.0 0.0 0.0]) (ship 1 :b [1.0 0.0 0.0])]
                                 :roster (assoc-in roster [:b :hp] 5.0))
                             1))
    => 0))

(fact "alive-count counts only living ships of the given owner"
  (let [w (mk [(ship 0 :a [0.0 0.0 0.0]) (ship 0 :a [1.0 0.0 0.0]) (ship 1 :b [50.0 0.0 0.0])])]
    (world/alive-count w 0) => 2
    (world/alive-count w 1) => 1))

;; ------------------------------------------------------------ damage log

(fact "damage-log is empty before any shot"
  (world/damage-log (mk [(ship 0 :a [0.0 0.0 0.0]) (ship 1 :b [50.0 0.0 0.0])])) => {})

(fact "damage-log records raw damage per (attacker-type, target-type)"
  (let [w (mk [(ship 0 :a [0.0 0.0 0.0]) (ship 1 :b [5.0 0.0 0.0])]
              :matrix {:default 1.0 :overrides {:a {:b 1.5}}})
        log (world/damage-log (world/step w))]
    (get log [:a :b]) => (roughly 15.0)
    (get log [:b :a]) => (roughly 10.0)
    (count log) => 2))

(fact "without overkill the damage log total equals the hp lost"
  (let [w (mk [(ship 0 :a [0.0 0.0 0.0]) (ship 1 :b [5.0 0.0 0.0]) (ship 1 :b [6.0 0.0 0.0])])
        s (world/run w 6)
        lost (- 300.0 (reduce + (hps s)))]
    (reduce + (vals (world/damage-log s))) => (roughly lost)))

;; ------------------------------------------------------------ determinism & symmetry

(def noisy-ships
  (vec (concat (for [i (range 6)] (ship 0 :a [(- 10.0) (* 2.0 i) 0.0] :goal [10.0 0.0 0.0]))
               (for [i (range 6)] (ship 1 :b [10.0 (* 2.0 i) 0.0] :goal [-10.0 0.0 0.0])))))

(defn- run-noisy [seed]
  (world/run (mk noisy-ships :seed seed :params {:noise-amp 0.3 :bounds [-100.0 100.0]}) 40))

(fact "the same seed gives an identical outcome"
  (hps (run-noisy 7)) => (hps (run-noisy 7))
  (world/damage-log (run-noisy 7)) => (world/damage-log (run-noisy 7)))

(fact "different seeds give different outcomes when noise is on"
  (hps (run-noisy 7)) =not=> (hps (run-noisy 8)))

(fact "a mirrored 1v1 with no noise ends symmetrically"
  (let [w (mk [(ship 0 :a [-3.0 0.0 0.0]) (ship 1 :a [3.0 0.0 0.0])])
        s (world/run w 10)]
    (hp-of s 0) => (hp-of s 1)))
