(ns sim.fleet-test
  (:require [midje.sweet :refer [fact roughly throws]]
            [sim.fleet :as fleet]
            [sim.map :as smap]
            [sim.world :as world]))

(def roster
  {:a {:hp 100.0 :speed 2.0 :weapon {:range 10.0 :dps 10.0}}
   :b {:hp 100.0 :speed 1.0 :weapon {:range 10.0 :dps 10.0}}
   :w {:hp 5.0 :speed 2.0 :weapon {:range 10.0 :dps 10.0}}
   :u {:hp 100.0 :speed 2.0}})

;; Three sectors on the x axis: 0 at x=0, 1 at x=50, 2 at x=100.
(def line (smap/from-sectors [[0 0 0] [50 0 0] [100 0 0]] [[0 1] [1 2]] [0 2]))

(defn- mk [ships]
  (world/new-world {:roster roster :matrix {:default 1.0 :overrides {}} :seed 1 :map line
                    :ships ships :params {:noise-amp 0.0 :bounds [-200.0 200.0]}}))

(defn- ship [owner type pos] {:owner owner :type type :pos pos})
(defn- fleet-of [w owner fid] (get-in w [:fleets owner fid]))
(defn- pos-of [w i] (:pos (nth (world/ships w) i)))
(defn- orders [w owner & os] (fleet/apply-orders w owner os))
(defn- assign [fid ids] {:type :assign :fleet fid :ships ids})

;; ------------------------------------------------------------- lattice-offsets

(fact "a one-ship formation is the center"
  (fleet/lattice-offsets 1 3.0) => [[0.0 0.0 0.0]])

(fact "lattice-offsets returns m distinct slots starting at the center"
  (let [os (fleet/lattice-offsets 10 3.0)]
    (count os) => 10
    (count (distinct os)) => 10
    (first os) => [0.0 0.0 0.0]))

(fact "lattice-offsets keeps the center even when m is a perfect even cube"
  (first (fleet/lattice-offsets 8 3.0)) => [0.0 0.0 0.0])

(fact "lattice slots are ordered nearest-first and at least `spacing` apart"
  (let [os (fleet/lattice-offsets 27 3.0)
        r (map #(smap/dist % [0 0 0]) os)]
    (= r (sort r)) => true
    (every? #(>= % 3.0) (for [a os b os :when (not= a b)] (smap/dist a b))) => true))

;; ------------------------------------------------------------- assign

(fact "assign creates an idle fleet at the centroid with slots by ascending ship id"
  (let [w (orders (mk [(ship 0 :a [0 0 0]) (ship 0 :a [2 0 0])]) 0 (assign :f [1 0]))
        f (fleet-of w 0 :f)]
    (:ships f) => [0 1]
    (:slots f) => {0 0 1 1}
    (:pos f) => [1.0 0.0 0.0]
    (:mode f) => :idle
    (:path f) => []))

(fact "assign rejects a ship owned by the other player"
  (orders (mk [(ship 0 :a [0 0 0]) (ship 1 :a [2 0 0])]) 0 (assign :f [0 1]))
  => (throws clojure.lang.ExceptionInfo))

(fact "assign rejects a ship id that does not exist"
  (orders (mk [(ship 0 :a [0 0 0])]) 0 (assign :f [5]))
  => (throws clojure.lang.ExceptionInfo))

(fact "assign moves a ship out of its previous fleet and keeps the remaining members there"
  (let [w (orders (mk [(ship 0 :a [0 0 0]) (ship 0 :a [2 0 0])]) 0
                  (assign :f [0 1]) (assign :g [1]))]
    (:ships (fleet-of w 0 :f)) => [0]
    (:ships (fleet-of w 0 :g)) => [1]))

(fact "assign deletes a previous fleet that loses all its ships"
  (let [w (orders (mk [(ship 0 :a [0 0 0])]) 0 (assign :f [0]) (assign :g [0]))]
    (fleet-of w 0 :f) => nil
    (:ships (fleet-of w 0 :g)) => [0]))

(fact "assign adds ships to an existing fleet and keeps its center"
  (let [w (orders (mk [(ship 0 :a [0 0 0]) (ship 0 :a [20 0 0])]) 0 (assign :f [0]) (assign :f [1]))
        f (fleet-of w 0 :f)]
    (:ships f) => [0 1]
    (:pos f) => [0.0 0.0 0.0]))

(fact "assign silently drops dead ships and creates no fleet from dead ships only"
  (let [w (world/run (mk [(ship 0 :w [0 0 0]) (ship 0 :a [-1 0 0]) (ship 1 :a [5 0 0])]) 1)]
    (world/alive? w 0) => false
    (:ships (fleet-of (orders w 0 (assign :f [0 1])) 0 :f)) => [1]
    (fleet-of (orders w 0 (assign :g [0])) 0 :g) => nil))

;; ------------------------------------------------------------- attack / retreat orders

(fact "attack sets mode, destination and the route to the sector"
  (let [w (orders (mk [(ship 0 :a [1 0 0])]) 0 (assign :f [0]) {:type :attack :fleet :f :sector 2})
        f (fleet-of w 0 :f)]
    (:mode f) => :attack
    (:dest f) => 2
    (:path f) => [[0.0 0.0 0.0] [50.0 0.0 0.0] [100.0 0.0 0.0]]))

(fact "a move order for an unknown fleet throws"
  (orders (mk [(ship 0 :a [0 0 0])]) 0 {:type :attack :fleet :nope :sector 1})
  => (throws clojure.lang.ExceptionInfo))

(fact "a move order to an unknown sector throws"
  (orders (mk [(ship 0 :a [0 0 0])]) 0 (assign :f [0]) {:type :retreat :fleet :f :sector 9})
  => (throws clojure.lang.ExceptionInfo))

(fact "an order of an unknown type or shape throws"
  (orders (mk [(ship 0 :a [0 0 0])]) 0 {:type :teleport :fleet :f})
  => (throws clojure.lang.ExceptionInfo)
  (orders (mk [(ship 0 :a [0 0 0])]) 0 {:type :assign :fleet "f" :ships [0]})
  => (throws clojure.lang.ExceptionInfo))

(fact "repeating the same order keeps the current path"
  (let [attack {:type :attack :fleet :f :sector 2}
        w (world/run (orders (mk [(ship 0 :a [0 0 0])]) 0 (assign :f [0]) attack) 5)]
    (fleet-of (orders w 0 attack) 0 :f) => (fleet-of w 0 :f)))

;; ------------------------------------------------------------- per-tick movement

(fact "advance returns the world unchanged when nobody has a fleet"
  (let [w (mk [(ship 0 :a [0 0 0])])]
    (identical? w (fleet/advance w)) => true))

(fact "member goals are the fleet center plus the slot offsets"
  (let [w (world/step (orders (mk [(ship 0 :a [0 0 0]) (ship 0 :a [2 0 0])]) 0 (assign :f [0 1])))]
    [(aget ^doubles (:gx w) 0) (aget ^doubles (:gy w) 0) (aget ^doubles (:gz w) 0)] => [1.0 0.0 0.0]
    [(aget ^doubles (:gx w) 1) (aget ^doubles (:gy w) 1) (aget ^doubles (:gz w) 1)] => [-2.0 0.0 0.0]))

(fact "a moving fleet advances at the speed of its slowest member"
  (let [w (orders (mk [(ship 0 :a [0 0 3]) (ship 0 :b [0 0 -3])]) 0
                  (assign :f [0 1]) {:type :attack :fleet :f :sector 2})
        x (fn [k] (first (:pos (fleet-of (world/run w k) 0 :f))))]
    ;; tick 1 pops the start waypoint (sector 0 at the center), then 1.0 * dt per tick
    (- (x 3) (x 2)) => (roughly 0.5)
    (- (x 4) (x 3)) => (roughly 0.5)))

(fact "an attack-moving fleet halts while a member has a target"
  (let [go (fn [ships] (-> (mk ships)
                           (orders 0 (assign :f [0]) {:type :attack :fleet :f :sector 2})
                           (world/run 6)))]
    ;; without an enemy: tick 1 pops the start waypoint, then 1.0 per tick for 5 ticks
    (first (:pos (fleet-of (go [(ship 0 :a [0 0 0])]) 0 :f))) => (roughly 5.0)
    (first (:pos (fleet-of (go [(ship 0 :a [0 0 0]) (ship 1 :u [8 0 0])]) 0 :f))) => (roughly 0.0)))

(fact "a retreating fleet keeps moving while engaged and its ships fire on the move"
  (let [base (mk [(ship 0 :a [100 0 0]) (ship 1 :a [108 0 0])])
        go (fn [type] (-> base
                          (orders 0 (assign :f [0]) {:type type :fleet :f :sector 0})
                          (world/run 4)))
        retreated (go :retreat)]
    (first (pos-of retreated 0)) => #(< % 100.0)
    (:hp (nth (world/ships retreated) 1)) => #(< % 100.0)
    (first (pos-of (go :attack) 0)) => (roughly 100.0)))

(fact "a fleet that reaches its destination becomes idle at the sector"
  (let [w (world/run (orders (mk [(ship 0 :a [0 0 0])]) 0 (assign :f [0]) {:type :attack :fleet :f :sector 1}) 60)
        f (fleet-of w 0 :f)]
    (:mode f) => :idle
    (:dest f) => 1
    (:pos f) => [50.0 0.0 0.0]))

(fact "a dead member leaves its fleet without reshuffling the survivors' slots"
  (let [w (orders (mk [(ship 0 :w [0 0 0]) (ship 0 :a [-2 0 0]) (ship 1 :a [5 0 0])]) 0 (assign :f [0 1]))
        f (fleet-of (world/run w 2) 0 :f)]
    (:ships f) => [1]
    (:slots f) => {1 1}))

(fact "a fleet whose members are all dead is removed"
  (let [w (orders (mk [(ship 0 :w [0 0 0]) (ship 1 :a [5 0 0])]) 0 (assign :f [0]))]
    (fleet-of (world/run w 2) 0 :f) => nil))
