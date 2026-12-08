(ns sim.map-test
  (:require [midje.sweet :refer [fact roughly throws]]
            [sim.map :as smap]))

;; Hand-built map: a short route 0-1-2 and a long detour 0-3-2, plus an isolated sector 4.
(def small
  (smap/from-sectors [[0 0 0] [10 0 0] [20 0 0] [10 50 0] [100 100 100]]
                     [[0 1] [1 2] [0 3] [3 2]]
                     [0 2]))

(def generated (smap/generate {:seed 11}))

(defn- connected? [m]
  (let [n (count (:sectors m))]
    (= n (count (:dist (smap/distances m 0))))))

;; ------------------------------------------------------------- from-sectors

(fact "from-sectors stores sectors as double positions with ids"
  (smap/sector-pos small 1) => [10.0 0.0 0.0]
  (:id (nth (:sectors small) 3)) => 3)

(fact "from-sectors builds a symmetric adjacency list"
  (:adj small) => [[1 3] [0 2] [1 3] [0 2] []])

(fact "from-sectors normalizes and deduplicates edges"
  (:edges (smap/from-sectors [[0 0 0] [1 0 0]] [[1 0] [0 1]] [0 1])) => [[0 1]])

;; ------------------------------------------------------------- generate

(fact "generate creates the requested number of sectors"
  (count (:sectors (smap/generate {:seed 1 :n-sectors 24}))) => 24)

(fact "generate rejects an odd number of sectors"
  (smap/generate {:n-sectors 25}) => (throws clojure.lang.ExceptionInfo))

(fact "generate throws when the sectors cannot be placed far enough apart"
  (smap/generate {:n-sectors 40 :extent 10.0 :min-dist 40.0 :max-attempts 50})
  => (throws clojure.lang.ExceptionInfo))

(fact "every generated sector has its mirror at the negated position"
  (every? (fn [{:keys [id pos]}]
            (= (smap/neg pos) (smap/sector-pos generated (nth (:mirror generated) id))))
          (:sectors generated))
  => true)

(fact "the mirror of every generated edge is also an edge"
  (let [mir (:mirror generated) es (set (:edges generated))]
    (every? (fn [[a b]] (es (vec (sort [(mir a) (mir b)])))) es))
  => true)

(fact "the generated graph is connected"
  (connected? generated) => true
  (connected? (smap/generate {:seed 3 :n-sectors 40 :k-neighbors 1})) => true)

(fact "generated sectors keep the minimal distance from each other"
  (let [ps (map :pos (:sectors generated))]
    (every? #(>= % 40.0) (for [a ps b ps :when (not= a b)] (smap/dist a b))))
  => true)

(fact "generated sectors stay inside the extent box"
  (every? (fn [[x y z]] (and (<= (Math/abs x) 200.0) (<= (Math/abs y) 100.0) (<= (Math/abs z) 100.0)))
          (map :pos (:sectors generated)))
  => true)

(fact "the two homes are mirrors and home 0 is the sector of its half farthest from the origin"
  (let [[h0 h1] (:home generated)
        half (range (quot (count (:sectors generated)) 2))
        r #(smap/dist (smap/sector-pos generated %) [0 0 0])]
    h1 => (nth (:mirror generated) h0)
    (r h0) => (apply max (map r half))))

(fact "graph distances from home 0 equal mirrored distances from home 1"
  (let [[h0 h1] (:home generated)
        d0 (:dist (smap/distances generated h0))
        d1 (:dist (smap/distances generated h1))
        mir (:mirror generated)]
    (every? (fn [s] (< (Math/abs (- (d0 s) (d1 (mir s)))) 1e-9)) (keys d0)))
  => true)

(fact "generate is deterministic for a seed and differs between seeds"
  (smap/generate {:seed 11}) => generated
  (smap/generate {:seed 12}) =not=> generated)

;; ------------------------------------------------------------- queries

(fact "shortest-path takes the shorter of two routes"
  (smap/shortest-path small 0 2) => [0 1 2])

(fact "shortest-path from a sector to itself is that sector"
  (smap/shortest-path small 3 3) => [3])

(fact "shortest-path returns nil when the target is unreachable"
  (smap/shortest-path small 0 4) => nil)

(fact "path-length sums the 3D lengths of the path edges"
  (smap/path-length small [0 1 2]) => (roughly 20.0)
  (smap/path-length small [2]) => (roughly 0.0))

(fact "nearest-sector picks the closest sector"
  (smap/nearest-sector small [12 3 0]) => 1)

(fact "nearest-sector breaks ties by the lower id"
  (smap/nearest-sector small [5 0 0]) => 0)

(fact "route goes to the nearest sector first, then along the shortest path"
  (smap/route small [1 1 0] 2) => [[0.0 0.0 0.0] [10.0 0.0 0.0] [20.0 0.0 0.0]])

(fact "dist is the Euclidean 3D distance"
  (smap/dist [0 0 0] [1 2 2]) => (roughly 3.0))
