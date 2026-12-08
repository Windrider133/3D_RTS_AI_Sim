(ns sim.map
  "Sector map: 3D sector positions connected as an undirected graph.
  Generated maps are point-symmetric through the origin: sector i (i < n/2) has its mirror
  i + n/2 at -pos, edges are mirrored too, and the two home sectors are mirrors of each other.
  Travel cost along an edge is the 3D (Euclidean) distance between its sectors.
  The map is public knowledge: both players may see it."
  (:require [sim.rng :as rng]))

(def default-opts
  {:n-sectors 30      ;; even, both halves are mirrors
   :extent 200.0      ;; |x| <= extent
   :height 0.5        ;; |y|, |z| <= extent * height
   :min-dist 40.0     ;; minimal distance between any two sectors
   :k-neighbors 3
   :max-attempts 1000
   :seed 0})

;; ------------------------------------------------------------- geometry

(defn dist
  "Euclidean distance between two 3D points."
  ^double [[ax ay az] [bx by bz]]
  (let [dx (- (double ax) (double bx)) dy (- (double ay) (double by)) dz (- (double az) (double bz))]
    (Math/sqrt (+ (* dx dx) (* dy dy) (* dz dz)))))

(defn neg
  "Point mirror through the origin."
  [[x y z]]
  [(- (double x)) (- (double y)) (- (double z))])

(defn sector-pos
  "Position of sector `s`."
  [m s]
  (get-in m [:sectors s :pos]))

;; ------------------------------------------------------------- construction

(defn from-sectors
  "Builds a map from sector positions and undirected edges [a b].
  `home` is [home-of-player-0 home-of-player-1]; `mirror` (optional) is a vector sector -> mirror."
  ([positions edges home] (from-sectors positions edges home nil))
  ([positions edges home mirror]
   (let [edges (vec (sort (distinct (map (fn [[a b]] [(min a b) (max a b)]) edges))))
         n (count positions)
         adj (reduce (fn [acc [a b]] (-> acc (update a conj b) (update b conj a)))
                     (vec (repeat n (sorted-set)))
                     edges)]
     (cond-> {:sectors (vec (map-indexed (fn [i p] {:id i :pos (mapv double p)}) positions))
              :edges edges
              :adj (mapv vec adj)
              :home (vec home)}
       mirror (assoc :mirror (vec mirror))))))

(defn- sample-point [seed i attempt extent height]
  (let [u (fn [axis] (- (* 2.0 (rng/unit seed (+ (* 100000 i) attempt) axis)) 1.0))]
    [(* extent (u 0)) (* extent height (u 1)) (* extent height (u 2))]))

(defn- place-half
  "Rejection sampling of n/2 points so that every point keeps `min-dist` from all
  placed points, their mirrors and its own mirror."
  [{:keys [n-sectors extent height min-dist max-attempts seed]}]
  (reduce (fn [placed i]
            (let [ok? (fn [p] (and (>= (dist p (neg p)) min-dist)
                                   (every? #(and (>= (dist p %) min-dist)
                                                 (>= (dist p (neg %)) min-dist))
                                           placed)))
                  p (first (filter ok? (map #(sample-point seed i % extent height)
                                            (range max-attempts))))]
              (when-not p
                (throw (ex-info "Cannot place sector: map too dense" {:sector i})))
              (conj placed p)))
          []
          (range (quot n-sectors 2))))

(defn- components
  "Connected components (each a sorted set), in order of their smallest sector."
  [n adj]
  (loop [seen #{} comps [] i 0]
    (cond
      (>= i n) comps
      (seen i) (recur seen comps (inc i))
      :else (let [comp (loop [stack [i] c (sorted-set)]
                         (if-let [s (peek stack)]
                           (if (c s)
                             (recur (pop stack) c)
                             (recur (into (pop stack) (adj s)) (conj c s)))
                           c))]
              (recur (into seen comp) (conj comps comp) (inc i))))))

(defn generate
  "Generates a seeded, point-symmetric, connected sector map (see `default-opts`).
  Edges: each sector links to its k nearest sectors, every edge is mirrored, and
  disconnected parts are joined by their closest pair (plus its mirror)."
  ([] (generate {}))
  ([opts]
   (let [{:keys [n-sectors k-neighbors] :as o} (merge default-opts opts)
         _ (when (or (odd? n-sectors) (< n-sectors 2))
             (throw (ex-info "n-sectors must be even and >= 2" {:n-sectors n-sectors})))
         h (quot n-sectors 2)
         half (place-half o)
         pos (into half (map neg half))
         mirror (vec (concat (range h n-sectors) (range 0 h)))
         d (fn [a b] (dist (pos a) (pos b)))
         knn (for [a (range n-sectors)
                   b (take k-neighbors (sort-by (juxt #(d a %) identity)
                                                (remove #{a} (range n-sectors))))]
               [a b])
         mirrored (fn [es] (concat es (map (fn [[a b]] [(mirror a) (mirror b)]) es)))
         adj-of (fn [es] (:adj (from-sectors pos es [0 0])))
         edges (loop [es (vec (mirrored knn))]
                 (let [comps (components n-sectors (adj-of es))]
                   (if (<= (count comps) 1)
                     es
                     (let [c0 (first comps)
                           [a b] (apply min-key (fn [[a b]] (d a b))
                                        (for [a c0 b (range n-sectors) :when (not (c0 b))] [a b]))]
                       (recur (into es (mirrored [[a b]])))))))
         home0 (first (sort-by (juxt #(- (dist (pos %) [0 0 0])) identity) (range h)))]
     (from-sectors pos edges [home0 (mirror home0)] mirror))))

;; ------------------------------------------------------------- queries

(defn nearest-sector
  "Sector closest to `p` (ties: lower id)."
  [m p]
  (:id (first (sort-by (juxt #(dist p (:pos %)) :id) (:sectors m)))))

(defn distances
  "Shortest graph distances from `from`: {:dist {s d} :prev {s predecessor}} (Dijkstra)."
  [m from]
  (loop [frontier (sorted-set [0.0 from]) dist-of {from 0.0} prev {}]
    (if-let [[d s :as head] (first frontier)]
      (let [better (for [t ((:adj m) s)
                         :let [nd (+ (double d) (dist (sector-pos m s) (sector-pos m t)))]
                         :when (< nd (double (get dist-of t Double/POSITIVE_INFINITY)))]
                     [t nd])]
        (recur (reduce (fn [f [t nd]] (-> f (disj [(get dist-of t) t]) (conj [nd t])))
                       (disj frontier head)
                       better)
               (reduce (fn [acc [t nd]] (assoc acc t nd)) dist-of better)
               (reduce (fn [acc [t _]] (assoc acc t s)) prev better)))
      {:dist dist-of :prev prev})))

(defn shortest-path
  "Vector of sector ids from `from` to `to` (inclusive) along the graph, or nil if unreachable."
  [m from to]
  (let [{:keys [dist prev]} (distances m from)]
    (when (contains? dist to)
      (loop [path (list to)]
        (let [s (first path)]
          (if (= s from) (vec path) (recur (conj path (prev s)))))))))

(defn path-length
  "Total 3D length of a path given as sector ids."
  [m path]
  (reduce + 0.0 (map #(dist (sector-pos m %1) (sector-pos m %2)) path (rest path))))

(defn route
  "Waypoints (positions) for travelling from point `p` to sector `to`:
  straight to the nearest sector, then along the shortest graph path."
  [m p to]
  (mapv #(sector-pos m %) (shortest-path m (nearest-sector m p) to)))
