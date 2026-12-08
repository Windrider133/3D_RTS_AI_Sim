(ns sim.fleet
  "Fleets and strategic orders.

  A fleet is a group of one player's ships that hold 3D lattice slots around a moving center.
  World key :fleets is a vector indexed by owner of sorted maps {fleet-id fleet}, where
    fleet = {:id kw :owner o :ships [ids] :slots {id slot} :offsets [[dx dy dz] ...]
             :pos [x y z] :path [[x y z] ...] :dest sector-or-nil :mode :idle|:attack|:retreat}

  Per tick (`advance`, called by sim.world/step before micro):
   - dead members are dropped (their slots stay empty, nobody reshuffles); an empty fleet is deleted;
   - the center moves along :path at the speed of the slowest living member;
     an :attack fleet halts while any member has a target (attack-move), a :retreat fleet never halts;
   - when the path is used up the fleet becomes :idle;
   - every member's goal = center + its slot offset; members of a :retreat fleet get the retreat
     flag, so micro moves them even with a target in range (they still fire on the move).

  Orders (`apply-orders`, see sim.spec/::order), applied only between ticks:
   {:type :assign  :fleet f :ships [ids]}  move own ships into fleet f (created if missing)
   {:type :attack  :fleet f :sector s}     attack-move to sector s
   {:type :retreat :fleet f :sector s}     disengage and move to sector s
  Invalid orders (bad shape, foreign ship, unknown fleet or sector) throw: they are AI bugs.
  Dead ships in :assign are dropped silently."
  (:require [clojure.spec.alpha :as s]
            [sim.map :as smap]
            [sim.spec :as spec]))

;; ------------------------------------------------------------- formation

(defn lattice-offsets
  "First `m` slots of a cubic lattice with the given spacing, ordered by distance from the
  center (ties: x, y, z). The side is odd, so slot 0 is always the center [0 0 0]."
  [m spacing]
  (let [m (long m) spacing (double spacing)
        side (loop [k 1] (if (>= (* k k k) m) k (recur (+ k 2))))
        half (quot side 2)
        pts (for [i (range side) j (range side) l (range side)]
              [(* spacing (- i half)) (* spacing (- j half)) (* spacing (- l half))])]
    (vec (take m (sort-by (fn [[x y z]] [(+ (* x x) (* y y) (* z z)) x y z]) pts)))))

;; ------------------------------------------------------------- per-tick update

(defn- alive? [world i] (pos? (aget ^doubles (:hp world) (int i))))

(defn- ship-pos [world i]
  [(aget ^doubles (:x world) (int i)) (aget ^doubles (:y world) (int i)) (aget ^doubles (:z world) (int i))])

(defn- ship-speed ^double [world i]
  (aget ^doubles (:speed world) (aget ^ints (:typ world) (int i))))

(defn- move-along
  "Moves `pos` up to `step` toward the head of `path`. Returns [pos' path'].
  Reaching a waypoint pops it; leftover distance is not carried over."
  [pos path step]
  (if-let [head (first path)]
    (let [d (smap/dist pos head)]
      (if (<= d step)
        [head (subvec path 1)]
        (let [k (/ step d)]
          [(mapv #(+ (double %1) (* k (- (double %2) (double %1)))) pos head) path])))
    [pos path]))

(defn- advance-fleet
  "One tick of one fleet. Returns the updated fleet, or nil when no member is alive."
  [world f]
  (let [living (filterv #(alive? world %) (:ships f))]
    (when (seq living)
      (let [speed (reduce min (map #(ship-speed world %) living))
            engaged? (and (= :attack (:mode f))
                          (some #(>= (aget ^ints (:tgt world) (int %)) 0) living))
            [pos path] (if engaged?
                         [(:pos f) (:path f)]
                         (move-along (:pos f) (:path f) (* speed (double (:dt world)))))]
        (assoc f
               :ships living
               :slots (select-keys (:slots f) living)
               :pos pos
               :path path
               :mode (if (empty? path) :idle (:mode f)))))))

(defn- write-goals! [f ^doubles gx ^doubles gy ^doubles gz ^ints retreat]
  (let [[px py pz] (:pos f) flag (if (= :retreat (:mode f)) 1 0)]
    (doseq [i (:ships f)
            :let [[ox oy oz] (nth (:offsets f) (get (:slots f) i))]]
      (aset gx (int i) (+ (double px) (double ox)))
      (aset gy (int i) (+ (double py) (double oy)))
      (aset gz (int i) (+ (double pz) (double oz)))
      (aset retreat (int i) (int flag)))))

(defn advance
  "Advances every fleet by one tick and writes member goals and retreat flags into fresh
  arrays. Returns the world unchanged when nobody has a fleet."
  [world]
  (if (every? empty? (:fleets world))
    world
    (let [gx (aclone ^doubles (:gx world)) gy (aclone ^doubles (:gy world)) gz (aclone ^doubles (:gz world))
          retreat (int-array (:n world))
          fleets (mapv (fn [owned]
                         (reduce-kv (fn [acc k f]
                                      (if-let [f' (advance-fleet world f)]
                                        (do (write-goals! f' gx gy gz retreat) (assoc acc k f'))
                                        acc))
                                    (sorted-map)
                                    owned))
                       (:fleets world))]
      (assoc world :fleets fleets :gx gx :gy gy :gz gz :retreat retreat))))

;; ------------------------------------------------------------- orders

(defn- invalid! [msg data] (throw (ex-info msg data)))

(defn- check-ships! [world owner ids]
  (doseq [i ids]
    (when-not (and (< -1 i (:n world)) (= owner (aget ^ints (:owner world) (int i))))
      (invalid! "Order references a ship that is not owned by the player" {:owner owner :ship i}))))

(defn- centroid [world ids]
  (let [ps (map #(ship-pos world %) ids) n (double (count ps))]
    (mapv #(/ (double %) n) (apply map + ps))))

(defn- assign [world owner {fid :fleet ids :ships}]
  (check-ships! world owner ids)
  (let [moved (set (filter #(alive? world %) ids))
        others (reduce-kv (fn [acc k f]
                            (let [left (vec (remove moved (:ships f)))]
                              (cond (= k fid) (assoc acc k f)
                                    (seq left) (assoc acc k (assoc f :ships left
                                                                   :slots (select-keys (:slots f) left)))
                                    :else acc)))
                          (sorted-map)
                          (get-in world [:fleets owner]))
        old (get others fid)
        members (vec (sort (into moved (filter #(alive? world %) (:ships old)))))
        spacing (:formation-spacing world)]
    (assoc-in world [:fleets owner]
              (if (empty? members)
                (dissoc others fid)
                (assoc others fid
                       {:id fid :owner owner
                        :ships members
                        :slots (zipmap members (range))
                        :offsets (lattice-offsets (count members) spacing)
                        :pos (or (:pos old) (centroid world members))
                        :path (or (:path old) [])
                        :dest (:dest old)
                        :mode (or (:mode old) :idle)})))))

(defn- move-order [world owner mode {fid :fleet sector :sector}]
  (let [f (get-in world [:fleets owner fid])
        m (:map world)]
    (when-not f (invalid! "Order references an unknown fleet" {:owner owner :fleet fid}))
    (when-not (and m (< -1 sector (count (:sectors m))))
      (invalid! "Order references an unknown sector" {:sector sector}))
    (if (and (= sector (:dest f)) (= mode (:mode f)))
      world ;; same order again: keep the current path
      (assoc-in world [:fleets owner fid]
                (assoc f :dest sector :mode mode :path (smap/route m (:pos f) sector))))))

(defn apply-order
  "Applies one order of `owner` to the world."
  [world owner order]
  (when-not (s/valid? ::spec/order order)
    (invalid! "Invalid order" {:order order :explain (s/explain-data ::spec/order order)}))
  (case (:type order)
    :assign (assign world owner order)
    :attack (move-order world owner :attack order)
    :retreat (move-order world owner :retreat order)))

(defn apply-orders
  "Applies `orders` of `owner` in sequence."
  [world owner orders]
  (reduce #(apply-order %1 owner %2) world orders))
