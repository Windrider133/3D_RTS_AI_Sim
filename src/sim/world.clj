(ns sim.world
  "World state (struct-of-arrays) and the public `step`.
  `(step world) -> world'` copies the mutable arrays on entry and mutates the copy,
  so the input world is never changed. Everything is determined by the seed in the world."
  (:require [sim.combat :as combat]
            [sim.fleet :as fleet]
            [sim.map :as smap]
            [sim.micro :as micro]))

(def default-params
  {:dt 0.5
   :retarget-interval 4
   :sep-radius 2.0
   :sep-gain 0.3
   :noise-amp 0.1
   :formation-spacing 3.0
   :bounds [-400.0 400.0]})

(defn- mothership-indices
  "Index of the first ship of class :mothership per owner, or nil."
  [roster ships]
  (mapv (fn [o]
          (first (keep-indexed (fn [i s] (when (and (= o (:owner s))
                                                    (= :mothership (get-in roster [(:type s) :class])))
                                           i))
                               ships)))
        [0 1]))

(defn new-world
  "Builds a world.
  opts: :roster, :matrix (prior, as given to AIs), :ships, :seed,
        :matrix-perturbation ({attacker {target factor}}, applied to the TRUE matrix only),
        :map (sector map, see sim.map; needed for move orders),
        :params (overrides of `default-params`).
  Ship: {:owner 0|1, :type kw (any roster type), :pos [x y z], :goal [x y z] (default: pos)}.
  Types without :weapon never target or fire, but can be targeted."
  [{:keys [roster matrix ships seed matrix-perturbation params] smap :map :or {seed 0}}]
  (let [params (merge default-params params)
        true-matrix (combat/perturb-matrix matrix (or matrix-perturbation {}))
        types (vec (sort (keys roster)))
        dm (combat/dense-matrix roster true-matrix types)
        {:keys [index n]} dm
        [lo hi] (:bounds params)
        weapon #(get-in roster [% :weapon])
        max-range (apply max (:sep-radius params) (map #(double (:range (weapon %))) (filter weapon types)))
        cell max-range
        gn (max 1 (long (Math/ceil (/ (- hi lo) cell))))
        ns (count ships)
        col (fn [f] (double-array (map f ships)))
        goal (fn [k s] (double (nth (or (:goal s) (:pos s)) k)))]
    {:tick 0
     :seed (long seed)
     :n ns
     :nt n
     :types types
     :prior-matrix matrix
     :matrix-perturbation (or matrix-perturbation {})
     :map smap
     :fleets [(sorted-map) (sorted-map)]
     :mothership (mothership-indices roster ships)
     :dt (double (:dt params))
     :retarget (long (:retarget-interval params))
     :sep-radius (double (:sep-radius params))
     :sep-gain (double (:sep-gain params))
     :noise-amp (double (:noise-amp params))
     :formation-spacing (double (:formation-spacing params))
     :lo (double lo) :cell (double cell) :gn gn
     ;; per-type constants (unarmed types: range 0, shot 0)
     :mat (:mat dm)
     :armed (boolean-array (map #(some? (weapon %)) types))
     :range (double-array (map #(double (or (:range (weapon %)) 0.0)) types))
     :shot (double-array (map #(if (weapon %) (combat/shot-damage (weapon %)) 0.0) types))
     :rate (double-array (map #(if (weapon %) (combat/weapon-rate (weapon %)) 1.0) types))
     :speed (double-array (map #(get-in roster [% :speed]) types))
     :hp0 (double-array (map #(get-in roster [% :hp]) types))
     :cost (double-array (map #(double (get-in roster [% :cost] 0.0)) types))
     ;; per-ship state
     :x (col #(get-in % [:pos 0])) :y (col #(get-in % [:pos 1])) :z (col #(get-in % [:pos 2]))
     :gx (col #(goal 0 %)) :gy (col #(goal 1 %)) :gz (col #(goal 2 %))
     :retreat (int-array ns)
     :hp (double-array (map #(get-in roster [(:type %) :hp]) ships))
     :cd (double-array ns)
     :owner (int-array (map :owner ships))
     :typ (int-array (map #(index (:type %)) ships))
     :tgt (int-array ns -1)
     ;; scratch + damage log (attacker x target, row = attacker)
     :dmg (double-array ns)
     :log (double-array (* n n))
     :cell-of (int-array ns)
     :cell-start (int-array (inc (* gn gn gn)))
     :items (int-array ns)}))

(defn- mothership-type [roster]
  (or (first (sort (keep (fn [[t u]] (when (= :mothership (:class u)) t)) roster)))
      (throw (ex-info "Roster has no :mothership class" {}))))

(defn new-match
  "Builds a symmetric match world on map `:map`. Each player gets its mothership at its
  home sector plus the same starting ships `:start` ({type count}) in lattice slots around it.
  Player 1 is the point mirror (p -> -p) of player 0, like the map itself.
  Other opts as in `new-world`."
  [{:keys [roster start params] smap :map :as opts}]
  (let [home (smap/sector-pos smap (first (:home smap)))
        extra (vec (for [[t c] (sort start) _ (range c)] t))
        spacing (:formation-spacing (merge default-params params))
        offsets (rest (fleet/lattice-offsets (inc (count extra)) spacing))
        p0 (cons {:owner 0 :type (mothership-type roster) :pos home}
                 (map (fn [t o] {:owner 0 :type t :pos (mapv + home o)}) extra offsets))
        p1 (map #(-> % (assoc :owner 1) (update :pos smap/neg)) p0)]
    (new-world (assoc opts :ships (vec (concat p0 p1))))))

(defn step
  "Advances the world by one tick (dt): fleets (centers, goals), then micro.
  Does not modify its argument."
  [world]
  (let [world (fleet/advance world)
        out (-> world
                (update :x aclone) (update :y aclone) (update :z aclone)
                (update :hp aclone) (update :cd aclone) (update :tgt aclone)
                (update :log aclone) (update :dmg aclone)
                (update :cell-of aclone) (update :cell-start aclone) (update :items aclone))]
    (micro/step-arrays! world out)
    (update out :tick inc)))

(defn run
  "Steps `ticks` times, or until `done?` (called on each new world) returns true."
  ([world ticks] (run world ticks (constantly false)))
  ([world ticks done?]
   (loop [w world k 0]
     (if (or (>= k ticks) (done? w)) w (recur (step w) (inc k))))))

;; ------------------------------------------------------------- queries

(defn seconds
  "Simulated time in seconds."
  [world]
  (* (double (:tick world)) (double (:dt world))))

(defn alive?
  "Is ship `i` alive?"
  [world i]
  (pos? (aget ^doubles (:hp world) (int i))))

(defn alive-count
  "Living ships of `owner`."
  [world owner]
  (count (filter #(and (= owner (aget ^ints (:owner world) %)) (alive? world %))
                 (range (:n world)))))

(defn ships
  "Vector of ship maps (all, alive or not) decoded from the arrays."
  [world]
  (let [^doubles x (:x world) ^doubles y (:y world) ^doubles z (:z world)]
    (mapv (fn [i]
            {:id i
             :owner (aget ^ints (:owner world) i)
             :type (nth (:types world) (aget ^ints (:typ world) i))
             :pos [(aget x i) (aget y i) (aget z i)]
             :hp (aget ^doubles (:hp world) i)
             :alive? (alive? world i)})
          (range (:n world)))))

(defn damage-log
  "Cumulative damage dealt as {[attacker-type target-type] damage}, non-zero cells only.
  Raw damage before overkill clamp. Full (unfiltered) log: AIs must only get a filtered view (Phase 2)."
  [world]
  (let [^doubles log (:log world) nt (:nt world) types (:types world)]
    (into {}
          (for [a (range nt) t (range nt)
                :let [v (aget log (+ (* a nt) t))]
                :when (pos? v)]
            [[(nth types a) (nth types t)] v]))))

(defn winner
  "0 or 1 when exactly one side still has living ships, else nil."
  [world]
  (let [a (alive-count world 0) b (alive-count world 1)]
    (cond (and (pos? a) (zero? b)) 0
          (and (zero? a) (pos? b)) 1)))

;; ------------------------------------------------------------- match outcome

(defn mothership-alive?
  "true/false for the mothership of `owner`, nil when the world has none."
  [world owner]
  (when-let [i (get-in world [:mothership owner])]
    (alive? world i)))

(defn fleet-value
  "Surviving fleet value of `owner`: sum over living ships of cost * hp / max-hp.
  (Economy is added to the time-limit score once it exists.)"
  [world owner]
  (let [^doubles hp (:hp world) ^doubles hp0 (:hp0 world) ^doubles cost (:cost world)
        ^ints typ (:typ world) ^ints own (:owner world)]
    (reduce + 0.0
            (for [i (range (:n world))
                  :when (and (= owner (aget own i)) (pos? (aget hp i)))
                  :let [t (aget typ i)]]
              (* (aget cost t) (/ (aget hp i) (aget hp0 t)))))))

(defn outcome
  "nil while the match goes on, else {:winner 0|1|nil :reason r :score [v0 v1]}.
  Ends when a mothership is destroyed (both on the same tick = draw), or at `max-ticks`,
  where the higher `fleet-value` wins (equal = draw)."
  [world max-ticks]
  (let [a (mothership-alive? world 0)
        b (mothership-alive? world 1)
        done (fn [w r score] {:winner w :reason r :score score})]
    (cond
      (and (false? a) (false? b)) (done nil :both-motherships-destroyed [(fleet-value world 0) (fleet-value world 1)])
      (false? b) (done 0 :mothership-destroyed [(fleet-value world 0) (fleet-value world 1)])
      (false? a) (done 1 :mothership-destroyed [(fleet-value world 0) (fleet-value world 1)])
      (>= (:tick world) max-ticks) (let [s0 (fleet-value world 0) s1 (fleet-value world 1)]
                                     (done (cond (> s0 s1) 0 (< s0 s1) 1) :time-limit [s0 s1]))
      :else nil)))

;; ------------------------------------------------------------- AI view of own side

(defn own-state
  "Everything a player knows about ITS OWN side, as plain data (no enemy information):
  {:t seconds :tick :owner :home sector :map public-map
   :ships [{:id :type :pos :hp :fleet}] (living only)
   :fleets {fleet-id {:ships :pos :dest :mode}}}"
  [world owner]
  (let [fleets (get-in world [:fleets owner])
        fleet-of (into {} (for [[k f] fleets i (:ships f)] [i k]))]
    {:t (seconds world)
     :tick (:tick world)
     :owner owner
     :home (get-in world [:map :home owner])
     :map (:map world)
     :ships (vec (for [s (ships world)
                       :when (and (= owner (:owner s)) (:alive? s))]
                   (-> (select-keys s [:id :type :pos :hp])
                       (assoc :fleet (fleet-of (:id s))))))
     :fleets (into (sorted-map)
                   (for [[k f] fleets] [k (select-keys f [:ships :pos :dest :mode])]))}))
