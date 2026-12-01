(ns sim.world
  "World state (struct-of-arrays) and the public `step`.
  `(step world) -> world'` copies the mutable arrays on entry and mutates the copy,
  so the input world is never changed. Everything is determined by the seed in the world."
  (:require [sim.combat :as combat]
            [sim.micro :as micro]))

(def default-params
  {:dt 0.5
   :retarget-interval 4
   :sep-radius 2.0
   :sep-gain 0.3
   :noise-amp 0.1
   :bounds [-400.0 400.0]})

(defn new-world
  "Builds a world.
  opts: :roster, :matrix (prior, as given to AIs), :ships, :seed,
        :matrix-perturbation ({attacker {target factor}}, applied to the TRUE matrix only),
        :params (overrides of `default-params`).
  Ship: {:owner 0|1, :type kw (a combat type), :pos [x y z], :goal [x y z] (default: pos)}."
  [{:keys [roster matrix ships seed matrix-perturbation params] :or {seed 0}}]
  (let [params (merge default-params params)
        true-matrix (combat/perturb-matrix matrix (or matrix-perturbation {}))
        dm (combat/dense-matrix roster true-matrix)
        {:keys [types index n]} dm
        [lo hi] (:bounds params)
        weapon #(get-in roster [% :weapon])
        max-range (apply max (:sep-radius params) (map #(double (:range (weapon %))) types))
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
     :dt (double (:dt params))
     :retarget (long (:retarget-interval params))
     :sep-radius (double (:sep-radius params))
     :sep-gain (double (:sep-gain params))
     :noise-amp (double (:noise-amp params))
     :lo (double lo) :cell (double cell) :gn gn
     ;; per-type constants
     :mat (:mat dm)
     :range (double-array (map #(:range (weapon %)) types))
     :shot (double-array (map #(combat/shot-damage (weapon %)) types))
     :rate (double-array (map #(combat/weapon-rate (weapon %)) types))
     :speed (double-array (map #(get-in roster [% :speed]) types))
     :hp0 (double-array (map #(get-in roster [% :hp]) types))
     ;; per-ship state
     :x (col #(get-in % [:pos 0])) :y (col #(get-in % [:pos 1])) :z (col #(get-in % [:pos 2]))
     :gx (col #(goal 0 %)) :gy (col #(goal 1 %)) :gz (col #(goal 2 %))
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

(defn step
  "Advances the world by one tick (dt). Does not modify its argument."
  [world]
  (let [out (-> world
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
