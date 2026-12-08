(ns sim.micro
  "Shared, fixed micro controller: one simulation tick over struct-of-arrays state.
  Reads positions/hp from the INPUT arrays and writes to the OUTPUT arrays, so ship
  order never changes the outcome. Damage is applied simultaneously at the end of the tick.

  Per ship, every tick:
   1. scan the 3x3x3 grid neighbourhood once (enemy candidates + friend separation);
   2. keep the current target while it is alive and in range, unless it is this ship's
      re-evaluation tick; otherwise pick by priority = highest damage multiplier, then nearest,
      then lowest index;
   3. fire when the cooldown has elapsed (damage = dps/rate * multiplier * (1 + noise));
   4. move toward the goal when it has no target, or when it is retreating (it still fires
      on the move); otherwise hold position.
  Ships of unarmed types (no :weapon) never target or fire.

  Explicitly omitted (see CLAUDE.md 4.4): collision avoidance, inertia, directional damage."
  (:require [sim.rng :as rng]))

(set! *warn-on-reflection* true)
(set! *unchecked-math* :warn-on-boxed)

(defn- cell-index ^long [^double v ^double lo ^double cell ^long gn]
  (let [c (long (Math/floor (/ (- v lo) cell)))]
    (max 0 (min (dec gn) c))))

(defn- build-grid!
  "Counting sort of living ships into grid cells. Fills cell-of, cstart, items."
  [^doubles x ^doubles y ^doubles z ^doubles hp ^ints cell-of ^ints cstart ^ints items
   n lo cell gn]
  (let [n (long n) lo (double lo) cell (double cell) gn (long gn)
        ncell (* gn gn gn)]
    (java.util.Arrays/fill cstart 0)
    (dotimes [i n]
      (when (pos? (aget hp i))
        (let [c (+ (* (+ (* (cell-index (aget x i) lo cell gn) gn)
                         (cell-index (aget y i) lo cell gn))
                      gn)
                   (cell-index (aget z i) lo cell gn))]
          (aset cell-of i (int c))
          (aset cstart (inc c) (inc (aget cstart (inc c)))))))
    (dotimes [c ncell]
      (aset cstart (inc c) (+ (aget cstart (inc c)) (aget cstart c))))
    (let [fill (java.util.Arrays/copyOf cstart (int ncell))]
      (dotimes [i n]
        (when (pos? (aget hp i))
          (let [c (aget cell-of i) p (aget fill c)]
            (aset items p (int i))
            (aset fill c (inc p))))))))

(defn step-arrays!
  "Advances one tick. `in` holds the state at tick start, `out` is a copy that gets mutated.
  Both are maps with the world's arrays; `out` shares only read-only arrays with `in`.
  Returns nil."
  [in out]
  (let [{:keys [n dt seed tick lo cell gn sep-radius sep-gain noise-amp retarget nt]} in
        n (long n) nt (long nt) gn (long gn) tick (long tick) seed (long seed)
        retarget (long retarget)
        dt (double dt) lo (double lo) cell (double cell)
        sep2 (* (double sep-radius) (double sep-radius))
        sep-gain (double sep-gain) noise-amp (double noise-amp)
        ^doubles x (:x in) ^doubles y (:y in) ^doubles z (:z in) ^doubles hp (:hp in)
        ^ints owner (:owner in) ^ints typ (:typ in)
        ^doubles gx (:gx in) ^doubles gy (:gy in) ^doubles gz (:gz in)
        ^doubles rng (:range in) ^doubles shot (:shot in) ^doubles rate (:rate in)
        ^doubles spd (:speed in) ^doubles mat (:mat in)
        ^booleans armed (:armed in) ^ints retreat (:retreat in)
        ^doubles ox (:x out) ^doubles oy (:y out) ^doubles oz (:z out) ^doubles ohp (:hp out)
        ^doubles ocd (:cd out) ^ints otgt (:tgt out) ^doubles log (:log out)
        ^doubles dmg (:dmg out)
        ^ints cell-of (:cell-of out) ^ints cstart (:cell-start out) ^ints items (:items out)
        ^doubles acc (double-array 3)
        ^doubles cd (:cd in)]
    (build-grid! x y z hp cell-of cstart items n lo cell gn)
    (java.util.Arrays/fill dmg 0.0)
    (dotimes [i n]
      (when (pos? (aget hp i))
        (let [xi (aget x i) yi (aget y i) zi (aget z i)
              oi (aget owner i) ti (long (aget typ i))
              armed? (aget armed ti)
              r (aget rng ti) r2 (* r r)
              old (long (aget otgt i))
              ci (cell-index xi lo cell gn) cj (cell-index yi lo cell gn) ck (cell-index zi lo cell gn)
              ;; acc: 0 best multiplier, 1 best dist2, 2 best index; sepx: separation vector
              sepx (double-array 3)]
          (aset acc 0 -1.0) (aset acc 1 Double/MAX_VALUE) (aset acc 2 -1.0)
          (dotimes [da 3]
            (let [a (+ ci da -1)]
              (when (and (>= a 0) (< a gn))
                (dotimes [db 3]
                  (let [b (+ cj db -1)]
                    (when (and (>= b 0) (< b gn))
                      (dotimes [dc 3]
                        (let [c (+ ck dc -1)]
                          (when (and (>= c 0) (< c gn))
                            (let [cid (+ (* (+ (* a gn) b) gn) c)]
                              (loop [p (aget cstart cid)]
                                (when (< p (aget cstart (inc cid)))
                                  (let [j (long (aget items p))]
                                    (when (not= j i)
                                      (let [dx (- (aget x j) xi) dy (- (aget y j) yi) dz (- (aget z j) zi)
                                            d (+ (* dx dx) (* dy dy) (* dz dz))]
                                        (if (== (aget owner j) oi)
                                          (when (< d sep2)
                                            (aset sepx 0 (- (aget sepx 0) dx))
                                            (aset sepx 1 (- (aget sepx 1) dy))
                                            (aset sepx 2 (- (aget sepx 2) dz)))
                                          (when (and armed? (<= d r2))
                                            (let [m (aget mat (+ (* ti nt) (long (aget typ j))))]
                                              (when (or (> m (aget acc 0))
                                                        (and (== m (aget acc 0)) (< d (aget acc 1))))
                                                (aset acc 0 m) (aset acc 1 d) (aset acc 2 (double j))))))))
                                    (recur (inc p)))))))))))))))
          ;; --- target selection
          (let [keep? (and (>= old 0)
                           (pos? (aget hp old))
                           (not= 0 (rem (+ tick i) retarget))
                           (let [dx (- (aget x old) xi) dy (- (aget y old) yi) dz (- (aget z old) zi)]
                             (<= (+ (* dx dx) (* dy dy) (* dz dz)) r2)))
                tgt (if keep? old (long (aget acc 2)))]
            (aset otgt i (int tgt))
            ;; --- fire
            (let [cd0 (- (aget cd i) dt)]
              (if (and (>= tgt 0) (<= cd0 0.0))
                (let [tj (long (aget typ tgt))
                      m (aget mat (+ (* ti nt) tj))
                      d (* (aget shot ti) m (+ 1.0 (* noise-amp (rng/noise seed tick i))))]
                  (aset dmg tgt (+ (aget dmg tgt) d))
                  (aset log (+ (* ti nt) tj) (+ (aget log (+ (* ti nt) tj)) d))
                  (aset ocd i (+ (Math/max 0.0 cd0) (/ 1.0 (aget rate ti)))))
                (aset ocd i (Math/max 0.0 cd0))))
            ;; --- move (without a target, or when retreating)
            (when (or (< tgt 0) (== 1 (aget retreat i)))
              (let [dx (- (aget gx i) xi) dy (- (aget gy i) yi) dz (- (aget gz i) zi)
                    len (Math/sqrt (+ (* dx dx) (* dy dy) (* dz dz)))
                    step (* (aget spd ti) dt)
                    k (double (cond (<= len 0.0) 0.0
                            (<= len step) 1.0
                            :else (/ step len)))]
                (aset ox i (+ xi (* dx k) (* sep-gain (aget sepx 0))))
                (aset oy i (+ yi (* dy k) (* sep-gain (aget sepx 1))))
                (aset oz i (+ zi (* dz k) (* sep-gain (aget sepx 2))))))))))
    ;; --- apply damage simultaneously
    (dotimes [i n]
      (when (pos? (aget hp i))
        (aset ohp i (- (aget hp i) (aget dmg i)))))
    nil))
