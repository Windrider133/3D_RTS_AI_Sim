(ns sim.combat
  "Combat data helpers shared by the simulator and the benchmark spike.")

(defn combat-types
  "Deterministically ordered vector of types that carry a weapon."
  [roster]
  (->> roster (filter (fn [[_ u]] (:weapon u))) (map key) sort vec))

(defn dense-matrix
  "Returns {:types [...] :index {type i} :n n :mat double-array(n*n)}, row = attacker.
  `types` defaults to the weapon-bearing types of `roster`."
  ([roster matrix] (dense-matrix roster matrix (combat-types roster)))
  ([_roster matrix types]
   (let [types (vec types)
         index (zipmap types (range))
         n (count types)
         mat (double-array (* n n) (double (:default matrix)))]
     (doseq [[a row] (:overrides matrix)
             [t v] row
             :when (and (index a) (index t))]
       (aset mat (+ (* (index a) n) (index t)) (double v)))
     {:types types :index index :n n :mat mat})))

(defn weapon-rate
  "Shots per second of a weapon; 1.0 when the roster does not specify `:rate`."
  ^double [weapon]
  (double (or (:rate weapon) 1.0)))

(defn shot-damage
  "Base damage of one shot (before matrix multiplier and noise): dps / rate."
  ^double [weapon]
  (/ (double (:dps weapon)) (weapon-rate weapon)))

(defn perturb-matrix
  "Returns a matrix whose listed cells are scaled by `perturbation`
  ({attacker {target factor}}). Cells not listed keep their value (default or override).
  Used to make the TRUE matrix of a match differ from the prior given to AIs."
  [matrix perturbation]
  (let [base (fn [a t] (double (get-in matrix [:overrides a t] (:default matrix))))
        pairs (for [[a row] perturbation [t f] row] [a t f])]
    (reduce (fn [m [a t f]]
              (assoc-in m [:overrides a t] (* (base a t) (double f))))
            matrix
            pairs)))

(defn multiplier ^double [{:keys [index n ^doubles mat]} a t]
  (aget mat (+ (* (long (index a)) (long n)) (long (index t)))))
