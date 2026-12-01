(ns sim.rng
  "Stateless, counter-based randomness (splitmix64 finalizer).
  Every draw is a pure function of (seed, tick, id), so results never depend
  on iteration order. This keeps `step` deterministic and easy to port.")

(set! *unchecked-math* :warn-on-boxed)

(defn mix64
  "splitmix64 finalizer: scrambles a 64-bit value."
  ^long [^long x]
  (let [z (unchecked-add x -7046029254386353131)
        z (unchecked-multiply (bit-xor z (unsigned-bit-shift-right z 30)) -4658895280553007687)
        z (unchecked-multiply (bit-xor z (unsigned-bit-shift-right z 27)) -7723592293110705685)]
    (bit-xor z (unsigned-bit-shift-right z 31))))

(defn hash3
  "64-bit hash of three longs."
  ^long [^long seed ^long a ^long b]
  (mix64 (unchecked-add (mix64 (unchecked-add (mix64 seed) a)) b)))

(defn unit
  "Uniform double in [0, 1) from (seed, a, b)."
  ^double [^long seed ^long a ^long b]
  (* (double (unsigned-bit-shift-right (hash3 seed a b) 11)) 1.1102230246251565E-16))

(defn noise
  "Uniform double in [-1, 1) from (seed, tick, id)."
  ^double [^long seed ^long tick ^long id]
  (- (* 2.0 (unit seed tick id)) 1.0))
