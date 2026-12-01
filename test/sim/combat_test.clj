(ns sim.combat-test
  (:require [midje.sweet :refer [fact]]
            [sim.combat :as combat]))

(fact "combat-types returns an empty vector for an empty roster"
  (combat/combat-types {}) => [])

(fact "combat-types returns weapon-bearing types in deterministic sorted order"
  (combat/combat-types {:fighter {:weapon {}}
                        :capital {:weapon {}}
                        :collector {}})
  => [:capital :fighter])

(fact "combat-types excludes units whose weapon is nil"
  (combat/combat-types {:fighter {:weapon {}}
                        :collector {:weapon nil}
                        :probe {}})
  => [:fighter])

(fact "dense-matrix creates a one-cell matrix for one combat type"
  (let [dense (combat/dense-matrix
               {:fighter {:weapon {}}}
               {:default 0.75
                :overrides {}})]
    (select-keys dense [:types :index :n]) => {:types [:fighter]
                                               :index {:fighter 0}
                                               :n 1}
    (combat/multiplier dense :fighter :fighter) => 0.75))

(fact "dense-matrix creates an empty matrix for a roster without weapons"
  (let [dense (combat/dense-matrix
               {:collector {}
                :probe {}}
               {:default 1.0
                :overrides {}})]
    (select-keys dense [:types :index :n]) => {:types []
                                               :index {}
                                               :n 0}))

(fact "multiplier uses the default for every missing matrix pair"
  (let [dense (combat/dense-matrix
               {:fighter {:weapon {}}
                :capital {:weapon {}}}
               {:default 0.75
                :overrides {}})]
    (combat/multiplier dense :capital :fighter) => 0.75
    (combat/multiplier dense :fighter :capital) => 0.75
    (combat/multiplier dense :capital :capital) => 0.75
    (combat/multiplier dense :fighter :fighter) => 0.75))

(fact "multiplier returns an override for the requested attacker and target"
  (let [dense (combat/dense-matrix
               {:fighter {:weapon {}}
                :capital {:weapon {}}}
               {:default 1.0
                :overrides {:fighter {:capital 1.5}}})]
    (combat/multiplier dense :fighter :capital) => 1.5
    (combat/multiplier dense :capital :fighter) => 1.0))

(fact "dense-matrix stores multiple overrides independently"
  (let [dense (combat/dense-matrix
               {:fighter {:weapon {}}
                :capital {:weapon {}}
                :corvette {:weapon {}}}
               {:default 1.0
                :overrides {:fighter {:capital 1.5
                                      :corvette 0.5}
                            :capital {:fighter 1.25}}})]
    (combat/multiplier dense :fighter :capital) => 1.5
    (combat/multiplier dense :fighter :corvette) => 0.5
    (combat/multiplier dense :capital :fighter) => 1.25
    (combat/multiplier dense :capital :corvette) => 1.0
    (combat/multiplier dense :corvette :fighter) => 1.0))

(fact "dense-matrix preserves a zero-valued override"
  (let [dense (combat/dense-matrix
               {:fighter {:weapon {}}}
               {:default 1.0
                :overrides {:fighter {:fighter 0.0}}})]
    (combat/multiplier dense :fighter :fighter) => 0.0))

(fact "dense-matrix ignores overrides that reference unknown types"
  (let [dense (combat/dense-matrix
               {:fighter {:weapon {}}}
               {:default 1.0
                :overrides {:unknown {:fighter 2.0}
                            :fighter {:unknown 2.0}}})]
    (select-keys dense [:types :index :n]) => {:types [:fighter]
                                               :index {:fighter 0}
                                               :n 1}
    (combat/multiplier dense :fighter :fighter) => 1.0))

(fact "weapon-rate defaults to one shot per second"
  (combat/weapon-rate {:dps 10.0}) => 1.0
  (combat/weapon-rate {:dps 10.0 :rate 2.5}) => 2.5)

(fact "shot-damage is dps divided by rate"
  (combat/shot-damage {:dps 10.0}) => 10.0
  (combat/shot-damage {:dps 10.0 :rate 4.0}) => 2.5)

(fact "perturb-matrix scales an explicit override"
  (let [m {:default 1.0 :overrides {:a {:b 1.5}}}]
    (get-in (combat/perturb-matrix m {:a {:b 0.5}}) [:overrides :a :b]) => 0.75))

(fact "perturb-matrix scales the default for a cell without override"
  (let [m {:default 1.0 :overrides {}}]
    (get-in (combat/perturb-matrix m {:a {:b 2.0}}) [:overrides :a :b]) => 2.0))

(fact "perturb-matrix leaves unlisted cells and the input untouched"
  (let [m {:default 1.0 :overrides {:a {:b 1.5 :c 0.5}}}
        p (combat/perturb-matrix m {:a {:b 2.0}})]
    (get-in p [:overrides :a :c]) => 0.5
    (:default p) => 1.0
    m => {:default 1.0 :overrides {:a {:b 1.5 :c 0.5}}}))

(fact "perturb-matrix with an empty perturbation returns the matrix unchanged"
  (let [m {:default 1.0 :overrides {:a {:b 1.5}}}]
    (combat/perturb-matrix m {}) => m))
