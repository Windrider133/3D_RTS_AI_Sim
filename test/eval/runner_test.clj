(ns eval.runner-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [eval.runner :as runner]
            [midje.sweet :refer [fact]]
            [sim.world :as world]))

(def roster
  {:a {:hp 50.0 :speed 2.0 :weapon {:range 10.0 :dps 10.0}}})

(defn- duel [seed]
  (world/new-world {:roster roster
                    :matrix {:default 1.0 :overrides {}}
                    :seed seed
                    :ships [{:owner 0 :type :a :pos [0.0 0.0 0.0]}
                            {:owner 0 :type :a :pos [0.0 1.0 0.0]}
                            {:owner 1 :type :a :pos [5.0 0.0 0.0]}]
                    :params {:noise-amp 0.0 :bounds [-50.0 50.0]}}))

(fact "play ends when one side is eliminated and reports the winner"
  (let [r (runner/play (duel 1) 200)]
    (:winner r) => 0
    (:alive r) => [2 0]
    (:hit-limit? r) => false))

(fact "play stops at max-ticks and flags the time limit when nobody wins"
  (let [w (world/new-world {:roster roster
                            :matrix {:default 1.0 :overrides {}}
                            :seed 1
                            :ships [{:owner 0 :type :a :pos [0.0 0.0 0.0]}
                                    {:owner 1 :type :a :pos [40.0 0.0 0.0]}]
                            :params {:noise-amp 0.0 :bounds [-50.0 50.0]}})
        r (runner/play w 5)]
    (:ticks r) => 5
    (:winner r) => nil
    (:hit-limit? r) => true))

(fact "play is deterministic for equal seeds"
  (runner/play (duel 3) 200) => (runner/play (duel 3) 200))

(fact "write-result! writes EDN with meta (seeds, git hash) and results"
  (let [root (.toString (java.nio.file.Files/createTempDirectory "runner-test" (make-array java.nio.file.attribute.FileAttribute 0)))
        results [(runner/play (duel 1) 200) (runner/play (duel 2) 200)]
        file (runner/write-result! root :unit-test results)
        data (edn/read-string (slurp file))]
    (.exists (io/file root "unit-test" "results.edn")) => true
    (get-in data [:meta :seeds]) => [1 2]
    (string? (get-in data [:meta :git-hash])) => true
    (:results data) => results))
