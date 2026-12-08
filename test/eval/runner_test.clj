(ns eval.runner-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [eval.runner :as runner]
            [midje.sweet :refer [fact]]
            [sim.map :as smap]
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

;; ------------------------------------------------------------ play-match

(def match-roster
  {:a {:class :strike :cost 10 :hp 100.0 :speed 4.0 :weapon {:range 10.0 :dps 10.0}}
   :m {:class :mothership :cost 100 :hp 50.0 :speed 1.0}})

(def two-sectors (smap/from-sectors [[-50 0 0] [50 0 0]] [[0 1]] [0 1] [1 0]))

(defn- new-match [seed]
  (world/new-match {:roster match-roster :matrix {:default 1.0 :overrides {}} :seed seed
                    :map two-sectors :start {:a 2} :params {:bounds [-100.0 100.0]}}))

(def idle {:decide (fn [_ _ belief _] {:orders [] :belief belief}) :params nil :belief nil})

(defn- rush-decide
  "Once: puts all non-mothership ships into :main and attack-moves to the enemy home."
  [own _obs sent? _params]
  {:orders (if sent?
             []
             [{:type :assign :fleet :main :ships (vec (keep #(when (= :a (:type %)) (:id %)) (:ships own)))}
              {:type :attack :fleet :main :sector (get-in own [:map :home (- 1 (:owner own))])}])
   :belief true})

(def rush {:decide rush-decide :params nil :belief false})

(fact "play-match lets the strategic layer decide every decision-interval ticks, player 0 first"
  (let [calls (atom [])
        spy {:decide (fn [own _ b _] (swap! calls conj [(:owner own) (:tick own)]) {:orders [] :belief b})
             :params nil :belief nil}]
    (runner/play-match (new-match 1) [spy spy] {:max-ticks 25 :decision-interval 10})
    @calls => [[0 0] [1 0] [0 10] [1 10] [0 20] [1 20]]))

(fact "play-match passes each player's returned belief back to its next decision"
  (let [seen (atom [])
        counter {:decide (fn [_ _ b _] (swap! seen conj b) {:orders [] :belief (inc b)}) :params nil :belief 0}]
    (runner/play-match (new-match 1) [counter idle] {:max-ticks 30 :decision-interval 10})
    @seen => [0 1 2]))

(fact "play-match gives an AI only its own ships, no enemy contacts and its params"
  (let [got (atom nil)
        probe {:decide (fn [own obs b params] (reset! got [own obs params]) {:orders [] :belief b})
               :params {:k 1} :belief nil}]
    (runner/play-match (new-match 1) [probe idle] {:max-ticks 1})
    (let [[own obs params] @got]
      (map :id (:ships own)) => [0 1 2]
      (:contacts obs) => []
      params => {:k 1})))

(fact "play-match applies orders: a rush destroys an undefended mothership"
  (let [w (world/new-world {:roster match-roster :matrix {:default 1.0 :overrides {}} :seed 1
                            :map two-sectors :params {:bounds [-100.0 100.0]}
                            :ships [{:owner 0 :type :m :pos [-50 0 0]}
                                    {:owner 0 :type :a :pos [-47 0 0]}
                                    {:owner 1 :type :m :pos [50 0 0]}]})
        r (runner/play-match w [rush idle])]
    (:winner r) => 0
    (:reason r) => :mothership-destroyed
    (< (:ticks r) 7200) => true))

(fact "play-match ends at max-ticks with a time-limit result when nothing happens"
  (let [r (runner/play-match (new-match 1) [idle idle] {:max-ticks 40})]
    (:ticks r) => 40
    (:reason r) => :time-limit
    (:winner r) => nil
    (:score r) => [120.0 120.0]))

(fact "play-match is deterministic for equal seeds"
  (runner/play-match (new-match 5) [rush rush]) => (runner/play-match (new-match 5) [rush rush]))
