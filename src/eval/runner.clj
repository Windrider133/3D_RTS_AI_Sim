(ns eval.runner
  "Thin match runner: plays a world to the end and writes reproducible EDN results.
  Results go to results/<experiment>/ and are never edited by hand."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [sim.fleet :as fleet]
            [sim.vision :as vision]
            [sim.world :as world]))

(def default-match-opts
  {:max-ticks 7200        ;; 60 simulated minutes at dt 0.5
   :decision-interval 10}) ;; strategic layer every 5 s

(defn play-match
  "Plays a full match. `controllers` is a vector indexed by player of
  {:decide f :params p :belief initial-belief}, where
  (f own-state observation belief params) => {:orders [...] :belief belief'}.
  An AI only ever gets its own state and its observation, never the world.
  Every `decision-interval` ticks (starting at tick 0) player 0 then player 1 decides and
  its orders are applied; then the world steps. Returns a plain-data summary."
  ([w controllers] (play-match w controllers {}))
  ([w controllers opts]
   (let [{:keys [max-ticks decision-interval]} (merge default-match-opts opts)
         decide (fn [w beliefs p]
                  (let [{:keys [decide params]} (nth controllers p)
                        {:keys [orders belief]} (decide (world/own-state w p) (vision/observe w p)
                                                        (nth beliefs p) params)]
                    [(fleet/apply-orders w p orders) (assoc beliefs p belief)]))]
     (loop [w w beliefs (mapv :belief controllers)]
       (if-let [result (world/outcome w max-ticks)]
         (merge {:seed (:seed w)
                 :ticks (:tick w)
                 :sim-seconds (world/seconds w)
                 :alive [(world/alive-count w 0) (world/alive-count w 1)]
                 :damage-log (world/damage-log w)}
                result)
         (let [[w beliefs] (if (zero? (rem (:tick w) decision-interval))
                             (let [[w b] (decide w beliefs 0)] (decide w b 1))
                             [w beliefs])]
           (recur (world/step w) beliefs)))))))

(defn play
  "Runs `w` until one side is eliminated or `max-ticks`. Returns a plain-data summary."
  [w max-ticks]
  (let [side-gone? #(or (zero? (world/alive-count % 0)) (zero? (world/alive-count % 1)))
        end (world/run w max-ticks side-gone?)]
    {:seed (:seed end)
     :ticks (:tick end)
     :sim-seconds (* (:tick end) (:dt end))
     :winner (world/winner end)
     :alive [(world/alive-count end 0) (world/alive-count end 1)]
     :hit-limit? (and (nil? (world/winner end)) (>= (:tick end) max-ticks))
     :damage-log (world/damage-log end)}))

(defn git-hash
  "Short git hash of HEAD, or \"unknown\" when git is unavailable."
  []
  (try (let [{:keys [exit out]} (shell/sh "git" "rev-parse" "--short" "HEAD")]
         (if (zero? exit) (str/trim out) "unknown"))
       (catch Exception _ "unknown")))

(defn write-result!
  "Writes {:meta ... :results ...} to results/<experiment>/<file>.edn. Returns the file."
  ([experiment results] (write-result! "results" experiment results))
  ([root experiment results]
   (let [dir (io/file root (name experiment))
         file (io/file dir "results.edn")]
     (.mkdirs dir)
     (spit file (pr-str {:meta {:experiment experiment
                                :git-hash (git-hash)
                                :seeds (mapv :seed results)}
                         :results results}))
     file)))
