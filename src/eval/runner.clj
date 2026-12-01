(ns eval.runner
  "Thin match runner: plays a world to the end and writes reproducible EDN results.
  Results go to results/<experiment>/ and are never edited by hand."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [sim.world :as world]))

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
