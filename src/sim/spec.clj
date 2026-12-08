(ns sim.spec
  "Data contracts for data/*.edn and loaders that validate on read."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.spec.alpha :as s]))

(s/def ::class #{:strike :corvette :frigate :capital :aux :mothership})
(s/def ::cost pos?)
(s/def ::build-time pos?)
(s/def ::hp pos?)
(s/def ::speed pos?)
(s/def ::sensor-range pos?)
(s/def ::range pos?)
(s/def ::dps pos?)
(s/def ::rate pos?) ;; shots per second; optional, defaults to 1.0 (see sim.combat/shot-damage)
(s/def ::weapon (s/keys :req-un [::range ::dps] :opt-un [::rate]))
(s/def ::unit (s/keys :req-un [::class ::cost ::build-time ::hp ::speed]
                      :opt-un [::weapon ::sensor-range]))
(s/def ::roster (s/map-of keyword? ::unit))

(s/def ::multiplier (s/and number? #(<= 0.25 % 2.0)))
(s/def ::default number?)
(s/def ::overrides (s/map-of keyword? (s/map-of keyword? ::multiplier)))
(s/def ::matrix (s/keys :req-un [::default ::overrides]))

;; ------------------------------------------------------------- strategic orders
;; Orders are issued by an AI for its own ships only (see sim.fleet/apply-orders).

(s/def ::fleet keyword?)
(s/def ::ships (s/coll-of nat-int? :kind sequential?))
(s/def ::sector nat-int?)

(defmulti order-type :type)
(defmethod order-type :assign  [_] (s/keys :req-un [::fleet ::ships]))
(defmethod order-type :attack  [_] (s/keys :req-un [::fleet ::sector]))
(defmethod order-type :retreat [_] (s/keys :req-un [::fleet ::sector]))
(s/def ::order (s/multi-spec order-type :type))

(defn- read-edn [path]
  (with-open [r (java.io.PushbackReader. (io/reader (io/file path)))]
    (edn/read r)))

(defn- check! [spec x what]
  (when-not (s/valid? spec x)
    (throw (ex-info (str "Invalid " what) {:explain (s/explain-data spec x)})))
  x)

(defn load-roster
  ([] (load-roster "data/roster.edn"))
  ([path] (check! ::roster (read-edn path) "roster")))

(defn load-matrix
  "Loads the matrix and checks that every referenced type exists in `roster`."
  ([roster] (load-matrix roster "data/matrix.edn"))
  ([roster path]
   (let [m (check! ::matrix (read-edn path) "matrix")
         known (set (keys roster))
         used (into #{} (mapcat (fn [[a row]] (cons a (keys row)))) (:overrides m))]
     (when-let [bad (seq (remove known used))]
       (throw (ex-info "Matrix references unknown types" {:unknown (vec bad)})))
     m)))
