(ns tieminos.habitat.osc
  (:require
   [clojure.edn :as edn]
   [clojure.math :refer [round]]
   [overtone.osc :as osc]
   [taoensso.timbre :as timbre]
   [tieminos.network-utils :refer [get-local-host]]
   [tieminos.osc.core :refer [init-server]]
   [tieminos.osc.health :refer [quiet-peer]]))

(declare init responder)
(comment
  ;; USAGE
  (init)
  (responder
   (fn [{:keys [path args] :as msg}]
     (println "msg")
     (case path
       "/hola" (apply println "dicen hola" args)
       "/adios" (println "dicen adios" args)
       (println "Unknown path for message: " msg))))

  ;; TEST
  (osc/osc-debug true)
  (osc/osc-debug false)
  (def client (osc/osc-client (get-local-host) 16180))
  (def client2 (osc/osc-client (get-local-host) 16180))
  (osc/osc-send client "/hola" 1)
  (osc/osc-send client2 "/adios" 3 5 6))

(defonce osc-server (atom nil))

(defn init
  [& {:keys [port] :or {port 16180}}]
  (if-not @osc-server
    (reset! osc-server (:server (init-server port)))
    (timbre/warn "OSC Server is already running on:" (str (get-local-host) "@" port))))

(defn responder
  "The `::default` keyword is an identifier, so calling responder with different functions will overwrite the previous function.
  See usage example at the top of the file."
  [f]
  (if-not @osc-server
    (throw (ex-info "You must `init` the `osc-server` first" {}))
    (osc/osc-listen @osc-server f ::defaults)))

(defn args->map [args]
  (try
    (->> args
         (partition 2 2)
         (map (fn [[k v]]
                {(keyword k) (cond (and (= "in" k) (string? v)) (edn/read-string v)
                                   (string? v) (keyword v)
                                   :else v)}))
         (apply merge))
    (catch Exception e
      (throw (ex-info "Could not convert args to map"
                      {:args args
                       :exception e})))))

(defn map-val
  "Linearly maps a `value-key` from an `args-map` between `min*` and `max*`,
  assuming the input `value-key` refers to a number between `0` and `1`
  The `value-key` defaults to `:value`"
  ([args-map min* max*] (map-val :value args-map min* max*))
  ([value-key args-map min* max*]
   (update args-map
           value-key #(->> %
                           (* max*)
                           round
                           (max min*)
                           ;; ensure it doesn't go beyond stated max, if value is > 1
                           (min max*)))))

(defonce
  reaper-client (atom nil))
(comment
  (reset! reaper-client nil))
(defn make-reaper-osc-client
  []
  (if @reaper-client
    @reaper-client
    (reset! reaper-client (osc/osc-client
                           #_(get-local-host) ;; for some reason this is not working
                           #_"0.0.0.0" ;; and this doesn't work anymore (after OS update?)
                           "127.0.0.1" ;; this one seems to work for now
                           65432))))

(defonce internal-client (atom nil))

(defn make-internal-osc-client
  []
  (if @internal-client
    @internal-client
    (reset! internal-client (osc/osc-client
                             (get-local-host)
                             16180))))

(defonce receiver-clients (atom {}))

(defn make-receiver-clients
  "`clients` is a vector of [host port]"
  [clients]
  ;; Close existing clients
  (doseq [client (vals @receiver-clients)]
    (osc/osc-close client))

  (reset! receiver-clients {})

  (doseq [client clients]
    (when-not (@receiver-clients client)
      (let [[host port] client]
        (if (and (#{(get-local-host) "127.0.0.1"} host)
                 (= port (-> @osc-server :port deref)))
          (timbre/warn "Skipping: OSC receiver client cannot be the osc-server:"
                       (format "%s@%s" host port))
          (swap! receiver-clients assoc client (quiet-peer (osc/osc-client host port))))))))

(comment
  (init)
  (-> (vals @receiver-clients))
  (reset! osc-server nil)
  (osc/osc-debug true)
  (-> @reaper-client)
  (make-reaper-osc-client)
  (osc/osc-send @reaper-client "/track/14/send/1/volume" (float 0.6))
  (def client (osc/osc-client (get-local-host) 16180))
  (osc/osc-send client "/holas" 1)

  (def touchosc-fb-client (osc/osc-client (get-local-host) 16181))
  (osc/osc-send touchosc-fb-client "/gusano/gusano-active-btn" (int 1))

  (responder
   (fn [{:keys [path args] :as msg}]
     (let [args-map (args->map args)]
       (case path
         (println "Unknown path for message: " msg))))))
