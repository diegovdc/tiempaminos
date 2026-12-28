(ns tieminos.osc.health
  (:require [taoensso.timbre :as timbre]))

(defonce peer-health
  ;; {[host port] {:online? bool :at ms :error "..." :class "..."}}
  (atom {}))

(defn- deref-safe [x]
  (if (instance? clojure.lang.IDeref x) @x x))

(defn peer-key [peer]
  [(deref-safe (:host peer)) (deref-safe (:port peer))])

(defn quiet-send-fn
  "Wrap a peer's :send-fn. Transport failures (NoRouteToHost, Host is down,
  SocketException, ...) are logged at most once per interval per peer and
  swallowed so overtone's send-loop doesn't dump two stack traces per message."
  ([orig-send-fn] (quiet-send-fn orig-send-fn {}))
  ([orig-send-fn {:keys [health min-log-interval-ms]
                  :or   {health peer-health
                         min-log-interval-ms 5000}}]
   (let [last-at  (atom 0)
         last-err (atom nil)]
     (fn [peer buf]
       (let [k (peer-key peer)]
         (try
           (let [res (orig-send-fn peer buf)]
             (when-not (:online? (get @health k))
               (swap! health assoc k {:online? true :at (System/currentTimeMillis)}))
             res)
           (catch Exception e
             (let [now (System/currentTimeMillis)
                   sig [(class e) (.getMessage e)]
                   host (deref-safe (:host peer))
                   port (deref-safe (:port peer))]
               (swap! health assoc k
                      {:online? false
                       :at      now
                       :class   (.getName (class e))
                       :error   (.getMessage e)})
               (when (or (not= sig @last-err)
                         (> (- now @last-at) min-log-interval-ms))
                 (reset! last-err sig)
                 (reset! last-at now)
                 (timbre/warn "OSC transport error: peer unreachable"
                              {:host   host
                               :port   port
                               :class  (.getName (class e))
                               :error  (.getMessage e)
                               :thread (.getName (Thread/currentThread))}))
               nil))))))))

(defn quiet-peer
  "Return the peer with a wrapped :send-fn. Reusable for clients and servers.
  Sending errors (when peer is offline) are now nice useful logs."
  ([peer] (quiet-peer peer peer-health))
  ([peer health]
   (update peer :send-fn
           (fn [orig] (quiet-send-fn orig {:health health})))))
