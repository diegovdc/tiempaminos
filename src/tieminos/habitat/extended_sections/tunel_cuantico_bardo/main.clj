(ns tieminos.habitat.extended-sections.tunel-cuantico-bardo.main
  "The code from the recorded versions of `2.3.x`, `2.2.9.x`"
  (:require
   [clojure.string :as str]
   [taoensso.timbre :as timbre]
   [tieminos.habitat.extended-sections.tunel-cuantico-bardo.init :as bardo.init]
   [tieminos.habitat.extended-sections.tunel-cuantico-bardo.live-state :as bardo.live-state]
   [tieminos.habitat.extended-sections.tunel-cuantico-bardo.osc :as bardo.osc]
   [tieminos.habitat.extended-sections.tunel-cuantico-bardo.re-affect :as bardo.ræ]
   [tieminos.habitat.extended-sections.tunel-cuantico-bardo.rec :as-alias bardo.rec]
   [tieminos.habitat.extended-sections.tunel-cuantico-bardo.harmony :as-alias bardo.harmony]
   [tieminos.habitat.extended-sections.tunel-cuantico-bardo.scratch.main]))

(comment
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  ;;* main initialization section
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

  ;; init OSC communication
  (bardo.osc/init!
    ;; NOTE if a client is missing there will be a "Host is Down" error.
   [["127.0.0.1" 16181]      ;; local
    #_["192.168.0.102" 16180] ;; diego
    #_["192.168.0.103" 16180]   ;; milo
    ])

  (reset-default-state! {:cloud-harmonies [:fib
                                           :meta-slendro-5
                                           :meta-slendro-12
                                           :meta-pelog-5
                                           :meta-pelog-7
                                           :meta-pelog-11]
                         :gusano-harmonies [:fib
                                            :meta-slendro-22
                                            :meta-pelog-20]})
  ;; init everything (habitat and input synths, bardo.comms) except SC, REAPER and OSC communications
  (bardo.init/all! {:take-version "2.3.47"})
  (bardo.osc/post-live-state-to-ui!)
  (bardo.osc/post-live-state-to-ui! :print-instead? true)

  (bardo.ræ/dispatch {::bardo.rec/load-samples "2.3.43"})

;;;;;;;;;;;;;;;;;;
  ;; * Harmonies
;;;;;;;;;;;;;;;;;;
  (let [config (fn [zone size] {:zone zone ;; #{:cloud :gusano}
                                :id (keyword (str "meru21-" size))
                                :seed [21, 25, 8, 4, 4, 12, 10, 29]
                                :params {8 1, 7 1}
                                :drop-n 100
                                :take-n size})]
    (doseq [size [8 15 22 37]]
      (bardo.ræ/dispatch {::bardo.harmony/add-harmony (config :cloud size)}))
    (doseq [size [22 37 52]]
      (bardo.ræ/dispatch {::bardo.harmony/add-harmony (config :gusano size)})))

  (let [config (fn [zone size] {:zone zone ;; #{:cloud :gusano}
                                :id (keyword (str "meru4.3-" size))
                                :seed [1 1 1 1]
                                :params {4 1, 3 1}
                                :drop-n 71
                                :take-n size})
        sizes [7 10 17 24]]
    (doseq [size sizes]
      (bardo.ræ/dispatch {::bardo.harmony/add-harmony (config :cloud size)})

      (bardo.ræ/dispatch {::bardo.harmony/add-harmony (config :gusano size)})))
  (let [config (fn [zone size] {:zone zone ;; #{:cloud :gusano}
                                :id (keyword (str "meru8.3-" size))
                                :seed [1 1 1 1]
                                :params {4 1, 3 1}
                                :drop-n 300
                                :take-n size})
        sizes [5 6 11 16 21]]
    (doseq [size sizes]
      (bardo.ræ/dispatch {::bardo.harmony/add-harmony (config :cloud size)})

      (bardo.ræ/dispatch {::bardo.harmony/add-harmony (config :gusano size)})))
  (let [config (fn [zone size] {:zone zone ;; #{:cloud :gusano}
                                :id (keyword (str "meta7o6-" size))
                                :seed [3,3,3,3,3,3,3,3,3,3,7,7,7,7,7,7,7]
                                #_(concat (repeat 6 4)
                                          (repeat 6 11)
                                          (repeat 5 23))
                                :params {17 1, 5 2}
                                :drop-n 1500
                                :take-n size})
        sizes [5 9 14 23]]
    (doseq [size sizes]
      (bardo.ræ/dispatch {::bardo.harmony/add-harmony (config :cloud size)})

      (bardo.ræ/dispatch {::bardo.harmony/add-harmony (config :gusano size)}))) ;; => nil
  )

(defn reset-default-state!
  [initial-state-config]
  (bardo.live-state/init-state! initial-state-config)
  ;; TODO: perhaps here the default-touch-osc state is duplicated and the state of the :selected-synth should be used instead?
  (doseq [[path args] bardo.live-state/default-touch-osc-state]
    (when-not (or (some #(str/ends-with? path %) ["-visible" "-label" "-group"])
                  (str/includes? path "toggle-bank"))
      (bardo.osc/osc-responder {:path path :args args})
      ;; if a some buttons get activated, deactivate them
      (when (#{"/gusano/harmonic-seq-up-btn"
               "/gusano/harmony-up-btn"}
             path)
        (Thread/sleep 100)
        (bardo.osc/osc-responder {:path path :args [(float 0)]}))))
  (timbre/info "State has been reset"))


