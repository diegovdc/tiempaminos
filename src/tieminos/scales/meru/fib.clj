(ns tieminos.scales.meru.fib
  (:require
   [erv.meru.core :as meru]
   [erv.mos.v3.core :as mos]
   [erv.utils.conversions :as conv]
   [erv.utils.ratios :refer [ratios->scale]]
   [erv.utils.scale :refer [get-degrees]]
   [tieminos.osc.surge :as surge]))
(do
  (def fib
    (->> {:seed [1 1 2]
          :formula :fibonacci}
         (meru/recurrent-series)
         :series
         (drop 5)
         (take 36)
         (ratios->scale)))
  (-> fib)
  #_(surge/set-scale
     {:scale {:scale fib}
      :scale-name (:scl/name (:meta (format "dev/fib[%s]" (count fib))))}))

(comment
  (conv/ratio->cents 987/512)
  (require '[clojure.string :as str])
  (-> fib)
  (->> (mos/gen->mos-ratios (rationalize 1.618) 2 100)

       (map (juxt (comp :size :meta)
                  (comp :mos/sL-ratio.float :meta))))
  (surge/init)
  ;; usamos dev/a-ma-mere/... para evitar sobreescribir las originales, guardades en a-ma-mere/
  (surge/set-scale
   {:scale {:scale fib}
    :scale-name (format "dev/a-ma-mere/fib[%s]" (count fib))})

  (surge/set-kbm
   (let [degrees (->> [0 6 12 16 22 26 31]
                       ;;6 6  4  6  4  5  5
                      (mapcat (fn [%] [(mod (+ 5 %) (count fib))
                                       #_(mod (+ 9 %) (count fib))]))
                      set
                      sort)]
     (println degrees)
     {:kbm-name (format "dev/a-ma-mere/fib[%s]_%s" (count fib) (str/join "-" degrees))
      :scale-data {:scale fib}
      :degrees degrees}))

  ;; el kbm como scl
  (surge/set-scale
   (let [scale (get-degrees fib [0 5 11 17 21 27 31])]
     {:scale {:scale scale}
      :scale-name (format "dev/a-ma-mere/fib-a-ma-mere-subscale[%s]" (count scale))})))

(comment
  ;; might be interesting
  (def fib2
    (->> {:seed [1 1 2 10]
          :formula :fibonacci}
         (meru/recurrent-series)
         :series
         (drop 18)
         (take 36)
         (ratios->scale))))
