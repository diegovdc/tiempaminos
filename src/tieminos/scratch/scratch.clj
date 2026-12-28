(ns tieminos.scratch.scratch
  #_{:clj-kondo/ignore [:unused-referred-var]}
  (:require
   [clojure.core.async :as a]
   [clojure.string :as str]
   [clojure.edn :as edn]
   [clojure.math :as math]
   [clojure.math.combinatorics :as combo]
   [erv.mos.core :as mos.v3]
   [erv.mos.ratios :as mos.ratios]
   [erv.mos.zig-zag :as zig-zag]
   [erv.utils.conversions :as conv]
   [erv.utils.core :refer [period-reduce round2]]
   [erv.utils.ratios :refer [ratios->scale]]
   [tieminos.osc.surge :as surge]))
(comment
  (conv/ratio->cents (/ 19 14))
  (conv/ratio->cents 5/4)
  (conv/ratio->cents 7/4)

  (->> (ratios->scale [3, 5, 8, 13, 21])
       (map :ratio)))

(comment
  [28,33,39,46,54,64,76,88,104,122,144,160]
  (- (* 4 122)
     (* 2 144))
  (/ 132 33)
  (/ 1 1.17950902460)

  (rationalize 23.75)

  (+ (conv/ratio->cents (rationalize 1.17950902460))
     (conv/ratio->cents (rationalize 1.69562076956)))

  (def m1 (mos.ratios/gen->mos-ratios
           (rationalize 1.17950902460)
           2))
  (def m2 (mos.ratios/gen->mos-ratios
           (rationalize 1.69562076956)
           2))
  (-> m1 (nth 7) :meta  (select-keys [:mos/s.cents :mos/L.cents]))
  ;; => #:mos{:s.cents 56.705006903106145, :L.cents 59.00372066180135}
  (-> m2 (nth 7) :meta  (select-keys [:mos/s.cents :mos/L.cents]))
  (def left-conv-meru

    (->> [46,39,33,28,23.75,20.125,17.06,14.47,12.27]
         (map rationalize)
         (map #(/ % 28))
         (ratios->scale)))
  (surge/init)

  (surge/set-scale
   {:scale {:scale left-conv-meru}
    :scale-name "dev/left-conv-meru-test"})
  (surge/set-scale
   {:scale {:scale (->> '({:ratio 1, :bounded-ratio 1, :bounding-period 2}
                          {:ratio 73053277383675799/64000000000000000,
                           :bounded-ratio 73053277383675799/64000000000000000,
                           :bounding-period 2}
                          {:ratio 2359/2000, :bounded-ratio 2359/2000, :bounding-period 2}
                          {:ratio 172332681348091209841/128000000000000000000,
                           :bounded-ratio 172332681348091209841/128000000000000000000,
                           :bounding-period 2}
                          {:ratio 5564881/4000000, :bounded-ratio 5564881/4000000, :bounding-period 2}
                          {:ratio 406532795300147164014919/256000000000000000000000,
                           :bounded-ratio 406532795300147164014919/256000000000000000000000,
                           :bounding-period 2}
                          {:ratio 13127554279/8000000000,
                           :bounded-ratio 13127554279/8000000000,
                           :bounding-period 2}
                          {:ratio 959010864113047159911193921/512000000000000000000000000,
                           :bounded-ratio 959010864113047159911193921/512000000000000000000000000,
                           :bounding-period 2}
                          {:ratio 30967900544161/16000000000000,
                           :bounded-ratio 30967900544161/16000000000000,
                           :bounding-period 2})
                        (map #(update % :bounded-ratio float)))}
    :scale-name "dev/left-conv-meru-test-wilson"}))

(comment

  (defn recurrence->polynomial
    "Convierte un mapa de recurrencia en un vector de coeficientes.
   Ejemplo: {5 1.0, 2 1.0} para H_n = 1*H_n-5 + 1*H_n-2.
   El vector resultante va del grado máximo al grado 0."
    [lag-coeff-map]
    (let [max-lag (apply max (keys lag-coeff-map))
          ;; Creamos un vector de ceros del tamaño correcto (max-lag + 1)
          ;; El coeficiente de x^max-lag siempre es 1.0
          initial-vector (vec (concat [1.0] (repeat max-lag 0.0)))]

      (reduce-kv
       (fn [coeffs lag coeff]
          ;; La potencia de x correspondiente a este lag es (max-lag - lag)
          ;; Nota: Como pasamos todo a un lado de la ecuación, los coeficientes
          ;; que estaban sumando a la derecha se vuelven negativos.
         (update coeffs (- max-lag lag) - coeff))
       initial-vector
       lag-coeff-map)))

  ;; --- EJEMPLOS ---

  ;; H_n = H_n-5 + H_n-2  => x^5 - x^3 - 1 = 0
  (recurrence->polynomial {5 1.0, 2 1.0})
  ;; => [1.0 0.0 -1.0 0.0 0.0 -1.0]

  ;; Wilson: H_n = 4H_n-3 - 2H_n-2 => x^3 + 2x - 4 = 0
  (recurrence->polynomial {3 4.0, 2 -2.0}))
;; => [1.0 0.0 2.0 -4.0]
(comment

  (do

    ;; --- 1. ARITMÉTICA COMPLEJA BÁSICA ---
    (defrecord Complex [re im])
    (defn c-add [a b] (->Complex (+ (:re a) (:re b)) (+ (:im a) (:im b))))
    (defn c-sub [a b] (->Complex (- (:re a) (:re b)) (- (:im a) (:im b))))
    (defn c-mul [a b]
      (->Complex (- (* (:re a) (:re b)) (* (:im a) (:im b)))
                 (+ (* (:re a) (:im b)) (* (:im a) (:re b)))))
    (defn c-div [a b]
      (let [den (+ (* (:re b) (:re b)) (* (:im b) (:im b)))]
        (->Complex (/ (+ (* (:re a) (:re b)) (* (:im a) (:im b))) den)
                   (/ (- (* (:im a) (:re b)) (* (:re a) (:im b))) den))))
    (defn c-abs [a] (math/sqrt (+ (* (:re a) (:re a)) (* (:im a) (:im a)))))

    ;; --- 2. EVALUACIÓN DE POLINOMIOS Y DURAND-KERNER ---
    (defn eval-poly [coeffs x]
      (reduce (fn [acc c] (c-add (c-mul acc x) (->Complex c 0.0)))
              (->Complex 0 0) coeffs))

    (defn remove-at [coll idx]
      (concat (take idx coll) (drop (inc idx) coll)))

    (defn find-roots [coeffs & {:keys [iterations] :or {iterations 300}}]
      (let [n (dec (count coeffs))
            initial-roots (map (fn [k]
                                 (let [base (->Complex 0.4 0.9)]
                                   (reduce c-mul (->Complex 1 0) (repeat k base))))
                               (range n))]
        (loop [roots initial-roots, i 0]
          (if (>= i iterations)
            roots
            (let [new-roots
                  (map-indexed
                   (fn [idx z_i]
                     (let [p_zi (eval-poly coeffs z_i)
                           denom (reduce c-mul (->Complex 1 0)
                                         (map (fn [z_j] (c-sub z_i z_j))
                                              (remove-at roots idx)))]
                       (if (< (c-abs denom) 1e-12) z_i
                           (c-sub z_i (c-div p_zi denom)))))
                   roots)]
              (recur new-roots (inc i)))))))

    ;; --- 3. DERIVACIÓN DEL POLINOMIO (CORREGIDA) ---
    (defn recurrence->polynomial [lag-coeff-map]
      (let [max-lag (apply max (keys lag-coeff-map))
            initial-vector (vec (concat [1.0] (repeat max-lag 0.0)))]
        (reduce-kv
          ;; AQUI ESTABA EL BUG: ahora actualizamos directamente en el índice 'lag'
         (fn [coeffs lag coeff] (update coeffs lag - coeff))
         initial-vector
         lag-coeff-map)))

    ;; --- 4. LA FUNCIÓN DE PREDICCIÓN ---
    (defn classify-convergence
      "Dada una recurrencia H_n = sum(c * H_{n-lag}), predice su comportamiento."
      [lag-coeff-map & {:keys [tolerance] :or {tolerance 1e-6}}]
      (let [coeffs (recurrence->polynomial lag-coeff-map)
            roots (find-roots coeffs)
            roots-with-mag (map (fn [r] {:root r :mag (c-abs r)}) roots)

            ;; Raíz dominante Forward (la de mayor magnitud)
            max-root (apply max-key :mag roots-with-mag)

            ;; Raíz dominante Backward (la de menor magnitud no-cero)
            min-root (apply min-key :mag (filter #(> (:mag %) tolerance) roots-with-mag))

            ;; Análisis Forward
            fwd-real? (< (abs (:im (:root max-root))) tolerance)
            fwd-pos? (pos? (:re (:root max-root)))
            fwd-converges? (and fwd-real? fwd-pos?)

            ;; Análisis Backward
            bwd-real? (< (abs (:im (:root min-root))) tolerance)
            bwd-pos? (pos? (:re (:root min-root)))
            bwd-converges? (and bwd-real? bwd-pos?)]

        {:forward {:converges? fwd-converges?
                   :dominant-value (if fwd-real? (:re (:root max-root)) nil)
                   :oscillates? (not fwd-real?)}
         :backward {:converges? bwd-converges?
                    :dominant-value (if bwd-real? (/ 1.0 (:re (:root min-root))) nil)
                    :oscillates? (not bwd-real?)}}))

    ;; --- 5. EJEMPLOS DE USO ---

    ;; Ejemplo 1: Fibonacci (H_n = H_n-1 + H_n-2)
    ;; Debería converger hacia adelante (1.618) y oscilar hacia atrás (raíz negativa -0.618)
    (classify-convergence {1 1.0, 2 1.0})
    ;; => {:forward {:converges? true, :dominant-value 1.618033..., :oscillates? false}
    ;;     :backward {:converges? false, :oscillates? false} ...} 
    ;; (Nota: backward tiene una raíz negativa, por lo que no "converge" a un valor positivo estable)

    ;; Ejemplo 2: Wilson (H_n = 2H_n-3 + H_n-1)
    ;; Debería converger hacia adelante (1.695) y oscilar hacia atrás (raíces complejas)
    (classify-convergence {3 2.0, 1 1.0})

    ;; Ejemplo 3: Wilson (H_n = 4H_n-3 - 2H_n-2)
    ;; Debería divergir/oscular hacia adelante (raíces complejas dominantes) 
    ;; y converger hacia atrás (raíz real pequeña 1.1795)
    (classify-convergence {3 4.0, 2 -2.0})

    (defn classify-convergence-wilson
      "Versión que refleja la visión de Wilson: usa la magnitud de la raíz dominante
   como el generador, sin importar si la secuencia alterna signo u oscila."
      [lag-coeff-map & {:keys [tolerance] :or {tolerance 1e-6}}]
      (let [coeffs (recurrence->polynomial lag-coeff-map)
            roots (find-roots coeffs)
            roots-with-mag (map (fn [r] {:root r :mag (c-abs r)}) roots)

            ;; --- Forward ---
            max-mag (apply max (map :mag roots-with-mag))
            ;; Buscamos todas las raíces que comparten la magnitud máxima
            dominant-roots (filter #(<= (abs (- (:mag %) max-mag)) tolerance) roots-with-mag)
            ;; Si hay más de una raíz con la misma magnitud, la secuencia "salta" entre ellas.
            fwd-multiple? (> (count dominant-roots) 1)
            ;; Si la raíz dominante es compleja, oscila.
            fwd-complex? (some #(> (abs (:im (:root %))) tolerance) dominant-roots)

            ;; --- Backward ---
            ;; Excluimos las raíces que son casi cero para no dividir por cero.
            valid-roots (filter #(> (:mag %) tolerance) roots-with-mag)
            min-mag (apply min (map :mag valid-roots))
            bwd-dominant-roots (filter #(<= (abs (- (:mag %) min-mag)) tolerance) valid-roots)
            bwd-multiple? (> (count bwd-dominant-roots) 1)
            bwd-complex? (some #(> (abs (:im (:root %))) tolerance) bwd-dominant-roots)]

        {:forward {:converges? true ;; Wilson acepta la magnitud como generador
                   :generator max-mag
                   :behavior (cond
                               fwd-complex? "oscillates (complex)"
                               fwd-multiple? "zig-zags (equal magnitudes)"
                               :else "converges smoothly")}
         :backward {:converges? true
                    :generator (/ 1.0 min-mag)
                    :behavior (cond
                                bwd-complex? "oscillates (complex)"
                                bwd-multiple? "zig-zags (equal magnitudes)"
                                :else "converges smoothly")}}))))

(comment
  (require '[clojure.string :as str])
  (conv/ratio->cents 19/16)
  (conv/ratio->cents 26/19)

  (/ (Math/log 1.618)
     (Math/log 2))
  (/ (Math/log)
     (Math/log 2))

  (/ 1.618 1.465)
  (/ 1.465 1.324)
  (/ 1.324 1.380) 2

  (combo/combinations
   (range 1 20) 2)
  (for [comb (combo/combinations (range 1 39) 2)
        coefs (combo/combinations (range 1 10) 2)]
    [comb coefs])

  (def classify-convergence*
    (memoize (fn [coefs]
               #_(println coefs)
               (try (classify-convergence coefs)
                    (catch Exception _
                      (with-precision 10
                        (let [c ->Complex]
                          (with-redefs [->Complex (fn [r i] (c (bigdec r) (bigdec i)))]
                            (classify-convergence coefs)))))))))

  (classify-convergence* {2 1/2 5 1/2})
  (def r2
    (let [ha 5 hb 1]
      (->> (combo/combinations (range 1 20) 2)
           (pmap (fn [[a b] #_[c d]]
                   #_(println [a b])
                   (let [coefs {a ha, b hb}]
                     (try
                       {:coefs coefs
                        :analysis (classify-convergence* coefs)}
                       (catch Error _ "==============" coefs))))))))
  (->> r2 process reverse)
  (swap! data conj (reverse (process r2)))
  (def data (atom []))
  (-> @data last)
  (conv/ratio->cents 1.0168)
  (defn process
    [r]
    (->> r
         (keep (fn [{:keys [coefs analysis]}]
                 (when-let [g (->> analysis
                                   vals
                                   (filter :converges?)
                                   first
                                   :dominant-value)]
                   {:params coefs
                    :g g})))
         (sort-by :g)))
  (->> r)

  (def data*
    (->> (slurp "resources/data-sets/meru-convergences-1.edn")
         edn/read-string
         :data
         flatten))
  (doseq [d data*]
    (let [g (rationalize (round2 4 (:g d)))]
      (println g)
      (println (zig-zag/mos-sizes g))))
  (zig-zag/mos-sizes 12071/5000)
  (def gen->mos-ratios (memoize mos.ratios/gen->mos-ratios))
  (->> data*
       #_(drop 70)
       (take 100)
       (pmap (fn [{:keys [g] :as d}]
               (assoc d
                      :mos/analysis
                      (->>
                       (let [gen (rationalize (round2 4 g))]

                         (gen->mos-ratios 2
                                          gen
                                          {:sizes (zig-zag/mos-sizes gen)}))
                       (keep (fn [{:keys [meta scale]}]
                               #_(println (first scale))
                               (let [{:keys [size]} meta
                                     s (:mos/s.cents meta)
                                     L (:mos/L.cents meta)]
                                 (when (> size 4)
                                   {:size size :sL (:mos/pattern.name meta) :sL-diff (- L s) :s s :L L}))))))))

       #_#_#_last

           ((juxt :g (comp (partial map #(-> %
                                             :meta
                                             :mos/pattern.name))
                           :mos/analysis)))
         (println))
  (def d
    (->> data*
         #_(drop 70)
         (pmap (fn [{:keys [g] :as d}]
                 (assoc d
                        :mos/analysis
                        (->>
                         (let [gen (rationalize (round2 4 g))
                               gen-seq (reductions * (repeat gen))
                               sizes (try (zig-zag/mos-sizes gen)
                                          (catch Exception _ (do (println "error with gen:" gen)
                                                                 [])))]
                           (keep (fn [size]
                                   (let [ratios (sort (map period-reduce
                                                           (conj (take (dec size)
                                                                       gen-seq)
                                                                 1)))
                                         intervals (mos.ratios/seq-intervals 2 ratios)
                                         int-freqs (mos.ratios/interval-frequencies
                                                    2
                                                    ratios)
                                         [s L] (->> int-freqs
                                                    (keys)
                                                    sort)
                                         s* (conv/ratio->cents s)
                                         L* (conv/ratio->cents L)]
                                     {:size size
                                      :Ls-pattern (->> intervals (mapv #(if (= s %) "s" "L"))
                                                       str/join)
                                      :Ls (format "%sL%ss" (int-freqs L) (int-freqs s))
                                      :Ls-diff (round2 2 (- L* s*))
                                      :s (round2 2 s*) :L (round2 2 L*)}
                                     #_int-freqs))

                                 sizes))))))
         #_(take 1)

         #_#_#_last

             ((juxt :g (comp (partial map #(-> %
                                               :meta
                                               :mos/pattern.name))
                             :mos/analysis)))
           (println)))
  (-> d)
  (->> d (mapv :mos/analysis) doall)
  (+ 1 1)

  (let [gen 5333/5000]
    (gen->mos-ratios 2
                     gen
                     {:sizes (zig-zag/mos-sizes gen)}))

  (spit "resources/data-sets/meru-convergences-1_mos-analysis.edn"
        (with-out-str
          (clojure.pprint/pprint
           {:note "- Based on meru-convergences-1.edn
- :mos/analysis: Interval measurements of :s, :L and :sL-diff are in cents"
            :data d})))

  (spit "resources/data-sets/meru-convergences-1.edn" (with-out-str (clojure.pprint/pprint
                                                                     {:note "- params are the parameters of the recurrent sequence the keys are the indexes of H and the values are the coefficients multiplying them. So for H_n = (a*H_n-x) - (b*H_n-y) the params map will look like {x a, y b}.
- g is the generator at which the recurrence converges.

- This file contains data for:
With a=1, b=1: x,y 0->50
With a=2, b=1: x,y 0->20
With a=3, b=1: x,y 0->20
With a=3, b=2: x,y 0->20
With a=4, b=1: x,y 0->20
With a=5, b=1: x,y 0->20

These are all in different lists.
"
                                                                      :data @data_})))
  (->> r
       (remove (comp nil? second))
       #_(sort-by (juxt first second))
       #_(sort-by second)
       (reverse)
       (partition 2 1)
       (map (fn [[a b]] [[(first a) (first b)] (/ (second a) (second b))]))

       reverse

       reverse (take 200))

  (with-precision 10
    (let [c ->Complex]
      (with-redefs [->Complex (fn [r i] (c (bigdec r) (bigdec i)))]
        (classify-convergence {1 1.0, 40 1.0}))))
  (map))
