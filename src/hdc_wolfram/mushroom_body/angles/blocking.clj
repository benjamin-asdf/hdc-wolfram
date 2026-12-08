(ns hdc-wolfram.mushroom-body.angles.blocking
  "Angle A: does blocking in the mushroom body model depend on odor similarity,
  on the readout normalization (mean vs sum over active KCs) and on sparsity?
  Alongside: summation and overexpectation under both readouts.

  The model is `hdc-wolfram.mushroom-body.olf-learning` (aliased `mb`). Its
  network, odors and KC codes are reused unchanged. The readout and the
  learning rule are re-implemented here on cached KC codes (the PN-KC weights
  never change, so a code is computed once per odor), with two additions:

  Readout (:readout in a config)
    :mean  pref = sum_j w_j / |code|            (the base model)
    :sum   pref = sum_j w_j / k-expected, k-expected = kc-sparsity * n-kc
           ASSUMPTION: the EN sums its KC input; the divisor is a fixed
           constant, not the size of the current code.

  Coding (:coding of a bee setup)
    :kwta       the base model: k winners per KC class, so every odor has
                (nearly) the same code size.
    :threshold  ASSUMPTION (not in the base model): feedforward threshold
                instead of k-winners. Per KC class the threshold is the k-th
                largest input of a calibration odor (k = sparsity * class
                size). A mixture of two odors drives more KCs over threshold,
                so its code is larger. Without this, `:sum` and `:mean` can
                differ only by the small spread in |code| that ties create,
                which this namespace shows is negligible."
  (:require
   [hdc-wolfram.mushroom-body.olf-learning :as mb]))

(defn- mean [xs] (/ (reduce + xs) (double (count xs))))

;; ---------------------------------------------------------------------------
;; # Codes
;; ---------------------------------------------------------------------------

(defn kwta-code
  "The base model's code at a given kc-sparsity."
  [net sparsity odor]
  (mb/kc-code (assoc-in net [:params :kc-sparsity] sparsity) odor))

(defn class-thresholds
  "Per KC class, the k-th largest input of the calibration odor `ref-odor`."
  [net sparsity ref-odor]
  (let [inputs (mb/kc-input net ref-odor)]
    (update-vals
     (group-by (:kc-class net) (range (count inputs)))
     (fn [idxs]
       (let [k (max 1 (Math/round (double (* sparsity (count idxs)))))]
         (max 1e-9 (nth (sort > (map inputs idxs)) (dec k))))))))

(defn threshold-code
  "KCs whose input reaches their class threshold (see ns docstring)."
  [net thresholds odor]
  (let [inputs (mb/kc-input net odor)
        classes (:kc-class net)]
    (into (sorted-set)
          (filter #(>= (inputs %) (thresholds (classes %))))
          (range (count inputs)))))

;; ---------------------------------------------------------------------------
;; # Readout and learning on codes
;; ---------------------------------------------------------------------------

(defn preference
  "Valence read out of `code` from weights `w`. cfg: {:readout :k-expected}."
  [w code {:keys [readout k-expected]}]
  (if (empty? code)
    0.0
    (/ (reduce + (map w code))
       (if (= readout :sum) (double k-expected) (double (count code))))))

(defn response-probability
  [pref {:keys [beta bias]}]
  (/ 1.0 (+ 1.0 (Math/exp (- (+ (* beta pref) bias))))))

(defn learn
  "The base model's delta rule, on cached codes. Weights clipped at +-w-max."
  [w code reinforcement cfg]
  (let [{:keys [eta w-max stable? k-expected]} cfg
        delta (- (mb/target-valence reinforcement) (preference w code cfg))
        ;; ASSUMPTION (:stable? true, sum readout only): the step is divided by
        ;; |code| / k-expected (a normalized delta rule), so one trial changes the
        ;; preference of the trained code by eta * delta whatever its size. The
        ;; plain rule changes it by eta * delta * |code| / k-expected, which
        ;; diverges once |code| / k-expected > 2 / eta (about 6.7 here).
        eta (if stable? (* eta (/ (double k-expected) (max 1 (count code)))) eta)
        step #(max (- w-max) (min w-max (+ % (* eta delta))))]
    (reduce (fn [w j] (update w j step)) w code)))

(defn train
  "Run trials [[stimulus-key reinforcement] ...] against `codes` {key code}.
  Returns the weights."
  [w codes trials cfg]
  (reduce (fn [w [k r]] (learn w (codes k) r cfg)) w trials))

(defn config
  "A readout config for `sparsity`; `m` overrides eta, w-max, readout, beta, bias."
  [sparsity m]
  (let [p mb/default-params]
    (merge {:readout :mean
            :eta (:eta p) :w-max (:w-max p) :beta (:beta p) :bias (:bias p)
            :k-expected (* sparsity (:n-kc p))}
           m)))

;; ---------------------------------------------------------------------------
;; # Protocols
;; ---------------------------------------------------------------------------

(defn blocking-trials [first-cs] (concat (repeat 6 [first-cs :reward]) (repeat 6 [:AB :reward])))

(def summation-trials (take 12 (cycle [[:A :reward] [:B :reward]])))

(def overexpectation-trials (concat summation-trials (repeat 4 [:AB :reward])))

(defn- p-and-pref [w code cfg]
  (let [pref (preference w code cfg)]
    {:pref pref :p (response-probability pref cfg)}))

(defn bee-outcomes
  "All measures for one bee. `codes` {:A :B :C :AB -> KC code}, `cfg` readout config.
  Blocking: A+ x6 then AB+ x6, test B; control C+ x6 then AB+ x6, test B.
  Summation: A+, B+ alternating x6 each, test AB against A.
  Overexpectation: that, then AB+ x4, test A against A before the AB phase."
  [codes cfg]
  (let [w0 (vec (repeat (:n-kc cfg) 0.0))
        test-of (fn [w k] (p-and-pref w (codes k) cfg))
        b-block (test-of (train w0 codes (blocking-trials :A) cfg) :B)
        b-ctl (test-of (train w0 codes (blocking-trials :C) cfg) :B)
        ;; Generalization baselines: B after phase 1 alone (A+ x6 or C+ x6).
        ;; With shared KCs, A+ already raises B; the corrected index compares
        ;; only what the AB+ phase adds to B in each group.
        b-gen-block (test-of (train w0 codes (take 6 (blocking-trials :A)) cfg) :B)
        b-gen-ctl (test-of (train w0 codes (take 6 (blocking-trials :C)) cfg) :B)
        w-sum (train w0 codes summation-trials cfg)
        ab (test-of w-sum :AB)
        a (test-of w-sum :A)
        a-after (test-of (train w-sum codes (drop 12 overexpectation-trials) cfg) :A)
        a-code (codes :A)
        ab-code (codes :AB)]
    {:block-p (- (:p b-ctl) (:p b-block))
     :block-pref (- (:pref b-ctl) (:pref b-block))
     :block-corrected-p (- (- (:p b-ctl) (:p b-gen-ctl)) (- (:p b-block) (:p b-gen-block)))
     :block-corrected-pref (- (- (:pref b-ctl) (:pref b-gen-ctl)) (- (:pref b-block) (:pref b-gen-block)))
     :b-gen-block-p (:p b-gen-block)
     :b-block-p (:p b-block)
     :b-ctl-p (:p b-ctl)
     :summation-p (- (:p ab) (:p a))
     :summation-pref (- (:pref ab) (:pref a))
     :overexp-p (- (:p a) (:p a-after))
     :overexp-pref (- (:pref a) (:pref a-after))
     :ab-in-a (/ (count (filter a-code ab-code)) (double (max 1 (count ab-code))))
     :a-size (count a-code)
     :ab-size (count ab-code)}))

;; ---------------------------------------------------------------------------
;; # Sweep
;; ---------------------------------------------------------------------------

(def overlaps [0.0 0.2 0.4 0.6 0.8])
(def sparsities [0.01 0.05 0.2])
(def readouts
  "name -> readout config overrides. wmax3 allows weights up to 3, stable uses
  the normalized delta rule (see `learn`)."
  {:mean {:readout :mean}
   :sum {:readout :sum}
   :sum-wmax3 {:readout :sum :w-max 3.0}
   :sum-stable {:readout :sum :stable? true}
   :sum-stable-wmax3 {:readout :sum :stable? true :w-max 3.0}})

(defn- stimuli
  "A, B (PN overlap `overlap` with A), C (independent), AB. Drawn from `r`."
  [r params overlap]
  (let [{:keys [A B AB]} (mb/patterning-stimuli r params overlap)]
    {:A A :B B :C (mb/random-odor r params) :AB AB}))

(defn- codes-for
  [net sparsity coding ref-odor odors]
  (update-vals odors
               (if (= coding :kwta)
                 #(kwta-code net sparsity %)
                 (let [th (class-thresholds net sparsity ref-odor)]
                   #(threshold-code net th %)))))

(defn seed-results
  "One seed, `n-bees` bees. Returns {[coding readout sparsity overlap] -> mean
  of every measure over bees}. Per bee the network and odors are shared by all
  variants, so variants are compared on the same bees."
  [seed n-bees]
  (let [params mb/default-params
        per-bee
        (for [b (range n-bees)
              [oi overlap] (map-indexed vector overlaps)]
          (let [net (mb/network (mb/rng (+ seed (* 7919 b))) params)
                r (mb/rng (+ seed (* 7919 b) (* 104729 (inc oi))))
                odors (stimuli r params overlap)
                ref-odor (mb/random-odor r params)]
            (for [sparsity sparsities
                  coding [:kwta :threshold]
                  :let [codes (codes-for net sparsity coding ref-odor odors)]
                  [rname rcfg] readouts]
              [[coding rname sparsity overlap]
               (bee-outcomes codes (assoc (config sparsity rcfg) :n-kc (:n-kc params)))])))]
    (update-vals (group-by first (apply concat per-bee))
                 (fn [rows]
                   (let [ms (map second rows)]
                     (into {} (for [k (keys (first ms))] [k (mean (map k ms))])))))))

(defn sweep
  "seed-results for each of `seeds`: {seed -> results}."
  [seeds n-bees]
  (into (sorted-map) (for [s seeds] [s (seed-results s n-bees)])))

(defn headline
  "Across seeds: {cell -> {measure {:mean :min :max}}} from `sweep` output."
  [sw]
  (let [cells (keys (val (first sw)))]
    (into (sorted-map-by compare)
          (for [c cells]
            [c (let [rs (map #(get % c) (vals sw))]
                 (into {} (for [m (keys (first rs))]
                            (let [xs (map m rs)]
                              [m {:mean (mean xs) :min (apply min xs) :max (apply max xs)}]))))]))))

;; ---------------------------------------------------------------------------
;; # Printing
;; ---------------------------------------------------------------------------

(defn- fmt [x] (format "%.2f" (double x)))

(defn print-table
  "Rows: overlaps. Columns: the given readouts. Cells: mean [min..max] of `measure`."
  [hl coding sparsity measure]
  (println (str "coding " (name coding) ", sparsity " sparsity ", " (name measure)))
  (doseq [o overlaps]
    (println (str "  overlap " o ": "
                  (apply str
                         (for [rn (keys readouts)
                               :let [{:keys [mean min max]} (get-in hl [[coding rn sparsity o] measure])]]
                           (format "%-16s %s [%s..%s]  " (name rn) (fmt mean) (fmt min) (fmt max))))))))

(defn print-all [hl]
  (doseq [coding [:kwta :threshold]
          sparsity sparsities
          measure [:block-p :block-pref]]
    (print-table hl coding sparsity measure))
  (doseq [coding [:kwta :threshold]
          measure [:summation-p :summation-pref :overexp-p :overexp-pref]
          o [0.0 0.4]]
    (println (str (name coding) " " (name measure) " overlap " o ": "
                  (apply str (for [rn (keys readouts)
                                   :let [{:keys [mean min max]} (get-in hl [[coding rn 0.05 o] measure])]]
                               (format "%-16s %s [%s..%s]  " (name rn) (fmt mean) (fmt min) (fmt max)))))))
  (doseq [coding [:kwta :threshold]
          o overlaps]
    (let [c (get hl [coding :mean 0.05 o])]
      (println (str (name coding) " overlap " o " code sizes A/AB: "
                    (fmt (get-in c [:a-size :mean])) "/" (fmt (get-in c [:ab-size :mean]))
                    ", fraction of AB code inside A code: " (fmt (get-in c [:ab-in-a :mean])))))))

(defn -main [& _]
  (let [sw (sweep [1 2 3] 20)]
    (print-all (headline sw))
    (spit "/tmp/claude-1000/s/267263772400/scratchpad/blocking-headline.edn" (pr-str (headline sw)))
    (shutdown-agents)))
