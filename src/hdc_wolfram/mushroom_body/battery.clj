(ns hdc-wolfram.mushroom-body.battery
  "Phenomenon battery for the toy honeybee mushroom body model.

  A data table of Pavlovian phenomena (`phenomena`) is run against thin
  adapters (`variants`), one per model variant. An adapter only composes the
  public functions of the model namespaces (olf-learning, olf-questions and the
  four angle namespaces); no model is reimplemented here. An adapter declares
  what it can represent (`:pause`, `:sequential`); a phenomenon that needs a
  missing capability is :not-expressible for that variant.

  Every phenomenon has one measure (a number), a bee direction (all measures
  are signed so that the bee direction is > 0) and a pass criterion, all fixed
  in this file before the first run. Per seed (20 bees, seeds 1, 2, 3) a cell
  is :replicated or :fails; over seeds it counts only if all seeds agree,
  otherwise :seed-dependent."
  (:require
   [clojure.string :as string]
   [hdc-wolfram.mushroom-body.olf-learning :as mb]
   [hdc-wolfram.mushroom-body.olf-questions :as q]
   [hdc-wolfram.mushroom-body.angles.blocking :as blk]
   [hdc-wolfram.mushroom-body.angles.reinforcer :as rf]
   [hdc-wolfram.mushroom-body.angles.history :as hist]
   [hdc-wolfram.mushroom-body.angles.timescales :as ts]))

;; ---------------------------------------------------------------------------
;; # Stimuli
;; ---------------------------------------------------------------------------

(def generalization-overlaps [1.0 0.8 0.6 0.4 0.2 0.0])

(defn- draw-odors
  "Every odor a protocol needs, drawn from `r` in a fixed order so that all
  variants see the same odors for the same bee. A, B, C, D are independent;
  AB, CB, CD are mixtures; the numbers are variants of A at that PN overlap;
  :ref is a calibration odor (used by the threshold coding only)."
  [r params]
  (let [[a b c d] (vec (repeatedly 4 #(mb/random-odor r params)))
        variants (mapv (fn [o] [o (mb/odor-variant r a o params)]) generalization-overlaps)
        ref (mb/random-odor r params)]
    (into {:A a :B b :C c :D d
           :AB (mb/mixture a b) :CB (mb/mixture c b) :CD (mb/mixture c d)
           :ref ref}
          variants)))

;; ---------------------------------------------------------------------------
;; # Adapters
;; ---------------------------------------------------------------------------
;;
;; An adapter is a map
;;   :network     (fn [r]) -> a naive network, drawn from the bee's rng
;;   :init        (fn [net odors]) -> initial state (immutable, reused)
;;   :learn       (fn [state stim reinforcement]) -> state; stim is a key, or a
;;                vector of keys for a sequential trial
;;   :pref, :p    (fn [state key]) -> preference / response probability
;;   :pause       (fn [state n]) -> state, or nil if the variant has no time
;;   :sequential? true if a vector stim is a sequence the variant can represent

(defn- mb-adapter
  "olf-learning itself, with readout `params` merged over the defaults."
  [params]
  (let [params (merge mb/default-params params)]
    {:network #(mb/network % params)
     :init (fn [net odors] {:net net :odors odors})
     :learn (fn [{:keys [odors] :as st} k r] (update st :net mb/learn (odors k) r))
     :pref (fn [{:keys [net odors]} k] (mb/preference net (mb/kc-code net (odors k))))
     :p (fn [{:keys [net odors]} k] (mb/response-probability net (odors k)))
     :pause (fn [st n] (update st :net mb/pause n))
     :sequential? false}))

(defn- blocking-adapter
  "Angle A headline: sum readout with the normalized delta rule (:sum-stable)
  on threshold coding, at sparsity 0.05. No pause, no sequential trial."
  []
  (let [sparsity 0.05
        cfg (assoc (blk/config sparsity (:sum-stable blk/readouts)) :n-kc (:n-kc mb/default-params))]
    {:network #(mb/network % mb/default-params)
     :init (fn [net odors]
             (let [th (blk/class-thresholds net sparsity (:ref odors))]
               {:w (vec (repeat (:n-kc cfg) 0.0))
                :codes (update-vals (dissoc odors :ref) #(blk/threshold-code net th %))}))
     :learn (fn [{:keys [codes] :as st} k r]
              (when (vector? k) (throw (ex-info "no sequential trial" {:stim k})))
              (update st :w blk/learn (codes k) r cfg))
     :pref (fn [{:keys [w codes]} k] (blk/preference w (codes k) cfg))
     :p (fn [{:keys [w codes]} k] (blk/response-probability (blk/preference w (codes k) cfg) cfg))
     :pause nil
     :sequential? false}))

(defn- reinforcer-adapter
  "Angle B headline: successor-drive reinforcer (:b2) at `gamma`. Delta
  readout, sequential trials, no pause."
  [gamma]
  (let [drive (assoc (rf/variants :b2) :gamma gamma)]
    {:network #(mb/network % mb/default-params)
     :init (fn [net odors] {:net net :odors odors})
     :learn (fn [{:keys [odors] :as st} k r]
              (update st :net rf/trial-step (mapv odors (if (vector? k) k [k])) r drive))
     :pref (fn [{:keys [net odors]} k] (mb/preference net (mb/kc-code net (odors k))))
     :p (fn [{:keys [net odors]} k] (mb/response-probability net (odors k)))
     :pause nil
     :sequential? true}))

(defn- history-adapter
  "Angle C: familiarity gating (C1) and/or KC links (C2), by `hist/models` key."
  [model]
  {:network #(hist/network % (hist/models model))
   :init (fn [net odors] {:net net :odors odors})
   :learn (fn [{:keys [odors] :as st} k r]
            (update st :net (fn [net] (hist/learn net (mb/kc-code net (odors k)) r))))
   :pref (fn [{:keys [net odors]} k] (hist/preference net (mb/kc-code net (odors k))))
   :p (fn [{:keys [net odors]} k] (hist/response-probability net (mb/kc-code net (odors k))))
   :pause (fn [st n] (update st :net hist/pause n))
   :sequential? false})

(def timescales-setting-a
  "Angle D headline setting A: transfer 0.4, EN-/EN+ consolidation ratio 0.25,
  fast decay of EN+ 0.03, slow decay 0."
  {:transfer 0.4 :ratio 0.25 :decay-fast-approach 0.03 :decay-slow 0.0})

(defn- timescales-adapter []
  (let [params (ts/setting-params timescales-setting-a)]
    {:network #(ts/network % params)
     :init (fn [net odors] {:net net :odors odors})
     :learn (fn [{:keys [odors] :as st} k r]
              (update st :net (fn [net] (ts/learn net (mb/kc-code net (odors k)) r))))
     :pref (fn [{:keys [net odors]} k] (ts/preference net (mb/kc-code net (odors k))))
     :p (fn [{:keys [net odors]} k] (ts/response-probability net (mb/kc-code net (odors k))))
     :pause (fn [st n] (update st :net ts/pause n))
     :sequential? false}))

(def reinforcer-headline-gamma
  ;; ASSUMPTION: "headline gamma" is 1.0, the end of the angle B grid, where the
  ;; successor drive gives its headline second-order effect (0.40) and (being
  ;; B2 only) changes nothing in single-odor protocols. Gamma 0.5 is the
  ;; smallest gamma meeting the angle's own criterion (0.16, marginal).
  1.0)

(def variants
  "Column order of the matrix."
  [{:id :base-delta :label "base delta" :adapter (mb-adapter (:delta q/readouts))}
   {:id :base-opponent :label "base opponent-fast-avoid-decay"
    :adapter (mb-adapter (:opponent-fast-avoid-decay q/readouts))}
   {:id :blocking-sum-stable :label "A: sum-stable + threshold coding" :adapter (blocking-adapter)}
   {:id :reinforcer-b2 :label "B: successor drive, gamma 1" :adapter (reinforcer-adapter reinforcer-headline-gamma)}
   {:id :history-c1c2 :label "C: C1+C2" :adapter (history-adapter :both)}
   {:id :history-c1 :label "C: C1 only" :adapter (history-adapter :c1)}
   {:id :history-c2 :label "C: C2 only" :adapter (history-adapter :c2)}
   {:id :timescales-a :label "D: setting A" :adapter (timescales-adapter)}])

;; ---------------------------------------------------------------------------
;; # Protocol helpers
;; ---------------------------------------------------------------------------

(defn- run-trials
  "Run trials [stim reinforcement] or [:pause n] from `st`."
  [{:keys [adapter]} st trials]
  (reduce (fn [st [k x]]
            (if (= k :pause)
              (if-let [f (:pause adapter)]
                (f st x)
                (throw (ex-info "no pause" {})))
              ((:learn adapter) st k x)))
          st trials))

(defn- p* [{:keys [adapter]} st k] ((:p adapter) st k))
(defn- pref* [{:keys [adapter]} st k] ((:pref adapter) st k))

(defn- maybe-pause
  "ASSUMPTION: used only where the phenomenon does not depend on time; a
  variant without time behaves as if the pause were a no-op (as in the base
  delta readout)."
  [{:keys [adapter]} st n]
  (if-let [f (:pause adapter)] (f st n) st))

(defn- alternate [& trials] (cycle trials))

(def ^:private npatterning-blocks
  (apply concat (repeat 15 [[:AB nil] [:A :reward] [:AB nil] [:B :reward]])))

(def ^:private ppatterning-blocks
  (apply concat (repeat 15 [[:AB :reward] [:A nil] [:AB :reward] [:B nil]])))

(defn- mean [xs] (/ (reduce + 0.0 xs) (double (count xs))))

;; ---------------------------------------------------------------------------
;; # The phenomena
;; ---------------------------------------------------------------------------
;;
;; :measure  (fn [ctx st0]) -> map of numbers for one bee ({:value x} or more)
;; :value    (fn [means]) -> the reported number, from the means over bees
;;           (default :value)
;; :pass     (fn [means value]) -> boolean; fixed before the first run
;; :needs    capabilities of the variant: #{:pause :sequential}
;; All units are response probability p unless the measure says pref.

(defn- monotone-decreasing? [xs tol]
  (every? (fn [[a b]] (<= b (+ a tol))) (partition 2 1 xs)))

(def phenomena
  [{:id :acquisition :name "acquisition"
    :protocol "A+ x6; test A"
    :measure-desc "p(A) after training minus p(A) naive"
    :direction ">0" :bee-source "https://pmc.ncbi.nlm.nih.gov/articles/PMC311365 (bees learn odor-sucrose pairings; Deisig et al. 2001)"
    :pass-desc "value >= 0.5"
    :measure (fn [ctx st0]
               (let [st (run-trials ctx st0 (repeat 6 [:A :reward]))]
                 {:value (- (p* ctx st :A) (p* ctx st0 :A))}))
    :pass (fn [_ v] (>= v 0.5))}

   {:id :extinction :name "extinction"
    :protocol "A+ x6, then A- x10; test A"
    :measure-desc "p(A) after acquisition minus p(A) after extinction"
    :direction ">0" :bee-source "https://www.egce.universite-paris-saclay.fr/wp-content/uploads/2014/04/Sandoz_Learn-Mem_2004.pdf (Sandoz & Pham-Delegue 2004: extinction after repeated unrewarded CS, read in angle-timescales; PMC https://pmc.ncbi.nlm.nih.gov/articles/PMC523077)"
    :pass-desc "value >= 0.5"
    :measure (fn [ctx st0]
               (let [s1 (run-trials ctx st0 (repeat 6 [:A :reward]))
                     s2 (run-trials ctx s1 (repeat 10 [:A nil]))]
                 {:value (- (p* ctx s1 :A) (p* ctx s2 :A))}))
    :pass (fn [_ v] (>= v 0.5))}

   {:id :spontaneous-recovery :name "spontaneous recovery (partial)"
    :needs #{:pause}
    :protocol "A+ x6, A- x10, pause 300; test A"
    :measure-desc "min(p(after pause) - p(after extinction), p(after acquisition) - p(after pause)): recovers, but below the acquisition level"
    :direction ">0 (partial, protocol-dependent)" :bee-source "https://www.egce.universite-paris-saclay.fr/wp-content/uploads/2014/04/Sandoz_Learn-Mem_2004.pdf (Sandoz & Pham-Delegue 2004; read in angle-timescales)"
    :pass-desc "value >= 0.15 (the angle D criterion, pause 300)"
    :measure (fn [ctx st0]
               (let [s1 (run-trials ctx st0 (repeat 6 [:A :reward]))
                     s2 (run-trials ctx s1 (repeat 10 [:A nil]))
                     s3 (run-trials ctx s2 [[:pause 300]])
                     [acq ext rec] [(p* ctx s1 :A) (p* ctx s2 :A) (p* ctx s3 :A)]]
                 {:end-acq acq :after-ext ext :after-pause rec}))
    :value (fn [m] (min (- (:after-pause m) (:after-ext m)) (- (:end-acq m) (:after-pause m))))
    :pass (fn [_ v] (>= v 0.15))}

   {:id :savings :name "savings"
    :protocol "A+ x6, A- x10, (pause 10 where the variant has time), A+; compare p(A) before the 2nd reacquisition trial with p(A) before the 2nd trial of first acquisition"
    :measure-desc "p(A | 1 reacquisition trial) minus p(A | 1 trial of first acquisition)"
    :direction ">0" :bee-source "unchecked"
    :pass-desc "value >= 0.10"
    :measure (fn [ctx st0]
               (let [first-acq (run-trials ctx st0 [[:A :reward]])
                     s2 (run-trials ctx (run-trials ctx st0 (repeat 6 [:A :reward])) (repeat 10 [:A nil]))
                     s2 (maybe-pause ctx s2 10)
                     reacq (run-trials ctx s2 [[:A :reward]])]
                 {:value (- (p* ctx reacq :A) (p* ctx first-acq :A))}))
    :pass (fn [_ v] (>= v 0.10))}

   {:id :latent-inhibition :name "latent inhibition"
    :protocol "A- x10 then A+ x3 against C- x10 then A+ x3; test A"
    :measure-desc "p(A | C pre-exposed) minus p(A | A pre-exposed)"
    :direction ">0" :bee-source "https://asu.elsevierpure.com/en/publications/heritable-variation-for-latent-inhibition-and-its-correlation-wit (Chandra, Hosler & Smith 2000; abstract only)"
    :pass-desc "value >= 0.10"
    :measure (fn [ctx st0]
               (let [t (fn [pre] (run-trials ctx st0 (concat (repeat 10 [pre nil]) (repeat 3 [:A :reward]))))]
                 {:value (- (p* ctx (t :C) :A) (p* ctx (t :A) :A))}))
    :pass (fn [_ v] (>= v 0.10))}

   {:id :blocking :name "blocking (generalization-corrected)"
    :protocol "C+ x6 then AB+ x6, and A+ x6 then AB+ x6; test B (and B after the first phase only)"
    :measure-desc "(p(B | C+, AB+) - p(B | C+)) - (p(B | A+, AB+) - p(B | A+))"
    :direction ">0, disputed (4 of 24 odor pairs)" :bee-source "https://pmc.ncbi.nlm.nih.gov/articles/PMC1074325 (Guerrieri et al. 2005; abstract level)"
    :pass-desc "value >= 0.10"
    :measure (fn [ctx st0]
               (let [group (fn [first-cs]
                             (let [s1 (run-trials ctx st0 (repeat 6 [first-cs :reward]))
                                   s2 (run-trials ctx s1 (repeat 6 [:AB :reward]))]
                               (- (p* ctx s2 :B) (p* ctx s1 :B))))]
                 {:value (- (group :C) (group :A))}))
    :pass (fn [_ v] (>= v 0.10))}

   {:id :overshadowing :name "overshadowing"
    :protocol "AB+ x6 against A+ x6; test A"
    :measure-desc "p(A | A+) minus p(A | AB+)"
    :direction ">0 (element-dependent)" :bee-source "https://pmc.ncbi.nlm.nih.gov/articles/PMC4344151 (Schubert et al. 2015; abstract only)"
    :pass-desc "value >= 0.10"
    :measure (fn [ctx st0]
               (let [el (run-trials ctx st0 (repeat 6 [:A :reward]))
                     comp (run-trials ctx st0 (repeat 6 [:AB :reward]))]
                 {:value (- (p* ctx el :A) (p* ctx comp :A))}))
    :pass (fn [_ v] (>= v 0.10))}

   {:id :overexpectation :name "overexpectation"
    :protocol "A+, B+ alternating x6 each, then AB+ x4; test A"
    :measure-desc "pref(A) before the AB+ phase minus pref(A) after it (preference units; p saturates)"
    :direction ">0" :bee-source "unchecked in bees (a cricket study: https://pmc.ncbi.nlm.nih.gov/articles/PMC9198028)"
    :pass-desc "value >= 0.10"
    :measure (fn [ctx st0]
               (let [s1 (run-trials ctx st0 (take 12 (alternate [:A :reward] [:B :reward])))
                     s2 (run-trials ctx s1 (repeat 4 [:AB :reward]))]
                 {:value (- (pref* ctx s1 :A) (pref* ctx s2 :A))}))
    :pass (fn [_ v] (>= v 0.10))}

   {:id :summation :name "summation"
    :protocol "A+, B+ alternating x6 each; test AB and A"
    :measure-desc "pref(AB) minus pref(A) (preference units; p saturates)"
    :direction ">0" :bee-source "unchecked"
    :pass-desc "value >= 0.10"
    :measure (fn [ctx st0]
               (let [s (run-trials ctx st0 (take 12 (alternate [:A :reward] [:B :reward])))]
                 {:value (- (pref* ctx s :AB) (pref* ctx s :A))}))
    :pass (fn [_ v] (>= v 0.10))}

   {:id :conditioned-inhibition :name "conditioned inhibition"
    :protocol "A+ / AB- alternating x12 each, then C+ x6; summation test: C with the inhibitor B (CB) against C with a neutral odor D (CD)"
    :measure-desc "pref(CD) minus pref(CB) (preference units)"
    :direction ">0 (variable between individuals)" :bee-source "https://pmc.ncbi.nlm.nih.gov/articles/PMC11199939 (Mahoney, Hosler & Smith 2024; feature-negative design with US downshift, abstract only)"
    :pass-desc "value >= 0.10"
    :measure (fn [ctx st0]
               (let [s (run-trials ctx st0 (concat (take 24 (alternate [:A :reward] [:AB nil]))
                                                   (repeat 6 [:C :reward])))]
                 {:value (- (pref* ctx s :CD) (pref* ctx s :CB))}))
    :pass (fn [_ v] (>= v 0.10))}

   {:id :sensory-preconditioning :name "sensory preconditioning"
    :protocol "AB- x10 then A+ x6, against A-, B- alternating x10 each then A+ x6; test B"
    :measure-desc "p(B | paired) minus p(B | unpaired)"
    :direction ">0" :bee-source "https://pubmed.ncbi.nlm.nih.gov/10729283 (Muller et al. 2000; abstract only)"
    :pass-desc "value >= 0.10"
    :measure (fn [ctx st0]
               (let [paired (run-trials ctx st0 (concat (repeat 10 [:AB nil]) (repeat 6 [:A :reward])))
                     unpaired (run-trials ctx st0 (concat (take 20 (alternate [:A nil] [:B nil]))
                                                          (repeat 6 [:A :reward])))]
                 {:value (- (p* ctx paired :B) (p* ctx unpaired :B))}))
    :pass (fn [_ v] (>= v 0.10))}

   {:id :second-order-conditioning :name "second-order conditioning"
    :needs #{:sequential}
    :protocol "A+ x6, then B->A (A unrewarded) x6, against B and A unpaired x6; test B"
    :measure-desc "p(B | paired) minus p(B | unpaired)"
    :direction ">0 (weak, special conditions)" :bee-source "https://pmc.ncbi.nlm.nih.gov/articles/PMC2044558 (Hussaini et al. 2007; abstract only)"
    :pass-desc "value >= 0.10"
    :measure (fn [ctx st0]
               (let [s1 (run-trials ctx st0 (repeat 6 [:A :reward]))
                     paired (run-trials ctx s1 (repeat 6 [[:B :A] nil]))
                     unpaired (run-trials ctx s1 (take 12 (alternate [:B nil] [:A nil])))]
                 {:value (- (p* ctx paired :B) (p* ctx unpaired :B))}))
    :pass (fn [_ v] (>= v 0.10))}

   {:id :negative-patterning :name "negative patterning"
    :protocol "A+, B+, AB- interleaved, 15 blocks; test A, B, AB"
    :measure-desc "mean(p(A), p(B)) minus p(AB)"
    :direction ">0" :bee-source "https://pmc.ncbi.nlm.nih.gov/articles/PMC311365 (Deisig et al. 2001)"
    :pass-desc "value >= 0.5 (the criterion of the open-questions note)"
    :measure (fn [ctx st0]
               (let [s (run-trials ctx st0 npatterning-blocks)]
                 {:value (- (/ (+ (p* ctx s :A) (p* ctx s :B)) 2.0) (p* ctx s :AB))}))
    :pass (fn [_ v] (>= v 0.5))}

   {:id :positive-patterning :name "positive patterning"
    :protocol "AB+, A-, B- interleaved, 15 blocks; test A, B, AB"
    :measure-desc "p(AB) minus mean(p(A), p(B))"
    :direction ">0" :bee-source "https://pmc.ncbi.nlm.nih.gov/articles/PMC311365 (Deisig et al. 2001)"
    :pass-desc "value >= 0.5"
    :measure (fn [ctx st0]
               (let [s (run-trials ctx st0 ppatterning-blocks)]
                 {:value (- (p* ctx s :AB) (/ (+ (p* ctx s :A) (p* ctx s :B)) 2.0))}))
    :pass (fn [_ v] (>= v 0.5))}

   {:id :generalization :name "generalization gradient"
    :protocol "A+ x6; test odors with PN overlap 1.0, 0.8, 0.6, 0.4, 0.2, 0.0 with A"
    :measure-desc "p(overlap 0.8) minus p(overlap 0.2); the gradient must also be non-increasing (tolerance 0.02) over the six overlaps"
    :direction ">0 (graded)" :bee-source "https://pmc.ncbi.nlm.nih.gov/articles/PMC182589 (Deisig et al. 2002, similarity and discrimination)"
    :pass-desc "value >= 0.2 and monotone"
    :measure (fn [ctx st0]
               (let [s (run-trials ctx st0 (repeat 6 [:A :reward]))]
                 (into {} (for [o generalization-overlaps] [o (p* ctx s o)]))))
    :value (fn [m] (- (m 0.8) (m 0.2)))
    :pass (fn [m v] (and (>= v 0.2)
                         (monotone-decreasing? (map m generalization-overlaps) 0.02)))}

   {:id :spacing :name "spacing effect"
    :needs #{:pause}
    :protocol "A+ x6 massed against spaced (pause 10 between trials); test A after a retention pause of 100"
    :measure-desc "p(spaced) minus p(massed) at retention 100"
    :direction ">0" :bee-source "unchecked (Menzel 2001, https://learnmem.cshlp.org/content/8/2/53 returned 403)"
    :pass-desc "value >= 0.05 (the angle D criterion)"
    :measure (fn [ctx st0]
               (let [massed (run-trials ctx st0 (repeat 6 [:A :reward]))
                     spaced (run-trials ctx st0 (butlast (interleave (repeat 6 [:A :reward])
                                                                     (repeat [:pause 10]))))
                     ret (fn [s] (p* ctx (run-trials ctx s [[:pause 100]]) :A))]
                 {:value (- (ret spaced) (ret massed))}))
    :pass (fn [_ v] (>= v 0.05))}])

;; ---------------------------------------------------------------------------
;; # Capabilities
;; ---------------------------------------------------------------------------

(defn missing-capability
  "The reason a variant cannot represent a phenomenon, or nil."
  [{:keys [adapter]} {:keys [needs]}]
  (cond
    (and (contains? needs :pause) (nil? (:pause adapter))) "the variant has no pause (no time between trials)"
    (and (contains? needs :sequential) (not (:sequential? adapter))) "the variant has no sequential trial (reinforcement is an input only)"))

;; ---------------------------------------------------------------------------
;; # Running
;; ---------------------------------------------------------------------------

;; The KC code of an odor depends only on the wiring, which never changes in any
;; variant here (no PN-KC plasticity). `mb/kc-code` costs ~ms, so it is
;; memoized for the duration of a run (with-redefs); results are identical.
(def ^:private code-cache (atom {}))

(defn- memoized-kc-code [orig]
  (fn [net odor]
    (let [k [(:kc-pns net) odor (get-in net [:params :kc-sparsity])]]
      (or (@code-cache k)
          (let [c (orig net odor)] (swap! code-cache assoc k c) c)))))

(defn- bee-results
  "Per expressible phenomenon the measure map for one bee."
  [{:keys [adapter] :as variant} seed b]
  (let [r (mb/rng (+ seed (* 7919 b)))
        net ((:network adapter) r)
        odors (draw-odors r (:params net))
        ctx {:adapter adapter}
        st0 ((:init adapter) net odors)]
    (into {}
          (for [ph phenomena :when (not (missing-capability variant ph))]
            [(:id ph) ((:measure ph) ctx st0)]))))

(defn- mean-maps [ms]
  (into {} (for [k (keys (first ms))] [k (mean (map #(get % k) ms))])))

(defn seed-cells
  "One variant, one seed: {phenomenon-id {:status :value :means}}."
  [variant seed n-bees]
  (reset! code-cache {})
  (let [per-bee (with-redefs [mb/kc-code (memoized-kc-code mb/kc-code)]
                  (doall (pmap #(bee-results variant seed %) (range n-bees))))]
    (reset! code-cache {})
    (into {}
          (for [ph phenomena]
            [(:id ph)
             (if-let [why (missing-capability variant ph)]
               {:status :not-expressible :reason why}
               (let [means (mean-maps (map #(get % (:id ph)) per-bee))
                     value ((or (:value ph) :value) means)]
                 {:status (if ((:pass ph) means value) :replicated :fails)
                  :value value
                  :means means}))]))))

(defn aggregate
  "Combine per-seed cells [{:status :value} ...] into one cell: the status
  counts only if all seeds agree, otherwise :seed-dependent."
  [seed-cells]
  (let [statuses (map :status seed-cells)
        xs (keep :value seed-cells)]
    (cond-> {:status (if (apply = statuses) (first statuses) :seed-dependent)
             :seed-statuses (vec statuses)}
      (seq xs) (assoc :mean (mean xs) :min (apply min xs) :max (apply max xs)
                        :seed-values (vec xs))
      (= :not-expressible (first statuses)) (assoc :reason (:reason (first seed-cells))))))

(defn run-battery
  "{variant-id {phenomenon-id aggregated-cell}} over `seeds`.
  `variant-ids` default to all variants. `on-seed` is called with
  [variant-id seed cells] after each seed (for persistence)."
  [& {:keys [seeds n-bees variant-ids on-seed] :or {seeds [1 2 3] n-bees 20}}]
  (into (sorted-map)
        (for [v variants
              :when (or (nil? variant-ids) (contains? (set variant-ids) (:id v)))]
          [(:id v)
           (let [per-seed (mapv (fn [s]
                                  (let [cells (seed-cells v s n-bees)]
                                    (when on-seed (on-seed (:id v) s cells))
                                    cells))
                                seeds)]
             (into {} (for [ph phenomena]
                        [(:id ph) (aggregate (map #(get % (:id ph)) per-seed))])))])))

;; ---------------------------------------------------------------------------
;; # Output
;; ---------------------------------------------------------------------------

(defn- fmt [x] (format "%.2f" (double x)))

(defn cell-text [{:keys [status mean min max]}]
  (case status
    :not-expressible "not-expressible"
    (str (name status) " " (fmt mean) " [" (fmt min) ".." (fmt max) "]")))

(defn matrix-markdown
  "The phenomena x variants matrix as a markdown table."
  [results]
  (let [ids (map :id variants)]
    (string/join
     "\n"
     (concat
      [(str "| phenomenon | " (string/join " | " (map :label variants)) " |")
       (str "|---|" (string/join "|" (repeat (count variants) "---")) "|")]
      (for [ph phenomena]
        (str "| " (:name ph) " | "
             (string/join " | " (map #(cell-text (get-in results [% (:id ph)])) ids))
             " |"))))))

(defn run-and-persist!
  "Run the battery, persisting every (variant, seed) as EDN in `dir` (a seed
  file is reused if present, so an interrupted run resumes), and write
  `dir`/battery.edn and `dir`/matrix.md. Returns the results."
  [dir & {:keys [seeds n-bees variant-ids] :or {seeds [1 2 3] n-bees 20}}]
  (.mkdirs (java.io.File. ^String dir))
  (doseq [v variants
          :when (or (nil? variant-ids) (contains? (set variant-ids) (:id v)))
          s seeds
          :let [f (java.io.File. (str dir "/" (name (:id v)) "-seed" s ".edn"))]
          :when (not (.exists f))]
    (spit f (pr-str (seed-cells v s n-bees))))
  (let [results (into (sorted-map)
                      (for [v variants
                            :when (or (nil? variant-ids) (contains? (set variant-ids) (:id v)))]
                        [(:id v)
                         (let [per-seed (mapv #(read-string (slurp (str dir "/" (name (:id v)) "-seed" % ".edn"))) seeds)]
                           (into {} (for [ph phenomena]
                                      [(:id ph) (aggregate (map #(get % (:id ph)) per-seed))])))]))]
    (spit (str dir "/battery.edn") (pr-str results))
    (spit (str dir "/matrix.md") (matrix-markdown results))
    results))
