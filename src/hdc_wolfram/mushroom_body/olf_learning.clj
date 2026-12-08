(ns hdc-wolfram.mushroom-body.olf-learning
  "A small, runnable model of olfactory learning in the insect mushroom body (MB).

  Inspired by Peng & Chittka (2017), 'A Simple Computational Model of the Bee
  Mushroom Body Can Explain Seemingly Complex Forms of Olfactory Learning and
  Memory', Curr Biol 27:224-230,
  https://www.cell.com/current-biology/fulltext/S0960-9822(16)31288-X

  The circuit:

    odor -> PNs --(random, optionally plastic)--> KCs --(plastic)--> EN -> behaviour
                                                  ^ global          ^
                                                  | inhibition      | prediction error
                                                  | (k-winners)     | (reward / punishment)

  The KC layer is a sparse hypervector machine: every odor becomes a sparse
  ensemble of active KCs (a cell assembly, Braitenberg 1978), and learning is a
  linear readout of that ensemble. The last section maps the circuit onto
  Kanerva's Sparse Distributed Memory.

  Relation to the paper: PN-KC plasticity (here a reward-gated rule of my own,
  not the paper's) is implemented but off by default. Peng & Chittka report
  that PN-KC plasticity sets a trade-off between generalization (peak shift)
  and discrimination (patterning); `pn-kc-plasticity-effect` shows the same
  direction here: it breaks patterning. The patterning results come from fixed
  random KC codes plus an error-driven readout.

  Everything here is pure Clojure and deterministic given a seed. Plots live in
  `hdc-wolfram.mushroom-body.olf-learning-plots` (Wolfram).

  Modelling choices not taken from the paper are marked ASSUMPTION."
  (:require
   [clojure.set]))

;; ---------------------------------------------------------------------------
;; # Picture
;; ---------------------------------------------------------------------------
;;
;;   PN activations              PN-KC connectivity / weights g
;;   (address register)
;;   +---+                       +---------------+
;;   | 0 |                       | 0 g 0 0 0 0 0 |  rows: PN   (bee: ~800)
;;   | 1 | --------------------> | ...           |  cols: KC   (bee: ~170 000)
;;   | . |                       +---------------+
;;   +---+                               |
;;                                       | weighted sum
;;                                       v
;;                               +----------------+
;;                               | .4 0 0 .2 ...  |  kc-input
;;                               +----------------+
;;                                       |
;;                                       | global feedback inhibition:
;;                                       | only the top ~5% stay active
;;                                       v
;;                               +----------------+
;;                               |  1 0 0 0 ...   |  KC code  (output register)
;;                               +----------------+  = a sparse hypervector
;;                                       |
;;                                       | KC-EN valence weights w (plastic)
;;                                       v
;;                               EN: preference = mean of w over active KCs
;;                               P(response) = sigmoid(beta * preference + bias)
;;
;; An opponent pair EN+ (approach) / EN- (avoid) trained with equal and
;; opposite steps is the same model with w = w+ - w-, so one signed weight
;; per KC is used. Giving EN+ and EN- independent rules (as the fly MB
;; compartments have) is the natural extension.

;; ---------------------------------------------------------------------------
;; # Parameters
;; ---------------------------------------------------------------------------

(def default-params
  {;; ## Layer sizes. The bee has ~800 PNs and ~170 000 KCs; scaled down here.
   ;; Fan-ins are scaled too: class I KCs see about half of the 100 PNs.
   :n-pn 100
   :n-kc 2000

   ;; ## PN -> KC connectivity
   ;; Each KC draws a number of distinct PN inputs uniformly from a range.
   ;; ASSUMPTION: half of the KCs are class I.
   :class-I-fraction 0.5
   :class-I-pn-count-range [45 55]
   :class-II-pn-count-range [5 15]

   ;; ## PN -> KC weights g and their reward-gated plasticity
   :g-0 0.2
   ;; ASSUMPTION: initial weights are g-0 + uniform(-jitter, jitter). With
   ;; identical weights many KCs tie at the inhibition threshold.
   :g-0-jitter 0.01
   :g-min 0.0
   :g-max 0.4
   :alpha-plus 0.006
   :alpha-minus 0.007
   ;; Off by default: the rule in the Learning section (my reading of the
   ;; paper, not its text) makes positive patterning fail and negative
   ;; patterning collapse after ~30 rewarded trials (the time the weights take
   ;; to reach their bounds), because it retunes the KCs of rewarded odors
   ;; until A and AB recruit the same KCs (measured with a disjoint B: the KC
   ;; code overlap of A and AB rose from ~0.35 to ~0.67). After 40 blocks:
   ;; negative patterning A 0.70 / AB 0.73, positive A 0.69 / AB 0.87, against
   ;; 0.99 / 0.25 and 0.12 / 1.0 with fixed weights. See
   ;; `pn-kc-plasticity-effect`.
   :pn-kc-plasticity? false

   ;; ## Global feedback inhibition: fraction of KCs that stay active.
   ;; ASSUMPTION: applied within each KC class. With one pool, class I KCs
   ;; (5x the fan-in) win every contest and class II KCs never fire.
   :kc-sparsity 0.05

   ;; ## KC -> EN valence weights, start at 0, bounded in [-w-max, w-max],
   ;; trained by a prediction-error signal (see Learning).
   :w-max 1.0
   :eta 0.3 ;; fraction of the prediction error closed per trial

   ;; ## Readout variant
   ;; :delta    one signed weight per KC (default, see Picture).
   ;; :opponent two non-negative weight vectors, EN+ (approach) and EN-
   ;;           (avoid), preference = mean(w+ - w-). A positive error grows w+,
   ;;           a negative error grows w-; they never shrink by learning, only
   ;;           by decay during pauses. Extinction is then a second memory.
   :readout :delta
   ;; :opponent only: does an omitted expected reward (delta < 0 without
   ;; punishment) teach EN-? False means only punishment teaches EN-.
   :omission-signal? true
   ;; Decay per unit of time (see `pause`), applied as w <- w (1 - decay)^n.
   ;; ASSUMPTION: the extinction (EN-) memory decays faster.
   :decay-approach 0.0
   :decay-avoid 0.0

   ;; ## Behaviour: P(response) = sigmoid(beta * preference + bias)
   ;; ASSUMPTION: the bias makes a naive animal respond to ~12% of odors.
   :beta 8.0
   :bias -2.0

   ;; ## Odors
   :odor-pn-count 10})

;; ---------------------------------------------------------------------------
;; # Randomness
;; ---------------------------------------------------------------------------

(defn rng
  "A seeded random source. Every random choice in this namespace takes one."
  ^java.util.Random [seed]
  (java.util.Random. (long seed)))

(defn- rand-int-in
  "Uniform integer in the inclusive range [lo hi]."
  [^java.util.Random r [lo hi]]
  (+ lo (.nextInt r (inc (- hi lo)))))

(defn- sample-without-replacement
  "k distinct elements of coll, in random order (partial Fisher-Yates)."
  [^java.util.Random r k coll]
  (let [v (transient (vec coll))
        n (count v)]
    (when-not (<= 0 k n)
      (throw (ex-info (str "Cannot draw " k " distinct elements from " n)
                      {:k k :n n})))
    (loop [i 0 v v]
      (if (= i k)
        (subvec (persistent! v) 0 k)
        (let [j (+ i (.nextInt r (- n i)))
              vi (v i)]
          (recur (inc i) (-> v (assoc! i (v j)) (assoc! j vi))))))))

;; ---------------------------------------------------------------------------
;; # Odors: binary PN activity patterns
;; ---------------------------------------------------------------------------
;;
;; An odor is the set of PN indices it activates. A mixture is the union of
;; its components.

(defn random-odor
  [r {:keys [n-pn odor-pn-count]}]
  (set (sample-without-replacement r odor-pn-count (range n-pn))))

(defn odor-variant
  "An odor that shares round(overlap * |odor|) PNs with `odor` and gets the
  rest from PNs outside it. overlap 1.0 is the same odor, 0.0 a disjoint one."
  [r odor overlap {:keys [n-pn]}]
  (let [n (count odor)
        keep-count (Math/round (double (* overlap n)))
        kept (sample-without-replacement r keep-count (sort odor))
        others (remove odor (range n-pn))
        fresh (sample-without-replacement r (- n keep-count) others)]
    (into (set kept) fresh)))

(defn mixture [& odors] (apply clojure.set/union odors))

(defn odor-overlap
  "Fraction of shared active units, |a ∩ b| / sqrt(|a| |b|) (cosine for binary sets)."
  [a b]
  (if (or (empty? a) (empty? b))
    0.0
    (/ (count (clojure.set/intersection a b))
       (Math/sqrt (* (count a) (count b))))))

;; ---------------------------------------------------------------------------
;; # Network
;; ---------------------------------------------------------------------------
;;
;; The PN-KC matrix is stored by column: for each KC, the PNs it listens to
;; (`:kc-pns`) and the weights of those synapses (`:kc-g`). Rows of the dense
;; matrix are almost all zeros, so this is the natural layout.

(defn- kc-class [^java.util.Random r {:keys [class-I-fraction]}]
  (if (< (.nextDouble r) class-I-fraction) :class-I :class-II))

(defn network
  "A naive mushroom body with random PN-KC wiring."
  [r {:keys [n-pn n-kc g-0 g-0-jitter class-I-pn-count-range class-II-pn-count-range]
      :as params}]
  (let [classes (vec (repeatedly n-kc #(kc-class r params)))
        kc-pns (mapv (fn [c]
                       (let [k (rand-int-in r (if (= c :class-I)
                                                class-I-pn-count-range
                                                class-II-pn-count-range))]
                         (vec (sort (sample-without-replacement r k (range n-pn))))))
                     classes)]
    {:params params
     :kc-class classes
     :kc-pns kc-pns
     :kc-g (mapv (fn [pns]
                   (vec (repeatedly (count pns)
                                    #(+ g-0 (* g-0-jitter (- (* 2.0 (.nextDouble r)) 1.0))))))
                 kc-pns)
     :w (vec (repeat n-kc 0.0))
     :w-approach (vec (repeat n-kc 0.0))
     :w-avoid (vec (repeat n-kc 0.0))}))

;; ---------------------------------------------------------------------------
;; # Forward pass
;; ---------------------------------------------------------------------------

(defn kc-input
  "Weighted PN input to every KC."
  [{:keys [kc-pns kc-g]} odor]
  (mapv (fn [pns gs]
          (loop [i 0 acc 0.0]
            (if (= i (count pns))
              acc
              (recur (inc i) (if (odor (pns i)) (+ acc (double (gs i))) acc)))))
        kc-pns kc-g))

(defn- k-winners
  "Indices (from `idxs`) whose input reaches the k-th largest input among them.
  Ties at the threshold all fire; zero input never fires."
  [inputs idxs sparsity]
  (when (seq idxs)
    (let [k (max 1 (Math/round (double (* sparsity (count idxs)))))
          threshold (max 1e-9 (nth (sort > (map inputs idxs)) (dec k)))]
      (filter #(>= (inputs %) threshold) idxs))))

(defn kc-code
  "The set of active KCs. Global feedback inhibition is modelled as
  k-winners-take-all within each KC class, k = sparsity * class size.
  Because tied KCs all fire, the code can be somewhat larger than k."
  [net odor]
  (let [inputs (kc-input net odor)
        sparsity (get-in net [:params :kc-sparsity])
        by-class (group-by (:kc-class net) (range (count inputs)))]
    (into (sorted-set)
          (mapcat #(k-winners inputs % sparsity))
          (vals by-class))))

(defn preference
  "The valence weights w of the active KCs, averaged so that it does not depend on
  how many KCs an odor recruits. Ranges over [-w-max, w-max], naive 0."
  [{:keys [w w-approach w-avoid params]} code]
  (cond
    (empty? code) 0.0
    (= :opponent (:readout params))
    (/ (reduce + (map #(- (w-approach %) (w-avoid %)) code)) (count code))
    :else
    (/ (reduce + (map w code)) (count code))))

(defn response-probability
  "Probability of a conditioned response (e.g. proboscis extension)."
  [net odor]
  (let [{:keys [beta bias]} (:params net)
        x (+ (* beta (preference net (kc-code net odor))) bias)]
    (/ 1.0 (+ 1.0 (Math/exp (- x))))))

;; ---------------------------------------------------------------------------
;; # Learning
;; ---------------------------------------------------------------------------
;;
;; Reinforcement r is :reward, :punish or nil (odor alone), with target
;; valence v = +1, -1, 0.
;;
;; KC -> EN, for the active KCs only, driven by the prediction error
;;   delta = v - preference(code)
;; (ASSUMPTION: the reinforcement neuron signals prediction error, including a
;; negative error when an expected reward is omitted. The bee's VUMmx1 neuron
;; can substitute for sucrose reward and responds to a learned odor, Hammer
;; 1993; a negative omission signal has not been shown for it):
;;   w <- clip(w + eta delta, -w-max, w-max)
;; An unreinforced odor that the animal expects to be rewarded has delta < 0
;; and is actively un-learned. This gives the extinction curve (as erasure:
;; the model shows no spontaneous recovery or savings, which bees do), and
;; together with the non-linear mixture code it is what solves negative
;; patterning.
;;
;; PN -> KC, on rewarded trials, for synapses onto active KCs only
;; (ASSUMPTION about the paper's 'simple supervised rule'):
;;   presynaptic PN active   : g <- min(g-max, g + alpha-plus)
;;   presynaptic PN inactive : g <- max(g-min, g - alpha-minus)
;; This tunes the KCs that coded a rewarded odor more tightly to that odor.

(def target-valence {:reward 1.0 :punish -1.0 nil 0.0})

(defn- valence [reinforcement]
  (if (contains? target-valence reinforcement)
    (target-valence reinforcement)
    (throw (ex-info (str "Unknown reinforcement " (pr-str reinforcement)
                         ", expected one of " (keys target-valence))
                    {:reinforcement reinforcement}))))

(defn- update-weights-at [ws code f]
  (persistent! (reduce (fn [ws j] (assoc! ws j (f (ws j)))) (transient ws) code)))

(defn- learn-opponent [net code reinforcement]
  (let [{:keys [eta w-max omission-signal?]} (:params net)
        delta (- (valence reinforcement) (preference net code))
        grow (fn [d] #(min w-max (+ % d)))]
    (cond
      (pos? delta) (update net :w-approach update-weights-at code (grow (* eta delta)))
      (and (neg? delta) (or omission-signal? (= reinforcement :punish)))
      (update net :w-avoid update-weights-at code (grow (* eta (- delta))))
      :else net)))

(defn pause
  "Let `n` units of time pass without odors: opponent weights decay."
  [net n]
  (let [{:keys [decay-approach decay-avoid]} (:params net)
        f (fn [d] (let [k (Math/pow (- 1.0 d) n)] (fn [ws] (mapv #(* k %) ws))))]
    (-> net
        (update :w-approach (f decay-approach))
        (update :w-avoid (f decay-avoid)))))

(defn- learn-kc-en [net code reinforcement]
  (let [{:keys [eta w-max]} (:params net)
        delta (- (valence reinforcement) (preference net code))
        step #(max (- w-max) (min w-max (+ % (* eta delta))))]
    (update net :w update-weights-at code step)))

(defn- learn-pn-kc [net odor code]
  (let [{:keys [alpha-plus alpha-minus g-min g-max]} (:params net)
        pns (:kc-pns net)
        tune (fn [gs j]
               (let [pj (pns j)]
                 (vec (map-indexed
                       (fn [i g]
                         (if (odor (pj i))
                           (min g-max (+ g alpha-plus))
                           (max g-min (- g alpha-minus))))
                       gs))))]
    (update net :kc-g
            (fn [kc-g]
              (persistent!
               (reduce (fn [acc j] (assoc! acc j (tune (acc j) j)))
                       (transient kc-g) code))))))

(defn learn
  "One conditioning trial: present `odor` with `reinforcement`, return the
  updated network."
  [net odor reinforcement]
  (let [code (kc-code net odor)
        net (if (= :opponent (get-in net [:params :readout]))
              (learn-opponent net code reinforcement)
              (learn-kc-en net code reinforcement))]
    (if (and (= reinforcement :reward) (get-in net [:params :pn-kc-plasticity?]))
      (learn-pn-kc net odor code)
      net)))

;; ---------------------------------------------------------------------------
;; # Experiments
;; ---------------------------------------------------------------------------
;;
;; A protocol is a sequence of trials [stimulus-key reinforcement]. A trial
;; records the response probability *before* learning, like the first seconds
;; of a real conditioning trial where the animal answers before the reward.
;; Results are averaged over independently wired "bees".

(defn run-protocol
  "Run trials on one network. Returns {:net final-net :trials [...]}.
  A trial [:pause n] lets n units of time pass (see `pause`) and records nothing."
  [net stimuli trials]
  (reduce (fn [{:keys [net] :as acc} [k reinforcement]]
            (if (= k :pause)
             (assoc acc :net (pause net reinforcement))
             (let [odor (or (stimuli k)
                           (throw (ex-info (str "No stimulus " (pr-str k)) {:stimulus k :known (keys stimuli)})))
                  p (response-probability net odor)]
              (-> acc
                  (assoc :net (learn net odor reinforcement))
                  (update :trials conj {:stimulus k :reinforcement reinforcement :p p})))))
          {:net net :trials []}
          trials))

(defn- mean [xs] (/ (reduce + xs) (count xs)))

(defn- curves
  "Per stimulus, the mean response probability at each of its presentations."
  [runs]
  (let [per-run (map (fn [{:keys [trials]}]
                       (update-vals (group-by :stimulus trials) #(mapv :p %)))
                     runs)]
    (into (sorted-map)
          (for [k (keys (first per-run))]
            [k (apply mapv (fn [& ps] (mean ps)) (map #(% k) per-run))]))))

(defn- trial-indices
  "Per stimulus, the (1-based) trial numbers at which it was presented. Every
  bee runs the same protocol, so one run is enough."
  [{:keys [trials]}]
  (update-vals (group-by :stimulus (map-indexed #(assoc %2 :trial (inc %1)) trials))
               #(mapv :trial %)))

(defn- tests
  "Per test stimulus, the mean response probability after training."
  [runs stimuli-per-run test-keys]
  (into (sorted-map)
        (for [k test-keys]
          [k (mean (map (fn [{:keys [net]} stimuli]
                          (response-probability
                           net (or (stimuli k)
                                   (throw (ex-info (str "No test stimulus " (pr-str k))
                                                   {:stimulus k :known (keys stimuli)})))))
                        runs stimuli-per-run))])))


(defn experiment
  "Run `trials` on `n-bees` independent networks.

  `make-stimuli` is (fn [rng params] {key odor}), called once per bee so that
  every bee smells its own random odors. `params` is merged over
  `default-params`. Returns
  {:curves       {stimulus [p per presentation of that stimulus]}
   :trial-curves {stimulus [[trial-number p] ...]}  ;; shared time axis
   :test         {stimulus p after the last trial}}."
  [{:keys [params n-bees seed make-stimuli trials test-keys]
    :or {n-bees 20 seed 1}}]
  (when-not (pos-int? n-bees)
    (throw (ex-info "n-bees must be a positive integer" {:n-bees n-bees})))
  (let [params (merge default-params params)
        setups (for [b (range n-bees)]
                 (let [r (rng (+ seed (* 7919 b)))]
                   {:net (network r params) :stimuli (make-stimuli r params)}))
        runs (mapv (fn [{:keys [net stimuli]}] (run-protocol net stimuli trials)) setups)]
    {:curves (curves runs)
     :trial-curves (let [idx (trial-indices (first runs))]
                     (into (sorted-map)
                           (for [[k ps] (curves runs)] [k (mapv vector (idx k) ps)])))
     :test (tests runs (map :stimuli setups) (or test-keys (keys (:stimuli (first setups)))))}))

;; ## Absolute conditioning: A+ repeatedly, then test A and a novel odor N

(defn absolute-conditioning [& {:keys [n-trials] :or {n-trials 6} :as opts}]
  (experiment
   (merge {:make-stimuli (fn [r p] {:A (random-odor r p) :N (random-odor r p)})
           :trials (repeat n-trials [:A :reward])}
          opts)))

;; ## Differential conditioning: A+ and B- interleaved

(defn differential-conditioning [& {:keys [n-blocks] :or {n-blocks 8} :as opts}]
  (experiment
   (merge {:make-stimuli (fn [r p] (let [a (random-odor r p)]
                                     ;; B is similar to A, which makes the task hard
                                     {:A a :B (odor-variant r a 0.5 p)}))
           :trials (apply concat (repeat n-blocks [[:A :reward] [:B nil]]))}
          opts)))

;; ## Extinction: A+ then A alone

(defn extinction [& {:keys [n-acquisition n-extinction]
                     :or {n-acquisition 6 n-extinction 10} :as opts}]
  (experiment
   (merge {:make-stimuli (fn [r p] {:A (random-odor r p)})
           :trials (concat (repeat n-acquisition [:A :reward])
                           (repeat n-extinction [:A nil]))}
          opts)))

;; ## Generalization: train A+, test odors with decreasing PN overlap with A
;;
;; The gradient falls off faster in the KC layer than in the PN layer:
;; sparsening decorrelates similar inputs (pattern separation).

(def generalization-overlaps [1.0 0.8 0.6 0.4 0.2 0.0])

(defn generalization [& {:keys [n-trials] :or {n-trials 6} :as opts}]
  (experiment
   (merge {:make-stimuli (fn [r p]
                           (let [a (random-odor r p)]
                             (into {:A a}
                                   (for [q generalization-overlaps]
                                     [q (odor-variant r a q p)]))))
           :trials (repeat n-trials [:A :reward])
           :test-keys generalization-overlaps}
          opts)))

;; ## Patterning
;;
;; Positive patterning: A-, B-, AB+.  Negative patterning: A+, B+, AB-.
;; A purely elemental learner (the response to AB is a sum of the responses to
;; A and B) cannot solve negative patterning. The KC layer can, because
;; global inhibition keeps the code size fixed: AB keeps only part of the
;; codes of A and of B, and ~25% of its KCs are in neither (see
;; `mean-mixture-code-novelty`). The mixture is a configural pattern of its own, and
;; a linear readout of the KCs separates it from its elements.

(defn patterning-stimuli
  "A, B and their mixture AB. B is an independent random odor (sharing ~1 PN
  with A by chance), or shares round(overlap * |A|) PNs with A when given."
  ([r p] (patterning-stimuli r p nil))
  ([r p overlap]
   (let [a (random-odor r p)
         b (if overlap (odor-variant r a overlap p) (random-odor r p))]
     {:A a :B b :AB (mixture a b)})))

;; Each block interleaves the trials so that the test after the last trial is
;; not taken right after two mixture trials in a row (a trough in negative,
;; a peak in positive patterning).

(defn negative-patterning [& {:keys [n-blocks] :or {n-blocks 15} :as opts}]
  (experiment
   (merge {:make-stimuli patterning-stimuli
           :trials (apply concat (repeat n-blocks [[:AB nil] [:A :reward] [:AB nil] [:B :reward]]))}
          opts)))

(defn positive-patterning [& {:keys [n-blocks] :or {n-blocks 15} :as opts}]
  (experiment
   (merge {:make-stimuli patterning-stimuli
           :trials (apply concat (repeat n-blocks [[:AB :reward] [:A nil] [:AB :reward] [:B nil]]))}
          opts)))

(defn pn-kc-plasticity-effect
  "Final test responses of both patterning tasks after `n-blocks`, with fixed
  and with reward-gated PN-KC weights. Other opts go to the experiments."
  [& {:keys [n-blocks params] :or {n-blocks 40} :as opts}]
  (into (sorted-map)
        (for [plastic? [false true]
              [task f] [[:negative negative-patterning] [:positive positive-patterning]]]
          [[task (if plastic? :plastic :fixed)]
           (:test (f (assoc opts
                            :n-blocks n-blocks
                            :params (assoc params :pn-kc-plasticity? plastic?))))])))

;; ---------------------------------------------------------------------------
;; # The KC layer as a hypervector encoder
;; ---------------------------------------------------------------------------

(defn chance-corrected
  "Overlap rescaled so that 0 is the overlap of two random patterns with
  `chance` overlap and 1 is identity: (o - chance) / (1 - chance)."
  [o chance]
  (/ (- o chance) (- 1.0 chance)))

(defn code-overlap-curve
  "For PN overlaps q, the mean overlap of the KC codes of an odor and a variant
  with PN overlap q. Compare with `chance-corrected`: random odors overlap by
  ~odor-pn-count / n-pn, their KC codes by roughly kc-sparsity (measured
  ~0.08 with the defaults: high-fan-in KCs win more often). Correcting with
  kc-sparsity overstates the KC overlap slightly, so the comparison is
  conservative. With the defaults
  the corrected KC overlap is below the corrected PN overlap: similar odors
  get more distinct codes (pattern separation)."
  [& {:keys [params n-bees seed overlaps]
      :or {n-bees 20 seed 1 overlaps generalization-overlaps}}]
  (let [params (merge default-params params)]
   (into (sorted-map)
        (for [q overlaps]
          [q (mean (for [b (range n-bees)]
                     (let [r (rng (+ seed (* 7919 b)))
                           net (network r params)
                           a (random-odor r params)
                           v (odor-variant r a q params)]
                       (odor-overlap (kc-code net a) (kc-code net v)))))]))))

(defn mixture-code-novelty
  "Fraction of the KC code for A+B that is in neither the code for A nor the
  code for B: the configural part of the mixture representation."
  [net a b]
  (let [ca (kc-code net a)
        cb (kc-code net b)
        cab (kc-code net (mixture a b))]
    (/ (count (remove #(or (ca %) (cb %)) cab))
       (double (max 1 (count cab))))))

(defn mean-mixture-code-novelty
  "`mixture-code-novelty` averaged over bees, on the patterning stimuli."
  [& {:keys [params n-bees seed] :or {n-bees 20 seed 1}}]
  (let [params (merge default-params params)]
    (mean (for [b (range n-bees)]
            (let [r (rng (+ seed (* 7919 b)))
                  net (network r params)
                  {:keys [A B]} (patterning-stimuli r params)]
              (mixture-code-novelty net A B))))))

;; ---------------------------------------------------------------------------
;; # Mushroom body vs Sparse Distributed Memory (Kanerva 1988)
;; ---------------------------------------------------------------------------
;;
;;   Mushroom body                     | SDM
;;   ----------------------------------+------------------------------------
;;   PN activity pattern               | address (input) register
;;   KC                                | hard location
;;   PN -> KC wiring (random)          | the hard location's address
;;   PN -> KC weighted sum             | similarity of input to that address
;;   global inhibition, top k%         | activation radius (here: fixed count
;;                                     |   instead of fixed Hamming distance)
;;   KC code                           | the set of selected hard locations
;;   KC -> EN weights                  | counters of the hard locations
;;   EN = mean over active KCs         | read: sum of the selected counters
;;   error-driven KC->EN change        | write: add data to selected counters
;;   PN -> KC plasticity               | moving hard-location addresses toward
;;                                     |   frequent inputs (no plain-SDM analogue;
;;                                     |   cf. competitive learning)
;;
;; Differences worth noting:
;; - SDM's word is a long vector; the MB writes a scalar valence per output
;;   neuron (word size = number of ENs, here 1).
;; - SDM writes add the data blindly and without bound; the MB writes the
;;   prediction error (a delta rule) into bounded weights. Storing what is
;;   already known changes nothing, and unrewarded odors can be un-learned,
;;   which plain SDM cannot express.
;; - k-winners keeps the number of active locations constant whatever the
;;   input strength, which SDM's fixed radius does not. This is also what makes
;;   mixtures non-linear (see `mixture-code-novelty`).
;;
;; Braitenberg V (1978) Cell assemblies in the cerebral cortex. In: Heim R,
;; Palm G (eds) Theoretical approaches to complex systems. Lecture notes in
;; biomathematics 21, Springer, Berlin, pp 171-188.

(comment
  (absolute-conditioning)
  (differential-conditioning)
  (extinction)
  (generalization)
  (code-overlap-curve)
  (negative-patterning)
  (positive-patterning)
  (pn-kc-plasticity-effect)
  (mean-mixture-code-novelty))
