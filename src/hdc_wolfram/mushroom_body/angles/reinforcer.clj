(ns hdc-wolfram.mushroom-body.angles.reinforcer
  "Angle B: a learned reinforcer. The reward neuron (VUMmx1) is also driven by
  the learned output, so a learned odor can act as a reinforcer.

  Per element of a trial the reinforcer is
    R = min(1, v-US + gamma * drive),  delta = R - preference(code)
  with
    B1 (self drive)      drive includes max(0, preference of the element itself)
    B2 (successor drive) in a sequential trial [[:B :A] r], the non-final
                         element B gets max(0, preference of A) as drive
  Delta readout only (one signed weight per KC). `olf_learning.clj` is untouched;
  the pure functions of `mb` (network, kc-code, preference, ...) are reused.

  A trial is [stimulus reinforcement] where stimulus is a key or a vector of
  keys (a sequence, presented in order, reinforcement after the last)."
  (:require
   [hdc-wolfram.mushroom-body.olf-learning :as mb]))

(defn- mean [xs] (/ (reduce + xs) (double (count xs))))

(def variants
  "Which drives are on."
  {:b2 {:successor-drive? true :self-drive? false}
   :b1 {:successor-drive? false :self-drive? true}
   :full {:successor-drive? true :self-drive? true}
   :none {:successor-drive? false :self-drive? false}})

;; ASSUMPTION: R saturates at 1, the valence scale.
(defn reinforcer
  [gamma v-us drive]
  (min 1.0 (+ v-us (* gamma drive))))

(defn- step-weights
  [net code r]
  (let [{:keys [eta w-max]} (:params net)
        delta (- r (mb/preference net code))
        step #(max (- w-max) (min w-max (+ % (* eta delta))))]
    (update net :w (fn [ws]
                     (persistent! (reduce (fn [ws j] (assoc! ws j (step (ws j))))
                                          (transient ws) code))))))

(defn trial-step
  "One trial on `net`. `stimuli-seq` is the odors in presentation order,
  `us` is :reward, :punish or nil. Preferences used for the learned drive are
  read from the network at the start of the trial."
  [net stimuli-seq us {:keys [gamma successor-drive? self-drive?]}]
  (let [codes (mapv #(mb/kc-code net %) stimuli-seq)
        prefs (mapv #(max 0.0 (mb/preference net %)) codes)
        n (count codes)]
    (reduce (fn [net i]
              (let [last? (= i (dec n))
                    v-us (if last? (mb/target-valence us) 0.0)
                    drive (+ (if self-drive? (prefs i) 0.0)
                             (if (and successor-drive? (not last?)) (prefs (inc i)) 0.0))]
                (step-weights net (codes i) (reinforcer gamma v-us drive))))
            net (range n))))

(defn- elements [stimulus] (if (vector? stimulus) stimulus [stimulus]))

(defn run-bee
  "Run `trials` on one network. After every trial (and before the first) the
  response probability of every `probe-keys` stimulus is recorded without
  learning. Returns {:net .. :probes [{key p} ..]} with one entry per trial
  plus the initial one."
  [net stimuli trials probe-keys drive-params]
  (let [probe #(into {} (for [k probe-keys] [k (mb/response-probability % (stimuli k))]))]
    (reduce (fn [{:keys [net] :as acc} [stim us]]
              (let [net (trial-step net (mapv stimuli (elements stim)) us drive-params)]
                (-> acc (assoc :net net) (update :probes conj (probe net)))))
            {:net net :probes [(probe net)]}
            trials)))

(defn experiment
  "Mean over `n-bees` independently wired bees. Returns
  {:curves {key [mean p after trial 0, 1, ..]} :final {key p}}."
  [{:keys [params n-bees seed make-stimuli trials probe-keys variant gamma]
    :or {n-bees 20 seed 1 variant :full gamma 0.0}}]
  (let [params (merge mb/default-params params)
        drive-params (assoc (variants variant) :gamma gamma)
        runs (for [b (range n-bees)]
               (let [r (mb/rng (+ seed (* 7919 b)))
                     net (mb/network r params)
                     stimuli (make-stimuli r params)]
                 (:probes (run-bee net stimuli trials probe-keys drive-params))))
        curves (into {} (for [k probe-keys]
                          [k (apply mapv (fn [& ps] (mean ps)) (map #(mapv k %) runs))]))]
    {:curves curves
     :final (update-vals curves peek)}))

;; ---------------------------------------------------------------------------
;; # Second-order conditioning
;; ---------------------------------------------------------------------------

(defn- ab-stimuli [r p]
  (let [a (mb/random-odor r p) b (mb/random-odor r p)]
    {:A a :B b :BA (mb/mixture a b)}))

(def second-order-protocols
  {:paired (concat (repeat 6 [:A :reward]) (repeat 6 [[:B :A] nil]))
   :unpaired (concat (repeat 6 [:A :reward]) (take 12 (cycle [[:B nil] [:A nil]])))
   :simultaneous (concat (repeat 6 [:A :reward]) (repeat 6 [:BA nil]))
   ;; B->A with A never rewarded: B should stay at baseline
   :no-first-order (concat (repeat 6 [:N nil]) (repeat 6 [[:B :A] nil]))})

(defn second-order
  "Second-order conditioning for one protocol, variant and gamma. Returns
  {:B-final :B-peak :A-final :B-curve} where the curves cover phase 2 only."
  [protocol variant gamma & {:as opts}]
  (let [res (experiment (merge {:make-stimuli (fn [r p] (assoc (ab-stimuli r p) :N (mb/random-odor r p)))
                                :trials (second-order-protocols protocol)
                                :probe-keys [:A :B]
                                :variant variant :gamma gamma}
                               opts))
        b (drop 6 (get-in res [:curves :B]))]
    {:B-final (peek (vec b))
     :B-peak (apply max b)
     :A-final (get-in res [:final :A])
     :B-curve (vec b)}))

(defn second-order-table
  "For each gamma: paired, unpaired and simultaneous B test response."
  [variant gammas & {:as opts}]
  (vec (for [g gammas]
         (let [p (apply second-order :paired variant g (mapcat identity opts))
               u (apply second-order :unpaired variant g (mapcat identity opts))
               s (apply second-order :simultaneous variant g (mapcat identity opts))]
           {:gamma g
            :B-paired (:B-final p) :B-peak (:B-peak p) :A-after-paired (:A-final p)
            :B-unpaired (:B-final u)
            :B-simultaneous (:B-final s)
            :difference (- (:B-final p) (:B-final u))}))))

;; ---------------------------------------------------------------------------
;; # Do the other phenomena survive?
;; ---------------------------------------------------------------------------

(defn- patterning-trials [task n-blocks]
  (let [[ab-r el-r] (if (= task :negative) [nil :reward] [:reward nil])]
    (apply concat (repeat n-blocks [[:AB ab-r] [:A el-r] [:AB ab-r] [:B el-r]]))))

(defn survival
  "Extinction, differential conditioning, both patterning tasks, absolute
  conditioning, for one variant and gamma."
  [variant gamma & {:as opts}]
  (let [run (fn [stim trials keys]
              (:final (experiment (merge {:make-stimuli stim :trials trials :probe-keys keys
                                          :variant variant :gamma gamma}
                                         opts))))
        single (fn [r p] {:A (mb/random-odor r p)})
        acq (run single (repeat 6 [:A :reward]) [:A])
        ext (run single (concat (repeat 6 [:A :reward]) (repeat 10 [:A nil])) [:A])
        diff (run (fn [r p] (let [a (mb/random-odor r p)] {:A a :B (mb/odor-variant r a 0.5 p)}))
                  (apply concat (repeat 8 [[:A :reward] [:B nil]])) [:A :B])
        neg (run mb/patterning-stimuli (patterning-trials :negative 15) [:A :B :AB])
        pos (run mb/patterning-stimuli (patterning-trials :positive 15) [:A :B :AB])]
    {:gamma gamma
     :acquisition-A (:A acq)
     :extinction-A (:A ext)
     :differential-A-minus-B (- (:A diff) (:B diff))
     :negative-discrimination (- (/ (+ (:A neg) (:B neg)) 2) (:AB neg))
     :positive-discrimination (- (:AB pos) (/ (+ (:A pos) (:B pos)) 2))}))

(defn survival-table [variant gammas & {:as opts}]
  (vec (for [g gammas] (apply survival variant g (mapcat identity opts)))))

(defn headline
  "Second-order and survival tables for seeds 1, 2, 3."
  [gammas]
  (into {}
        (for [[variant] [[:b2] [:b1] [:full]]]
          [variant {:second-order (into {} (for [s [1 2 3]] [s (second-order-table variant gammas :seed s)]))
                    :survival (into {} (for [s [1 2 3]] [s (survival-table variant gammas :seed s)]))}])))

(comment
  (second-order-table :b2 [0 0.5 1.0])
  (survival-table :full [0 0.5]))
