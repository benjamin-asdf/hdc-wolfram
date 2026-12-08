(ns hdc-wolfram.mushroom-body.angles.timescales
  "Angle D: multi-timescale (fast + slow, cascade-style) EN+ and EN- traces.

  Every KC-EN weight of the opponent readout is split into a fast and a slow
  trace (`:fast-approach`, `:slow-approach`, `:fast-avoid`, `:slow-avoid`).
  Learning (delta rule, as `mb/learn-opponent`) writes into the fast trace.
  During a pause the fast trace decays at `:decay-fast-*`; a fraction
  `:transfer-*` of what it loses moves into the slow trace (the rest is
  forgotten); the slow trace decays at `:decay-slow`. Readout = fast + slow.
  This is a two-level, one-directional reading of the cascade idea of Benna &
  Fusi 2016 (Nat Neurosci 19:1697), not their full model.

  The network, odors and KC code are reused from
  `hdc-wolfram.mushroom-body.olf-learning` (alias mb), which is not modified.
  Without pauses this model equals mb's `:opponent` readout."
  (:require
   [hdc-wolfram.mushroom-body.olf-learning :as mb]))

(def default-params
  (merge mb/default-params
         {:readout :opponent
          ;; ASSUMPTION: the fast rates are the rates mb's opponent variant used
          ;; (`:opponent-fast-avoid-decay`), so transfer 0 reproduces it.
          :decay-fast-approach 0.01
          :decay-fast-avoid 0.15
          ;; ASSUMPTION: share of the lost fast trace that is consolidated.
          :transfer-approach 0.0
          :transfer-avoid 0.0
          :decay-slow 0.0}))

(defn- mean [xs] (/ (reduce + xs) (double (count xs))))

;; ---------------------------------------------------------------------------
;; # Network, forward pass, learning, pause
;; ---------------------------------------------------------------------------

(defn network
  "A naive mushroom body (mb/network) with four zero trace vectors."
  [r params]
  (let [params (merge default-params params)
        net (mb/network r params)
        zeros (vec (repeat (:n-kc params) 0.0))]
    (assoc net
           :params params
           :fast-approach zeros :slow-approach zeros
           :fast-avoid zeros :slow-avoid zeros)))

(defn preference
  "Mean over the active KCs of (EN+ fast + slow) - (EN- fast + slow)."
  [{:keys [fast-approach slow-approach fast-avoid slow-avoid]} code]
  (if (empty? code)
    0.0
    (/ (reduce + (map #(- (+ (fast-approach %) (slow-approach %))
                          (+ (fast-avoid %) (slow-avoid %)))
                      code))
       (count code))))

(defn response-probability
  "P(response) for an odor whose KC code is `code`."
  [net code]
  (let [{:keys [beta bias]} (:params net)
        x (+ (* beta (preference net code)) bias)]
    (/ 1.0 (+ 1.0 (Math/exp (- x))))))

(defn- update-at [ws code f]
  (persistent! (reduce (fn [ws j] (assoc! ws j (f (ws j)))) (transient ws) code)))

(defn learn
  "One trial with reinforcement :reward, :punish or nil. Writes into the fast
  traces only, driven by the prediction error of the summed readout."
  [net code reinforcement]
  (let [{:keys [eta w-max omission-signal?]} (:params net)
        delta (- (mb/target-valence reinforcement) (preference net code))
        grow (fn [d] #(min w-max (+ % d)))]
    (cond
      (pos? delta) (update net :fast-approach update-at code (grow (* eta delta)))
      (and (neg? delta) (or omission-signal? (= reinforcement :punish)))
      (update net :fast-avoid update-at code (grow (* eta (- delta))))
      :else net)))

(defn- advance
  "Closed form of n pause steps for one fast/slow pair of vectors. Per step:
  fast' = a fast (a = 1 - decay-fast); slow' = b slow + transfer * decay-fast * fast
  (b = 1 - decay-slow)."
  [fast slow n decay-fast transfer decay-slow]
  (let [a (- 1.0 decay-fast)
        b (- 1.0 decay-slow)
        an (Math/pow a n)
        bn (Math/pow b n)
        ;; sum_{i<n} a^i b^(n-1-i), the weight of the fast trace in the slow one
        geo (if (< (Math/abs (- a b)) 1e-12)
              (* n (Math/pow a (max 0 (dec n))))
              (/ (- bn an) (- b a)))
        gain (* transfer decay-fast geo)]
    [(mapv #(* an %) fast)
     (mapv (fn [s f] (+ (* bn s) (* gain f))) slow fast)]))

(defn pause
  "Let `n` units of time pass without odors."
  [net n]
  (let [{:keys [decay-fast-approach decay-fast-avoid decay-slow
                transfer-approach transfer-avoid]} (:params net)
        [fa sa] (advance (:fast-approach net) (:slow-approach net) n
                         decay-fast-approach transfer-approach decay-slow)
        [fv sv] (advance (:fast-avoid net) (:slow-avoid net) n
                         decay-fast-avoid transfer-avoid decay-slow)]
    (assoc net :fast-approach fa :slow-approach sa :fast-avoid fv :slow-avoid sv)))

;; ---------------------------------------------------------------------------
;; # Bees: a network with its odors and their (fixed) KC codes
;; ---------------------------------------------------------------------------

(defn bees
  "`n-bees` setups {:net :stimuli :codes}, seeded like mb/experiment.
  `make-stimuli` is (fn [rng params] {key odor}). The KC code of an odor does
  not change (no PN-KC plasticity), so it is computed once. The setups can be
  reused for any dynamics parameters via `with-params`."
  [make-stimuli & {:keys [n-bees seed] :or {n-bees 20 seed 1}}]
  (vec (for [b (range n-bees)]
         (let [r (mb/rng (+ seed (* 7919 b)))
               net (network r {})
               stimuli (make-stimuli r (:params net))]
           {:net net
            :stimuli stimuli
            :codes (update-vals stimuli #(mb/kc-code net %))}))))

(defn with-params
  "The same bees with dynamics parameters `params` merged over the defaults."
  [bee-setups params]
  (mapv (fn [bee] (assoc-in bee [:net :params] (merge default-params params))) bee-setups))

(defn run-protocol
  "Trials [stimulus-key reinforcement] or [:pause n] on one bee. Returns
  {:net :trials [{:stimulus :p ...}]}, p recorded before learning."
  [{:keys [net codes]} trials]
  (reduce (fn [{:keys [net] :as acc} [k x]]
            (if (= k :pause)
              (assoc acc :net (pause net x))
              (let [code (or (codes k) (throw (ex-info "No stimulus" {:stimulus k})))]
                (-> acc
                    (assoc :net (learn net code x))
                    (update :trials conj {:stimulus k :reinforcement x
                                          :p (response-probability net code)})))))
          {:net net :trials []}
          trials))

(defn- probability-of [bee net k] (response-probability net (get-in bee [:codes k])))

;; ---------------------------------------------------------------------------
;; # Single-odor stimuli
;; ---------------------------------------------------------------------------

(defn single-odor-stimuli [r p] {:A (mb/random-odor r p)})

(defn single-odor-bees [& opts] (apply bees single-odor-stimuli opts))

;; ---------------------------------------------------------------------------
;; # Measurements on single-odor bees
;; ---------------------------------------------------------------------------

(def pauses [0 1 3 10 30 100 300])

(defn recovery
  "Acquisition A+ x6, extinction A x10, then for each pause the response to A.
  Also the response on trial 2 of the first acquisition, and on trial 2 of
  reacquisition (2 reward trials) after pauses 10 and 100 (savings)."
  [single-bees]
  (let [runs (for [bee single-bees]
               (let [acq (run-protocol bee (repeat 6 [:A :reward]))
                     ext (run-protocol (assoc bee :net (:net acq)) (repeat 10 [:A nil]))
                     net (:net ext)
                     reacq (fn [n] (:p (second (:trials (run-protocol (assoc bee :net (pause net n))
                                                                      [[:A :reward] [:A :reward]])))))]
                 {:acq-2 (:p (second (:trials acq)))
                  :end-acquisition (probability-of bee (:net acq) :A)
                  :after-extinction (probability-of bee net :A)
                  :after-pause (mapv #(probability-of bee (pause net %) :A) pauses)
                  :reacq-2 {10 (reacq 10) 100 (reacq 100)}}))
        after (apply mapv (fn [& ps] (mean ps)) (map :after-pause runs))]
    {:acq-2 (mean (map :acq-2 runs))
     :end-acquisition (mean (map :end-acquisition runs))
     :after-extinction (mean (map :after-extinction runs))
     :after-pause (zipmap pauses after)
     :reacq-2 {10 (mean (map #(get-in % [:reacq-2 10]) runs))
               100 (mean (map #(get-in % [:reacq-2 100]) runs))}}))

(defn forgetting
  "Acquisition A+ x6 (no extinction), then the response to A after each pause."
  [single-bees]
  (let [runs (for [bee single-bees]
               (let [net (:net (run-protocol bee (repeat 6 [:A :reward])))]
                 (mapv #(probability-of bee (pause net %) :A) pauses)))]
    (zipmap pauses (apply mapv (fn [& ps] (mean ps)) runs))))

(defn spacing
  "6 rewarded A trials, massed (no pause) or spaced (pause `gap` between
  trials), tested after retention pauses 0 and 100. Returns
  {:massed {0 p 100 p} :spaced {0 p 100 p} :advantage {0 d 100 d}}."
  [single-bees gap]
  (let [massed (repeat 6 [:A :reward])
        spaced (butlast (interleave (repeat 6 [:A :reward]) (repeat [:pause gap])))
        at (fn [trials]
             (let [runs (for [bee single-bees]
                          (let [net (:net (run-protocol bee trials))]
                            [(probability-of bee net :A)
                             (probability-of bee (pause net 100) :A)]))]
               {0 (mean (map first runs)) 100 (mean (map second runs))}))
        m (at massed)
        s (at spaced)]
    {:massed m :spaced s
     :advantage {0 (- (s 0) (m 0)) 100 (- (s 100) (m 100))}}))

;; ---------------------------------------------------------------------------
;; # Basic tasks (no pauses, or `iti` units between trials)
;; ---------------------------------------------------------------------------

(defn- with-iti [trials iti]
  (if (pos? iti) (mapcat (fn [t] [t [:pause iti]]) trials) trials))

(defn- test-responses
  "Mean response after the trials, per test key."
  [bee-setups trials test-keys]
  (let [runs (for [bee bee-setups]
               (let [net (:net (run-protocol bee trials))]
                 (into {} (for [k test-keys] [k (probability-of bee net k)]))))]
    (into (sorted-map) (for [k test-keys] [k (mean (map #(% k) runs))]))))

(defn basic-tasks
  "Extinction, differential conditioning and both patterning tasks, as in
  mb/extinction etc., for `params`, with `iti` pause units between trials.
  Returns final test responses plus the summary the tasks ask for."
  [params & {:keys [n-bees seed iti] :or {n-bees 20 seed 1 iti 0}}]
  (let [ext-bees (with-params (single-odor-bees :n-bees n-bees :seed seed) params)
        diff-bees (with-params
                    (bees (fn [r p] (let [a (mb/random-odor r p)]
                                      {:A a :B (mb/odor-variant r a 0.5 p)}))
                          :n-bees n-bees :seed seed)
                    params)
        pat-bees (with-params (bees mb/patterning-stimuli :n-bees n-bees :seed seed) params)
        neg (test-responses pat-bees
                            (with-iti (apply concat (repeat 15 [[:AB nil] [:A :reward] [:AB nil] [:B :reward]])) iti)
                            [:A :B :AB])
        pos (test-responses pat-bees
                            (with-iti (apply concat (repeat 15 [[:AB :reward] [:A nil] [:AB :reward] [:B nil]])) iti)
                            [:A :B :AB])]
    {:extinction (test-responses ext-bees
                                 (with-iti (concat (repeat 6 [:A :reward]) (repeat 10 [:A nil])) iti)
                                 [:A])
     :differential (test-responses diff-bees
                                   (with-iti (apply concat (repeat 8 [[:A :reward] [:B nil]])) iti)
                                   [:A :B])
     :negative-patterning (assoc neg :discrimination (- (/ (+ (:A neg) (:B neg)) 2) (:AB neg)))
     :positive-patterning (assoc pos :discrimination (- (:AB pos) (/ (+ (:A pos) (:B pos)) 2)))}))

;; ---------------------------------------------------------------------------
;; # Grid and criteria
;; ---------------------------------------------------------------------------
;;
;; Criteria, fixed before running (see the result note):
;;   partial recovery: p(300) >= p(after extinction) + 0.15 and
;;                     p(300) <= p(end of acquisition) - 0.15
;;   spacing advantage (gap 10): spaced - massed >= 0.05 at retention 100 and
;;                     <= 0.02 at retention 0

(defn partial-recovery? [{:keys [after-pause after-extinction end-acquisition]}]
  (let [p300 (after-pause 300)]
    (and (>= p300 (+ after-extinction 0.15))
         (<= p300 (- end-acquisition 0.15)))))

(defn spacing-advantage? [{:keys [advantage]}]
  (and (>= (advantage 100) 0.05) (<= (advantage 0) 0.02)))

(defn setting-params
  [{:keys [transfer ratio decay-fast-approach decay-slow]}]
  {:transfer-approach transfer
   :transfer-avoid (* ratio transfer)
   :decay-fast-approach decay-fast-approach
   :decay-slow decay-slow})

(def grid-axes
  {:transfer [0.0 0.05 0.1 0.2 0.4 0.8]
   :ratio [0.25 0.5 1.0]
   :decay-fast-approach [0.01 0.03]
   :decay-slow [0.0 0.003]})

(defn grid
  "One row per grid setting (seed 1 by default): recovery curve, forgetting,
  spacing for gap 10 and 30, and the two criteria. The whole grid is returned."
  [& {:keys [n-bees seed] :or {n-bees 20 seed 1}}]
  (let [base (single-odor-bees :n-bees n-bees :seed seed)]
    (vec (for [transfer (:transfer grid-axes)
               ratio (:ratio grid-axes)
               dfa (:decay-fast-approach grid-axes)
               ds (:decay-slow grid-axes)
               ;; ratio is irrelevant at transfer 0: keep a single row
               :when (or (pos? transfer) (= ratio 1.0))]
           (let [setting {:transfer transfer :ratio ratio :decay-fast-approach dfa :decay-slow ds}
                 bs (with-params base (setting-params setting))
                 rec (recovery bs)
                 sp10 (spacing bs 10)
                 sp30 (spacing bs 30)]
             (assoc setting
                    :recovery rec
                    :forgetting (forgetting bs)
                    :spacing-10 sp10
                    :spacing-30 sp30
                    :partial-recovery? (partial-recovery? rec)
                    :spacing-advantage? (spacing-advantage? sp10)
                    :both? (and (partial-recovery? rec) (spacing-advantage? sp10))))))))

(defn headline
  "Recovery, forgetting, spacing and basic tasks for one setting over seeds."
  [setting & {:keys [seeds n-bees] :or {seeds [1 2 3] n-bees 20}}]
  (vec (for [seed seeds]
         (let [bs (with-params (single-odor-bees :n-bees n-bees :seed seed) (setting-params setting))]
           {:seed seed
            :recovery (recovery bs)
            :forgetting (forgetting bs)
            :spacing-10 (spacing bs 10)
            :spacing-30 (spacing bs 30)
            :tasks (basic-tasks (setting-params setting) :n-bees n-bees :seed seed)}))))
