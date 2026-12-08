(ns hdc-wolfram.mushroom-body.olf-questions
  "Experiments on the open questions of the mushroom body model
  (`hdc-wolfram.mushroom-body.olf-learning`):

  1. How does patterning difficulty depend on how much A and B share, and on
     KC sparsity?
  2. Antennal lobe mixture suppression: more or fewer mixture-only KCs?
  3. How many odor-valence pairs does the KC code hold, as a function of
     sparsity? Does capacity * sparsity stay constant, as in SDM?
  4. What is the smallest change that gives spontaneous recovery after
     extinction?
  5. Does unlearning need an omission signal?

  All results are means over independently wired bees, deterministic per seed."
  (:require
   [hdc-wolfram.mushroom-body.olf-learning :as mb]))

(defn- mean [xs] (/ (reduce + xs) (double (count xs))))

(defn- shuffle-with [^java.util.Random r coll]
  (let [al (java.util.ArrayList. ^java.util.Collection coll)]
    (java.util.Collections/shuffle al r)
    (vec al)))

(defn- bee-rngs [n-bees seed] (for [b (range n-bees)] (mb/rng (+ seed (* 7919 b)))))

;; ---------------------------------------------------------------------------
;; # Patterning measures
;; ---------------------------------------------------------------------------

(defn discrimination-per-block
  "Per block, the discrimination the task asks for: negative patterning
  mean(A, B) - AB, positive patterning AB - mean(A, B). Uses the response
  before learning on each trial; AB is presented twice per block."
  [task {:keys [curves]}]
  (let [ab (map mean (partition 2 (:AB curves)))
        el (map (fn [a b] (/ (+ a b) 2.0)) (:A curves) (:B curves))]
    (mapv (if (= task :negative) - #(- %2 %1)) el ab)))

(defn blocks-to-criterion
  "First block (1-based) whose discrimination reaches `criterion`, or nil."
  [discrimination criterion]
  (some (fn [[i d]] (when (>= d criterion) (inc i))) (map-indexed vector discrimination)))

(defn- patterning-summary [task result]
  (let [d (discrimination-per-block task result)
        {:keys [A B AB]} (:test result)]
    {:final (if (= task :negative) (- (/ (+ A B) 2) AB) (- AB (/ (+ A B) 2)))
     :blocks-to-0.5 (blocks-to-criterion d 0.5)}))

(defn- run-patterning [task opts]
  (let [f (if (= task :negative) mb/negative-patterning mb/positive-patterning)]
    (patterning-summary task (f opts))))

(defn mixture-novelty
  "Mean fraction of the KC code of the mixture that is in neither component's
  code, for stimuli from `make-stimuli`."
  [make-stimuli & {:keys [params n-bees seed] :or {n-bees 20 seed 1}}]
  (let [params (merge mb/default-params params)]
    (mean (for [r (bee-rngs n-bees seed)]
            (let [net (mb/network r params)
                  {:keys [A B AB]} (make-stimuli r params)
                  ca (mb/kc-code net A)
                  cb (mb/kc-code net B)
                  cab (mb/kc-code net AB)]
              (/ (count (remove #(or (ca %) (cb %)) cab)) (double (max 1 (count cab)))))))))

;; ---------------------------------------------------------------------------
;; # 1. Patterning against component overlap and sparsity
;; ---------------------------------------------------------------------------

(defn patterning-vs-overlap
  "For each PN overlap q between A and B: mixture novelty, and final
  discrimination plus blocks to criterion for both patterning tasks."
  [& {:keys [overlaps n-blocks params] :or {overlaps [0.0 0.2 0.4 0.6 0.8] n-blocks 15}}]
  (vec (for [q overlaps]
         (let [stim #(mb/patterning-stimuli %1 %2 q)
               opts {:make-stimuli stim :n-blocks n-blocks :params params}]
           {:overlap q
            :novelty (mixture-novelty stim :params params)
            :negative (run-patterning :negative opts)
            :positive (run-patterning :positive opts)}))))

(defn patterning-vs-sparsity
  [& {:keys [sparsities n-blocks] :or {sparsities [0.01 0.02 0.05 0.1 0.2] n-blocks 15}}]
  (vec (for [s sparsities]
         (let [params {:kc-sparsity s}
               opts {:n-blocks n-blocks :params params}]
           {:kc-sparsity s
            :novelty (mixture-novelty mb/patterning-stimuli :params params)
            :negative (run-patterning :negative opts)
            :positive (run-patterning :positive opts)}))))

;; ---------------------------------------------------------------------------
;; # 2. Antennal lobe mixture suppression
;; ---------------------------------------------------------------------------
;;
;; ASSUMPTION: suppression is modelled as the mixture activating only a
;; fraction (1 - s) of the union of its components' PNs, the survivors drawn at
;; random per bee. Real AL interactions are odor-specific; this only asks what
;; losing PNs from the union does to the KC code.

(defn suppressed-mixture-stimuli
  [s]
  (fn [r p]
    (let [{:keys [A B AB]} (mb/patterning-stimuli r p)
          keep-n (max 1 (Math/round (* (- 1.0 s) (count AB))))
          kept (take keep-n (shuffle-with r (sort AB)))]
      {:A A :B B :AB (set kept)})))

(defn patterning-vs-suppression
  [& {:keys [suppressions n-blocks] :or {suppressions [0.0 0.2 0.4 0.6] n-blocks 15}}]
  (vec (for [s suppressions]
         (let [stim (suppressed-mixture-stimuli s)
               opts {:make-stimuli stim :n-blocks n-blocks}]
           {:suppression s
            :novelty (mixture-novelty stim)
            :negative (run-patterning :negative opts)
            :positive (run-patterning :positive opts)}))))

;; ---------------------------------------------------------------------------
;; # 3. Capacity
;; ---------------------------------------------------------------------------
;;
;; N random odors, each paired with reward or punishment (random, balanced),
;; each presented `presentations` times in a shuffled order. Afterwards an
;; odor counts as remembered if the sign of its preference matches its
;; valence. Capacity = the largest N with at least `criterion` remembered.

(defn recall-accuracy
  [n-odors & {:keys [params n-bees seed presentations]
              :or {n-bees 8 seed 1 presentations 3}}]
  (let [params (merge mb/default-params params)]
    (mean (for [r (bee-rngs n-bees seed)]
            (let [net (mb/network r params)
                  odors (vec (repeatedly n-odors #(mb/random-odor r params)))
                  valences (vec (for [i (range n-odors)] (if (even? i) :reward :punish)))
                  order (shuffle-with r (apply concat (repeat presentations (range n-odors))))
                  net (reduce (fn [net i] (mb/learn net (odors i) (valences i))) net order)]
              (mean (for [i (range n-odors)]
                      (let [pref (mb/preference net (mb/kc-code net (odors i)))]
                        (if (= (pos? pref) (= :reward (valences i))) 1.0 0.0)))))))))

(defn capacity
  "Largest N from `ns` whose recall accuracy is at least `criterion`."
  [& {:keys [params ns criterion] :or {ns [10 20 40 80 160 320 640] criterion 0.9} :as opts}]
  (let [accs (vec (for [n ns] [n (recall-accuracy n :params params)]))]
    {:accuracies accs
     :capacity (last (keep (fn [[n a]] (when (>= a criterion) n)) accs))}))

(defn capacity-vs-sparsity
  [& {:keys [sparsities] :or {sparsities [0.01 0.02 0.05 0.1 0.2]}}]
  (vec (for [s sparsities]
         (assoc (capacity :params {:kc-sparsity s}) :kc-sparsity s))))

;; ---------------------------------------------------------------------------
;; # 4. Spontaneous recovery, 5. omission signal
;; ---------------------------------------------------------------------------

(defn extinction-then-pause
  "Acquisition A+ x6, extinction A x10, then for each pause length the
  response to A after that pause (a fresh copy of the extinguished net per
  pause). Also: reacquisition savings, the response on the 2nd reacquisition
  trial compared with the 2nd trial of the first acquisition."
  [& {:keys [params pauses n-bees seed] :or {pauses [0 1 3 10 30] n-bees 20 seed 1}}]
  (let [params (merge mb/default-params params)
        runs (for [r (bee-rngs n-bees seed)]
               (let [net (mb/network r params)
                     a (mb/random-odor r params)
                     acq (mb/run-protocol net {:A a} (repeat 6 [:A :reward]))
                     ext (mb/run-protocol (:net acq) {:A a} (repeat 10 [:A nil]))]
                 {:after-extinction (mb/response-probability (:net ext) a)
                  :after-pause (vec (for [n pauses] (mb/response-probability (mb/pause (:net ext) n) a)))
                  :acq-2 (:p (second (:trials acq)))
                  :reacq-2 (:p (second (:trials (mb/run-protocol (mb/pause (:net ext) 10) {:A a}
                                                                  (repeat 2 [:A :reward])))))}))]
    {:after-acquisition-trial-2 (mean (map :acq-2 runs))
     :after-extinction (mean (map :after-extinction runs))
     :after-pause (zipmap pauses (apply map (fn [& ps] (mean ps)) (map :after-pause runs)))
     :reacquisition-trial-2-after-pause-10 (mean (map :reacq-2 runs))}))

(def readouts
  "The readout variants compared for questions 4 and 5."
  {:delta {:readout :delta}
   :opponent {:readout :opponent}
   :opponent-fast-avoid-decay {:readout :opponent :decay-approach 0.01 :decay-avoid 0.15}
   :opponent-no-omission {:readout :opponent :omission-signal? false}})

(defn readout-comparison
  "For every readout variant: the basic tasks and spontaneous recovery."
  []
  (into (sorted-map)
        (for [[k params] readouts]
          [k {:extinction (:test (mb/extinction :params params))
              :differential (:test (mb/differential-conditioning :params params))
              :negative (run-patterning :negative {:params params})
              :positive (run-patterning :positive {:params params})
              :recovery (extinction-then-pause :params params)}])))

(comment
  (patterning-vs-overlap)
  (patterning-vs-sparsity)
  (patterning-vs-suppression)
  (capacity-vs-sparsity)
  (readout-comparison))
