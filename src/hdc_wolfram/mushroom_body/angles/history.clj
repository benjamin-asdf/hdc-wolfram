(ns hdc-wolfram.mushroom-body.angles.history
  "Angle C: stimulus history in the mushroom body toy model.

  C1, familiarity gating: every KC has an exposure trace e (sparse map). It rises
  on each unreinforced activation, decays during `pause`, and scales the KC's
  learning rate: eta_j = eta (1 - lambda e_j).

  C2, KC-KC association: on unreinforced trials, co-active KCs strengthen
  symmetric links M (sparse map KC -> {KC strength}). The readout of an active KC
  j adds one association step: rho * sum_i M_ji w_i / (s0 + sum_i M_ji).

  Both run on the :delta readout of `olf-learning`; its pure functions (network,
  kc-code, odors) are reused, learning/readout are re-implemented here."
  (:require
   [clojure.set :as set]
   [clojure.string]
   [hdc-wolfram.mushroom-body.olf-learning :as mb]
   [hdc-wolfram.mushroom-body.olf-questions :as q]))

(def history-params
  "All off by default, which reproduces `olf-learning` exactly."
  {;; C1. ASSUMPTION: e <- e + gamma (1 - e) on every unreinforced activation.
   :familiarity-lambda 0.0
   :familiarity-gamma 0.2
   ;; per unit of pause time, e <- e (1 - decay)^n
   :familiarity-decay 0.02
   ;; C2. ASSUMPTION: Hebbian, saturating: m <- m + kappa (1 - m) for every
   ;; co-active pair on an unreinforced trial; s0 sets how much link mass is
   ;; needed for the full associative gain.
   :assoc-rho 0.0
   :assoc-kappa 0.2
   :assoc-s0 20.0})

(def models
  {:baseline {}
   :c1 {:familiarity-lambda 0.8}
   :c2 {:assoc-rho 1.0}
   :both {:familiarity-lambda 0.8 :assoc-rho 1.0}})

(defn- mean [xs] (/ (reduce + 0.0 xs) (double (max 1 (count xs)))))

;; ---------------------------------------------------------------------------
;; # Network, readout, learning
;; ---------------------------------------------------------------------------

(defn network [r params]
  (let [params (merge mb/default-params history-params params)]
    (when (not= :delta (:readout params))
      (throw (ex-info "history supports only the :delta readout" {:readout (:readout params)})))
    (assoc (mb/network r params) :exposure {} :links {})))

(defn- associative-input
  "sum_i M_ji w_i / (s0 + sum_i M_ji) for KC j."
  [links w s0 j]
  (if-let [row (get links j)]
    (let [[s ws] (reduce-kv (fn [[s ws] i m] [(+ s m) (+ ws (* m (double (w i))))])
                            [0.0 0.0] row)]
      (/ ws (+ s0 s)))
    0.0))

(defn preference
  "Mean over the active KCs of the direct weight plus rho times the one-step
  associative input."
  [{:keys [w links params]} code]
  (if (empty? code)
    0.0
    (let [rho (:assoc-rho params) s0 (:assoc-s0 params)]
      (/ (reduce + (map (fn [j] (+ (w j) (if (pos? rho) (* rho (associative-input links w s0 j)) 0.0)))
                        code))
         (count code)))))

(defn response-probability [net code]
  (let [{:keys [beta bias]} (:params net)]
    (/ 1.0 (+ 1.0 (Math/exp (- (+ (* beta (preference net code)) bias)))))))

(defn- raise-exposure [exposure code gamma]
  (reduce (fn [e j] (assoc e j (let [x (get e j 0.0)] (+ x (* gamma (- 1.0 x)))))) exposure code))

(defn- strengthen-links [links code kappa]
  (reduce (fn [links j]
            (assoc links j
                   (persistent!
                    (reduce (fn [row i]
                              (if (= i j)
                                row
                                (let [m (get row i 0.0)] (assoc! row i (+ m (* kappa (- 1.0 m)))))))
                            (transient (get links j {}))
                            code))))
          links code))

(defn learn
  "One trial on an already computed KC code. ASSUMPTION: the prediction error
  uses the full readout (direct plus associative), as the EN output would."
  [net code reinforcement]
  (when-not (contains? mb/target-valence reinforcement)
    (throw (ex-info "Unknown reinforcement" {:reinforcement reinforcement})))
  (let [{:keys [eta w-max familiarity-lambda familiarity-gamma assoc-rho assoc-kappa]} (:params net)
        delta (- (mb/target-valence reinforcement) (preference net code))
        exposure (:exposure net)
        w (reduce (fn [w j]
                    (let [rate (* eta (- 1.0 (* familiarity-lambda (get exposure j 0.0))))]
                      (assoc w j (max (- w-max) (min w-max (+ (w j) (* rate delta)))))))
                  (:w net) code)
        unreinforced? (nil? reinforcement)]
    (cond-> (assoc net :w w)
      (and unreinforced? (pos? familiarity-lambda))
      (update :exposure raise-exposure code familiarity-gamma)
      (and unreinforced? (pos? assoc-rho))
      (update :links strengthen-links code assoc-kappa))))

(defn pause [net n]
  (let [k (Math/pow (- 1.0 (get-in net [:params :familiarity-decay])) n)]
    (-> (mb/pause net n)
        (update :exposure update-vals #(* k %)))))

;; ---------------------------------------------------------------------------
;; # Experiments
;; ---------------------------------------------------------------------------

(defn- code-cache
  "KC codes are fixed (no PN-KC plasticity here), so memoize per odor."
  [net]
  (let [cache (atom {})]
    (fn [odor]
      (or (@cache odor)
          (let [c (mb/kc-code net odor)] (swap! cache assoc odor c) c)))))

(defn- run-bee [{:keys [r params make-stimuli trials test-keys extras]}]
  (let [net0 (network r params)
        stimuli (make-stimuli r (:params net0))
        codes (code-cache net0)
        [net log] (reduce (fn [[net log] [k reinforcement]]
                            (if (= k :pause)
                              [(pause net reinforcement) log]
                              (let [code (codes (stimuli k))]
                                [(learn net code reinforcement)
                                 (conj log {:stimulus k :p (response-probability net code)})])))
                          [net0 []] trials)]
    {:trials log
     :test (into {} (for [k test-keys] [k (response-probability net (codes (stimuli k)))]))
     :extra (when extras (extras net stimuli codes))}))

(defn experiment
  "Like `mb/experiment`: {:curves :test :extras}. `extras` is
  (fn [final-net stimuli codes]) evaluated per bee."
  [{:keys [params n-bees seed make-stimuli trials test-keys extras] :or {n-bees 20 seed 1}}]
  (let [runs (mapv (fn [b] (run-bee {:r (mb/rng (+ seed (* 7919 b))) :params params
                                     :make-stimuli make-stimuli :trials trials
                                     :test-keys test-keys :extras extras}))
                   (range n-bees))]
    {:curves (into {}
                   (for [k (distinct (map :stimulus (:trials (first runs))))]
                     [k (apply mapv (fn [& ps] (mean ps))
                               (map (fn [run] (mapv :p (filter #(= k (:stimulus %)) (:trials run)))) runs))]))
     :test (into {}
                 (for [k test-keys] [k (mean (map #(get-in % [:test k]) runs))]))
     :extras (mapv :extra runs)}))

(defn- share
  "Fraction of code `a` that is also in code `b`."
  [a b]
  (/ (count (set/intersection a b)) (double (max 1 (count a)))))

;; ## Stimuli

(defn stimuli
  "A, B, the mixture AB and an unrelated C."
  [r p]
  (assoc (mb/patterning-stimuli r p) :C (mb/random-odor r p)))

(defn overlap-stimuli
  "B shares round(overlap * |A|) PNs with A."
  [overlap]
  (fn [r p] (assoc (mb/patterning-stimuli r p overlap) :C (mb/random-odor r p))))

(defn suppressed-stimuli
  "AL suppression s, using `olf-questions/suppressed-mixture-stimuli`."
  [s]
  (let [f (q/suppressed-mixture-stimuli s)]
    (fn [r p] (assoc (f r p) :C (mb/random-odor r p)))))

(def generalization-overlaps [1.0 0.8 0.6 0.4 0.2 0.0])

(defn variant-stimuli [r p]
  (let [a (mb/random-odor r p)]
    (into {:A a :C (mb/random-odor r p)}
          (for [o generalization-overlaps] [o (mb/odor-variant r a o p)]))))

;; ## Seeds

(defn seed-stats
  "f: seed -> {k number}. Returns {k {:mean :min :max}} over the seeds."
  [f seeds]
  (let [rs (map f seeds)]
    (into {}
          (for [k (keys (first rs))]
            (let [xs (map #(get % k) rs)]
              [k {:mean (mean xs) :min (apply min xs) :max (apply max xs)}])))))

(defn fmt [{:keys [mean min max]}] (format "%.2f [%.2f-%.2f]" (double mean) (double min) (double max)))

(defn- print-row [label stats ks]
  (println (str "| " label " | " (clojure.string/join " | " (map #(fmt (stats %)) ks)) " |")))

(def default-seeds [1 2 3])

;; ## Latent inhibition

(defn latent-inhibition
  "Pre-expose X x n-pre (X = A or C), pause, then A+ x n-train; test A.
  Returns the response to A after the first and after all training trials."
  [{:keys [params seed n-pre n-train pause-n] :or {n-pre 10 n-train 3 pause-n 0}}]
  (let [run (fn [pre]
              (let [res (experiment {:params params :seed seed :make-stimuli stimuli
                                     :trials (concat (repeat n-pre [pre nil])
                                                     (when (pos? pause-n) [[:pause pause-n]])
                                                     (repeat n-train [:A :reward]))
                                     :test-keys [:A]})]
                {:after-1 (nth (:A (:curves res)) (+ (if (= pre :A) n-pre 0) 1))
                 :final (get-in res [:test :A])}))
        li (run :A) ctl (run :C)]
    {:ctl-1 (:after-1 ctl) :li-1 (:after-1 li)
     :ctl (:final ctl) :li (:final li) :effect (- (:final ctl) (:final li))}))

(defn latent-inhibition-table [& {:keys [seeds] :or {seeds default-seeds}}]
  (println "## LI: control (C pre-exposed) vs A pre-exposed; test A after 3 A+ trials")
  (doseq [[label params n-pre pause-n]
          [["baseline x10" (:baseline models) 10 0]
           ["C1 x10" (:c1 models) 10 0]
           ["C1 x20" (:c1 models) 20 0]
           ["C1 lambda .4 x10" {:familiarity-lambda 0.4} 10 0]
           ["C1 gamma .1 x10" (assoc (:c1 models) :familiarity-gamma 0.1) 10 0]
           ["C1 x10, pause 30" (:c1 models) 10 30]
           ["C1 x10, pause 100" (:c1 models) 10 100]]]
    (print-row label
               (seed-stats #(latent-inhibition {:params params :seed % :n-pre n-pre :pause-n pause-n}) seeds)
               [:ctl-1 :li-1 :ctl :li :effect])))

(defn latent-inhibition-generalization
  "Pre-expose A (or C as control) x n-pre, train variant o+ x3, test o."
  [{:keys [params seed n-pre] :or {n-pre 10}}]
  (into {}
        (mapcat
         (fn [o]
           (let [run (fn [pre]
                       (experiment {:params params :seed seed :make-stimuli variant-stimuli
                                    :trials (concat (repeat n-pre [pre nil]) (repeat 3 [o :reward]))
                                    :test-keys [o]
                                    :extras (fn [net st codes]
                                              (let [co (codes (st o))]
                                                {:share (share co (codes (st :A)))
                                                 :e (mean (map #(get (:exposure net) % 0.0) co))}))}))
                 li (run :A) ctl (run :C)]
             [[[o :ctl] (get-in ctl [:test o])]
              [[o :li] (get-in li [:test o])]
              [[o :effect] (- (get-in ctl [:test o]) (get-in li [:test o]))]
              [[o :share] (mean (map :share (:extras li)))]
              [[o :e] (mean (map :e (:extras li)))]]))
         generalization-overlaps)))

(defn latent-inhibition-generalization-table [& {:keys [seeds params] :or {seeds default-seeds params (:c1 models)}}]
  (println "## LI generalization (C1): PN overlap of trained odor with pre-exposed A")
  (let [stats (seed-stats #(latent-inhibition-generalization {:params params :seed %}) seeds)]
    (doseq [o generalization-overlaps]
      (println (str "| " o " | " (fmt (stats [o :share])) " | " (fmt (stats [o :e])) " | "
                    (fmt (stats [o :ctl])) " | " (fmt (stats [o :li])) " | " (fmt (stats [o :effect])) " |")))))

;; ## Sensory preconditioning

(defn preconditioning
  "AB- x10 then A+ x6 (paired) against A-, B- alternating x10 each then A+ x6
  (unpaired). Test B, C, A."
  [{:keys [params seed make-stimuli] :or {make-stimuli stimuli}}]
  (let [test (fn [pre]
               (experiment {:params params :seed seed :make-stimuli make-stimuli
                            :trials (concat pre (repeat 6 [:A :reward]))
                            :test-keys [:A :B :C]
                            :extras (fn [net st codes]
                                      (let [ca (codes (st :A)) cb (codes (st :B)) cab (codes (st :AB))]
                                        {:b-in-mix (share cb cab) :a-in-mix (share ca cab)
                                         :mix-only (/ (count (remove #(or (ca %) (cb %)) cab)) (double (count cab)))}))}))
        paired (test (repeat 10 [:AB nil]))
        unpaired (test (take 20 (cycle [[:A nil] [:B nil]])))]
    {:B-paired (get-in paired [:test :B]) :B-unpaired (get-in unpaired [:test :B])
     :C-paired (get-in paired [:test :C]) :A-paired (get-in paired [:test :A])
     :effect (- (get-in paired [:test :B]) (get-in unpaired [:test :B]))
     :b-in-mix (mean (map :b-in-mix (:extras paired)))
     :mix-only (mean (map :mix-only (:extras paired)))}))

(def preconditioning-keys [:A-paired :B-paired :B-unpaired :C-paired :effect])

(defn preconditioning-table [& {:keys [seeds] :or {seeds default-seeds}}]
  (println "## SPC models, independent A and B (paired AB- x10 vs unpaired)")
  (doseq [m [:baseline :c1 :c2 :both]]
    (print-row (name m) (seed-stats #(preconditioning {:params (models m) :seed %}) seeds) preconditioning-keys))
  (println "## SPC vs component overlap (C2)")
  (doseq [o [0.0 0.2 0.4 0.6 0.8]]
    (print-row (str "overlap " o)
               (seed-stats #(preconditioning {:params (:c2 models) :seed % :make-stimuli (overlap-stimuli o)}) seeds)
               (conj preconditioning-keys :b-in-mix)))
  (println "## SPC vs AL suppression (C2)")
  (doseq [s [0.0 0.2 0.4 0.6 0.8]]
    (print-row (str "suppression " s)
               (seed-stats #(preconditioning {:params (:c2 models) :seed % :make-stimuli (suppressed-stimuli s)}) seeds)
               (conj preconditioning-keys :b-in-mix :mix-only)))
  (println "## SPC vs AL suppression (C1+C2)")
  (doseq [s [0.0 0.4 0.8]]
    (print-row (str "suppression " s)
               (seed-stats #(preconditioning {:params (:both models) :seed % :make-stimuli (suppressed-stimuli s)}) seeds)
               preconditioning-keys)))

;; ## Patterning check

(defn patterning
  [task {:keys [params seed make-stimuli] :or {make-stimuli stimuli}}]
  (let [blocks (if (= task :negative)
                 [[:AB nil] [:A :reward] [:AB nil] [:B :reward]]
                 [[:AB :reward] [:A nil] [:AB :reward] [:B nil]])
        res (experiment {:params params :seed seed :make-stimuli make-stimuli
                         :trials (apply concat (repeat 15 blocks)) :test-keys [:A :B :AB]})
        {:keys [A B AB]} (:test res)
        el (/ (+ A B) 2.0)]
    {:A A :B B :AB AB :final (if (= task :negative) (- el AB) (- AB el))
     :blocks (or (q/blocks-to-criterion (q/discrimination-per-block task res) 0.5) 99)}))

(defn patterning-table [& {:keys [seeds] :or {seeds default-seeds}}]
  (doseq [task [:negative :positive]]
    (println (str "## patterning " (name task) " (final discrimination; blocks to 0.5, 99 = never)"))
    (doseq [m [:baseline :c1 :c2 :both]]
      (print-row (name m) (seed-stats #(patterning task {:params (models m) :seed %}) seeds) [:A :B :AB :final :blocks]))))

(comment
  (latent-inhibition-table)
  (latent-inhibition-generalization-table)
  (preconditioning-table)
  (patterning-table))
