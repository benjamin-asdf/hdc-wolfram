(ns hdc-wolfram.mushroom-body.olf-learning-test
  "Qualitative results the model has to reproduce. Thresholds leave margin
  around the values seen with the default seed."
  (:require
   [clojure.set]
   [clojure.test :refer [deftest is testing]]
   [hdc-wolfram.mushroom-body.olf-learning :as mb]))

(deftest kc-code-is-sparse
  (let [r (mb/rng 1)
        net (mb/network r mb/default-params)
        code (mb/kc-code net (mb/random-odor r mb/default-params))]
    (is (<= 98 (count code) 102) "5% of 2000 KCs, k rounded per class")
    (is (= #{:class-I :class-II} (set (map (:kc-class net) code))))))

(deftest odor-variant-has-requested-overlap
  (let [r (mb/rng 2)
        a (mb/random-odor r mb/default-params)]
    (doseq [q [0.0 0.4 1.0]]
      (is (= (Math/round (* q 10))
             (count (clojure.set/intersection a (mb/odor-variant r a q mb/default-params))))))))

(deftest absolute-conditioning
  (let [{:keys [curves test]} (mb/absolute-conditioning)]
    (is (< (first (:A curves)) 0.2) "naive response is low")
    (is (> (:A test) 0.95))
    (is (< (:N test) 0.25) "a novel odor is not responded to")))

(deftest differential-conditioning
  (let [{:keys [test]} (mb/differential-conditioning)]
    (is (> (:A test) 0.95))
    (is (< (:B test) 0.3))))

(deftest extinction
  (let [{:keys [curves test]} (mb/extinction)]
    (is (> (nth (:A curves) 6) 0.95) "learned")
    (is (< (:A test) 0.2) "extinguished")))

(deftest generalization-falls-with-similarity
  (let [ps (map (:test (mb/generalization)) mb/generalization-overlaps)]
    (is (every? (fn [[a b]] (>= a (- b 0.03))) (partition 2 1 ps))
        "non-increasing up to noise")
    (is (> (first ps) 0.95))
    (is (< (last ps) 0.2))))

(deftest kc-layer-decorrelates
  (testing "chance-corrected KC code overlap is below chance-corrected PN overlap"
    (let [{:keys [kc-sparsity odor-pn-count n-pn]} mb/default-params]
      (doseq [[q kc-overlap] (mb/code-overlap-curve)
              :when (< 0.2 q 1.0)]
        (is (< (+ 0.05 (mb/chance-corrected kc-overlap kc-sparsity))
               (mb/chance-corrected q (/ (double odor-pn-count) n-pn))))))))

(deftest negative-patterning
  (let [{:keys [test]} (mb/negative-patterning)]
    (is (> (:A test) 0.9))
    (is (> (:B test) 0.9))
    (is (< (:AB test) 0.4))))

(deftest positive-patterning
  (let [{:keys [test]} (mb/positive-patterning)]
    (is (< (:A test) 0.3))
    (is (< (:B test) 0.3))
    (is (> (:AB test) 0.9))))

(deftest punishment-drives-response-below-baseline
  (let [{:keys [curves test]} (mb/experiment
                               {:make-stimuli (fn [r p] {:A (mb/random-odor r p)})
                                :trials (repeat 6 [:A :punish])})]
    (is (< (:A test) (/ (first (:A curves)) 2)))))

(deftest mixture-code-is-partly-configural
  (is (< 0.15 (mb/mean-mixture-code-novelty) 0.4)))

(deftest pn-kc-plasticity-hurts-patterning
  (let [r (mb/pn-kc-plasticity-effect)
        np (fn [k] (let [{:keys [A AB]} (r k)] (- A AB)))
        pp (fn [k] (let [{:keys [A AB]} (r k)] (- AB A)))]
    (is (> (np [:negative :fixed]) (+ 0.3 (np [:negative :plastic]))))
    (is (> (pp [:positive :fixed]) (+ 0.3 (pp [:positive :plastic]))))))

(deftest trial-curves-share-the-trial-axis
  (let [{:keys [trial-curves]} (mb/negative-patterning :n-blocks 2)]
    (is (= [1 3 5 7] (mapv first (:AB trial-curves))))
    (is (= [2 6] (mapv first (:A trial-curves))))))

(deftest bad-input-fails-with-a-message
  (is (map? (mb/absolute-conditioning :params {:eta 0.3}))
      "partial params are merged over the defaults")
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Unknown reinforcement"
                        (mb/absolute-conditioning :trials [[:A :rewarded]])))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"No stimulus"
                        (mb/absolute-conditioning :trials [[:C :reward]])))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"Cannot draw"
                        (mb/absolute-conditioning :params {:n-pn 40})))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"n-bees"
                        (mb/absolute-conditioning :n-bees 0))))
