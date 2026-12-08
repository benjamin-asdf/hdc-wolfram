(ns hdc-wolfram.mushroom-body.battery-test
  "Fast checks of the phenomenon battery (few bees, one seed)."
  (:require
   [clojure.test :refer [deftest is testing]]
   [hdc-wolfram.mushroom-body.battery :as b]))

(def statuses #{:replicated :fails :not-expressible :seed-dependent})

(deftest battery-runs-for-the-base-variant
  (let [res (b/run-battery :seeds [1] :n-bees 3 :variant-ids [:base-delta])
        cells (:base-delta res)]
    (is (= (set (map :id b/phenomena)) (set (keys cells))))
    (is (every? (comp statuses :status) (vals cells)))
    (is (every? #(or (= :not-expressible (:status %)) (number? (:mean %))) (vals cells)))))

(deftest base-model-known-statuses
  (let [cells (:base-delta (b/run-battery :seeds [1] :n-bees 4 :variant-ids [:base-delta]))]
    (testing "from the notes: extinction works, nothing like latent inhibition, no second-order trials"
      (is (= :replicated (:status (:extinction cells))))
      (is (= :fails (:status (:latent-inhibition cells))))
      (is (= :not-expressible (:status (:second-order-conditioning cells)))))))

(deftest capabilities-decide-not-expressible
  (let [by-id (into {} (map (juxt :id identity) b/variants))
        ph (into {} (map (juxt :id identity) b/phenomena))]
    (is (nil? (b/missing-capability (by-id :base-delta) (ph :spacing))))
    (is (some? (b/missing-capability (by-id :reinforcer-b2) (ph :spacing))))
    (is (nil? (b/missing-capability (by-id :reinforcer-b2) (ph :second-order-conditioning))))
    (is (some? (b/missing-capability (by-id :history-c1c2) (ph :second-order-conditioning))))))

(deftest a-status-counts-only-if-all-seeds-agree
  (is (= :replicated (:status (b/aggregate [{:status :replicated :value 0.3}
                                            {:status :replicated :value 0.4}
                                            {:status :replicated :value 0.2}]))))
  (is (= :seed-dependent (:status (b/aggregate [{:status :replicated :value 0.12}
                                                {:status :fails :value 0.09}
                                                {:status :replicated :value 0.11}]))))
  (is (= :not-expressible (:status (b/aggregate (repeat 3 {:status :not-expressible :reason "x"}))))))
