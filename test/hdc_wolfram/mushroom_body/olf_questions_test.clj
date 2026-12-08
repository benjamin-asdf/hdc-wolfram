(ns hdc-wolfram.mushroom-body.olf-questions-test
  "Qualitative answers to the open questions; see olf-questions."
  (:require
   [clojure.test :refer [deftest is]]
   [hdc-wolfram.mushroom-body.olf-learning :as mb]
   [hdc-wolfram.mushroom-body.olf-questions :as q]))

(deftest overlap-reduces-mixture-novelty
  (let [novelty #(q/mixture-novelty (fn [r p] (mb/patterning-stimuli r p %)))]
    (is (> (novelty 0.0) (+ 0.08 (novelty 0.8))))))

(deftest sparser-codes-hold-more-associations
  (is (>= (q/recall-accuracy 40 :params {:kc-sparsity 0.05}) 0.95))
  (is (< (q/recall-accuracy 40 :params {:kc-sparsity 0.2}) 0.95)))

(deftest opponent-readout-extinguishes-with-an-omission-signal
  (is (< (:A (:test (mb/extinction :params {:readout :opponent}))) 0.2))
  (is (> (:A (:test (mb/extinction :params {:readout :opponent :omission-signal? false}))) 0.9)
      "without an omission signal nothing is unlearned"))

(deftest fast-forgetting-of-extinction-gives-spontaneous-recovery
  (let [recovery #(get-in (q/extinction-then-pause :params % :pauses [0 10] :n-bees 8)
                          [:after-pause 10])]
    (is (< (recovery {:readout :delta}) 0.2) "delta readout: extinction is erasure")
    (is (> (recovery (q/readouts :opponent-fast-avoid-decay)) 0.5))))

(deftest pause-records-no-trial
  (let [r (mb/rng 1)
        net (mb/network r mb/default-params)
        a (mb/random-odor r mb/default-params)]
    (is (= 2 (count (:trials (mb/run-protocol net {:A a} [[:A :reward] [:pause 3] [:A nil]])))))))
