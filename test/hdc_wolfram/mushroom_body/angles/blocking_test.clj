(ns hdc-wolfram.mushroom-body.angles.blocking-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [hdc-wolfram.mushroom-body.angles.blocking :as b]))

(def results (delay (b/seed-results 1 4)))

(defn- cell [coding readout sparsity overlap measure]
  (get-in @results [[coding readout sparsity overlap] measure]))

(deftest kwta-mean-and-sum-agree
  ;; k-winners keeps |code| near k-expected, so the two readouts nearly coincide.
  (testing "blocking index under k-winners"
    (is (< (Math/abs (- (cell :kwta :mean 0.05 0.0 :block-pref)
                        (cell :kwta :sum 0.05 0.0 :block-pref)))
           0.01))))

(deftest blocking-present-at-low-overlap
  (is (pos? (cell :kwta :mean 0.05 0.0 :block-p))))

(deftest corrected-blocking-rises-with-overlap
  ;; Subtracting the A-to-B generalization of phase 1 reverses the raw trend.
  (is (> (cell :kwta :mean 0.05 0.8 :block-corrected-p)
         (+ 0.2 (cell :kwta :mean 0.05 0.0 :block-corrected-p))))
  (is (> (cell :kwta :mean 0.05 0.0 :block-p)
         (cell :kwta :mean 0.05 0.8 :block-p))))

(deftest threshold-code-grows-with-mixture
  (is (> (cell :threshold :mean 0.05 0.0 :ab-size)
         (* 3 (cell :threshold :mean 0.05 0.0 :a-size)))))

(deftest sum-summates-only-with-growing-code
  (is (neg? (cell :kwta :sum 0.05 0.0 :summation-pref)))
  (is (pos? (cell :threshold :sum-stable 0.05 0.0 :summation-pref))))
