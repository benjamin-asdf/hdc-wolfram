(ns hdc-wolfram.mushroom-body.angles.timescales-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [hdc-wolfram.mushroom-body.olf-learning :as mb]
   [hdc-wolfram.mushroom-body.olf-questions :as q]
   [hdc-wolfram.mushroom-body.angles.timescales :as t]))

(def n-bees 6)

(def consolidating
  {:transfer 0.4 :ratio 0.25 :decay-fast-approach 0.03 :decay-slow 0.0})

(deftest transfer-zero-is-the-opponent-variant
  (testing "no consolidation reproduces mb's opponent readout with fast avoid decay"
    (let [mine (t/recovery (t/with-params (t/single-odor-bees :n-bees n-bees)
                                          {:decay-fast-approach 0.01}))
          theirs (q/extinction-then-pause :params (q/readouts :opponent-fast-avoid-decay)
                                          :pauses [0 10 30] :n-bees n-bees)]
      (is (< (Math/abs (- (get-in mine [:after-pause 30]) (get-in theirs [:after-pause 30]))) 1e-9))
      (is (< (Math/abs (- (get-in mine [:after-pause 10]) (get-in theirs [:after-pause 10]))) 1e-9)))))

(deftest basic-tasks-unchanged-without-pauses
  (let [params (t/setting-params consolidating)
        tasks (t/basic-tasks params :n-bees n-bees)
        theirs (:test (mb/extinction :params {:readout :opponent} :n-bees n-bees))]
    (is (< (Math/abs (- (get-in tasks [:extinction :A]) (:A theirs))) 1e-9))
    (is (< (get-in tasks [:extinction :A]) 0.3))
    (is (> (get-in tasks [:differential :A]) (+ 0.3 (get-in tasks [:differential :B]))))
    (is (> (:discrimination (:negative-patterning tasks)) 0.3))
    (is (> (:discrimination (:positive-patterning tasks)) 0.3))))

(deftest consolidation-slows-forgetting
  (let [base (t/single-odor-bees :n-bees n-bees)
        none (t/forgetting (t/with-params base {:decay-fast-approach 0.03}))
        some (t/forgetting (t/with-params base (t/setting-params consolidating)))]
    (is (> (some 300) (+ 0.1 (none 300))))))

(deftest partial-recovery-and-spacing-from-one-setting
  (let [bs (t/with-params (t/single-odor-bees :n-bees n-bees) (t/setting-params consolidating))
        rec (t/recovery bs)
        sp (t/spacing bs 10)]
    (is (> (get-in rec [:after-pause 300]) (+ 0.1 (:after-extinction rec))))
    (is (< (get-in rec [:after-pause 300]) (- (:end-acquisition rec) 0.1)))
    (is (> (get-in sp [:advantage 100]) 0.02))
    (is (< (get-in sp [:advantage 0]) 0.02))))
