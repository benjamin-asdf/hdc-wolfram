(ns hdc-wolfram.mushroom-body.angles.reinforcer-test
  "Qualitative checks for angle B (learned reinforcer); see reinforcer."
  (:require
   [clojure.test :refer [deftest is]]
   [hdc-wolfram.mushroom-body.angles.reinforcer :as rf]))

(deftest gamma-zero-gives-no-second-order-conditioning
  (let [paired (rf/second-order :paired :b2 0.0 :n-bees 8)
        unpaired (rf/second-order :unpaired :b2 0.0 :n-bees 8)]
    (is (< (Math/abs (- (:B-final paired) (:B-final unpaired))) 0.1))))

(deftest successor-drive-gives-second-order-conditioning
  (let [paired (rf/second-order :paired :b2 1.0 :n-bees 8)
        unpaired (rf/second-order :unpaired :b2 1.0 :n-bees 8)]
    (is (> (:B-final paired) (+ 0.15 (:B-final unpaired))))))

(deftest self-drive-alone-cannot-teach-another-odor
  (let [sim (rf/second-order :simultaneous :b1 1.0 :n-bees 8)
        unpaired (rf/second-order :unpaired :b1 1.0 :n-bees 8)]
    (is (<= (:B-final sim) (+ 0.05 (:B-final unpaired))))))

(deftest self-drive-slows-extinction
  (is (> (:extinction-A (rf/survival :full 0.75 :n-bees 8))
         (+ 0.1 (:extinction-A (rf/survival :full 0.0 :n-bees 8))))))
