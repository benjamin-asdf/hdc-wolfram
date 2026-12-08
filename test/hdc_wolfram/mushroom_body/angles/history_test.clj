(ns hdc-wolfram.mushroom-body.angles.history-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [hdc-wolfram.mushroom-body.angles.history :as h]
   [hdc-wolfram.mushroom-body.olf-learning :as mb]))

(deftest baseline-reproduces-olf-learning
  (let [trials (concat (repeat 3 [:A :reward]) (repeat 2 [:A nil]))
        make (fn [r p] {:A (mb/random-odor r p)})
        old (:test (mb/experiment {:n-bees 3 :make-stimuli make :trials trials :test-keys [:A]}))
        new (:test (h/experiment {:n-bees 3 :make-stimuli make :trials trials :test-keys [:A]}))]
    (is (< (Math/abs (- (:A old) (:A new))) 1e-9))))

(deftest familiarity-gating-gives-latent-inhibition
  (let [base (h/latent-inhibition {:params (:baseline h/models) :seed 1 :n-pre 10})
        c1 (h/latent-inhibition {:params (:c1 h/models) :seed 1 :n-pre 10})]
    (is (< (Math/abs (:effect base)) 1e-6))
    (is (> (:effect c1) 0.2))))

(deftest latent-inhibition-is-code-local
  (let [e (h/latent-inhibition-generalization {:params (:c1 h/models) :seed 1})]
    (is (> (e [1.0 :effect]) (e [0.8 :effect]) 0.0))
    (is (< (e [0.0 :effect]) 0.05))))

(deftest association-gives-preconditioning-that-suppression-removes
  (let [none (h/preconditioning {:params (:c2 h/models) :seed 1})
        strong (h/preconditioning {:params (:c2 h/models) :seed 1
                                   :make-stimuli (h/suppressed-stimuli 0.8)})
        off (h/preconditioning {:params (:baseline h/models) :seed 1})]
    (is (> (:effect none) 0.08))
    (is (< (Math/abs (:effect off)) 1e-6))
    (is (< (:effect strong) (/ (:effect none) 3)))))
