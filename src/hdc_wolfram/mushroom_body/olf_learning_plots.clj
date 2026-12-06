(ns hdc-wolfram.mushroom-body.olf-learning-plots
  "Wolfram plots of the mushroom body experiments in
  `hdc-wolfram.mushroom-body.olf-learning`. Needs a Wolfram kernel.

  Outside a REPL, put JLink on the classpath, otherwise `wl/start!` fails
  adding it at runtime:
    clojure -Sdeps '{:deps {wolfram/jlink {:local/root \"/opt/WolframEngine/SystemFiles/Links/JLink/JLink.jar\"}}}' -M ..."
  (:require
   [hdc-wolfram.mushroom-body.olf-learning :as mb]
   [wolframite.api.v1 :as wl]
   [wolframite.wolfram :as w]))

(defn- curve-plot
  "Response probability on each trial, one line per stimulus, all on the
  shared trial axis (mixtures shown twice per block stay aligned)."
  [title {:keys [trial-curves]}]
  (w/ListLinePlot
   (vec (vals trial-curves))
   (w/-> w/PlotLabel title)
   (w/-> w/PlotLegends (mapv name (keys trial-curves)))
   (w/-> w/PlotRange [[0 w/All] [0 1]])
   (w/-> w/PlotMarkers w/Automatic)
   (w/-> w/AxesLabel ["trial" "P(response)"])
   (w/-> w/ImageSize 360)))

(defn- generalization-plot []
  (let [behaviour (:test (mb/generalization))
        kc (mb/code-overlap-curve)
        {:keys [kc-sparsity odor-pn-count n-pn]} mb/default-params
        pn-chance (/ (double odor-pn-count) n-pn)]
    (w/ListLinePlot
     [(vec (map vector (keys behaviour) (vals behaviour)))
      (vec (for [[q o] kc] [q (mb/chance-corrected o kc-sparsity)]))
      (vec (for [q (keys kc)] [q (mb/chance-corrected q pn-chance)]))]
     (w/-> w/PlotLabel "Generalization after A+ training")
     (w/-> w/PlotLegends ["P(response) to variant"
                          "KC code overlap, chance-corrected"
                          "PN overlap, chance-corrected"])
     (w/-> w/PlotRange [-0.15 1])
     (w/-> w/PlotMarkers w/Automatic)
     (w/-> w/AxesLabel ["PN overlap with A" ""])
     (w/-> w/ImageSize 360))))

(defn results-grid
  "All experiments as one Wolfram grid. (Not GraphicsGrid: it cannot lay out
  plots with legends.)"
  []
  (w/Grid
   [[(curve-plot "Absolute conditioning (A+)" (mb/absolute-conditioning))
     (curve-plot "Differential conditioning (A+ B-)" (mb/differential-conditioning))]
    [(curve-plot "Acquisition and extinction" (mb/extinction))
     (generalization-plot)]
    [(curve-plot "Negative patterning (A+ B+ AB-)" (mb/negative-patterning))
     (curve-plot "Positive patterning (A- B- AB+)" (mb/positive-patterning))]]
   (w/-> w/Spacings [2 2])))

(defn export-results!
  "Render all experiments to a PNG at `path`; returns the path."
  [path]
  (wl/! (w/Export path (results-grid)))
  path)

(comment
  (wl/start!)
  (export-results! "/tmp/mushroom-body.png"))
