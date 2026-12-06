(ns hdc-wolfram.attic.olf-learning-sdm-scratch
  (:require
   [wolframite.api.v1 :as wl]
   [wolframite.runtime.defaults]
   [wolframite.tools.hiccup :as wh]
   [wolframite.wolfram :as w]
   [wolframite.impl.wolfram-syms.intern :as wi]))

;;

;; Paper:
;;
;; https://www.cell.com/current-biology/fulltext/S0960-9822(16)31288-X#mmc1
;;

;; - Projection Neurons (PNs)
;; - Kenyon Cells (KCs)
;; - PN-KC connectivity matrix (either plastic or not)
;; - downstream readers: extrinsic neurons (ENs)
;; - EN-KC connectivity matrix (plastic)
;;

;;
;;
;;
;;  address register              PN-KC connectivity matrix
;;                                = pn-kc-synapses
;;
;;   PN
;;  +---+                         +---------------+
;;  | 0 |                         | 0 1 0 0 0 0 0 |  rows: PN
;;  | 0 |                         | ...           |  columns: KC,   KC-count: ~ 170.000
;;  | 1 |                         |               |
;;  | . | ----------------------> |               |
;;  | . |                         |               |
;;  +---+                         +---------------+  PN-count x KC-count
;;                                  |
;;   activations                    |
;;   PN-count: ~ 800 - 900          |
;;                                  |  inner product
;;                                  v
;;                               +----------------+
;;                               |  2 0 0 1 ...   |  `kc-inputs`     = dot product (pn-activations vector,  PN-KC-connectiviy matrix)
;;                               +----------------+
;;                                  |
;;                                  |
;;                                  | top-p   5%
;;                                  v
;;                               +----------------+
;;                               |   1 0 0 0 ...  |   `kc-activations` |  output register
;;                               +----------------+
;;                                                   👉 is a sparse hypervector / a neuronal ensemble
;;
;;                                     |
;;                                     |
;;                                     |
;;                                     v
;;                                downstream readers
;;
;;                               ...
;;
;;

;;
;; # Preference readout
;;
;;
;;
;;                               +--------------------+
;;   kc-activations -----------> |                    |    KC-EN connectivity matrix
;;                               |                    |
;;                               +--------------------+
;;                                          |              EN-count = 2         (?)
;;                                          |
;;                                          | inner prouct
;;                                          v
;;                              +---------------------+
;;                              |  200      ,    500  |   en-inputs = dot product(kc-activations vector, KC-EN-connectivity matrix)
;;                              +---------------------+
;;                                                        extrinsic neurons

;;                                EN+         EN-
;;
;;                               preference:   EN+ - EN-
;;
;;
;;
;;

;;
;; # Reward pathway / plasticity
;;
;;
;; - reward neuron
;; - plasticity at the pn-kc synapses
;; - learning related plasticity at the kc-en synapses

;; # The mushrooom body circuit model

;; - biologically constraint neuronal network
;; - binary neurons
;; - global feedback inhibition
;; - reward-based synaptic modifications
;; - learning in  input region PN-KC synapses and output region KC-EN synapses

;; # Projection neuron to Kenyon cell (kc) connectivity

(def hyperparameters
  {:pn-kc
   {:alpha-plus 0.006 :alpha-minus 0.007
    :g-0 0.2
    :g-max 0.4
    :g-min 0
    :class-II-pn-kc-count-range [5 15]
    :class-I-pn-kc-count-range [45 55]}})

;; 1. draw for each kc j a number of connections, kc-connection-count from a uniform distribution over
;;    a user definend interval
;;    5-15 for class II and 45-55 for class I

;; 2. Randomly choose kc-connection-count unrepeated projection neurons (pn)  that kc j connects to
;; 3. The chosen connectivity is stored in `connectivity-matrix-pn-kc` using 1 for exiting connections and 0 otherwise.
;; 3. The synapic weight amon pn-kc synapses are stored in the matrix `weights-pc-kc` and initiliazed by assigning a non-zero identical weight `g-0`  to all existing pn-kc connections

;; # pn-kc synapses learning rule

;; (the detailed plasticity rule isyet to be discovered)

;; - simple supervised learning rule

;; next-weights

(defn update-pn-kc-weights
  [weights connectivity-matrix reward-signal pn-activations kc-activations])

 ;; ## SDM with Sparse Vectors using Wolfram

(defn create-sparse-vector
  "Create a sparse vector with 1s at given positions"
  [positions total-size]
  (let [rules (map #(vector (inc %) '-> 1) positions)] ; Wolfram uses 1-based indexing
    (wl/! ['SparseArray rules total-size])))

(defn sparse-dot-product
  "Compute dot product of two sparse vectors using Wolfram"
  [sparse-vec1 sparse-vec2]
  (wl/! ['Dot sparse-vec1 sparse-vec2]))

(defn create-random-sparse-matrix
  "Create random sparse connectivity matrix for SDM"
  [rows cols density]
  (wl/! ['SparseArray
         ['RandomReal [0 1] (vector rows cols)]
         '-> ['If ['#'< density] ['RandomReal [0.1 1.0]] 0]]))

(defn top-k-activations
  "Get indices of top-k activations from input vector"
  [inputs k]
  (let [positions (wl/! ['Ordering inputs (- k)])] ; Get top k positions
    (wl/->clj positions)))

(defn create-sdm
  "Create a Sparse Distributed Memory with given parameters"
  [address-size word-size memory-size]
  {:address-size address-size
   :word-size word-size
   :memory-size memory-size
   :addresses (wl/! ['Table ['RandomInteger [0 1] address-size] ['i memory-size]])
   :words (wl/! ['Table ['ConstantArray 0 word-size] ['i memory-size]])})

(defn hamming-distance
  "Calculate Hamming distance between two binary vectors"
  [vec1 vec2]
  (wl/! ['HammingDistance vec1 vec2]))

(defn select-addresses
  "Select memory addresses within threshold distance of input address"
  [sdm input-address threshold]
  (let [addresses (:addresses sdm)]
    (wl/! ['Select ['Range (:memory-size sdm)]
           (fn [i] ['HammingDistance input-address ['Part addresses i]] '< threshold)])))

(defn write-sdm
  "Write data to SDM at addresses similar to input address"
  [sdm input-address data threshold]
  (let [selected-addrs (select-addresses sdm input-address threshold)
        words (:words sdm)]
    (assoc sdm :words
           (wl/! ['ReplacePart words
                  ['Map (fn [i] [i '-> ['Plus ['Part words i] data]]) selected-addrs]]))))

(defn read-sdm
  "Read from SDM by summing words at addresses similar to input"
  [sdm input-address threshold]
  (let [selected-addrs (select-addresses sdm input-address threshold)
        words (:words sdm)]
    (wl/! ['Total ['Part words selected-addrs]])))

 ;; ## ARC AGI Pattern Encoding

(defn grid-to-sparse-vector
  "Convert ARC grid to sparse vector using spatial and color features"
  [grid vector-size]
  (let [dims (wl/->clj (wl/! ['Dimensions grid]))
        height (first dims)
        width (second dims)
        ;; Create position-color features
        positions (for [i (range height)
                        j (range width)
                        :let [color (wl/->clj (wl/! ['Part grid (inc i) (inc j)]))
                              pos-idx (+ (* i width) j)
                              color-offset (* 10 pos-idx)]] ; Each position gets 10 color slots
                    (when (not= color 0) ; Only encode non-zero colors
                      (+ color-offset color)))
        active-positions (filter some? positions)]
    (create-sparse-vector active-positions vector-size)))

(defn encode-arc-pattern
  "Encode ARC input-output pair as address-data pair for SDM"
  [input-grid output-grid vector-size]
  (let [input-vec (grid-to-sparse-vector input-grid vector-size)
        output-vec (grid-to-sparse-vector output-grid vector-size)]
    {:address input-vec
     :data output-vec}))

(defn train-arc-sdm
  "Train SDM on ARC pattern pairs"
  [sdm pattern-pairs threshold]
  (reduce (fn [current-sdm {:keys [address data]}]
            (write-sdm current-sdm address data threshold))
          sdm
          pattern-pairs))

 ;; ## Simplified SDM for ARC patterns

(defn create-simple-sdm
  "Create simple SDM with string-based operations"
  [memory-size]
  (atom {:addresses []
         :patterns []
         :memory-size memory-size}))

(defn store-pattern
  "Store input-output pattern pair in SDM"
  [sdm input-pattern output-pattern]
  (swap! sdm (fn [s]
               (-> s
                   (update :addresses conj input-pattern)
                   (update :patterns conj output-pattern)))))

(defn retrieve-pattern
  "Find most similar stored pattern and return output"
  [sdm query-pattern threshold]
  (let [stored-addresses (:addresses @sdm)
        stored-patterns (:patterns @sdm)
        similarities (map #(wl/! (str "1 - HammingDistance["
                                      (pr-str (wl/->clj query-pattern))
                                      ", "
                                      (pr-str (wl/->clj %))
                                      "] / Length["
                                      (pr-str (wl/->clj query-pattern)) "]"))
                          stored-addresses)]
    (when-let [best-idx (first (keep-indexed
                                (fn [idx sim]
                                  (when (> (wl/->clj sim) threshold) idx))
                                similarities))]
      (nth stored-patterns best-idx))))

 ;; ## Working ARC-SDM Demo

(defn flatten-grid
  "Convert 2D grid to flat vector for pattern matching"
  [grid]
  (wl/->clj (wl/! ['Flatten grid])))

(defn demo-arc-sdm
  "Simple working demo of SDM for ARC patterns"
  []
  (let [sdm (atom {:patterns []})]

    ;; Define simple transformation patterns
    (let [;; Pattern 1: flip checkerboard
          input1 "{{0, 1, 0}, {1, 0, 1}, {0, 1, 0}}"
          output1 "{{1, 0, 1}, {0, 1, 0}, {1, 0, 1}}"

          ;; Pattern 2: shift right
          input2 "{{1, 0, 0}, {0, 1, 0}, {0, 0, 1}}"
          output2 "{{0, 1, 0}, {0, 0, 1}, {1, 0, 0}}"]

      ;; Store patterns as flattened vectors
      (swap! sdm update :patterns conj
             {:input (flatten-grid (wl/! input1))
              :output (flatten-grid (wl/! output1))
              :name "flip-checkerboard"})

      (swap! sdm update :patterns conj
             {:input (flatten-grid (wl/! input2))
              :output (flatten-grid (wl/! output2))
              :name "shift-right"})

      sdm)))

(defn query-arc-pattern
  "Query SDM for pattern transformation"
  [sdm query-grid]
  (let [query-flat (flatten-grid query-grid)
        patterns (:patterns @sdm)]
    (first (filter #(= (:input %) query-flat) patterns))))

 ;; ## Copycat-style Analogies with SDM

(defn string-to-vector
  "Convert letter string to numerical vector for SDM"
  [s]
  (mapv #(- (int %) (int \a)) s))

(defn vector-to-string
  "Convert numerical vector back to letter string"
  [v]
  (apply str (map #(char (+ % (int \a))) v)))

(defn create-copycat-sdm
  "Create SDM for storing letter string transformations"
  []
  (atom {:analogies []}))

(defn store-analogy
  "Store a transformation pattern: source → target"
  [sdm source target]
  (let [source-vec (string-to-vector source)
        target-vec (string-to-vector target)
        ;; Extract transformation pattern
        transformation (mapv - target-vec source-vec)]
    (swap! sdm update :analogies conj
           {:source source
            :target target
            :source-vec source-vec
            :target-vec target-vec
            :transformation transformation
            :length (count source)})))

(defn find-analogy
  "Find similar transformation pattern and apply to query"
  [sdm query]
  (let [query-vec (string-to-vector query)
        analogies (:analogies @sdm)
        ;; Find analogies with same length
        same-length (filter #(= (:length %) (count query)) analogies)]
    (when-let [match (first same-length)]
      (let [transformation (:transformation match)
            result-vec (mapv + query-vec transformation)]
        {:query query
         :match-source (:source match)
         :match-target (:target match)
         :result (vector-to-string result-vec)
         :pattern (str "Change each letter by: " transformation)}))))

(defn find-best-analogy
  "Find the most similar transformation pattern using Wolfram distance metrics"
  [sdm query]
  (let [query-vec (string-to-vector query)
        analogies (:analogies @sdm)
        same-length (filter #(= (:length %) (count query)) analogies)]

    (when (seq same-length)
      ;; Calculate similarity scores using Wolfram
      (let [similarities (map (fn [analogy]
                                (let [source-vec (:source-vec analogy)
                                     ;; Use Wolfram to calculate vector similarity
                                      similarity (wl/! (str "1 - EuclideanDistance["
                                                            (pr-str query-vec)
                                                            ", "
                                                            (pr-str source-vec)
                                                            "] / "
                                                            (count query-vec)))]
                                  {:analogy analogy
                                   :similarity (wl/->clj similarity)}))
                              same-length)
            ;; Sort by similarity score
            best-match (first (sort-by #(- (:similarity %)) similarities))
            analogy (:analogy best-match)]

        (let [transformation (:transformation analogy)
              result-vec (mapv + query-vec transformation)]
          {:query query
           :match-source (:source analogy)
           :match-target (:target analogy)
           :result (vector-to-string result-vec)
           :similarity (:similarity best-match)
           :pattern (str "Apply transformation: " transformation)})))))

(defn extract-pattern-features
  "Extract more sophisticated pattern features for better matching"
  [source target]
  (let [source-vec (string-to-vector source)
        target-vec (string-to-vector target)
        transformation (mapv - target-vec source-vec)]
    {:transformation transformation
     :is-successor? (= transformation [0 0 1])
     :is-predecessor? (= transformation [0 0 -1])
     :is-wrap-around? (or (= transformation [0 0 -25]) ; z→a
                          (= transformation [0 0 25])) ; a→z
     :magnitude (apply max (map #(Math/abs %) transformation))
     :pattern-type (cond
                     (= transformation [0 0 1]) :successor
                     (= transformation [0 0 -1]) :predecessor
                     (= (last transformation) -25) :wrap-z-to-a
                     (every? zero? transformation) :identity
                     :else :other)}))

(defn demonstrate-advanced-copycat []
  (println "\n=== ADVANCED COPYCAT PATTERNS ===")

  ;; Analyze pattern types
  (let [patterns [["abc" "abd"] ["xyz" "xya"] ["def" "dec"] ["pqr" "pqs"]]]
    (doseq [[source target] patterns]
      (let [features (extract-pattern-features source target)]
        (println (str source " → " target ": " (:pattern-type features)
                      " (transform: " (:transformation features) ")"))))))

;; Run advanced demo
(comment (demonstrate-advanced-copycat))

(defn demo-copycat
  "Demonstrate copycat analogies"
  []
  (let [sdm (create-copycat-sdm)]

    ;; Store basic successor patterns
    (store-analogy sdm "abc" "abd") ; last letter +1
    (store-analogy sdm "xyz" "xya") ; last letter wraps around
    (store-analogy sdm "ijk" "ijl") ; last letter +1

    ;; Store predecessor patterns
    (store-analogy sdm "def" "dec") ; last letter -1

    ;; Return the SDM for testing
    sdm))

 ;; ## Hyperdimensional Computing for Copycat Domain

(def hdc-config
  {:dimension 1000 ; High-dimensional vectors (reduced for testing)
   :sparsity 0.05 ; 5% of bits are 1 (sparse)
   :seed 42}) ; For reproducible random vectors

(defn create-hd-vector
  "Create random hyperdimensional vector using Wolfram"
  [dimension sparsity seed]
  (let [num-ones (int (* dimension sparsity))
        positions (wl/! (str "RandomSample[Range[" dimension "], " num-ones ", SeedRandom[" seed "]]"))]
    (create-sparse-vector (map dec (wl/->clj positions)) dimension)))

(defn bind-hd-vectors
  "Bind two HD vectors using element-wise XOR"
  [vec1 vec2]
  (wl/! ['BitXor ['Normal vec1] ['Normal vec2]]))

(defn bundle-hd-vectors
  "Bundle (superpose) multiple HD vectors using majority vote"
  [vectors threshold]
  (let [sum-vec (wl/! ['Total (map #(wl/! ['Normal %]) vectors)])]
    (wl/! ['Map ['If ['#'>= threshold] 1 0] sum-vec])))

(defn create-symbol-codebook
  "Create HD vectors for basic symbols (letters, positions, transformations)"
  []
  (let [dim (:dimension hdc-config)
        sparsity (:sparsity hdc-config)]
    {:letters
     (into {} (map-indexed
               (fn [i letter]
                 [(str letter) (create-hd-vector dim sparsity (+ 100 i))])
               "abcdefghijklmnopqrstuvwxyz"))

     :positions
     (into {} (map-indexed
               (fn [i pos]
                 [pos (create-hd-vector dim sparsity (+ 200 i))])
               (range 5))) ; Support strings up to length 5

     :transformations
     {:successor (create-hd-vector dim sparsity 300)
      :predecessor (create-hd-vector dim sparsity 301)
      :identity (create-hd-vector dim sparsity 302)
      :wrap-around (create-hd-vector dim sparsity 303)}}))

(defn encode-string-to-hd
  "Encode a string as hyperdimensional vector using binding of letters and positions"
  [string codebook]
  (let [letters (:letters codebook)
        positions (:positions codebook)
        letter-vecs (map-indexed
                     (fn [pos letter]
                       (bind-hd-vectors
                        (get letters (str letter))
                        (get positions pos)))
                     string)]
    (bundle-hd-vectors letter-vecs 1))) ; Bundle all position-letter pairs

(defn encode-transformation-to-hd
  "Encode a string transformation as HD vector"
  [source-string target-string codebook]
  (let [source-hd (encode-string-to-hd source-string codebook)
        target-hd (encode-string-to-hd target-string codebook)
        transform-type (let [features (extract-pattern-features source-string target-string)]
                         (:pattern-type features))
        transform-hd (get-in codebook [:transformations transform-type])]

    ;; Create transformation vector by binding source, target, and transformation type
    (bind-hd-vectors
     (bind-hd-vectors source-hd target-hd)
     transform-hd)))

(defn create-hdc-copycat-memory
  "Create HD memory for storing copycat analogies in superposition"
  []
  (atom {:codebook (create-symbol-codebook)
         :memory-vector nil
         :transformations []}))

(defn store-hd-analogy
  "Store analogy in superposed HD memory"
  [hd-memory source target]
  (let [codebook (:codebook @hd-memory)
        transform-hd (encode-transformation-to-hd source target codebook)]

    (swap! hd-memory
           (fn [mem]
             (let [current-memory (:memory-vector mem)
                   new-memory (if current-memory
                                (bundle-hd-vectors [current-memory transform-hd] 1)
                                transform-hd)]
               (-> mem
                   (assoc :memory-vector new-memory)
                   (update :transformations conj {:source source :target target})))))))

(defn query-hd-memory
  "Query superposed HD memory for similar transformations"
  [hd-memory query-string]
  (let [codebook (:codebook @hd-memory)
        memory-vec (:memory-vector @hd-memory)]
    (when memory-vec
      ;; For now, return the stored transformations (full implementation would use similarity)
      (:transformations @hd-memory))))

(comment

  (store-analogy
   (create-copycat-sdm)
   "abc" "abd"))

;;
;; TODO
;;
;; # Mushroom body               | Sparse Distributed Memory
;;
;;
;;
;; - sensor-pn synapses  ?       | address decoder
;; - pn activations              | address decoder activations
;; - pn-kc synapses matrix       | content madrix
;;
;; - kc-count                    | word length
;; - kc sparsenes                | content word sparseness

;; missing:
;; - input register
;;
;; - conditionend stimulus ?     | input word
;;

;;
;; # Inhibition Model
;;

;; ## top-p:
;;
;; - calculate synaptic inputs for each neuron
;; - say the top `p` percent are *activated*
;;
;; Alternatives: top-k
;;
;; ## dynamic top-p:
;;
;; - 👉 Braitenberg (1978), G. Palm (2022) suggest dynamic inhibition + iterative lookups
;;      as search process mechanisms, dubbed 'thought pumps'.
;;

;;
;; ## Simple inh. models are sufficient.
;;
;; Conjecture:
;; - you don't need to model spiking interneurons to model a global inhibition

;; Quote:
;;
;; > We simulate feedback inhibition by selecting 5% of Kenyon cells that receive the largest summed inputs and we label these Kenyon cells as activated for each stimulus (Supplemental Experimental Procedures). To verify the efficiency of this implementation, we compare the sets of activated Kenyon cells so generated with the ones by a spiking network with a global feedback inhibition, showing that the two are almost identical (Figure S2A), indicating that this implementation can adequately substitute a computationally more complex spiking model.

;; ---

;; Braitenberg V (1978) Cell assemblies in the cerebral cortex. In: Heim R, Palm G (eds) Proceedings Symposium on theoretical approaches to complex systems 1977. Lecture notes in biomathematics 21, Springer, Berlin, pp 171–188
