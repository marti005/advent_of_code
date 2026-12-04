(require '[clojure.string :as str])

(defn get-squares [grid]
  (let [processed_map (str/split grid #"\n")
        size (count processed_map)]
    (for [select-size (range 2 (inc size))
          index-y (range 0 size) :when (<= (+ select-size index-y) size)
          index-x (range 0 size) :when (<= (+ select-size index-x) size)
          ]
      (->>
       processed_map
       (drop index-y)
       (take select-size)
       (map (comp (partial take select-size)
                  (partial drop index-x)))
       (vec)
       ))
  ))

(defn afforestation [grid]
  (reduce (fn [count square]
           (let [corners (list (first (first square))
                          (first (last square))
                          (last (first square))
                          (last (last square)) )]
             (if (every? (partial = \#) corners)
              (inc count)
              count))) 
            0 (get-squares grid)))

(defn afforestation-rotated [grid]
  (let [processed-grid (str/split grid #"\n")
        tree-coords (set (for [y (range 0 (count grid))
                              x (range 0 (count grid)) :when (= \# (get (get processed-grid y) x))]
                          [x y]))]
        (quot
       (count
        (for [[r1 c1] tree-coords
              [r2 c2] tree-coords
              :when (not= [r1 c1] [r2 c2])
              :let [dr (- r2 r1)
                    dc (- c2 c1)]
              :when (and (tree-coords [(- r2 dc) (+ c2 dr)])
                         (tree-coords [(- r1 dc) (+ c1 dr)]))]
          1))
       4)))