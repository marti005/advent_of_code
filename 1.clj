(defn three-more-common [input]
  (->> input
       (reduce (fn [map number]
                 (assoc map number (inc (get map number 0))))
               {})
       (sort-by val >)
       (take 3)
       (keys)
       (reduce *)))

(defn three-least-common [input]
  (->> input
       (reduce (fn [map number]
                 (assoc map number (inc (get map number 0))))
               {})
       (sort-by val <)
       (take 3)
       (keys)
       (reduce *)))