(require '[clojure.string :as str])

(defn flip [ff] (fn [x y] (ff y x)))

(defn foldr
  [f val coll]
  (if (empty? coll) val
      (f (first coll) (foldr f val (rest coll)))))

(defn bTck [succ obj]
  (letfn [(bTck' [v]
            (cond
              (empty? v)     []
              (obj (peek v)) (conj (bTck' (pop v)) (peek v))
              :else          (let [x (peek v)]
                               (recur (foldr (flip conj) (pop v) (succ x))))))]
    (fn [inicial]
      (bTck' [inicial]))))

(defn initial [input]
  [[] input])

(defn objectiu? [[sol input]]
  (if (empty? sol) false
      (every? (fn [[index val]]
                (or (= val (get sol (mod index (count sol))))
                    (= val \?)))
              (map-indexed (fn [index val] [index val]) input)))
  )

(defn next-sol [[sol input]]
  (if (>= (count sol) (count input)) []
          (let [instructions [\r \o \y \g \b \v]]
            (for [i (range 0 (count instructions))] 
              [(conj sol (get instructions i)) input]))
          ))

(defn nombre-min-instruccions [input]
  (->>
   (apply min-key (comp (partial count) (partial first)) ((bTck next-sol objectiu?) (initial input)))
   (first)
   (count)
   ))

(defn min-cost [input]
  (reduce (fn [tally barcode]
            (println [barcode tally])
            (+ tally (nombre-min-instruccions barcode)))
          0 (str/split input #"\n")))