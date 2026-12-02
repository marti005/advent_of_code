(def color-vals {\r 0 \o 1 \y 2 \g 3 \b 4 \v 5})

(defn robot-steps [instructions]
    (reduce (fn [cur_pos next_color] 
              (let [next_val (get color-vals next_color)
                    offset_pos (mod cur_pos 6)
                    diff (abs (- next_val offset_pos))]
                (if (> next_val offset_pos)
                  (+ cur_pos diff)
                  (+ cur_pos (- 6 diff)))))
            0 instructions))

(defn robot-steps-rearranged [instructions]
  (robot-steps (apply str (sort #(let [val1 (color-vals %1)
                                       val2 (color-vals %2)]
                                   (cond (and (= val1 0) (= val2 0)) false
                                         (= val1 0) true
                                         (= val2 0) false
                                         :else
                                         (> val1 val2))) instructions))))