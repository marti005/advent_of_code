(defn robot-steps [instructions]
  (let [vals {\r 0 \o 1 \y 2 \g 3 \b 4 \v 5}]
    (reduce (fn [cur_pos next_color] 
              (let [next_val (get vals next_color)
                    offset_pos (mod cur_pos 6)
                    diff (abs (- next_val offset_pos))]
                (if (> next_val offset_pos)
                  (+ cur_pos diff)
                  (+ cur_pos (- 6 diff)))))
            0 instructions)))