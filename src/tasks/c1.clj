(ns tasks.c1)

(defn strings-no-eq-subseq
  [alphabet n]
  (cond
    (neg? n) (throw (ex-info "n must be >= 0" {:n n}))
    (= n 0) '("")
    (= n 1) (seq alphabet)
    :else
    (let [step
          (fn [acc _]
            (->> acc
                 (map (fn [s]
                        (let [last-ch (subs s (dec (count s)))]
                          (->> alphabet
                               (remove #(= last-ch %))
                               (map #(str s %))))))
                 (reduce concat)))]
      (reduce step (seq alphabet) (range (dec n))))))
