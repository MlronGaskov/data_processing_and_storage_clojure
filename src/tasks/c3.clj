(ns tasks.c3)

(defn pfilter-blocked
  ([pred coll] (pfilter-blocked pred coll 1024 3))
  ([pred coll block-size] (pfilter-blocked pred coll block-size 3))
  ([pred coll block-size par]
   (assert (pos? block-size) "block-size must be >= 1")
   (let [blocks (partition-all block-size coll)
         futs   (map (fn [blk]
                       (future (doall (filter pred blk))))
                     blocks)]
     (letfn [(prefetch [fs n]
               (when (and (pos? n) (seq fs)) 
                 (first fs)
                 (recur (rest fs) (dec n))))
             (flatten-futs [fs]
               (lazy-seq
                (when-let [s (seq fs)]
                  (prefetch (rest s) (dec par))
                  (concat @(first s)
                          (flatten-futs (rest s))))))]
       (flatten-futs futs)))))
