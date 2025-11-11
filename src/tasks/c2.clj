(ns tasks.c2)

(defn sieve
  [nums]
  (lazy-seq 
    (let [p (first nums)] 
       (cons p (sieve (filter #(not (zero? (mod % p))) (rest nums)))))))

(def primes
  (sieve (iterate inc 2)))
