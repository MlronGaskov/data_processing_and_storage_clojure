(ns tasks.c2-test
  (:require [clojure.test :refer :all]
            [tasks.c2 :as c2]))

(deftest c2-first-10
  (is (= (take 10 c2/primes)
         [2 3 5 7 11 13 17 19 23 29])))

(deftest c2-sanity-under-100
  (let [ps (set (take-while #(<= % 100) c2/primes))]
    (doseq [n (range 2 101)]
      (let [prime? (every? #(pos? (mod n %))
                           (range 2 (inc (Math/floor (Math/sqrt n)))))]
        (is (= (contains? ps n) prime?))))))
