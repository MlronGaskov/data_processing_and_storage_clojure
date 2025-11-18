(ns tasks.c3-test
  (:require [clojure.test :refer :all]
            [tasks.c3 :as c3]))

(deftest c3-correctness-finite
  (let [xs (range 10000)
        p  (fn [x] (zero? (mod (* x x 13) 7)))]
    (is (= (doall (filter p xs))
           (doall (c3/pfilter-blocked p xs 257))))))

(deftest c3-laziness-infinite
  (is (= (take 5 (c3/pfilter-blocked even? (iterate inc 1) 10))
         [2 4 6 8 10])))

(deftest ^:performance c3-timing-demo
  (let [xs  (range 1 5000000)
        p   (fn [n]
              (cond
                (< n 2) false
                (= n 2) true
                (even? n) false
                :else (let [lim (long (Math/sqrt n))]
                        (not-any? #(zero? (mod n %))
                                  (range 3 (inc lim) 2)))))]
    (println "Serial (filter):")
    (time (count (doall (filter p xs))))
    (println "Parallel (pfilter-blocked, 4096):")
    (time (count (doall (c3/pfilter-blocked p xs 4096))))))
