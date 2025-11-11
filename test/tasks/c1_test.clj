(ns tasks.c1-test
  (:require [clojure.test :refer :all]
            [tasks.c1 :as c1]))

(deftest c1-basic
  (is (= (set (c1/strings-no-eq-subseq ["a" "b" "c"] 2))
         #{"ab" "ac" "ba" "bc" "ca" "cb"})))

(deftest c1-counts
  (let [alphabet ["a" "b" "c" "d"]
        k (count alphabet)]
    (doseq [n (range 1 6)]
      (is (= (count (c1/strings-no-eq-subseq alphabet n))
             (* k (long (Math/pow (dec k) (dec n)))))))))

(deftest c1-edge
  (is (= (c1/strings-no-eq-subseq ["x"] 1) '("x")))
  (is (= (c1/strings-no-eq-subseq ["x"] 0) '("")))
  (is (= (c1/strings-no-eq-subseq ["x" "y"] 3)
         '("xyx" "yxy"))))
