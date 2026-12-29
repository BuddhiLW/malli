(ns malli.impl.platform-test
  "What Malli expects from every `malli.impl.platform`. Uses only portable code, so
  that a new platform can run this namespace first, before malli.core loads."
  (:require [clojure.test :refer [are deftest is testing]]
            [malli.impl.platform :as platform]))

(defn- throws? [f]
  (try (f) false (catch #?(:cljs :default, :default Exception) _ true)))

(deftest max-double-test
  (is (< 1.0E308 platform/max-double ##Inf))
  (testing "is the largest finite double"
    (is (= ##Inf (* 2.0 platform/max-double)))
    (is (= ##Inf (platform/next-up platform/max-double)))))

(deftest next-up-test
  (testing "is greater, by a few units in the last place at most"
    (are [x] (let [x' (platform/next-up x)]
               (and (< x x')
                    (<= (- x' x) (max 1.0E-300 (* 4.5E-16 (max x (- x)))))))
      0.0 1.0 -1.0 0.1 1.5 1.0E15 1.0E300 -1.0E300 (- platform/max-double))))

(deftest parse-date-test
  (testing "returns the inst? type of the platform"
    (is (inst? (platform/parse-date "2018-04-27T18:25:37Z"))))
  (testing "supported shapes, milliseconds since the epoch"
    (are [s ms] (= ms (inst-ms (platform/parse-date s)))
      "2018-04-27" 1524787200000
      "2018-04-27T18:25:37Z" 1524853537000
      "2018-04-27T18:25:37.1Z" 1524853537100
      "2018-04-27T18:25:37.123Z" 1524853537123
      "2018-04-27T18:25:37.123456Z" 1524853537123
      "2018-04-27T18:25:37.123+0000" 1524853537123
      "2018-04-27T20:25:37.123+0200" 1524853537123
      "2018-04-27T16:25:37.123-0200" 1524853537123
      "2018-04-27T08:00:00+03:00" 1524805200000))
  (testing "throws on anything else"
    (is (throws? #(platform/parse-date "abba")))))

(deftest format-date-test
  (testing "UTC, always with milliseconds"
    (are [in out] (= out (platform/format-date (platform/parse-date in)))
      "2018-04-27" "2018-04-27T00:00:00.000Z"
      "2018-04-27T18:25:37.1Z" "2018-04-27T18:25:37.100Z"
      "2018-04-27T20:25:37.123+0200" "2018-04-27T18:25:37.123Z")))

;; ClojureScript has no parse-uri
#?(:cljs nil
   :default
   (deftest parse-uri-test
     (is (= "http://example.com" (str (platform/parse-uri "http://example.com"))))))
