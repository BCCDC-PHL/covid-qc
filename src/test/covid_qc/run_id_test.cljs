(ns covid-qc.run-id-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [covid-qc.run-id :as run-id]))


(deftest run-date-test
  (testing "6-digit MiSeq/NextSeq dates are expanded to 8 digits"
    (is (= "20220315" (run-id/run-date "220315_M01234_0123_000000000-ABCDE")))
    (is (= "20240102" (run-id/run-date "240102_VH00123_45_AAC5YJ2M5"))))
  (testing "8-digit i100 dates are kept as-is"
    (is (= "20251201" (run-id/run-date "20251201_SH01234_0012_ASC2104829-SC3"))))
  (testing "unrecognized run IDs return nil"
    (is (nil? (run-id/run-date "not_a_run")))
    (is (nil? (run-id/run-date "1234567_X")))
    (is (nil? (run-id/run-date nil)))))


(deftest compare-run-ids-test
  (let [run-ids ["220315_M01234_0123_000000000-ABCDE"
                 "20251201_SH01234_0012_ASC2104829-SC3"
                 "251115_VH00123_88_AAFFGG2M5"
                 "20251203_SH01234_0013_ASC2104830-SC3"
                 "240102_VH00123_45_AAC5YJ2M5"
                 "junk"]]
    (testing "runs sort by date regardless of 6- or 8-digit prefix"
      (is (= ["20251203_SH01234_0013_ASC2104830-SC3"
              "20251201_SH01234_0012_ASC2104829-SC3"
              "251115_VH00123_88_AAFFGG2M5"
              "240102_VH00123_45_AAC5YJ2M5"
              "220315_M01234_0123_000000000-ABCDE"
              "junk"]
             (reverse (sort run-id/compare-run-ids run-ids)))))
    (testing "same-date runs are tie-broken by full run ID"
      (is (neg? (run-id/compare-run-ids "251201_M01234_0001_A"
                                        "251201_M01234_0002_A"))))))
