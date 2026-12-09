(ns covid-qc.core-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [covid-qc.core :as core]))


(deftest missing-values-test
  (testing "summary maths returns nil rather than NaN or 0 when there's no data"
    (is (nil? (core/mean [])))
    (is (nil? (core/percent 0 0)))
    (is (nil? (core/round-number nil))))
  (is (= 2 (core/mean [1 2 3])))
  (is (= 25 (core/percent 1 4)))
  (is (= 1.23 (core/round-number 1.2345))))


(deftest summarize-ncov-tools-qc-summary-test
  (testing "a plate whose summary hasn't loaded yet has no stats"
    (is (= {:num_libraries 0
            :percent_failed nil
            :percent_excess_ambiguity nil
            :avg_ct_failed_samples nil
            :num_ct_available_failed_samples 0
            :avg_median_depth_coverage nil}
           (core/summarize-ncov-tools-qc-summary nil))))
  (testing "stats over loaded libraries"
    (let [summary [{:genome_completeness 0.99 :qpcr_ct 20 :qc_pass ["PASS"] :median_sequencing_depth 100}
                   {:genome_completeness 0.50 :qpcr_ct 30 :qc_pass ["EXCESS_AMBIGUITY"] :median_sequencing_depth 300}]]
      (is (= {:num_libraries 2
              :percent_failed 50
              :percent_excess_ambiguity 50
              :avg_ct_failed_samples 30
              :num_ct_available_failed_samples 1
              :avg_median_depth_coverage 200}
             (core/summarize-ncov-tools-qc-summary summary))))))


(deftest data-shape-test
  (is (core/records? [{:a 1}]))
  (is (core/records? []))
  (is (not (core/records? {:a 1})))
  (is (core/runs? [{:run_id "R1" :plate_ids [1]}]))
  (is (not (core/runs? [{:id "R1"}]))))


(deftest no-rows-message-test
  (is (= "Select one or more runs to see their plates" (core/plates-no-rows-message {})))
  (is (= "Select a plate to see its libraries" (core/libraries-no-rows-message {})))
  (is (= "No libraries for the selected plate" (core/libraries-no-rows-message {:selected-plate-id 101})))
  (is (= "Sequencing runs couldn't be loaded (see the message above)"
         (core/runs-no-rows-message {:requests {"data/plates_by_run.json" {:status :error}}}))))


(deftest plates-loading?-test
  (let [db-state {:selected-run-ids ["R1"]
                  :requests {"a.json" {:status :loading :tags {:kind :artic-qc :run-id "R1"}}
                             "b.json" {:status :loading :tags {:kind :artic-qc :run-id "R2"}}}}]
    (is (core/plates-loading? db-state))
    (is (not (core/plates-loading? (assoc db-state :selected-run-ids ["R3"]))))))
