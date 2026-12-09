(ns covid-qc.requests-test
  (:require [cljs.test :refer-macros [deftest is testing]]
            [covid-qc.requests :as requests]))

(deftest http-result-test
  (testing "2xx is ok"
    (is (= {:status :ok} (requests/http-result 200 false))))
  (testing "a 404 on an optional file is just missing data"
    (is (= {:status :missing} (requests/http-result 404 true))))
  (testing "a 404 on a required file is an error"
    (is (= {:status :error :message "File not found (HTTP 404)"}
           (requests/http-result 404 false))))
  (testing "optional only excuses 404s"
    (is (= :error (:status (requests/http-result 500 true))))
    (is (= "Server error (HTTP 503)" (:message (requests/http-result 503 false))))
    (is (= "Request failed (HTTP 418)" (:message (requests/http-result 418 false))))))

(deftest exception-message-test
  (let [wrap (fn [name msg]
               (let [e (js/Error. msg)]
                 (set! (.-name e) name)
                 (ex-info "Promise error" {:error :promise-error} e)))]
    (is (= "File is not valid JSON" (requests/exception-message (wrap "SyntaxError" "Unexpected token"))))
    (is (= "Could not reach the server" (requests/exception-message (wrap "TypeError" "Failed to fetch"))))
    (is (= "Timed out after 30 seconds" (requests/exception-message (wrap "TimeoutError" "signal timed out"))))
    (testing "plain errors fall back to their message"
      (is (= "boom" (requests/exception-message (js/Error. "boom")))))))

(deftest check-body-test
  (is (nil? (requests/check-body [1 2] sequential?)))
  (is (nil? (requests/check-body "anything" nil)))
  (is (= :error (:status (requests/check-body {:a 1} sequential?)))))

(def db-state
  {:requests {"a.json" {:status :error :label "B thing" :message "x"}
              "b.json" {:status :error :label "A thing" :message "y" :dismissed? true}
              "c.json" {:status :error :label "A other" :message "z"}
              "d.json" {:status :loading :tags {:kind :artic-qc :run-id "R1"}}
              "e.json" {:status :ok :tags {:kind :artic-qc :run-id "R2"}}
              "f.json" {:status :missing}}})

(deftest errors-test
  (testing "undismissed errors only, sorted by label"
    (is (= ["c.json" "a.json"] (map first (requests/errors db-state)))))
  (testing "dismiss hides an error"
    (is (= ["c.json"] (map first (requests/errors (requests/dismiss db-state "a.json")))))))

(deftest loading?-test
  (is (requests/loading? db-state {:kind :artic-qc}))
  (is (requests/loading? db-state {:kind :artic-qc :run-id #{"R1" "R2"}}))
  (is (not (requests/loading? db-state {:kind :artic-qc :run-id #{"R2"}})))
  (is (not (requests/loading? db-state {:kind :amplicon-depth}))))
