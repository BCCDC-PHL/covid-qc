(ns covid-qc.requests
  "Loading JSON data files, with every request's progress recorded in the
  app db so the UI can show what's loading and what went wrong.

  Each request is stored under [:requests url] as a map:

    {:status    :loading | :ok | :missing | :error
     :label     \"ARTIC QC for run X\"     ; human-readable, for messages
     :message   \"File not found (HTTP 404)\" ; set when :status is :error
     :optional? true                        ; a 404 is expected, not an error
     :tags      {:kind :artic-qc :run-id \"X\"}   ; for filtering
     :retry     (fn [] ...)}                ; re-runs the same request

  `:missing` is an optional file that wasn't there. It isn't shown as an
  error."
  (:require-macros [cljs.core.async.macros :refer [go]])
  (:require [cljs.core.async.interop :refer-macros [<p!]]))

(def timeout-ms
  "Give up on a request after this long."
  30000)

(defn http-error-message
  "A short, human-readable explanation of a failed HTTP status."
  [status]
  (case status
    404 "File not found (HTTP 404)"
    403 "Access denied (HTTP 403)"
    (if (>= status 500)
      (str "Server error (HTTP " status ")")
      (str "Request failed (HTTP " status ")"))))

(defn exception-message
  "A short, human-readable explanation of an exception thrown while
  fetching or parsing. `<p!` wraps promise rejections in an ExceptionInfo
  whose cause is the original JS error."
  [e]
  (let [^js err (or (ex-cause e) e)]
    (case (.-name err)
      "TimeoutError" (str "Timed out after " (/ timeout-ms 1000) " seconds")
      "SyntaxError" "File is not valid JSON"
      "TypeError" "Could not reach the server"
      (or (ex-message e) (.-message err) (str err)))))

(defn http-result
  "Classify an HTTP status as a request result (minus any body handling)."
  [status optional?]
  (cond
    (<= 200 status 299) {:status :ok}
    (and optional? (= 404 status)) {:status :missing}
    :else {:status :error :message (http-error-message status)}))

(defn check-body
  "Returns nil if `body` passes `valid?` (or there's no `valid?`), otherwise
  an error result."
  [body valid?]
  (when (and valid? (not (valid? body)))
    {:status :error :message "File has an unexpected format"}))

(defn fetch-json!
  "GET `url`, parse it as JSON (keywordizing keys) and call `on-success`
  with the result. Progress and any failure are recorded in `db` under
  [:requests url]; nothing is thrown.

  Options:
    :label      human-readable name of what's being loaded (required)
    :on-success (fn [body]) called with the parsed data
    :valid?     predicate the parsed data must satisfy
    :optional?  true if a 404 just means there's no data
    :tags       extra data to store on the request, for filtering"
  [db url {:keys [label on-success valid? optional? tags] :as opts}]
  (swap! db assoc-in [:requests url] {:status :loading
                                      :label label
                                      :optional? optional?
                                      :tags tags
                                      :retry #(fetch-json! db url opts)})
  (go
    (let [result
          (try
            (let [^js response (<p! (js/fetch url #js {:signal (js/AbortSignal.timeout timeout-ms)}))
                  http (http-result (.-status response) optional?)]
              (if (not= :ok (:status http))
                http
                (let [body (js->clj (<p! (.json response)) :keywordize-keys true)]
                  (or (check-body body valid?)
                      (do (when on-success (on-success body))
                          {:status :ok})))))
            (catch :default e
              (js/console.error "Failed to load" url e)
              {:status :error :message (exception-message e)}))]
      (swap! db update-in [:requests url] #(-> % (dissoc :message) (merge result))))))

;; Queries over the request map

(defn errors
  "Failed requests that haven't been dismissed, as [url request] pairs."
  [db-state]
  (->> (:requests db-state)
       (filter (fn [[_ r]] (and (= :error (:status r)) (not (:dismissed? r)))))
       (sort-by (comp :label second))))

(defn loading?
  "True if any request whose :tags contain all of `tags` is still loading.
  A tag value may be a set, meaning \"any of these\"."
  [db-state tags]
  (letfn [(tag-matches? [request-tags [k v]]
            (if (set? v)
              (contains? v (get request-tags k))
              (= v (get request-tags k))))]
    (some (fn [r]
            (and (= :loading (:status r))
                 (every? #(tag-matches? (:tags r) %) tags)))
          (vals (:requests db-state)))))

(defn dismiss
  "Hide a failed request's error message."
  [db-state url]
  (assoc-in db-state [:requests url :dismissed?] true))
