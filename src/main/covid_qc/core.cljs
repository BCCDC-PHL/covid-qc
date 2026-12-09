(ns covid-qc.core
  (:require [clojure.set]
            [clojure.string]
            [reagent.core :as r]
            [reagent.dom.client :as rdomc]
            [ag-grid-community :as ag-grid-community]
            [ag-charts-community :as ag-charts-community]
            [covid-qc.components :as c]
            [covid-qc.requests :as requests]))

(defonce db (r/atom {}))


(def app-version "v0.4.1")


(def genome-completeness-qc-threshold 0.85)


(defn mean
  "Calculate the arithmetic mean of a collection of numbers.
  Returns nil for an empty collection."
  [coll]
  (when (seq coll)
    (/ (reduce + coll) (count coll))))


(defn percent
  "`n` as a percentage of `total`, or nil if `total` is zero."
  [n total]
  (when (pos? total)
    (* (/ n total) 100)))


(defn round-number
  "Round to 2 decimal places. Missing values stay missing rather than
  becoming 0."
  [f]
  (when (number? f)
    (/ (.round js/Math (* 100 f)) 100)))


(defn proportion-to-percent [x]
  (* x 100))


(defn in? 
  "true if coll contains elem"
  [coll elem]  
  (some #(= elem %) coll))


;; Data loading
;;
;; Every load goes through `requests/fetch-json!`, which records progress
;; and failures under :requests in the db (see covid-qc.requests).

(defn records?
  "True if `x` is a sequence of maps, the shape of every QC data file."
  [x]
  (and (sequential? x) (every? map? x)))


(defn runs? [x]
  (and (records? x) (every? :run_id x)))


(defn load-plates-by-run []
  (requests/fetch-json! db "data/plates_by_run.json"
                        {:label "Sequencing runs"
                         :valid? runs?
                         :tags {:kind :runs}
                         :on-success #(swap! db assoc :runs %)}))


(defn load-ncov-tools-qc-summary [run-id plate-id]
  (requests/fetch-json! db (str "data/ncov-tools-summary/" run-id "_" plate-id "_summary_qc.json")
                        {:label (str "ncov-tools summary for " run-id " plate " plate-id)
                         :valid? records?
                         :tags {:kind :ncov-tools-summary :run-id run-id :plate-id plate-id}
                         :on-success #(swap! db assoc-in [:ncov-tools-qc-summaries plate-id] %)}))


(defn summarize-artic-qc-summary-by-plate 
  "Take a full artic 'qc' and compute some relevant summary stats for a specific plate"
  [artic-qc-summary plate-id]
  (let [artic-qc-summary-for-plate (filter #(= (:plate_id %) plate-id) artic-qc-summary)
        num-libraries (count artic-qc-summary-for-plate)
        failed-libraries (filter #(< (/ (:genome_completeness %) 100) genome-completeness-qc-threshold) artic-qc-summary-for-plate)
        num-failed (count failed-libraries)
        percent-failed (percent num-failed num-libraries)]
    {:num_libraries num-libraries
     :percent_failed percent-failed}))


(defn summarize-ncov-tools-qc-summary 
  "Take a full ncov-tools 'summary_qc' and compute some relevant summary stats"
  [ncov-tools-qc-summary]
  (let [num-libraries (count ncov-tools-qc-summary)
        failed-libraries (filter #(< (:genome_completeness %) genome-completeness-qc-threshold) ncov-tools-qc-summary)
        num-failed (count failed-libraries)
        percent-failed (percent num-failed num-libraries)
        avail-ct-failed (filter #(and (not (nil? %)) (not (zero? %))) (map :qpcr_ct failed-libraries))
        avg-ct-failed (mean avail-ct-failed)
        num-ct-avail-failed (count avail-ct-failed)
        num-excess-ambig (count (filter #(contains? (set (:qc_pass %)) "EXCESS_AMBIGUITY") ncov-tools-qc-summary))
        percent-excess-ambig (percent num-excess-ambig num-libraries)
        avg-median-depth (mean (keep :median_sequencing_depth ncov-tools-qc-summary))]
    {:num_libraries num-libraries
     :percent_failed percent-failed
     :percent_excess_ambiguity percent-excess-ambig
     :avg_ct_failed_samples avg-ct-failed
     :num_ct_available_failed_samples num-ct-avail-failed
     :avg_median_depth_coverage avg-median-depth}))


(defn load-artic-qc-summary [run-id]
  (requests/fetch-json! db (str "data/artic-qc/" run-id "_qc.json")
                        {:label (str "ARTIC QC for " run-id)
                         :valid? records?
                         :tags {:kind :artic-qc :run-id run-id}
                         :on-success #(swap! db assoc-in [:artic-qc-summaries run-id] %)}))


(defn library-selected? [db-state library-id]
  (some #(= library-id (:library_id %)) (:selected-libraries db-state)))


(defn load-amplicon-coverage
  "Load amplicon depths for a library. Not every library has them (e.g.
  some controls), so a missing file isn't treated as an error. Results that
  arrive after the library has been deselected are dropped."
  [run-id library-id]
  (requests/fetch-json! db (str "data/ncov-tools-qc-sequencing/" run-id "/" library-id "_amplicon_depth.json")
                        {:label (str "Amplicon depths for " library-id)
                         :valid? records?
                         :optional? true
                         :tags {:kind :amplicon-depth :library-id library-id}
                         :on-success #(when (library-selected? @db library-id)
                                        (swap! db assoc-in [:selected-amplicon-coverage (keyword library-id)] %))}))


(defn get-selected-rows
  "Selected rows of the grid that fired selectionChanged event `e`."
  [^js e]
  (map (fn [^js node] (js->clj (.-data node) :keywordize-keys true))
       (.getSelectedNodes (.-api e))))


(defn expand-run 
  "Takes a run with shape {:run_id 'RUNID' :plate_ids [1 2 3]}
  and expands to ({:run_id 'RUNID' :plate_id 1} {:run_id 'RUNID' :plate_id 2} {:run_id 'RUNID' :plate_id 3})"
  [run]
  (let [run-id (:run_id run)
        plate-ids (:plate_ids run)]
    (map #(assoc {:run_id run-id} :plate_id %) plate-ids)))


(defn plate-selected [e]
  (let [selected-plate-id (:plate_id (first (get-selected-rows e)))]
    (swap! db assoc-in [:selected-plate-id] selected-plate-id)))


(defn run-selected
  "Loads QC data for any runs that weren't already selected."
  [e]
  (let [previously-selected-run-ids (:selected-run-ids @db)
        currently-selected-run-ids (map :run_id (get-selected-rows e))
        newly-selected-run-ids (clojure.set/difference (set currently-selected-run-ids)
                                                       (set previously-selected-run-ids))
        newly-selected-runs (filter #(contains? newly-selected-run-ids (:run_id %)) (:runs @db))]
    (doseq [{:keys [run_id plate_id]} (mapcat expand-run newly-selected-runs)]
      (load-ncov-tools-qc-summary run_id plate_id))
    (doseq [run-id newly-selected-run-ids]
      (load-artic-qc-summary run-id))
    (swap! db assoc :selected-run-ids currently-selected-run-ids)))


(defn restore-run-selection
  "Select the runs recorded in the db once the runs grid has rows. The grid
  forgets its selection when it remounts (in development, Reagent remounts
  the whole app on every hot reload), and this keeps the checkboxes in step
  with the other tables. Selects them in one call so there's a single
  selectionChanged event."
  [^js e]
  (let [selected-run-ids (set (:selected-run-ids @db))
        api (.-api e)
        nodes #js []]
    (when (seq selected-run-ids)
      (.forEachNode api (fn [^js node]
                          (when (contains? selected-run-ids (.-id node))
                            (.push nodes node))))
      (.setNodesSelected api #js {:nodes nodes :newValue true}))))


(defn library-selected
  "Loads amplicon depths for the selected libraries."
  [e]
  (let [selected-libraries (get-selected-rows e)]
    (swap! db assoc :selected-libraries selected-libraries :selected-amplicon-coverage nil)
    (doseq [{:keys [run_id library_id]} selected-libraries]
      (load-amplicon-coverage run_id library_id))))


(defn library-id-to-well [lib-id]
  (if lib-id
    (cond
      (re-find #"POS" lib-id) "G12"
      (re-find #"NEG" lib-id) "H12"
      :else (last (clojure.string/split lib-id #"-")))
    "-"))


;; Row data for tables and plots

(defn runs-row-data [runs]
  (map #(select-keys % [:run_id :num_fastq_symlink_pairs :num_covid19_production_samples_in_samplesheet])
       runs))


(defn plates-row-data [db-state]
  (let [selected-runs (filter #(in? (:selected-run-ids db-state) (:run_id %)) (:runs db-state))
        plates-for-selected-runs (mapcat expand-run selected-runs)
        add-tree-link #(assoc % :tree_link (str "data/ncov-tools-plots/tree-snps/" (:run_id %) "_" (:plate_id %) "_tree_snps.pdf"))
        add-coverage-link #(assoc % :coverage_profile_link (str "data/ncov-tools-plots/depth-by-position/" (:run_id %) "_" (:plate_id %) "_depth_by_position.pdf"))
        add-heatmap-link #(assoc % :coverage_heatmap_link (str "data/ncov-tools-plots/depth-heatmap/" (:run_id %) "_" (:plate_id %) "_amplicon_coverage_heatmap.pdf"))
        merge-artic-qc-summary #(merge % (summarize-artic-qc-summary-by-plate (get (:artic-qc-summaries db-state) (:run_id %)) (:plate_id %)))
        merge-ncov-tools-qc-summary-summary #(merge % (summarize-ncov-tools-qc-summary (get (:ncov-tools-qc-summaries db-state) (:plate_id %))))]
    (->> plates-for-selected-runs
         (map add-tree-link)
         (map add-coverage-link)
         (map add-heatmap-link)
         (map merge-ncov-tools-qc-summary-summary)
         (map merge-artic-qc-summary)
         (map #(update % :percent_failed round-number))
         (map #(update % :percent_excess_ambiguity round-number))
         (map #(update % :avg_ct_failed_samples round-number))
         (map #(update % :avg_median_depth_coverage round-number)))))


(defn libraries-row-data [db-state]
  (let [join-by-comma #(clojure.string/join ", " %)
        selected-plate-ncov-tools-qc-summary (get (:ncov-tools-qc-summaries db-state) (:selected-plate-id db-state))
        selected-ncov-tools-qc (map #(dissoc % :genome_completeness) selected-plate-ncov-tools-qc-summary)
        selected-artic-qc (filter #(= (:plate_id %) (:selected-plate-id db-state)) (apply concat (vals (:artic-qc-summaries db-state))))
        selected-merged-qc (map #(apply merge %) (vals (group-by :library_id (concat selected-ncov-tools-qc selected-artic-qc))))
        added-well (map #(assoc % :well (library-id-to-well (:library_id %))) selected-merged-qc)
        concat-qc-flags (map #(update % :qc_pass join-by-comma) added-well)]
    (map #(update % :qpcr_ct round-number) concat-qc-flags)))


(defn selected-plate-ncov-tools-qc-summary [db-state]
  (get (:ncov-tools-qc-summaries db-state) (:selected-plate-id db-state)))


(defn completeness-by-ct-data [db-state]
  (->> (selected-plate-ncov-tools-qc-summary db-state)
       (map #(select-keys % [:library_id :qpcr_ct :genome_completeness]))
       (map #(update % :genome_completeness proportion-to-percent))
       (filter #(some? (:qpcr_ct %)))))


(defn variants-histogram-data [db-state]
  (map #(select-keys % [:library_id :num_consensus_snvs :num_consensus_iupac :num_variants_indel])
       (selected-plate-ncov-tools-qc-summary db-state)))


(defn amplicon-coverage-data
  "Reshape {library-id [{:mean_depth d} ...]} into one map per amplicon:
  [{:amplicon_num \"1\" \"LIB-1\" d1 \"LIB-2\" d2} ...].
  Library IDs are used as string keys so they survive conversion to JS intact."
  [selected-coverages]
  (let [num-amplicons 29
        depths-by-library (into {} (map (fn [[lib coverage]] [(name lib) (mapv :mean_depth coverage)])
                                        selected-coverages))]
    {:library-ids (keys depths-by-library)
     :data (for [i (range num-amplicons)]
             (into {"amplicon_num" (str (inc i))}
                   (map (fn [[lib depths]] [lib (get depths i)]) depths-by-library)))}))


;; Loading and empty states

(defn runs-no-rows-message [db-state]
  (if (= :error (get-in db-state [:requests "data/plates_by_run.json" :status]))
    "Sequencing runs couldn't be loaded (see the message above)"
    "No sequencing runs"))


(defn plates-no-rows-message [db-state]
  (if (empty? (:selected-run-ids db-state))
    "Select one or more runs to see their plates"
    "No plates for the selected runs"))


(defn libraries-no-rows-message [db-state]
  (if (nil? (:selected-plate-id db-state))
    "Select a plate to see its libraries"
    "No libraries for the selected plate"))


(defn plates-loading?
  "True while QC summaries for any selected run are still loading."
  [db-state]
  (let [run-ids (set (:selected-run-ids db-state))]
    (or (requests/loading? db-state {:kind :ncov-tools-summary :run-id run-ids})
        (requests/loading? db-state {:kind :artic-qc :run-id run-ids}))))


(defn libraries-loading?
  "True while the selected plate's ncov-tools summary is still loading."
  [db-state]
  (requests/loading? db-state {:kind :ncov-tools-summary
                               :plate-id (:selected-plate-id db-state)}))


(defn dismiss-error! [url]
  (swap! db requests/dismiss url))


;; Layout
;;
;; The page is a flex column (.app in style.css): the header and any error
;; banner take the height they need and .app-body fills the rest. Inside the
;; body, resizable panels (also flexbox under the hood) make three rows:
;; runs | plates, the two plots, and libraries | amplicon coverage. Each
;; panel has its own error boundary, so a rendering bug in one leaves the
;; others working.

(defn app
  "Root component."
  []
  (let [db-state @db]
    [:div.app
     [c/header app-version]
     [c/error-banner {:errors (requests/errors db-state)
                      :on-dismiss dismiss-error!}]
     [:div.app-body
      [c/panel-group {:orientation "vertical" :style {:height "100%"}}

       [c/panel {:id "runs-plates-row" :defaultSize "30" :minSize "10"}
        [c/panel-group {:orientation "horizontal"}
         [c/panel {:id "runs"
                   ;; Wide enough for a full i100 run ID plus the two count
                   ;; columns; keeps its width when the window is resized.
                   :defaultSize "560px"
                   :minSize "300px"
                   :groupResizeBehavior "preserve-pixel-size"}
          [c/error-boundary
           [c/runs-table {:row-data (runs-row-data (:runs db-state))
                          :loading? (requests/loading? db-state {:kind :runs})
                          :no-rows-message (runs-no-rows-message db-state)
                          :on-first-data-rendered restore-run-selection
                          :on-selection-changed run-selected}]]]
         [c/resize-handle]
         [c/panel {:id "plates" :minSize "20"}
          [c/error-boundary
           [c/plates-table {:row-data (plates-row-data db-state)
                            :loading? (plates-loading? db-state)
                            :no-rows-message (plates-no-rows-message db-state)
                            :on-selection-changed plate-selected}]]]]]

       [c/resize-handle]

       [c/panel {:id "plots-row" :defaultSize "35" :minSize "10"}
        [c/panel-group {:orientation "horizontal"}
         [c/panel {:id "completeness-by-ct" :defaultSize "50" :minSize "10"}
          [c/error-boundary
           [c/completeness-by-ct-plot (completeness-by-ct-data db-state)]]]
         [c/resize-handle]
         [c/panel {:id "variants-histogram" :minSize "10"}
          [c/error-boundary
           [c/variants-histogram-plot (variants-histogram-data db-state)]]]]]

       [c/resize-handle]

       [c/panel {:id "libraries-coverage-row" :defaultSize "35" :minSize "10"}
        [c/panel-group {:orientation "horizontal"}
         [c/panel {:id "libraries" :defaultSize "50" :minSize "10"}
          [c/error-boundary
           [c/libraries-table {:row-data (libraries-row-data db-state)
                               :loading? (libraries-loading? db-state)
                               :no-rows-message (libraries-no-rows-message db-state)
                               :on-selection-changed library-selected}]]]
         [c/resize-handle]
         [c/panel {:id "amplicon-coverage" :minSize "10"}
          [c/error-boundary
           [c/amplicon-coverage-plot (amplicon-coverage-data (:selected-amplicon-coverage db-state))]]]]]]]]))

;;

(defonce root
  (when (exists? js/document)
    (rdomc/create-root (.getElementById js/document "app"))))

(defn render
  "Render the app into the root app div."
  []
  (rdomc/render root [app]))

(defn ^:dev/after-load re-render
  "Hot-reload hook called by shadow-cljs after code changes.
  Re-renders from root so that new component definitions take effect.
  State is preserved because it lives in `defonce` app state db atom."
  []
  (render))

(defn ^:export init
  "Exported entry point called by shadow-cljs on page load."
  []
  (.registerModules ag-grid-community/ModuleRegistry #js [ag-grid-community/AllCommunityModule])
  (.registerModules ag-charts-community/ModuleRegistry #js [ag-charts-community/AllCommunityModule])
  (load-plates-by-run)
  (render))


(comment

  )
