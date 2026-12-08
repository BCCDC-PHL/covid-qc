(ns covid-qc.core
  (:require-macros [cljs.core.async.macros :refer [go]])
  (:require [clojure.set]
            [clojure.string]
            [reagent.core :as r]
            [reagent.dom.client :as rdomc]
            [ag-grid-community :as ag-grid-community]
            [ag-charts-community :as ag-charts-community]
            [cljs-http.client :as http]
            [cljs.core.async :refer [<!]]
            [covid-qc.components :as c]))

(defonce db (r/atom {}))


(def app-version "v0.4.0")


(def genome-completeness-qc-threshold 0.85)


(defn mean
  "Calculate the artithmetic mean of a collection of numbers"
  [coll]
  (/ (reduce + coll) (count coll)))


(defn round-number 
   [f]
   (/ (.round js/Math (* 100 f)) 100))


(defn proportion-to-percent [x]
  (* x 100))


(defn in? 
  "true if coll contains elem"
  [coll elem]  
  (some #(= elem %) coll))


(defn load-plates-by-run []
  (go (let [response (<! (http/get "data/plates_by_run.json"))]
        (swap! db assoc-in [:runs] (:body response)))))


(defn load-ncov-tools-qc-summary [run-id plate-id]
  (go (let [filename (str run-id "_" plate-id "_summary_qc.json")
            path (str "data/ncov-tools-summary/" filename)
            response (<! (http/get path))]
        (cond (= 200 (:status response))
          (swap! db assoc-in [:ncov-tools-qc-summaries plate-id] (:body response))))))


(defn summarize-artic-qc-summary-by-plate 
  "Take a full artic 'qc' and compute some relevant summary stats for a specific plate"
  [artic-qc-summary plate-id]
  (let [artic-qc-summary-for-plate (filter #(= (:plate_id %) plate-id) artic-qc-summary)
        num-libraries (count artic-qc-summary-for-plate)
        failed-libraries (filter #(< (/ (:genome_completeness %) 100) genome-completeness-qc-threshold) artic-qc-summary-for-plate)
        num-failed (count failed-libraries)
        percent-failed (* (/ num-failed num-libraries) 100)]
    {:num_libraries num-libraries
     :percent_failed percent-failed}))


(defn summarize-ncov-tools-qc-summary 
  "Take a full ncov-tools 'summary_qc' and compute some relevant summary stats"
  [ncov-tools-qc-summary]
  (let [num-libraries (count ncov-tools-qc-summary)
        failed-libraries (filter #(< (:genome_completeness %) genome-completeness-qc-threshold) ncov-tools-qc-summary)
        num-failed (count failed-libraries)
        percent-failed (* (/ num-failed num-libraries) 100)
        avail-ct-failed (filter #(and (not (nil? %)) (not (zero? %))) (map :qpcr_ct failed-libraries))
        avg-ct-failed (mean avail-ct-failed)
        num-ct-avail-failed (count avail-ct-failed)
        num-excess-ambig (count (filter #(contains? (set (:qc_pass %)) "EXCESS_AMBIGUITY") ncov-tools-qc-summary))
        percent-excess-ambig (* (/ num-excess-ambig num-libraries) 100)
        avg-median-depth (mean (map :median_sequencing_depth ncov-tools-qc-summary))]
    {:num_libraries num-libraries
     :percent_failed percent-failed
     :percent_excess_ambiguity percent-excess-ambig
     :avg_ct_failed_samples avg-ct-failed
     :num_ct_available_failed_samples num-ct-avail-failed
     :avg_median_depth_coverage avg-median-depth}))


(defn load-artic-qc-summary [run-id]
  (go (let [filename (str run-id "_qc.json")
            path (str "data/artic-qc/" filename)
            response (<! (http/get path))]
        (cond (= 200 (:status response))
          (swap! db assoc-in [:artic-qc-summaries run-id] (:body response))))))


(defn load-amplicon-coverage [run-id library-id]
  (go (let [filename (str library-id "_amplicon_depth.json")
            path (str "data/ncov-tools-qc-sequencing/" run-id "/" filename)
            response (<! (http/get path))]
        (cond (= 200 (:status response))
          (swap! db assoc-in [:selected-amplicon-coverage (keyword library-id)] (:body response))))))


(defn get-selected-rows [e]
  (map #(js->clj (.-data %) :keywordize-keys true)
       (-> e
           .-api
           .getSelectedNodes)))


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


(defn run-selected [e]
  (let [previously-selected-run-ids (:selected-run-ids @db)
        currently-selected-run-ids (map :run_id (get-selected-rows e))
        newly-selected-run-ids (clojure.set/difference (set currently-selected-run-ids) (set previously-selected-run-ids))
        currently-selected-runs (filter #(in? currently-selected-run-ids (:run_id %)) (:runs @db))
        newly-selected-runs (filter #(in? newly-selected-run-ids (:run_id %)) (:runs @db))
        newly-selected-runs-expanded (mapcat expand-run newly-selected-runs) ;; ({:run_id a :plate_id 1} {:run_id a :plate_id 2} {:run_id b :plate_id 1} {:run_id b :plate_id 2})
        currently-loaded-ncov-tools-qc-summary-plate-ids (:ncov-tools-qc-summaries @db)]
    (doall
     (map #(load-ncov-tools-qc-summary (:run_id %) (:plate_id %)) newly-selected-runs-expanded))
    (doall
     (map load-artic-qc-summary newly-selected-run-ids))
    (swap! db assoc-in [:selected-run-ids] currently-selected-run-ids)))


(defn library-selected
  ""
  [e]
  (swap! db assoc-in [:selected-libraries] (get-selected-rows e))
  (if (:selected-libraries @db)
    (do
      (swap! db assoc-in [:selected-amplicon-coverage] nil)
      (doall
       (map #(apply load-amplicon-coverage %) (map (juxt :run_id :library_id) (:selected-libraries @db)))))
    (swap! db assoc-in [:selected-amplicon-coverage] nil)))


(defn get-plates-for-run-id 
  ""
  [run-id]
  (mapcat expand-run (filter #(= run-id (:run_id %)) (:runs @db))))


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


(defn app []
  (let [db-state @db]
    [:div.app
     [c/header app-version]
     [:div.app-body
      [c/panel-group {:orientation "vertical" :style {:height "100%"}}

       [c/panel {:id "runs-plates-row" :defaultSize "30" :minSize "10"}
        [c/panel-group {:orientation "horizontal"}
         [c/panel {:id "runs" :defaultSize "28" :minSize "10"}
          [c/runs-table {:row-data (runs-row-data (:runs db-state))
                         :on-selection-changed run-selected}]]
         [c/resize-handle]
         [c/panel {:id "plates" :minSize "10"}
          [c/plates-table {:row-data (plates-row-data db-state)
                           :on-selection-changed plate-selected}]]]]

       [c/resize-handle]

       [c/panel {:id "plots-row" :defaultSize "35" :minSize "10"}
        [c/panel-group {:orientation "horizontal"}
         [c/panel {:id "completeness-by-ct" :defaultSize "50" :minSize "10"}
          [c/completeness-by-ct-plot (completeness-by-ct-data db-state)]]
         [c/resize-handle]
         [c/panel {:id "variants-histogram" :minSize "10"}
          [c/variants-histogram-plot (variants-histogram-data db-state)]]]]

       [c/resize-handle]

       [c/panel {:id "libraries-coverage-row" :defaultSize "35" :minSize "10"}
        [c/panel-group {:orientation "horizontal"}
         [c/panel {:id "libraries" :defaultSize "50" :minSize "10"}
          [c/libraries-table {:row-data (libraries-row-data db-state)
                              :on-selection-changed library-selected}]]
         [c/resize-handle]
         [c/panel {:id "amplicon-coverage" :minSize "10"}
          [c/amplicon-coverage-plot (amplicon-coverage-data (:selected-amplicon-coverage db-state))]]]]]]]))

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
