(ns covid-qc.components
  "Presentational UI components. Components here take the data and event
  handlers they need as arguments; app state and data loading live in
  `covid-qc.core`."
  (:require [reagent.core :as r]
            [ag-grid-react :refer [AgGridReact]]
            [ag-charts-react :refer [AgCharts]]
            [react-resizable-panels :refer [Group Panel Separator]]
            [covid-qc.run-id :as run-id]))


(def ag-grid-react (r/adapt-react-class AgGridReact))

(def ag-charts (r/adapt-react-class AgCharts))


;; Resizable layout
;;
;; Thin wrappers around react-resizable-panels. A `panel-group` lays out its
;; `panel` children in a row (:orientation "horizontal") or column
;; ("vertical"); put a `resize-handle` between panels to let users drag
;; the boundary. Panel sizes given as strings are percentages.

(def panel-group (r/adapt-react-class Group))

(def ^:private panel* (r/adapt-react-class Panel))

(defn panel
  "A resizable panel. Its content is given the panel's full height so
  tables and charts inside can size themselves with height: 100%."
  [props & children]
  (into [panel* (update props :style #(merge {:height "100%"} %))] children))

(def separator (r/adapt-react-class Separator))

(defn resize-handle []
  [separator {:className "resize-handle"}])


;; Header

(defn header
  "Page header with title, app version and logo."
  [app-version]
  [:header.app-header {:style {:display "grid"
                               :grid-template-columns "repeat(2, 1fr)"
                               :align-items "center"}}
   [:div {:style {:display "grid"
                  :grid-template-columns "repeat(2, 1fr)"
                  :align-items "center"}}
    [:h1 {:style {:font-family "Arial" :color "#004a87" :margin 0}} "COVID-19 Genomics QC"]
    [:p {:style {:font-family "Arial" :color "grey" :justify-self "start" :margin 0}} app-version]]
   [:div {:style {:display "grid" :align-self "center" :justify-self "end"}}
    [:img {:src "images/bccdc_logo.svg" :height "48px"}]]])


;; Cell renderers
;;
;; AgGridReact treats a function `cellRenderer` as a React component, so
;; these return React elements rather than HTML strings.

(defn hyperlink-button-renderer
  "Returns a cellRenderer that shows a button linking to the cell's value."
  [text]
  (fn [^js params]
    (r/as-element
     [:a {:href (.-value params)
          :target "_blank"
          :style {:color "inherit" :text-decoration "inherit"}}
      [:button text]])))


;; Tables

(def default-col-def
  {:sortable true
   :resizable true
   :floatingFilter true})


(def runs-table-column-defs
  [{:field "run_id"
    :headerName "Run ID"
    :minWidth 265
    :filter "agTextColumnFilter"
    :comparator run-id/compare-run-ids
    :sort "desc"}

   {:field "num_fastq_symlink_pairs"
    :headerName "Fastq Pairs"
    :maxWidth 100
    :filter "agNumberColumnFilter"
    :type "numericColumn"}

   {:field "num_covid19_production_samples_in_samplesheet"
    :headerName "SampleSheet Count"
    :maxWidth 150
    :filter "agNumberColumnFilter"
    :type "numericColumn"}])


(defn runs-table
  "Sequencing runs table. Multiple runs may be selected."
  [{:keys [row-data on-selection-changed]}]
  [:div {:class "ag-theme-balham"
         :style {:height "100%"}}
   [ag-grid-react
    {:columnDefs runs-table-column-defs
     :defaultColDef default-col-def
     :rowData row-data
     :getRowId (fn [^js params] (.. params -data -run_id))
     :theme "legacy"
     :pagination false
     :rowSelection {:mode "multiRow"
                    :checkboxes true
                    :headerCheckbox false}
     :onFirstDataRendered #(-> % .-api .sizeColumnsToFit)
     :onGridSizeChanged #(-> % .-api .sizeColumnsToFit)
     :onSelectionChanged on-selection-changed}]])


(def plates-table-column-defs
  [{:field "plate_id"
    :headerName "Plate Number"
    :maxWidth 145
    :filter "agNumberColumnFilter"
    :sort "desc"}

   {:field "tree_link"
    :headerName "Tree"
    :maxWidth 72
    :sortable false
    :floatingFilter false
    :cellRenderer (hyperlink-button-renderer "Tree")}

   {:field "coverage_profile_link"
    :headerName "Coverage Profile"
    :maxWidth 130
    :sortable false
    :floatingFilter false
    :cellRenderer (hyperlink-button-renderer "Coverage Profile")}

   {:field "coverage_heatmap_link"
    :headerName "Coverage Heatmap"
    :maxWidth 145
    :sortable false
    :floatingFilter false
    :cellRenderer (hyperlink-button-renderer "Coverage Heatmap")}

   {:field "num_libraries"
    :headerName "Num. Libraries"
    :maxWidth 125
    :filter "agNumberColumnFilter"
    :type "numericColumn"}

   {:field "percent_failed"
    :headerName "% Failed"
    :maxWidth 95
    :filter "agNumberColumnFilter"
    :type "numericColumn"}

   {:field "percent_excess_ambiguity"
    :headerName "% Excess Ambig."
    :maxWidth 140
    :filter "agNumberColumnFilter"
    :type "numericColumn"}

   {:field "avg_ct_failed_samples"
    :headerName "Avg. Ct (Failed)"
    :maxWidth 130
    :filter "agNumberColumnFilter"
    :type "numericColumn"}

   {:field "num_ct_available_failed_samples"
    :headerName "Num. Ct Avail. (Failed)"
    :maxWidth 165
    :filter "agNumberColumnFilter"
    :type "numericColumn"}

   {:field "avg_median_depth_coverage"
    :headerName "Avg. Median Depth"
    :maxWidth 150
    :filter "agNumberColumnFilter"
    :type "numericColumn"}])


(defn plates-table
  "Plates for the selected runs. A single plate may be selected."
  [{:keys [row-data on-selection-changed]}]
  [:div {:class "ag-theme-balham"
         :style {:height "100%"}}
   [ag-grid-react
    {:columnDefs plates-table-column-defs
     :defaultColDef default-col-def
     :rowData row-data
     :getRowId (fn [^js params]
                 (let [^js data (.-data params)]
                   (str (.-run_id data) "_" (.-plate_id data))))
     :theme "legacy"
     :pagination false
     :rowSelection {:mode "singleRow"
                    :checkboxes true}
     :onFirstDataRendered #(-> % .-api .sizeColumnsToFit)
     :onGridSizeChanged #(-> % .-api .sizeColumnsToFit)
     :onSelectionChanged on-selection-changed}]])


(def libraries-table-column-defs
  [{:field "library_id"
    :headerName "Library ID"
    :maxWidth 200
    :filter "agTextColumnFilter"
    :pinned "left"}

   {:field "well"
    :headerName "Well"
    :maxWidth 100
    :filter "agTextColumnFilter"
    :sort "asc"}

   {:field "genome_completeness"
    :headerName "Completeness (%)"
    :maxWidth 140
    :filter "agNumberColumnFilter"
    :type "numericColumn"}

   {:field "num_aligned_reads"
    :headerName "Aligned Reads"
    :maxWidth 120
    :filter "agNumberColumnFilter"
    :type "numericColumn"}

   {:field "qpcr_ct"
    :headerName "qPCR Ct"
    :maxWidth 100
    :filter "agNumberColumnFilter"
    :type "numericColumn"}

   {:field "qc_pass"
    :headerName "QC Flags"
    :filter "agTextColumnFilter"}])


(defn libraries-table
  "Libraries on the selected plate. Multiple libraries may be selected."
  [{:keys [row-data on-selection-changed]}]
  [:div {:class "ag-theme-balham"
         :style {:height "100%"}}
   [ag-grid-react
    {:columnDefs libraries-table-column-defs
     :defaultColDef default-col-def
     :rowData row-data
     :getRowId (fn [^js params] (.. params -data -library_id))
     :theme "legacy"
     :pagination false
     :rowSelection {:mode "multiRow"
                    :checkboxes true
                    :headerCheckbox true
                    :selectAll "filtered"}
     :onFirstDataRendered #(-> % .-api .sizeColumnsToFit)
     :onGridSizeChanged #(-> % .-api .sizeColumnsToFit)
     :onSelectionChanged on-selection-changed}]])


;; Plots

(defn completeness-by-ct-plot
  "Scatter plot of genome completeness (%) against qPCR Ct.
  `data` is a seq of maps with :library_id, :qpcr_ct and :genome_completeness."
  [data]
  [:div.chart-container
   [ag-charts
    {:style {:height "100%" :width "100%"}
     :options {:legend {:enabled false}
               :data data
               :title {:text "Completeness by qPCR Ct"}
               :series [{:type "scatter"
                         :labelKey "library_id" :labelName "Library ID"
                         :xKey "qpcr_ct" :xName "qPCR Ct"
                         :yKey "genome_completeness" :yName "Completeness"}]
               :axes {:x {:type "number" :position "bottom"}
                      :y {:type "number" :position "left"}}}}]])


(def variant-histogram-bins
  [[0 1] [1 2] [2 4] [4 6] [6 8] [8 10] [10 12] [12 14] [14 16] [16 18] [18 20]
   [20 22] [22 24] [24 26] [26 28] [28 30] [30 32] [32 34] [34 36] [36 38] [38 40] [40 42]])


(defn variants-histogram-plot
  "Histograms of indel, ambiguous-base and SNV counts per library.
  `data` is a seq of maps with :num_variants_indel, :num_consensus_iupac
  and :num_consensus_snvs."
  [data]
  [:div.chart-container
   [ag-charts
    {:style {:height "100%" :width "100%"}
     :options {:legend {:enabled true}
               :data data
               :title {:text "Variant Histogram"}
               :series (for [[x-key y-name] [["num_variants_indel" "Indels"]
                                             ["num_consensus_iupac" "Ambiguous"]
                                             ["num_consensus_snvs" "SNVs"]]]
                         {:type "histogram"
                          :xKey x-key
                          :yName y-name
                          :bins variant-histogram-bins})
               :axes {:x {:type "number" :position "bottom"}
                      :y {:type "number" :position "left"}}}}]])


(defn amplicon-coverage-plot
  "Grouped bar chart of mean depth per amplicon, one series per library.
  `data` is a seq of maps with :amplicon_num plus one key per library ID;
  `library-ids` is the seq of those library IDs (strings)."
  [{:keys [data library-ids]}]
  [:div.chart-container
   [ag-charts
    {:style {:height "100%" :width "100%"}
     :options {:legend {:enabled true}
               :data data
               :title {:text "Amplicon Coverage"}
               :series (for [library-id library-ids]
                         {:type "bar"
                          :xKey "amplicon_num"
                          :yKey library-id
                          :yName library-id})}}]])
