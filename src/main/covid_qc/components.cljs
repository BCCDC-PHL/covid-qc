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
  "Page header: title and app version on the left, logo on the right.
  Styled by the .app-header rules in style.css."
  [app-version]
  [:header.app-header
   [:div.app-title
    [:h1 "COVID-19 Genomics QC"]
    [:span.app-version app-version]]
   [:img {:src "images/bccdc_logo.svg" :alt "BCCDC logo" :height "48px"}]])


;; Errors

(defn error-banner
  "Lists data files that failed to load, each with Retry and Dismiss.
  `errors` is a seq of [url request] pairs (see covid-qc.requests/errors).
  Renders nothing when there are no errors."
  [{:keys [errors on-dismiss]}]
  (when (seq errors)
    [:div.error-banner {:role "alert"}
     (for [[url {:keys [label message retry]}] errors]
       ^{:key url}
       [:div.error-banner-item
        [:span [:strong "Couldn't load " label ": "] message]
        [:span.error-banner-actions
         [:button {:on-click retry} "Retry"]
         [:button {:on-click #(on-dismiss url) :aria-label "Dismiss"} "\u00d7"]]])]))

(def error-boundary
  "Catches errors thrown while rendering its children, so a bug in one panel
  shows a message there instead of blanking the whole page.

  The error has to live in React state set by getDerivedStateFromError:
  React re-renders the boundary straight after that, before
  componentDidCatch runs, so anything set later is too late."
  (r/create-class
   {:display-name "ErrorBoundary"
    :get-derived-state-from-error (fn [e] #js {:error e})
    :component-did-catch (fn [_this e _info]
                           (js/console.error "Render error caught by boundary" e))
    :reagent-render
    (fn [& children]
      (let [^js this (r/current-component)
            ^js state (.-state this)
            error (when state (.-error state))]
        (if error
          [:div.panel-error
           [:p [:strong "Something went wrong displaying this panel."]]
           [:p.panel-error-detail (str (or (ex-message error) (.-message ^js error) error))]
           [:button {:on-click #(.setState this #js {:error nil})} "Try again"]]
          (into [:<>] children))))}))

;; ID cells
;;
;; IDs like 20251201_SH01234_0012_ASC2104829-SC3 contain a "-", which the
;; browser treats as a word break, so double-clicking only selects part of
;; the ID. These cells select the whole ID on double-click instead, and can
;; show a button that copies it.

(defn- select-contents!
  "Select all the text inside DOM element `el`."
  [el]
  (some-> (js/window.getSelection) (.selectAllChildren el)))

(defn- copy-button
  "Copies `text` to the clipboard and briefly shows a tick. Needs a secure
  context (https or localhost); clipboard failures fall back to selecting
  the text so the user can press Ctrl+C."
  [text select-fallback!]
  (let [copied? (r/atom false)]
    (fn [text select-fallback!]
      [:button.copy-button
       {:type "button"
        :title "Copy to clipboard"
        :aria-label (str "Copy " text)
        :on-click (fn [e]
                    (.stopPropagation e)
                    (-> (js/navigator.clipboard.writeText text)
                        (.then (fn []
                                 (reset! copied? true)
                                 (js/setTimeout #(reset! copied? false) 1500)))
                        (.catch (fn [_] (select-fallback!)))))}
       (if @copied? "\u2713" "\u29c9")])))

(defn- id-cell
  [{:keys [value copy-button?]}]
  (let [text-el (atom nil)
        select! #(some-> @text-el select-contents!)]
    [:span.id-cell
     [:span.id-cell-text {:ref #(reset! text-el %)
                          :on-double-click select!}
      value]
     (when (and copy-button? value js/navigator.clipboard)
       [copy-button value select!])]))

(defn id-cell-renderer
  "Returns a cellRenderer for ID columns: double-clicking selects the whole
  ID. With `copy-button?`, a copy button appears when the row is hovered."
  [& {:keys [copy-button?]}]
  (fn [^js params]
    (r/as-element [id-cell {:value (.-value params)
                            :copy-button? copy-button?}])))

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
  ;; :minWidth stops sizeColumnsToFit squeezing headers into unreadable
  ;; stubs in a narrow table; it scrolls sideways instead.
  {:minWidth 100
   :sortable true
   :resizable true
   :filter true
   :floatingFilter true})

(def selection-column-def
  "The checkbox column: a fixed width, left out of sizeColumnsToFit so it
  doesn't stretch when the table is widened."
  {:width 40
   :minWidth 40
   :maxWidth 40
   :resizable false
   :suppressSizeToFit true})

(defn- table
  "An ag-grid table that fills its container. `opts` is merged over the
  defaults shared by every table on the page; its :selectionColumnDef is
  merged over `selection-column-def`. `loading?` shows ag-grid's loading
  overlay; `no-rows-message` is shown when there are no rows;
  `on-first-data-rendered` is called with the grid event once rows appear."
  [{:keys [loading? no-rows-message on-first-data-rendered]} opts]
  [:div {:class "ag-theme-balham"
         :style {:height "100%"}}
   [ag-grid-react
    (merge {:loading (boolean loading?)
            :selectionColumnDef (merge selection-column-def (:selectionColumnDef opts))
            :overlayNoRowsTemplate (or no-rows-message "No rows")
            :defaultColDef default-col-def
            :theme "legacy"
            :pagination false
            :enableCellTextSelection true
            :onFirstDataRendered (fn [^js e]
                                   (.sizeColumnsToFit (.-api e))
                                   (when on-first-data-rendered (on-first-data-rendered e)))
            :onGridSizeChanged (fn [^js e] (.sizeColumnsToFit (.-api e)))}
           (dissoc opts :selectionColumnDef))]])

(def runs-table-column-defs
  ;; Run ID takes whatever width the numeric columns leave (they have
  ;; maxWidths); a truncated ID shows in full as a tooltip.
  [{:field "run_id"
    :headerName "Run ID"
    :minWidth 280
    :filter "agTextColumnFilter"
    :cellRenderer (id-cell-renderer :copy-button? true)
    :tooltipField "run_id"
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
  "Sequencing runs table. Multiple runs may be selected.
  Also takes :loading?, :no-rows-message and :on-first-data-rendered
  (see `table`)."
  [{:keys [row-data on-selection-changed] :as props}]
  [table props
   {:columnDefs runs-table-column-defs
    :rowData row-data
    :getRowId (fn [^js params] (.. params -data -run_id))
    :tooltipShowMode "whenTruncated"
    :rowSelection {:mode "multiRow"
                   :checkboxes true
                   :headerCheckbox false}
    :onSelectionChanged on-selection-changed}])


(def plates-table-column-defs
  [{:field "plate_id"
    :headerName "Plate Number"
    :maxWidth 145
    :filter "agNumberColumnFilter"
    :sort "desc"}

   {:field "tree_link"
    :headerName "Tree"
    :minWidth 75
    :maxWidth 80
    :sortable false
    :filter false
    :floatingFilter false
    :cellRenderer (hyperlink-button-renderer "Tree")}

   {:field "coverage_profile_link"
    :headerName "Coverage Profile"
    :minWidth 140
    :maxWidth 145
    :sortable false
    :filter false
    :floatingFilter false
    :cellRenderer (hyperlink-button-renderer "Coverage Profile")}

   {:field "coverage_heatmap_link"
    :headerName "Coverage Heatmap"
    :minWidth 160
    :maxWidth 165
    :sortable false
    :filter false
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
  "Plates for the selected runs. A single plate may be selected.
  Also takes :loading? and :no-rows-message (see `table`)."
  [{:keys [row-data on-selection-changed] :as props}]
  [table props
   {:columnDefs plates-table-column-defs
    :rowData row-data
    :getRowId (fn [^js params]
                (let [^js data (.-data params)]
                  (str (.-run_id data) "_" (.-plate_id data))))
    :rowSelection {:mode "singleRow"
                   :checkboxes true}
    :onSelectionChanged on-selection-changed}])


(def libraries-table-column-defs
  [{:field "library_id"
    :headerName "Library ID"
    :maxWidth 200
    :filter "agTextColumnFilter"
    :cellRenderer (id-cell-renderer)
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
  "Libraries on the selected plate. Multiple libraries may be selected.
  Also takes :loading? and :no-rows-message (see `table`)."
  [{:keys [row-data on-selection-changed] :as props}]
  [table props
   {:columnDefs libraries-table-column-defs
    :rowData row-data
    :getRowId (fn [^js params] (.. params -data -library_id))
    :rowSelection {:mode "multiRow"
                   :checkboxes true
                   :headerCheckbox true
                   :selectAll "filtered"}
    ;; Library ID is pinned left; pin the checkbox column too so it sits
    ;; before the ID rather than after it.
    :selectionColumnDef {:pinned "left"}
    :onSelectionChanged on-selection-changed}])


;; Plots

;; Chart tooltips
;;
;; AG Charts' default tooltips don't show which library a point (or a
;; histogram bar) belongs to, so these charts supply their own. A tooltip
;; renderer gets a JS params object and returns {:title ... :data [rows]}.

(defn- tooltip
  "Build a tooltip renderer result from a title and [label value] rows."
  [title rows]
  (clj->js {:title title
            :data (for [[label value] rows]
                    {:label label :value (str value)})}))


(defn- format-number [x]
  (if (number? x) (.toFixed x 1) "-"))


(defn- completeness-by-ct-tooltip
  "Tooltip for a point: the library ID, then its Ct and completeness."
  [^js params]
  (let [^js datum (.-datum params)]
    (tooltip (.-library_id datum)
             [["qPCR Ct" (format-number (.-qpcr_ct datum))]
              ["Completeness (%)" (format-number (.-genome_completeness datum))]])))


(defn- variants-histogram-tooltip
  "Tooltip for a histogram bar: the variant type (series name), the bin's
  range and how many libraries fall in it."
  [^js params]
  (let [[lo hi] (.-binRange params)]
    (tooltip (or (.-title params) (.-yName params))
             [["Range" (str lo " to " hi)]
              ["Libraries" (.-frequency params)]])))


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
                         :xKey "qpcr_ct" :xName "qPCR Ct"
                         :yKey "genome_completeness" :yName "Completeness"
                         :tooltip {:renderer completeness-by-ct-tooltip}}]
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
                          :bins variant-histogram-bins
                          :tooltip {:renderer variants-histogram-tooltip}})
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
