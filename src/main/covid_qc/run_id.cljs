(ns covid-qc.run-id
  "Helpers for working with Illumina sequencing run IDs.

  Older instruments (MiSeq, NextSeq) produce run IDs that start with a
  6-digit date (YYMMDD), e.g. 220315_M01234_0123_000000000-ABCDE.
  The i100 produces run IDs that start with an 8-digit date (YYYYMMDD),
  e.g. 20251201_SH01234_0012_ASC2104829-SC3.

  A plain string sort puts '20251201...' below '251201...', so we
  normalize both formats to an 8-digit date before comparing.")


(def ^:private run-date-regex #"^(\d{8}|\d{6})_")


(defn run-date
  "Extract the run date from a run ID as an 8-digit YYYYMMDD string.
  6-digit (YYMMDD) dates are assumed to be in the 2000s.
  Returns nil if the run ID doesn't start with a recognized date."
  [run-id]
  (when (string? run-id)
    (when-let [[_ date] (re-find run-date-regex run-id)]
      (if (= 6 (count date))
        (str "20" date)
        date))))


(defn compare-run-ids
  "Comparator that orders run IDs by run date (ascending), breaking ties
  by the full run ID. Run IDs without a recognizable date sort before
  all dated runs (so they end up at the bottom of a descending sort)."
  [a b]
  (let [date-a (run-date a)
        date-b (run-date b)]
    (cond
      (and (nil? date-a) (nil? date-b)) (compare (str a) (str b))
      (nil? date-a) -1
      (nil? date-b) 1
      :else (let [c (compare date-a date-b)]
              (if (zero? c)
                (compare a b)
                c)))))
