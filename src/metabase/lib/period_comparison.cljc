(ns metabase.lib.period-comparison
  "Lib support for the `:period-comparisons` stage clause (prototype of #54699): the columns the clause adds to a
  stage's returned columns, their names and labels, and validation.

  The column names here are the contract with the query processor: its expansion names the output expressions with
  [[output-column-name]], and its results are matched to these columns by name.

  Note for the query processor: when a comparison has [[problems]], its columns are still returned, filled with NULL.
  Build those NULLs as an always-false `:case` over the aggregation column rather than `[:value {...} nil]`; an untyped
  NULL literal comes back from Postgres as `:type/Text`, the `:case` keeps the aggregation's type."
  (:refer-clojure :exclude [empty? not-empty select-keys some #?(:clj for)])
  (:require
   [medley.core :as m]
   [metabase.lib.options :as lib.options]
   [metabase.lib.schema :as lib.schema]
   [metabase.lib.schema.aggregation :as lib.schema.aggregation]
   [metabase.lib.schema.period-comparison :as lib.schema.period-comparison]
   [metabase.lib.schema.temporal-bucketing :as lib.schema.temporal-bucketing]
   [metabase.lib.temporal-bucket :as lib.temporal-bucket]
   [metabase.lib.util :as lib.util]
   [metabase.lib.util.unique-name-generator :as lib.util.unique-name-generator]
   [metabase.util :as u]
   [metabase.util.i18n :as i18n]
   [metabase.util.malli :as mu]
   [metabase.util.performance :refer [empty? not-empty select-keys some #?(:clj for)]]))

(def supported-grains
  "Anchor temporal units the prototype can compare at."
  #{:month :quarter :year})

(def max-comparisons
  "Most `:period-comparisons` entries a stage may have."
  2)

(def max-earlier-periods
  "Most earlier periods a stage may have, over all its comparisons. Each one costs an extra scan."
  3)

(def ^:private ordered-outputs
  [:earlier-value :change :percent-change])

;;; ------------------------------------------------- accessors ---------------------------------------------------

(mu/defn period-comparisons :- [:maybe ::lib.schema.period-comparison/period-comparisons]
  "The `:period-comparisons` of a stage, if any."
  ([query :- ::lib.schema/query]
   (period-comparisons query -1))
  ([query        :- ::lib.schema/query
    stage-number :- :int]
   (not-empty (:period-comparisons (lib.util/query-stage query stage-number)))))

(mu/defn anchor-breakout :- [:maybe :mbql.clause/field]
  "The breakout clause `comparison` is anchored to, or nil if the stage has no such breakout."
  [query        :- ::lib.schema/query
   stage-number :- :int
   comparison   :- ::lib.schema.period-comparison/period-comparison]
  (m/find-first #(= (lib.options/uuid %) (:anchor comparison))
                (:breakout (lib.util/query-stage query stage-number))))

(mu/defn effective-grain :- [:maybe :keyword]
  "The temporal unit `comparison` currently compares at: that of its anchor breakout. It is not stored, so it follows a
  dashboard's time grouping parameter."
  [query        :- ::lib.schema/query
   stage-number :- :int
   comparison   :- ::lib.schema.period-comparison/period-comparison]
  (some-> (anchor-breakout query stage-number comparison)
          lib.temporal-bucket/raw-temporal-bucket))

(mu/defn compared-aggregations :- [:sequential ::lib.schema.aggregation/aggregation]
  "The aggregation clauses of the stage that `comparison` compares, in stage order: the ones listed in `:aggregations`,
  or, without a list, all of them except window aggregations (cumulative sum and count, offset)."
  [query        :- ::lib.schema/query
   stage-number :- :int
   comparison   :- ::lib.schema.period-comparison/period-comparison]
  (let [aggregations (:aggregation (lib.util/query-stage query stage-number))]
    (if-let [uuids (some-> (:aggregations comparison) set)]
      (filterv #(contains? uuids (lib.options/uuid %)) aggregations)
      (into [] (remove lib.schema.aggregation/window-aggregation-expression?) aggregations))))

;;; ------------------------------------------------- cascades ----------------------------------------------------

(defn- update-comparison-references
  [comparison old-uuid new-uuid]
  (cond
    (= (:anchor comparison) old-uuid)
    ;; a comparison can't outlive the breakout it is anchored to
    (when new-uuid
      (assoc comparison :anchor new-uuid))

    (some #{old-uuid} (:aggregations comparison))
    (let [aggregations (into []
                             (keep #(if (= % old-uuid) new-uuid %))
                             (:aggregations comparison))]
      ;; an explicit list that becomes empty has nothing left to compare
      (when (seq aggregations)
        (assoc comparison :aggregations aggregations)))

    :else
    comparison))

(defn update-references
  "Keep the `:period-comparisons` of `stage` (a stage map) in step with a breakout or aggregation of that stage that was
  replaced or removed. `old-uuid` is the `:lib/uuid` of the clause that went away; `new-uuid` is that of its
  replacement, or nil if it was removed.

  A replaced clause is followed: `:anchor` and `:aggregations` point at the replacement. Removing the anchor breakout
  removes the comparison, and so does removing the last aggregation of an explicit `:aggregations` list."
  [stage old-uuid new-uuid]
  (if-not (seq (:period-comparisons stage))
    stage
    (let [comparisons (into []
                            (keep #(update-comparison-references % old-uuid new-uuid))
                            (:period-comparisons stage))]
      (if (seq comparisons)
        (assoc stage :period-comparisons comparisons)
        (dissoc stage :period-comparisons)))))

;;; -------------------------------------------------- naming -----------------------------------------------------

(mu/defn output-column-name :- :string
  "Name of the result column for one `output` of comparing the aggregation column named `aggregation-name` with the
  earlier period named `period-name` of the comparison named `comparison-name`, e.g. `sum__cmp1_e2_pct`.

  This is the only place these names are built. They depend only on stored names, so they don't change with the
  grain."
  [aggregation-name :- :string
   comparison-name  :- :string
   period-name      :- :string
   output           :- ::lib.schema.period-comparison/output]
  (str aggregation-name "__" comparison-name "_" period-name
       (case output
         :earlier-value  ""
         :change         "_change"
         :percent-change "_pct")))

(defn- grain-name
  "Lower-case name of `grain` for use inside a label, e.g. \"month\"."
  [grain]
  (u/lower-case-en (lib.temporal-bucket/describe-temporal-unit grain)))

(defn- grains-name [n grain]
  (u/lower-case-en (lib.temporal-bucket/describe-temporal-unit n grain)))

(mu/defn period-label :- :string
  "Label for an earlier period at `grain`, e.g. \"same month last year\", \"2 years ago\" or \"previous quarter\".
  Without a usable `grain` the label is generic."
  [grain            :- [:maybe :keyword]
   {:keys [n unit]} :- ::lib.schema.period-comparison/earlier-period]
  (let [grain (when (contains? lib.schema.temporal-bucketing/datetime-truncation-units grain)
                grain)]
    (cond
      (and (= unit :year) (= n 1) (= grain :year)) (i18n/tru "previous year")
      (and (= unit :year) (= n 1) grain)           (i18n/tru "same {0} last year" (grain-name grain))
      (and (= unit :year) (= n 1))                 (i18n/tru "same period last year")
      (= unit :year)                               (i18n/tru "{0} years ago" n)
      (and (= n 1) grain)                          (i18n/tru "previous {0}" (grain-name grain))
      (= n 1)                                      (i18n/tru "previous period")
      grain                                        (i18n/tru "{0} {1} ago" n (grains-name n grain))
      :else                                        (i18n/tru "{0} periods ago" n))))

(mu/defn output-display-name :- :string
  "Display name of a comparison output column, e.g. \"Sum of Total (same month last year)\" or \"Sum of Total % change
  vs 2 years ago\"."
  [aggregation-display-name :- :string
   grain                    :- [:maybe :keyword]
   period                   :- ::lib.schema.period-comparison/earlier-period
   output                   :- ::lib.schema.period-comparison/output]
  (let [label (period-label grain period)]
    (case output
      :earlier-value  (i18n/tru "{0} ({1})" aggregation-display-name label)
      :change         (i18n/tru "{0} change vs {1}" aggregation-display-name label)
      :percent-change (i18n/tru "{0} % change vs {1}" aggregation-display-name label))))

;;; ------------------------------------------------ validation ---------------------------------------------------

(mu/defn problems :- [:sequential [:map [:reason :keyword] [:message :string]]]
  "Reasons why `comparison` can't be computed on this stage as it is now; empty when it can. A comparison with problems
  still has its columns (see [[splice-columns]]); the query processor returns them empty."
  [query        :- ::lib.schema/query
   stage-number :- :int
   comparison   :- ::lib.schema.period-comparison/period-comparison]
  (let [stage        (lib.util/query-stage query stage-number)
        comparisons  (:period-comparisons stage)
        aggregations (:aggregation stage)
        agg-uuids    (into #{} (map lib.options/uuid) aggregations)
        listed       (:aggregations comparison)
        anchor       (anchor-breakout query stage-number comparison)
        unit         (some-> anchor lib.temporal-bucket/raw-temporal-bucket)]
    (cond-> []
      (not anchor)
      (conj {:reason  :anchor-missing
             :message (i18n/tru "The date grouping this comparison is based on is no longer in the query.")})

      (and anchor (not (contains? supported-grains unit)))
      (conj {:reason  :unsupported-grain
             :message (i18n/tru "Comparisons are only supported when grouping by month, quarter or year.")})

      (> (count comparisons) max-comparisons)
      (conj {:reason  :too-many-comparisons
             :message (i18n/tru "A query can have at most {0} comparisons." max-comparisons)})

      (> (reduce + 0 (map (comp count :offsets) comparisons)) max-earlier-periods)
      (conj {:reason  :too-many-periods
             :message (i18n/tru "A query can compare with at most {0} earlier periods." max-earlier-periods)})

      (some #(not (contains? agg-uuids %)) listed)
      (conj {:reason  :unknown-aggregation
             :message (i18n/tru "This comparison refers to a summary that is no longer in the query.")})

      (and listed
           (some lib.schema.aggregation/window-aggregation-expression?
                 (compared-aggregations query stage-number comparison)))
      (conj {:reason  :window-aggregation
             :message (i18n/tru "Cumulative and offset summaries can''t be compared yet.")})

      (empty? (compared-aggregations query stage-number comparison))
      (conj {:reason  :no-aggregations
             :message (i18n/tru "This comparison has no summaries to compare.")}))))

;;; -------------------------------------------------- columns ----------------------------------------------------

(defn- output-column
  [aggregation-col aggregation-name grain comparison period output]
  (let [percent? (= output :percent-change)]
    (merge
     {:lib/type              :metadata/column
      :lib/source            :source/period-comparison
      :name                  (output-column-name aggregation-name (:name comparison) (:name period) output)
      :display-name          (output-display-name (:display-name aggregation-col) grain period output)
      :base-type             (if percent? :type/Float (:base-type aggregation-col))
      :effective-type        (if percent? :type/Float ((some-fn :effective-type :base-type) aggregation-col))
      :lib/period-comparison {:comparison-uuid  (:lib/uuid comparison)
                              :comparison-name  (:name comparison)
                              :period           period
                              :aggregation-uuid (:lib/source-uuid aggregation-col)
                              :aggregation-name aggregation-name
                              :output           output}}
     (if percent?
       {:semantic-type :type/Percentage}
       (select-keys aggregation-col [:semantic-type])))))

(defn- output-columns
  "The comparison columns that follow `aggregation-col`: per comparison in stage order, per earlier period nearest
  first, the comparison's outputs in the order earlier value, change, % change."
  [query stage-number comparisons aggregation-col aggregation-name]
  (for [comparison comparisons
        :when      (some #(= (lib.options/uuid %) (:lib/source-uuid aggregation-col))
                         (compared-aggregations query stage-number comparison))
        :let       [grain   (effective-grain query stage-number comparison)
                    outputs (set (:outputs comparison))]
        period     (sort-by :n (:offsets comparison))
        output     ordered-outputs
        :when      (contains? outputs output)]
    (output-column aggregation-col aggregation-name grain comparison period output)))

(mu/defn splice-columns :- [:sequential :map]
  "Insert the stage's period-comparison columns into `cols`, its summary columns: after each compared aggregation
  column come that aggregation's comparison columns.

  The columns are there whether or not a comparison has [[problems]], so the shape of a query's results doesn't change
  when, say, a dashboard switches the anchor to an unsupported grain."
  [query        :- ::lib.schema/query
   stage-number :- :int
   cols         :- [:maybe [:sequential :map]]]
  (let [comparisons (period-comparisons query stage-number)
        ;; the name the aggregation column gets in the results, e.g. `sum_2` for a second sum
        unique-name (lib.util.unique-name-generator/non-truncating-unique-name-generator)]
    (into []
          (mapcat (fn [col]
                    (let [col-name (unique-name ((some-fn :lib/deduplicated-name :name) col))]
                      (cons col
                            (when (and (= (:lib/source col) :source/aggregations)
                                       (:lib/source-uuid col))
                              (output-columns query stage-number comparisons col col-name))))))
          cols)))

(mu/defn period-comparison-columns :- [:sequential :map]
  "The period-comparison columns among `cols`, a stage's returned columns."
  [cols :- [:maybe [:sequential :map]]]
  (filterv #(= (:lib/source %) :source/period-comparison) cols))
