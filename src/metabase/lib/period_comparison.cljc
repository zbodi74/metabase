(ns metabase.lib.period-comparison
  "Lib support for the `:period-comparisons` stage clause (prototype of #54699): the columns the clause adds to a
  stage's returned columns, their names and labels, and validation.

  The column names here are the contract with the query processor: its expansion names the output expressions with
  [[output-column-name]], and its results are matched to these columns by name.

  Note for the query processor: when a comparison has [[problems]], its columns are still returned, filled with NULL.
  Build those NULLs as an always-false `:case` over the aggregation column rather than `[:value {...} nil]`; an untyped
  NULL literal comes back from Postgres as `:type/Text`, the `:case` keeps the aggregation's type."
  (:refer-clojure :exclude [empty? mapv not-empty select-keys some #?(:clj for)])
  (:require
   [clojure.string :as str]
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
   [metabase.util.performance :refer [empty? mapv not-empty select-keys some #?(:clj for)]]))

(def supported-grains
  "Anchor temporal units the prototype can compare at."
  #{:day :week :month :quarter :year})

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

;;; ----------------------------------------------- range basis ---------------------------------------------------

(defn- same-column?
  "Whether `:field` refs `a` and `b` are to the same column, whatever their temporal units."
  [a b]
  (and (vector? a) (vector? b)
       (= :field (first a) (first b))
       (= (nth a 2 nil) (nth b 2 nil))
       (= (:join-alias (second a)) (:join-alias (second b)))))

(defn- relative-filter-length
  "`{:column, :n, :unit}` for a relative date filter (\"Last 30 days\", \"This month\", \"Previous 3 months, starting
  12 months ago\"), nil for any other filter."
  [[tag _opts column value unit]]
  (when (and (#{:time-interval :relative-time-interval} tag)
             (vector? column)
             (= :field (first column))
             (keyword? unit)
             (or (= value :current) (integer? value)))
    {:column column
     :n      (if (integer? value) (max 1 (abs value)) 1)
     :unit   unit}))

(mu/defn range-length :- [:maybe [:map [:n pos-int?] [:unit :keyword]]]
  "How long the date range is that `comparison`'s `:range` steps go back by, as far as lib can tell from the stage's
  filters: `{:n 30, :unit :day}` for \"Last 30 days\". Only relative filters are read; for other filters (and to
  compute anything) the query processor works the range out itself. Used for labels such as \"previous 30 days\"."
  [query        :- ::lib.schema/query
   stage-number :- :int
   comparison   :- ::lib.schema.period-comparison/period-comparison]
  (let [anchor  (anchor-breakout query stage-number comparison)
        lengths (keep relative-filter-length (:filters (lib.util/query-stage query stage-number)))]
    (some-> (if anchor
              (m/find-first #(same-column? anchor (:column %)) lengths)
              (first lengths))
            (dissoc :column))))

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
  Without a usable `grain` the label is generic. `range-len` ([[range-length]]) names a `:range` step, e.g. \"previous
  30 days\"."
  ([grain  :- [:maybe :keyword]
    period :- [:map [:n pos-int?] [:unit [:ref ::lib.schema.period-comparison/unit]]]]
   (period-label grain period nil))
  ([grain            :- [:maybe :keyword]
    {:keys [n unit]} :- [:map [:n pos-int?] [:unit [:ref ::lib.schema.period-comparison/unit]]]
    range-len        :- [:maybe :map]]
   (let [grain (when (contains? lib.schema.temporal-bucketing/datetime-truncation-units grain)
                 grain)]
    (cond
      (and (= unit :range) (= n 1) range-len (= 1 (:n range-len)))
      (i18n/tru "previous {0}" (grain-name (:unit range-len)))

      (and (= unit :range) (= n 1) range-len)
      (i18n/tru "previous {0} {1}" (:n range-len) (grains-name (:n range-len) (:unit range-len)))

      (and (= unit :range) (= n 1))                (i18n/tru "previous period")
      (= unit :range)                              (i18n/tru "{0} periods before" n)
      (and (= unit :year) (= n 1) (= grain :year)) (i18n/tru "previous year")
      (and (= unit :year) (= n 1) grain)           (i18n/tru "same {0} last year" (grain-name grain))
      (and (= unit :year) (= n 1))                 (i18n/tru "same period last year")
      (= unit :year)                               (i18n/tru "{0} years ago" n)
      (and (= n 1) grain)                          (i18n/tru "previous {0}" (grain-name grain))
      (= n 1)                                      (i18n/tru "previous period")
      grain                                        (i18n/tru "{0} {1} ago" n (grains-name n grain))
      :else                                        (i18n/tru "{0} periods ago" n)))))

(mu/defn output-display-name :- :string
  "Display name of a comparison output column, e.g. \"Sum of Total (same month last year)\" or \"Sum of Total % change
  vs 2 years ago\"."
  [aggregation-display-name :- :string
   grain                    :- [:maybe :keyword]
   period                   :- ::lib.schema.period-comparison/earlier-period
   output                   :- ::lib.schema.period-comparison/output
   range-len                :- [:maybe :map]]
  (let [label (period-label grain period range-len)]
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
      (:disabled comparison)
      (conj {:reason  :disabled
             :message (i18n/tru "This comparison is turned off by a dashboard filter.")})

      (and (:anchor comparison) (not anchor))
      (conj {:reason  :anchor-missing
             :message (i18n/tru "The date grouping this comparison is based on is no longer in the query.")})

      (and (not (:anchor comparison))
           (some #(= (:unit %) :period) (:offsets comparison)))
      (conj {:reason  :anchor-missing
             :message (i18n/tru "Comparing with the previous row''s period needs a date grouping.")})

      (and (not (:anchor comparison))
           (seq (:breakout stage)))
      (conj {:reason  :ungrouped-only
             :message (i18n/tru "A comparison without a date grouping can only be used on a summary without groupings.")})

      (and anchor (not (contains? supported-grains unit)))
      (conj {:reason  :unsupported-grain
             :message (i18n/tru "Comparisons are only supported when grouping by day, week, month, quarter or year.")})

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
  [aggregation-col aggregation-name grain range-len comparison period output]
  (let [percent? (= output :percent-change)]
    (merge
     {:lib/type              :metadata/column
      :lib/source            :source/period-comparison
      :name                  (output-column-name aggregation-name (:name comparison) (:name period) output)
      :display-name          (output-display-name (:display-name aggregation-col) grain period output range-len)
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

(def ^:private unit-order
  {:range 0, :period 1, :year 2})

(defn sorted-offsets
  "The earlier periods of `comparison`, nearest first: date-filter ranges, then periods of the anchor's grain, then
  whole years; each by `:n`."
  [offsets]
  (sort-by (juxt (comp unit-order :unit) :n) offsets))

(defn- output-columns
  "The comparison columns that follow `aggregation-col`: per comparison in stage order, per earlier period nearest
  first, the comparison's outputs in the order earlier value, change, % change."
  [query stage-number comparisons aggregation-col aggregation-name]
  (for [comparison comparisons
        :when      (some #(= (lib.options/uuid %) (:lib/source-uuid aggregation-col))
                         (compared-aggregations query stage-number comparison))
        :let       [grain     (effective-grain query stage-number comparison)
                    range-len (range-length query stage-number comparison)
                    outputs   (set (:outputs comparison))]
        period     (sorted-offsets (:offsets comparison))
        output     ordered-outputs
        :when      (contains? outputs output)]
    (output-column aggregation-col aggregation-name grain range-len comparison period output)))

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

;;; ---------------------------------------------- lib operations -------------------------------------------------
;;; Used by the notebook's "Compare to" row. Comparisons are addressed by their stage-unique `:name`.

(mu/defn anchor-candidates :- [:sequential :mbql.clause/field]
  "Breakouts of the stage that a comparison can be based on: those with a date truncation unit (not an extraction such
  as \"Month of year\"). The grain may still be one the prototype can't compare at; see [[problems]]."
  [query        :- ::lib.schema/query
   stage-number :- :int]
  (into []
        (filter #(contains? lib.schema.temporal-bucketing/datetime-truncation-units
                            (lib.temporal-bucket/raw-temporal-bucket %)))
        (:breakout (lib.util/query-stage query stage-number))))

(mu/defn can-add-period-comparison? :- :boolean
  "Whether one more comparison (with one earlier period) fits on the stage: one based on a date grouping, or, on a
  summary without groupings, one with the date filter's range."
  [query        :- ::lib.schema/query
   stage-number :- :int]
  (let [comparisons (period-comparisons query stage-number)
        stage       (lib.util/query-stage query stage-number)]
    (boolean
     (and (or (seq (anchor-candidates query stage-number))
              (and (seq (:aggregation stage)) (empty? (:breakout stage))))
          (< (count comparisons) max-comparisons)
          (< (reduce + 0 (map (comp count :offsets) comparisons)) max-earlier-periods)))))

(mu/defn earlier-periods-left :- :int
  "How many more earlier periods the stage can take, over all its comparisons, not counting the ones of the comparison
  named `except-name` (the one being edited)."
  [query        :- ::lib.schema/query
   stage-number :- :int
   except-name  :- [:maybe :string]]
  (- max-earlier-periods
     (reduce + 0 (for [c (period-comparisons query stage-number)
                       :when (not= (:name c) except-name)]
                   (count (:offsets c))))))

(defn- next-name
  "The first `prefix<k>` (k from 1) not in `taken`."
  [prefix taken]
  (let [taken (set taken)]
    (m/find-first (complement taken) (map #(str prefix %) (iterate inc 1)))))

(defn- name-periods
  "Give each period of `offsets` (maps of `:n` and `:unit`) a name. A period keeps the name of the old period with the
  same `:n` and `:unit`, then left-over old names are reused in order (so changing \"1 year ago\" to \"2 years ago\"
  keeps its column settings), then fresh `e<k>` names are used."
  [old-offsets offsets]
  (let [period-key (juxt :n :unit)
        old-by-n  (into {} (map (juxt period-key :name)) old-offsets)
        kept      (into #{} (keep (comp old-by-n period-key)) offsets)
        left-over (into [] (comp (map :name) (remove kept)) old-offsets)]
    (loop [[period & more] offsets, left-over left-over, taken (set (map :name old-offsets)), acc []]
      (if-not period
        acc
        (let [period (select-keys period [:n :unit])]
          (if-let [nm (old-by-n (period-key period))]
            (recur more left-over taken (conj acc (assoc period :name nm)))
            (if-let [nm (first left-over)]
              (recur more (rest left-over) taken (conj acc (assoc period :name nm)))
              (let [nm (next-name "e" taken)]
                (recur more left-over (conj taken nm) (conj acc (assoc period :name nm)))))))))))

(defn- build-comparison
  "A `:period-comparisons` entry from `parts`: `:anchor` (a breakout clause), `:offsets` (`:n`/`:unit` maps),
  `:outputs`, optional `:to-date`, and `:aggregations` (aggregation clauses, or nil for all). `old` is the entry being
  replaced, if any."
  [old comparison-name {:keys [anchor offsets outputs to-date aggregations]}]
  (cond-> {:lib/type :mbql/period-comparison
           :lib/uuid (or (:lib/uuid old) (str (random-uuid)))
           :name     comparison-name
           :offsets  (name-periods (:offsets old) (sorted-offsets (m/distinct-by (juxt :n :unit) offsets)))
           :outputs  (into [] (filter (set outputs)) ordered-outputs)}
    anchor             (assoc :anchor (lib.options/uuid anchor))
    (some? to-date)    (assoc :to-date (boolean to-date))
    (seq aggregations) (assoc :aggregations (mapv lib.options/uuid aggregations))))

(mu/defn add-period-comparison :- ::lib.schema/query
  "Add a comparison built from `parts` (see [[build-comparison]]) to the stage. It gets the next unused `cmp<k>` name."
  [query        :- ::lib.schema/query
   stage-number :- :int
   parts        :- :map]
  (lib.util/update-query-stage
   query stage-number
   (fn [stage]
     (let [nm (next-name "cmp" (map :name (:period-comparisons stage)))]
       (update stage :period-comparisons (fnil conj []) (build-comparison nil nm parts))))))

(mu/defn update-period-comparison :- ::lib.schema/query
  "Replace the comparison named `comparison-name` with one built from `parts`, keeping its name, its UUID, and the names
  of its periods where it can."
  [query           :- ::lib.schema/query
   stage-number    :- :int
   comparison-name :- :string
   parts           :- :map]
  (lib.util/update-query-stage
   query stage-number
   update :period-comparisons
   (fn [comparisons]
     (mapv #(if (= (:name %) comparison-name)
              (build-comparison % comparison-name parts)
              %)
           comparisons))))

(mu/defn remove-period-comparison :- ::lib.schema/query
  "Remove the comparison named `comparison-name` from the stage."
  [query           :- ::lib.schema/query
   stage-number    :- :int
   comparison-name :- :string]
  (lib.util/update-query-stage
   query stage-number
   (fn [stage]
     (let [comparisons (into [] (remove #(= (:name %) comparison-name)) (:period-comparisons stage))]
       (if (seq comparisons)
         (assoc stage :period-comparisons comparisons)
         (dissoc stage :period-comparisons))))))

(defn- consecutive-from-1? [amounts]
  (= (sort amounts) (range 1 (inc (count amounts)))))

(defn- single-unit-offsets-label [grain range-len offsets]
  (let [offsets (sort-by :n offsets)
        unit    (:unit (first offsets))
        amounts (map :n offsets)
        grain'  (when (contains? lib.schema.temporal-bucketing/datetime-truncation-units grain) grain)]
    (cond
      (= 1 (count offsets))
      (period-label grain (first offsets) range-len)

      (= unit :range)
      (i18n/tru "{0} periods before" (str/join ", " amounts))

      (and (consecutive-from-1? amounts) (= unit :year))
      (i18n/tru "each of the last {0} years" (count amounts))

      (and (consecutive-from-1? amounts) grain')
      (i18n/tru "each of the last {0} {1}" (count amounts) (grains-name (count amounts) grain'))

      (consecutive-from-1? amounts)
      (i18n/tru "each of the last {0} periods" (count amounts))

      :else
      (let [nums (str (str/join ", " (butlast amounts)) " " (i18n/tru "and") " " (last amounts))]
        (cond
          (= unit :year) (i18n/tru "{0} years ago" nums)
          grain'         (i18n/tru "{0} {1} ago" nums (grains-name 2 grain'))
          :else          (i18n/tru "{0} periods ago" nums))))))

(mu/defn offsets-label :- :string
  "Label for the earlier periods of a comparison at `grain`: \"same month last year\", \"each of the last 3 years\",
  \"1 and 3 years ago\", \"previous month and same month last year\", \"previous 30 days and same period last
  year\". `range-len` is the comparison's [[range-length]], if known."
  ([grain   :- [:maybe :keyword]
    offsets :- [:sequential :map]]
   (offsets-label grain offsets nil))
  ([grain     :- [:maybe :keyword]
    offsets   :- [:sequential :map]
    range-len :- [:maybe :map]]
   (let [by-unit (group-by :unit offsets)
         labels  (for [unit  [:range :period :year]
                       :let  [unit-offsets (by-unit unit)]
                       :when (seq unit-offsets)]
                   (single-unit-offsets-label grain range-len unit-offsets))]
     (case (count labels)
       0 ""
       1 (first labels)
       2 (i18n/tru "{0} and {1}" (first labels) (second labels))
       (i18n/tru "{0}, {1} and {2}" (first labels) (second labels) (nth labels 2))))))

(defn- capitalize-first [s]
  (if (seq s) (str (u/upper-case-en (subs s 0 1)) (subs s 1)) s))

(mu/defn comparison-label :- :string
  "Pill text for a comparison, e.g. \"Same month last year · % change\" or \"Each of the last 3 years · Earlier value,
  % change\"."
  [query        :- ::lib.schema/query
   stage-number :- :int
   comparison   :- ::lib.schema.period-comparison/period-comparison]
  (let [grain   (effective-grain query stage-number comparison)
        outputs (filter (set (:outputs comparison)) ordered-outputs)]
    (str (capitalize-first (offsets-label grain (:offsets comparison) (range-length query stage-number comparison)))
         " · "
         (str/join ", " (map #(case %
                                :earlier-value  (i18n/tru "Earlier value")
                                :change         (i18n/tru "Change")
                                :percent-change (i18n/tru "% change"))
                             outputs)))))
