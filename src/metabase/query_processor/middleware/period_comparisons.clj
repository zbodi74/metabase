(ns metabase.query-processor.middleware.period-comparisons
  "Pre-processing middleware for the `:period-comparisons` stage clause (prototype of #54699).

  A stage with the clause is replaced by two stages: the stage itself, without the clause, and a new stage after it
  that returns the same columns plus one expression per comparison column, in the order and with the names
  `metabase.lib` gives them ([[metabase.lib.period-comparison]]).

  For each earlier period the new stage LEFT JOINs a copy of the summarizing stage whose filters on the anchor column
  are shifted back by that period. Buckets are matched on an integer calendar label, e.g. `year * 12 + month` at
  month grain; the earlier side adds the period's offset to its label. Matching is by date, never by row position.

    stage k    the summarizing stage, without :period-comparisons, :order-by and :limit
    stage k+1  :joins       one per earlier period, alias __<comparison>_<period>
                            :stages [<copy of stage k, shifted filters, extra count named __n>
                                     {:expressions [<label of the anchor + offset> named __key]}]
                            :conditions [[:= <label of the anchor> __key]]
               :expressions the outputs: earlier value (NULL unless __n > 0), change, % change
               :fields      lib's columns, :order-by the breakouts, :limit moved from stage k

  A comparison that can't be computed (see [[problems]]) keeps its columns, all NULL.

  The columns the query was expected to return before the expansion are stashed under [[::original-metadata]];
  `metabase.query-processor.middleware.annotate/expected-cols` merges them back by name, so results keep the display
  names, types and sources of the unexpanded query."
  (:refer-clojure :exclude [empty? every? mapv some])
  (:require
   [java-time.api :as t]
   [medley.core :as m]
   [metabase.lib.core :as lib]
   [metabase.lib.date-time :as lib.date-time]
   [metabase.lib.metadata.result-metadata :as lib.metadata.result-metadata]
   [metabase.lib.options :as lib.options]
   [metabase.lib.period-comparison :as lib.period-comparison]
   [metabase.lib.schema :as lib.schema]
   [metabase.lib.util :as lib.util]
   [metabase.util :as u]
   [metabase.util.log :as log]
   [metabase.util.malli :as mu]
   [metabase.util.performance :refer [empty? every? mapv some]])
  (:import
   (java.time LocalDate LocalDateTime)))

(set! *warn-on-reflection* true)

;;; --------------------------------------------------- keys ------------------------------------------------------

(def ^:private day-number-epoch
  "Day numbers count days from here. Only differences matter."
  "2000-01-01")

(defn- period-shift
  "How far back an earlier `period` is at `grain`, as `[amount unit]`. A year back at week grain is 52 weeks, so weeks
  line up by weekday (the design's default at week grain); everywhere else it is a calendar year."
  [grain {:keys [n unit]}]
  (case [unit grain]
    [:year :week] [(* 52 n) :week]
    ([:year :day]
     [:year :month]
     [:year :quarter]
     [:year :year]) [n :year]
    [n grain]))

(defn- key-kind
  "Which integer label buckets of `grain` are matched on for an earlier `period`:

  * `:calendar`   year * 12 + month (quarter, year likewise): month, quarter and year grain;
  * `:day-number` days since [[day-number-epoch]]: week grain, and period shifts at day grain;
  * `:ymd`        year * 10000 + month * 100 + day: a year back at day grain, so dates line up (29 Feb has no match)."
  [grain {:keys [unit]}]
  (cond
    (#{:month :quarter :year} grain) :calendar
    (= grain :week)                  :day-number
    (= unit :year)                   :ymd
    :else                            :day-number))

(defn- label-key
  "Integer label of temporal expression `x` (the anchor, bucketed to `grain`) for matching an earlier `period`, plus
  `offset`. Only equality matters, so the labels are not zero-based."
  [grain period x offset]
  (case (key-kind grain period)
    :calendar   (case grain
                  :month   [:+ {} [:* {} [:get-year {} x] 12] [:get-month {} x] offset]
                  :quarter [:+ {} [:* {} [:get-year {} x] 4] [:get-quarter {} x] offset]
                  :year    [:+ {} [:get-year {} x] offset])
    :day-number [:+ {} [:datetime-diff {} day-number-epoch x :day] offset]
    :ymd        [:+ {}
                 [:* {} [:get-year {} x] 10000]
                 [:* {} [:get-month {} x] 100]
                 [:get-day {} x]
                 offset]))

(defn- key-offset
  "What an earlier `period`'s label adds to bring it to the label of the current bucket it is compared with."
  [grain period]
  (let [[amount unit] (period-shift grain period)]
    (case (key-kind grain period)
      :calendar   (* amount (case [grain unit]
                              [:month :month]     1
                              [:month :year]      12
                              [:quarter :quarter] 1
                              [:quarter :year]    4
                              [:year :year]       1))
      :day-number (* amount (case unit :day 1, :week 7))
      :ymd        (* amount 10000))))

;;; ---------------------------------------------- shifting filters -----------------------------------------------

;;; The copy of the stage that computes an earlier period has the stage's filters, with the range filters on the anchor
;;; column moved back by the period:
;;;
;;; * filters that don't mention the anchor column are kept;
;;; * attribute filters on it ("exclude Mondays", "is not empty") are kept: they hold for both periods;
;;; * relative ranges ("previous 12 months", "this year", "today") become half-open ranges on the raw column whose
;;;   bounds stay relative, `[:+ [:relative-datetime ...] [:interval ...]]`, so the preprocessed query (the cache key)
;;;   doesn't change from day to day;
;;; * absolute ranges get literals shifted here, with java.time, which clamps to the end of the month. SQLite's date
;;;   arithmetic overflows instead (2019-01-31 + 1 month = 2019-03-03), so absolute bounds are never shifted in SQL;
;;; * anything else on the anchor column can't be shifted, and disables the comparison.

(def ^:private attribute-units
  "Temporal units that extract a part of a date. A filter on such a part selects the same kind of rows in any period."
  #{:minute-of-hour :hour-of-day :day-of-week :day-of-month :day-of-year :week-of-year :month-of-year
    :quarter-of-year :year-of-era})

(defn- anchor-ref?
  "Whether `x` is a `:field` ref to the column of the `anchor` breakout, with any temporal unit."
  [anchor x]
  (let [[_field anchor-opts anchor-id-or-name] anchor]
    (and (vector? x)
         (= (first x) :field)
         (= (nth x 2 nil) anchor-id-or-name)
         (= (:join-alias (second x)) (:join-alias anchor-opts)))))

(defn- anchor-refs [anchor filter-clause]
  (filter #(anchor-ref? anchor %) (tree-seq coll? seq filter-clause)))

(defn- attribute-filter?
  "Whether `filter-clause`, which mentions the anchor column, only looks at parts of the date or at its presence."
  [anchor filter-clause]
  (or (contains? #{:is-null :not-null} (first filter-clause))
      (every? #(contains? attribute-units (:temporal-unit (second %)))
              (anchor-refs anchor filter-clause))))

(defn- shift-temporal
  "java.time `temporal` (a `LocalDate` or `LocalDateTime`) moved back by `period` at `grain`."
  [temporal grain period]
  (let [[amount unit] (period-shift grain period)]
    (t/minus temporal (case unit
                        :day     (t/days amount)
                        :week    (t/weeks amount)
                        :month   (t/months amount)
                        :quarter (t/months (* 3 amount))
                        :year    (t/years amount)))))

(defn- parse-literal
  "`x` as a `LocalDate` or `LocalDateTime` if it is a date or datetime string without an offset."
  [x]
  (when (string? x)
    (or (u/ignore-exceptions (LocalDate/parse x))
        (u/ignore-exceptions (LocalDateTime/parse x)))))

(defn- format-literal [temporal]
  (if (instance? LocalDate temporal)
    (str temporal)
    (t/format :iso-local-date-time temporal)))

(defn- shift-start
  "Shift a literal that starts a range, or stands for a single day or moment."
  [literal grain period]
  (format-literal (shift-temporal (parse-literal literal) grain period)))

(defn- shift-inclusive-end
  "Shift a literal that is the last day of a range. It is shifted as the exclusive end it stands for: 2020-02-29 a year
  back is 2019-02-28, and 2019-06-30 a quarter back is 2019-03-31. Datetimes are shifted as they are."
  [literal grain period]
  (let [temporal (parse-literal literal)]
    (format-literal
     (if (instance? LocalDate temporal)
       (-> temporal (t/plus (t/days 1)) (shift-temporal grain period) (t/minus (t/days 1)))
       (shift-temporal temporal grain period)))))

(defn- shift-absolute
  "Shift a comparison of the anchor column with date or datetime literals."
  [grain period [tag opts field & literals]]
  (let [unit (:temporal-unit (second field) :default)]
    (when (and (every? parse-literal literals)
               ;; a literal compared with a month or year bucket would need the bucket's own rules
               (contains? #{:default :day} unit))
      (case [tag (count literals)]
        [:between 2] [[:between opts field
                       (shift-start (first literals) grain period)
                       (shift-inclusive-end (second literals) grain period)]]
        ([:= 1]
         [:< 1]
         [:>= 1])    [[tag opts field (shift-start (first literals) grain period)]]
        ;; the open side stays open
        ([:> 1]
         [:<= 1])    [[tag opts field (shift-inclusive-end (first literals) grain period)]]
        nil))))

(defn- relative-bound
  "If `x` is a relative moment, `[:relative-datetime {} n unit]` optionally inside a `[:+ ... interval]`, return
  `{:amount n, :unit unit, :intervals [...]}`."
  [x]
  (when (vector? x)
    (case (first x)
      :relative-datetime (let [[_tag _opts amount unit] x]
                           (when (and (integer? amount) unit)
                             {:amount amount, :unit unit, :intervals []}))
      :+                 (let [[_tag _opts base & intervals] x]
                           (when (every? #(and (vector? %) (= (first %) :interval)) intervals)
                             (some-> (relative-bound base)
                                     (assoc :intervals (vec intervals)))))
      nil)))

(defn- shifted-relative-bound
  "The start of the unit `delta` units after relative `bound`, moved back by `period`."
  [{:keys [amount unit intervals]} delta grain period]
  (let [[shift shift-unit] (period-shift grain period)]
    (into [:+ {} [:relative-datetime {} (+ amount delta) unit]]
          (conj intervals [:interval {} (- shift) shift-unit]))))

(defn- shift-relative
  "Shift a comparison of the anchor column with relative moments. The result is a half-open range on the raw column,
  the way `optimize-temporal-filters` would write the unshifted filter."
  [grain period [tag _opts field & bounds]]
  (let [field-unit (:temporal-unit (second field) :default)
        bounds     (map relative-bound bounds)
        raw-field  (lib.options/update-options field assoc :temporal-unit :default)
        from       (fn [bound delta] [:>= {} raw-field (shifted-relative-bound bound delta grain period)])
        before     (fn [bound delta] [:< {} raw-field (shifted-relative-bound bound delta grain period)])]
    (when (and (every? some? bounds)
               ;; the column is bucketed to the unit of the bounds (what `:time-interval` desugars to), or it is the raw
               ;; column compared with a bound that already has an interval (what `:relative-time-interval` desugars to)
               (every? #(or (= (:unit %) field-unit)
                            (and (= field-unit :default) (seq (:intervals %))))
                       bounds))
      (case [tag (count bounds)]
        [:between 2] [(from (first bounds) 0) (before (second bounds) 1)]
        [:= 1]       [(from (first bounds) 0) (before (first bounds) 1)]
        [:>= 1]      [(from (first bounds) 0)]
        [:> 1]       [(from (first bounds) 1)]
        [:< 1]       [(before (first bounds) 0)]
        [:<= 1]      [(before (first bounds) 1)]
        nil))))

(defn- flatten-and
  "`filter-clause` as a sequence of clauses, with (nested) `:and`s split into their parts."
  [filter-clause]
  (if (= (first filter-clause) :and)
    (mapcat flatten-and (drop 2 filter-clause))
    [filter-clause]))

(defn- shift-range-filter
  "Shift a filter that puts the anchor column in a range. Returns a sequence of clauses, or nil if it can't be
  shifted."
  [time-config anchor grain period filter-clause]
  ;; `:during` and custom expressions on the column are not supported
  (when-not (= (first filter-clause) :during)
    (let [shift-leaf (fn [[_tag _opts field & args :as leaf]]
                       (when (and (anchor-ref? anchor field)
                                  (seq args)
                                  (not-any? #(seq (anchor-refs anchor %)) args))
                         (or (shift-absolute grain period leaf)
                             (shift-relative grain period leaf))))
          shifted    (map shift-leaf (flatten-and (lib/desugar-filter-clause time-config filter-clause)))]
      (when (every? some? shifted)
        (apply concat shifted)))))

(defn- shift-filters
  "The stage's `filters` for the earlier `period`, or nil if one of them can't be shifted."
  [time-config anchor grain period filters]
  (let [shifted (for [filter-clause (mapcat flatten-and filters)]
                  (cond
                    (empty? (anchor-refs anchor filter-clause)) [filter-clause]
                    (attribute-filter? anchor filter-clause)    [filter-clause]
                    :else                                       (shift-range-filter time-config anchor grain period
                                                                                    filter-clause)))]
    (when (every? some? shifted)
      (into [] cat shifted))))

;;; ------------------------------------------------- problems ----------------------------------------------------

(defn- problems
  "Reasons why `comparison` can't be computed: lib's, plus what only the query processor knows."
  [query stage-number comparison]
  (let [lib-problems (lib.period-comparison/problems query stage-number comparison)]
    (if (seq lib-problems)
      lib-problems
      (let [anchor  (lib.period-comparison/anchor-breakout query stage-number comparison)
            grain   (lib.period-comparison/effective-grain query stage-number comparison)
            filters (:filters (lib.util/query-stage query stage-number))]
        (cond-> []
          (some #(nil? (shift-filters (lib.date-time/config query) anchor grain % filters)) (:offsets comparison))
          (conj {:reason  :unsupported-filter
                 :message "A filter on the comparison's date column can't be shifted to the earlier period yet."}))))))

(defn- log-problems! [comparison comparison-problems]
  (doseq [{:keys [reason message]} comparison-problems]
    (log/warnf "Period comparison %s is disabled (%s): %s" (pr-str (:name comparison)) reason message))
  (when (:to-date comparison)
    (log/warnf "Period comparison %s: :to-date is not supported yet and is ignored" (pr-str (:name comparison)))))

;;; -------------------------------------------------- joins ------------------------------------------------------

(defn- join-alias [comparison period]
  (str "__" (:name comparison) "_" (:name period)))

(defn- earlier-join
  "The join that computes `comparison`'s earlier `period`. `stages` are the query's stages up to and including the
  summarizing one, already without the clause, sort and limit. `anchor-ref` refers to the anchor column from the
  stage after it."
  [time-config stages anchor anchor-ref grain comparison period]
  (let [alias (join-alias comparison period)
        copy  (-> (peek stages)
                  (m/update-existing :filters #(shift-filters time-config anchor grain period %))
                  (update :aggregation conj [:count {:name "__n"}]))]
    {:lib/type   :mbql/join
     :alias      alias
     :strategy   :left-join
     :fields     :none
     :stages     (-> (lib.util/fresh-uuids-preserving-aggregation-refs (conj (pop stages) copy))
                     (conj {:lib/type    :mbql.stage/mbql
                            :expressions [(lib.options/update-options
                                           (label-key grain period anchor-ref (key-offset grain period))
                                           assoc :lib/expression-name "__key")]}))
     :conditions [[:= {}
                   (label-key grain period anchor-ref 0)
                   [:field {:join-alias alias, :base-type :type/Integer} "__key"]]]}))

;;; ----------------------------------------------- expressions ---------------------------------------------------

(def ^:private count-like-aggregations
  "Aggregations whose value over no rows is 0, not NULL."
  #{:count :count-where :distinct :distinct-where})

(defn- named [expression expression-name]
  (lib.options/update-options expression assoc :lib/expression-name expression-name))

(defn- output-expressions
  "The expressions for comparing one aggregation with one earlier period: the earlier value, which change and % change
  are computed from, then those of the two the comparison outputs.

  `aggregation-ref` refers to the current value. The earlier value is read through the `__n` marker, so that 'no
  earlier rows' is NULL whatever the database returns for an unmatched LEFT JOIN row."
  [{:keys [aggregation-name aggregation-ref aggregation-type count-like?]} comparison period]
  (let [alias    (join-alias comparison period)
        col-name #(lib.period-comparison/output-column-name aggregation-name (:name comparison) (:name period) %)
        earlier  [:expression {} (col-name :earlier-value)]
        matched  [:case {}
                  [[[:> {} [:field {:join-alias alias, :base-type :type/Integer} "__n"] 0]
                    [:field {:join-alias alias, :base-type aggregation-type} aggregation-name]]]]
        outputs  (set (:outputs comparison))]
    (cond-> [(named (if count-like? [:coalesce {} matched 0] matched)
                    (col-name :earlier-value))]
      (outputs :change)
      (conj (named [:- {} aggregation-ref earlier] (col-name :change)))

      (outputs :percent-change)
      ;; 0 when both are 0. When only the earlier value is 0 the compiler's NULLIF on the denominator gives NULL.
      (conj (named [:case {}
                    [[[:and {} [:= {} earlier 0] [:= {} aggregation-ref 0]] 0]]
                    [:/ {} [:- {} aggregation-ref earlier] [:abs {} earlier]]]
                   (col-name :percent-change))))))

(defn- null-expressions
  "Always-NULL expressions for the outputs of a disabled comparison.

  These are an always-false `:case` rather than `[:value {...} nil]`: an untyped NULL literal comes back from Postgres
  as text."
  [{:keys [aggregation-name aggregation-ref]} comparison period]
  (for [output (:outputs comparison)]
    (named [:case {} [[[:= {} 1 0] (if (= output :percent-change) 0.0 aggregation-ref)]]]
           (lib.period-comparison/output-column-name aggregation-name (:name comparison) (:name period) output))))

;;; --------------------------------------------------- stage -----------------------------------------------------

(defn- with-current-cols
  "Pair each non-comparison column of `cols` (lib's columns for the stage with the clause) with the matching column of
  `current-cols` (the columns of the stage without the clause, as the next stage sees them). They are in the same
  order."
  [cols current-cols]
  (first
   (reduce (fn [[acc i] col]
             (if (:lib/period-comparison col)
               [(conj acc col) i]
               [(conj acc (assoc col ::current-col (nth current-cols i))) (inc i)]))
           [[] 0]
           cols)))

(defn- comparison-stage
  "The stage that goes after stage `stage-number`: every column of that stage plus the comparison columns.

  `query` is the original query, with the clause. `stages` are its stages up to and including `stage-number`, without
  the clause, sort and limit."
  [query stage-number stages]
  (let [stage        (lib.util/query-stage query stage-number)
        comparisons  (:period-comparisons stage)
        ;; the columns the stage should return, in lib's order: breakouts, then each aggregation followed by its
        ;; comparison columns
        cols         (with-current-cols
                       (lib/returned-columns query stage-number)
                       (lib/returned-columns (assoc query :stages (conj stages {:lib/type :mbql.stage/mbql}))
                                             (inc stage-number)))
        col->ref     (fn [col]
                       (if (:lib/period-comparison col)
                         [:expression {} (:name col)]
                         (lib/ref (::current-col col))))
        ;; breakout columns come first, in breakout order
        breakout-ref (fn [breakout]
                       (let [index (first (keep-indexed (fn [i b]
                                                          (when (= (lib.options/uuid b) (lib.options/uuid breakout))
                                                            i))
                                                        (:breakout stage)))]
                         (col->ref (nth cols index))))
        disabled     (into {}
                           (keep (fn [comparison]
                                   (when-let [comparison-problems (seq (problems query stage-number comparison))]
                                     (log-problems! comparison comparison-problems)
                                     [(:name comparison) comparison-problems])))
                           comparisons)
        aggregations (for [col   cols
                           :when (= (:lib/source col) :source/aggregations)
                           :let  [clause (m/find-first #(= (lib.options/uuid %) (:lib/source-uuid col))
                                                       (:aggregation stage))]]
                       {:aggregation-uuid (:lib/source-uuid col)
                        :aggregation-name (:name (::current-col col))
                        :aggregation-ref  (col->ref col)
                        :aggregation-type ((some-fn :effective-type :base-type) col)
                        :count-like?      (contains? count-like-aggregations (first clause))})
        joins        (for [comparison comparisons
                           :when      (not (disabled (:name comparison)))
                           :let       [anchor (lib.period-comparison/anchor-breakout query stage-number comparison)
                                       grain  (lib.period-comparison/effective-grain query stage-number comparison)]
                           period     (lib.period-comparison/sorted-offsets (:offsets comparison))]
                       (earlier-join (lib.date-time/config query) stages anchor (breakout-ref anchor) grain comparison period))
        expressions  (for [aggregation aggregations
                           comparison  comparisons
                           :when       (some #(= (lib.options/uuid %) (:aggregation-uuid aggregation))
                                             (lib.period-comparison/compared-aggregations
                                              query stage-number comparison))
                           period      (lib.period-comparison/sorted-offsets (:offsets comparison))
                           expression  (if (disabled (:name comparison))
                                         (null-expressions aggregation comparison period)
                                         (output-expressions aggregation comparison period))]
                       expression)]
    ;; normalization adds the missing `:lib/uuid`s; the refs built above are used several times, so every clause then
    ;; gets a UUID of its own
    (->
     (cond-> {:lib/type    :mbql.stage/mbql
              :expressions (vec expressions)
              :fields      (mapv col->ref cols)
              :order-by    (into []
                                 (comp (filter :lib/breakout?)
                                       (map (fn [col] [:asc {} (col->ref col)])))
                                 cols)}
       (seq joins)    (assoc :joins (vec joins))
       (:limit stage) (assoc :limit (:limit stage))
       (:page stage)  (assoc :page (:page stage)))
     (->> (lib/normalize ::lib.schema/stage))
     lib.util/fresh-uuids-preserving-aggregation-refs)))

(defn- expand-stage
  "Replace stage `stage-number` of `query`, which has `:period-comparisons`, with two stages."
  [query stage-number]
  (let [stages (:stages query)
        stage  (dissoc (nth stages stage-number) :period-comparisons :order-by :limit :page)
        before (conj (into [] (take stage-number) stages) stage)]
    (assoc query :stages (-> before
                             (conj (comparison-stage query stage-number before))
                             (into (drop (inc stage-number)) stages)))))

(mu/defn- original-metadata :- ::lib.schema/period-comparisons.original-metadata
  [query :- ::lib.schema/query]
  (mapv lib/lib-metadata-column->legacy-metadata-column
        (lib.metadata.result-metadata/returned-columns query)))

(mu/defn expand :- ::lib.schema/query
  "Pre-processing middleware. Expand every stage that has `:period-comparisons`."
  [query :- ::lib.schema/query]
  (let [stage-numbers (keep-indexed (fn [i stage]
                                      (when (seq (:period-comparisons stage))
                                        i))
                                    (:stages query))]
    (if (empty? stage-numbers)
      query
      (-> (reduce expand-stage query (reverse stage-numbers))
          (assoc ::original-metadata (original-metadata query))))))
