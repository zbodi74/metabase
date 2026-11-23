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
  (:refer-clojure :exclude [empty? mapv some])
  (:require
   [medley.core :as m]
   [metabase.lib.core :as lib]
   [metabase.lib.metadata.result-metadata :as lib.metadata.result-metadata]
   [metabase.lib.options :as lib.options]
   [metabase.lib.period-comparison :as lib.period-comparison]
   [metabase.lib.schema :as lib.schema]
   [metabase.lib.util :as lib.util]
   [metabase.util.log :as log]
   [metabase.util.malli :as mu]
   [metabase.util.performance :refer [empty? mapv some]])
  (:import
   (java.time LocalDate)
   (java.time.format DateTimeParseException)))

(set! *warn-on-reflection* true)

;;; --------------------------------------------------- keys ------------------------------------------------------

(defn- label-key
  "Integer calendar label of temporal expression `x` at `grain`, plus `offset` (in units of the grain). Only equality
  matters, so the labels are not zero-based."
  [grain x offset]
  (case grain
    :month   [:+ {} [:* {} [:get-year {} x] 12] [:get-month {} x] offset]
    :quarter [:+ {} [:* {} [:get-year {} x] 4] [:get-quarter {} x] offset]
    :year    [:+ {} [:get-year {} x] offset]))

(defn- key-offset
  "Offset of an earlier `period` in units of `grain`."
  [grain {:keys [n unit]}]
  (case unit
    :period n
    :year   (* n (case grain :month 12, :quarter 4, :year 1))))

;;; ---------------------------------------------- shifting filters -----------------------------------------------

;;; Step 5 handles one shape only, an inclusive range of dates on the anchor column: `[:between f "2019-01-01"
;;; "2019-12-31"]`. Every other filter on the anchor column disables the comparison (step 6 replaces this section).

(defn- parse-date ^LocalDate [x]
  (when (string? x)
    (try
      (LocalDate/parse x)
      (catch DateTimeParseException _
        nil))))

(defn- shift-date
  "`date` moved back by `period` at `grain`. java.time clamps to the end of the month, which SQLite's date arithmetic
  does not, so absolute bounds are always shifted here and never in SQL."
  ^LocalDate [^LocalDate date grain {:keys [n unit]}]
  (case (if (= unit :year) :year grain)
    :month   (.minusMonths date n)
    :quarter (.minusMonths date (* 3 n))
    :year    (.minusYears date n)))

(defn- shift-inclusive-end
  "An inclusive end date is shifted as the exclusive end it stands for: 2020-02-29 a year back is 2019-02-28, and
  2019-06-30 a quarter back is 2019-03-31."
  ^LocalDate [^LocalDate date grain period]
  (-> date (.plusDays 1) (shift-date grain period) (.minusDays 1)))

(defn- references-anchor?
  "Whether `filter-clause` refers to the column of the `anchor` breakout, with any temporal unit."
  [anchor filter-clause]
  (let [[_field anchor-opts anchor-id-or-name] anchor]
    (boolean
     (some (fn [x]
             (and (vector? x)
                  (= (first x) :field)
                  (= (nth x 2 nil) anchor-id-or-name)
                  (= (:join-alias (second x)) (:join-alias anchor-opts))))
           (tree-seq coll? seq filter-clause)))))

(defn- shift-filter
  "`filter-clause` for the earlier `period`, or `::unsupported` if it is on the anchor column in a shape that can't be
  shifted."
  [anchor grain period filter-clause]
  (if-not (references-anchor? anchor filter-clause)
    filter-clause
    (let [[tag opts field start end] filter-clause
          start-date                 (parse-date start)
          end-date                   (parse-date end)]
      (if (and (= tag :between) (= (count filter-clause) 5) (= (first field) :field) start-date end-date)
        [:between opts field
         (str (shift-date start-date grain period))
         (str (shift-inclusive-end end-date grain period))]
        ::unsupported))))

(defn- shift-filters
  "The stage's `filters` for the earlier `period`, or nil if one of them can't be shifted."
  [anchor grain period filters]
  (let [shifted (mapv #(shift-filter anchor grain period %) filters)]
    (when-not (some #{::unsupported} shifted)
      shifted)))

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
          (some #(nil? (shift-filters anchor grain % filters)) (:offsets comparison))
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
  [stages anchor anchor-ref grain comparison period]
  (let [alias (join-alias comparison period)
        copy  (-> (peek stages)
                  (m/update-existing :filters #(shift-filters anchor grain period %))
                  (update :aggregation conj [:count {:name "__n"}]))]
    {:lib/type   :mbql/join
     :alias      alias
     :strategy   :left-join
     :fields     :none
     :stages     (-> (lib.util/fresh-uuids-preserving-aggregation-refs (conj (pop stages) copy))
                     (conj {:lib/type    :mbql.stage/mbql
                            :expressions [(lib.options/update-options
                                           (label-key grain anchor-ref (key-offset grain period))
                                           assoc :lib/expression-name "__key")]}))
     :conditions [[:= {}
                   (label-key grain anchor-ref 0)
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
                           period     (sort-by :n (:offsets comparison))]
                       (earlier-join stages anchor (breakout-ref anchor) grain comparison period))
        expressions  (for [aggregation aggregations
                           comparison  comparisons
                           :when       (some #(= (lib.options/uuid %) (:aggregation-uuid aggregation))
                                             (lib.period-comparison/compared-aggregations
                                              query stage-number comparison))
                           period      (sort-by :n (:offsets comparison))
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
