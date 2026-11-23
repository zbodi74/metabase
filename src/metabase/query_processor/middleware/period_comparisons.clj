(ns metabase.query-processor.middleware.period-comparisons
  "Pre-processing middleware for the `:period-comparisons` stage clause (prototype of #54699).

  A stage with the clause is replaced by two stages: the stage itself, without the clause, and a new stage after it
  that returns the same columns plus one expression per comparison column, in the order and with the names
  `metabase.lib` gives them ([[metabase.lib.period-comparison]]).

  The columns the query was expected to return before the expansion are stashed under [[::original-metadata]];
  `metabase.query-processor.middleware.annotate/expected-cols` merges them back by name, so results keep the display
  names, types and sources of the unexpanded query.

  For now every comparison column is NULL (the 'disabled' path)."
  (:refer-clojure :exclude [empty? get-in mapv])
  (:require
   [metabase.lib.core :as lib]
   [metabase.lib.metadata.result-metadata :as lib.metadata.result-metadata]
   [metabase.lib.period-comparison :as lib.period-comparison]
   [metabase.lib.schema :as lib.schema]
   [metabase.lib.util :as lib.util]
   [metabase.util.log :as log]
   [metabase.util.malli :as mu]
   [metabase.util.performance :refer [empty? get-in mapv]]))

(defn- clause
  "Add a fresh `:lib/uuid` to the options of a hand-built MBQL 5 clause."
  [[tag options & args]]
  (into [tag (assoc options :lib/uuid (str (random-uuid)))] args))

(defn- null-expression
  "An expression named `expression-name` that is always NULL, of the type of `value`.

  This is an always-false `:case` rather than `[:value {...} nil]`: an untyped NULL literal comes back from Postgres as
  text."
  [expression-name value]
  (clause [:case {:lib/expression-name expression-name}
           [[(clause [:= {} 1 0]) value]]]))

(defn- comparison-expression
  "The expression for comparison column `col`. `aggregation-ref` refers to the column of the compared aggregation."
  [col aggregation-ref]
  (null-expression (:name col)
                   (if (= (get-in col [:lib/period-comparison :output]) :percent-change)
                     0.0
                     aggregation-ref)))

(defn- log-problems! [query stage-number]
  (doseq [comparison (lib.period-comparison/period-comparisons query stage-number)]
    (doseq [{:keys [reason message]} (lib.period-comparison/problems query stage-number comparison)]
      (log/warnf "Period comparison %s is disabled (%s): %s" (pr-str (:name comparison)) reason message))
    (when (:to-date comparison)
      (log/warnf "Period comparison %s: :to-date is not supported yet and is ignored" (pr-str (:name comparison))))))

(defn- comparison-stage
  "The stage that goes after stage `stage-number`: every column of that stage plus the comparison columns.

  `query` is the original query, with the clause. `current-query` is the query up to and including the stage, with the
  clause removed and a blank stage appended."
  [query stage-number current-query]
  (let [stage           (lib.util/query-stage query stage-number)
        ;; the columns the stage should return, in lib's order: breakouts, then each aggregation followed by its
        ;; comparison columns
        cols            (lib/returned-columns query stage-number)
        ;; the columns of the stage without the clause, as the new stage sees them. Same order as the
        ;; non-comparison columns in `cols`.
        current-cols    (lib/returned-columns current-query (inc stage-number))
        indexed-cols    (first
                         (reduce (fn [[acc i] col]
                                   (if (:lib/period-comparison col)
                                     [(conj acc col) i]
                                     [(conj acc (assoc col ::current-col (nth current-cols i))) (inc i)]))
                                 [[] 0]
                                 cols))
        aggregation-col (into {}
                              (keep (fn [col]
                                      (when-let [current-col (::current-col col)]
                                        [(:lib/source-uuid col) current-col])))
                              indexed-cols)
        col->ref        (fn [col]
                          (if (:lib/period-comparison col)
                            (clause [:expression {} (:name col)])
                            (lib/ref (::current-col col))))
        aggregation-ref (fn [col]
                          (lib/ref (get aggregation-col (get-in col [:lib/period-comparison :aggregation-uuid]))))]
    (cond-> {:lib/type    :mbql.stage/mbql
             :expressions (into []
                                (comp (filter :lib/period-comparison)
                                      (map #(comparison-expression % (aggregation-ref %))))
                                indexed-cols)
             :fields      (mapv col->ref indexed-cols)
             :order-by    (into []
                                (comp (filter :lib/breakout?)
                                      (map (fn [col] (clause [:asc {} (col->ref col)]))))
                                indexed-cols)}
      (:limit stage) (assoc :limit (:limit stage))
      (:page stage)  (assoc :page (:page stage)))))

(defn- expand-stage
  "Replace stage `stage-number` of `query`, which has `:period-comparisons`, with two stages."
  [query stage-number]
  (log-problems! query stage-number)
  (let [stages        (:stages query)
        stage         (dissoc (nth stages stage-number) :period-comparisons :order-by :limit :page)
        current-query (assoc query :stages (-> (into [] (take stage-number) stages)
                                               (conj stage {:lib/type :mbql.stage/mbql})))]
    (assoc query :stages (-> (into [] (take stage-number) stages)
                             (conj stage (comparison-stage query stage-number current-query))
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
