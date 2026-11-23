(ns metabase.lib.schema.period-comparison-test
  (:require
   #?(:cljs [metabase.test-runner.assert-exprs.approximately-equal])
   [clojure.test :refer [are deftest is testing]]
   [metabase.lib.core :as lib]
   [metabase.lib.options :as lib.options]
   [metabase.lib.schema :as lib.schema]
   [metabase.lib.schema.period-comparison :as lib.schema.period-comparison]
   [metabase.lib.test-metadata :as meta]
   [metabase.lib.util :as lib.util]
   [metabase.util.malli.registry :as mr]))

#?(:cljs (comment metabase.test-runner.assert-exprs.approximately-equal/keep-me))

(def ^:private comparison
  {:lib/type :mbql/period-comparison
   :lib/uuid "00000000-0000-0000-0000-000000000001"
   :name     "cmp1"
   :anchor   "00000000-0000-0000-0000-000000000002"
   :offsets  [{:name "e1", :n 1, :unit :year}]
   :outputs  [:earlier-value :percent-change]})

(deftest ^:parallel valid-test
  (are [m] (mr/validate ::lib.schema.period-comparison/period-comparison m)
    comparison
    (assoc comparison :to-date false)
    (assoc comparison :align :same-weekdays, :week-numbering :iso)
    (assoc comparison :aggregations ["00000000-0000-0000-0000-000000000003"])
    (assoc comparison :offsets [{:name "e1", :n 1, :unit :period}
                                {:name "e2", :n 2, :unit :period}
                                {:name "e3", :n 3, :unit :period}])
    ;; mixed units, same :n
    (assoc comparison :offsets [{:name "e1", :n 1, :unit :period}
                                {:name "e2", :n 1, :unit :year}])
    ;; the date filter's range, and a comparison without a date grouping (a KPI)
    (assoc comparison :offsets [{:name "e1", :n 1, :unit :range}
                                {:name "e2", :n 1, :unit :year}])
    (dissoc comparison :anchor)))

(deftest ^:parallel invalid-test
  (are [m] (not (mr/validate ::lib.schema.period-comparison/period-comparison m))
    (assoc comparison :offsets [])
    (assoc comparison :offsets [{:name "e1", :n 1, :unit :week}])
    (assoc comparison :offsets [{:name "e1", :n 0, :unit :year}])
    ;; duplicate :n and :unit
    (assoc comparison :offsets [{:name "e1", :n 1, :unit :year} {:name "e2", :n 1, :unit :year}])
    ;; duplicate :name
    (assoc comparison :offsets [{:name "e1", :n 1, :unit :year} {:name "e1", :n 2, :unit :year}])
    ;; more than 3 periods
    (assoc comparison :offsets (for [n (range 1 5)] {:name (str "e" n), :n n, :unit :year}))
    (assoc comparison :offsets [{:name "e1", :n 1, :unit :year, :extra 1}])
    (assoc comparison :outputs [])
    (assoc comparison :outputs [:change :change])
    (assoc comparison :outputs [:ratio])
    (assoc comparison :aggregations [])
    (assoc comparison :unknown-key 1)
    (dissoc comparison :name))
  (testing "comparison names are unique within a stage"
    (is (not (mr/validate ::lib.schema.period-comparison/period-comparisons
                          [comparison (assoc comparison :lib/uuid "00000000-0000-0000-0000-000000000009")])))))

(deftest ^:parallel normalize-from-json-test
  (testing "a string-keyed, string-valued map (as it arrives from the REST API) normalizes to keywords"
    (is (= (assoc comparison :to-date false)
           (lib/normalize ::lib.schema.period-comparison/period-comparison
                          {"lib/type" "mbql/period-comparison"
                           "lib/uuid" "00000000-0000-0000-0000-000000000001"
                           "name"     "cmp1"
                           "anchor"   "00000000-0000-0000-0000-000000000002"
                           "offsets"  [{"name" "e1", "n" 1, "unit" "year"}]
                           "to-date"  false
                           "outputs"  ["earlier-value" "percent-change"]}))))
  (testing ":to-date has no default"
    (is (not (contains? (lib/normalize ::lib.schema.period-comparison/period-comparison comparison) :to-date)))))

(defn- query-with-comparison []
  (let [query (-> (lib/query meta/metadata-provider (meta/table-metadata :orders))
                  (lib/aggregate (lib/sum (meta/field-metadata :orders :total)))
                  (lib/aggregate (lib/count))
                  (lib/breakout (lib/with-temporal-bucket (meta/field-metadata :orders :created-at) :month)))]
    (lib.util/update-query-stage
     query -1 assoc :period-comparisons
     [(assoc comparison
             :anchor       (lib.options/uuid (first (lib/breakouts query)))
             :aggregations [(lib.options/uuid (first (lib/aggregations query)))])])))

(deftest ^:parallel query-test
  (let [query (query-with-comparison)]
    (testing "a query with :period-comparisons is valid"
      (is (mr/validate ::lib.schema/query query))
      (is (not (mr/validate ::lib.schema/query
                            (assoc-in query [:stages 0 :period-comparisons 0 :offsets 0 :unit] :week)))))
    (testing "the clause, with its UUIDs, survives serialization and deserialization"
      (let [round-tripped (-> query
                              lib/prepare-for-serialization
                              lib/prepare-after-deserialization)]
        (is (= (:period-comparisons (lib.util/query-stage query -1))
               (:period-comparisons (lib.util/query-stage round-tripped -1))))
        (is (= (lib.options/uuid (first (lib/breakouts query)))
               (lib.options/uuid (first (lib/breakouts round-tripped)))))))
    (testing "the clause normalizes inside a string-keyed query"
      (let [stage (-> (lib/prepare-for-serialization query)
                      (get-in [:stages 0])
                      (assoc :period-comparisons
                             [{"lib/type" "mbql/period-comparison"
                               "lib/uuid" "00000000-0000-0000-0000-000000000001"
                               "name"     "cmp1"
                               "anchor"   (lib.options/uuid (first (lib/breakouts query)))
                               "offsets"  [{"name" "e1", "n" 1, "unit" "year"}]
                               "outputs"  ["earlier-value" "percent-change"]}]))
            query' (lib/query meta/metadata-provider
                              (assoc (lib/prepare-for-serialization query) :stages [stage]))]
        (is (=? [{:lib/type :mbql/period-comparison
                  :offsets  [{:name "e1", :n 1, :unit :year}]
                  :outputs  [:earlier-value :percent-change]}]
                (:period-comparisons (lib.util/query-stage query' -1))))))))
