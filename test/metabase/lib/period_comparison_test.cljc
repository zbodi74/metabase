(ns metabase.lib.period-comparison-test
  (:require
   #?(:cljs [metabase.test-runner.assert-exprs.approximately-equal])
   [clojure.test :refer [are deftest is testing]]
   [medley.core :as m]
   [metabase.lib.core :as lib]
   [metabase.lib.options :as lib.options]
   [metabase.lib.period-comparison :as lib.period-comparison]
   [metabase.lib.test-metadata :as meta]
   [metabase.lib.util :as lib.util]))

#?(:cljs (comment metabase.test-runner.assert-exprs.approximately-equal/keep-me))

(defn- base-query
  "Orders, Sum of Total and Count by Created At at `unit`."
  [unit]
  (-> (lib/query meta/metadata-provider (meta/table-metadata :orders))
      (lib/aggregate (lib/sum (meta/field-metadata :orders :total)))
      (lib/aggregate (lib/count))
      (lib/breakout (lib/with-temporal-bucket (meta/field-metadata :orders :created-at) unit))))

(defn- years [& amounts]
  (vec (for [n amounts] {:name (str "e" n), :n n, :unit :year})))

(defn- periods [& amounts]
  (vec (for [n amounts] {:name (str "e" n), :n n, :unit :period})))

(defn- comparison
  [query cmp-name offsets & {:as more}]
  (merge {:lib/type :mbql/period-comparison
          :lib/uuid (str (random-uuid))
          :name     cmp-name
          :anchor   (lib.options/uuid (first (lib/breakouts query)))
          :offsets  offsets
          :outputs  [:earlier-value :change :percent-change]}
         more))

(defn- with-comparisons [query & comparisons]
  (lib.util/update-query-stage query -1 assoc :period-comparisons (mapv #(m/remove-vals nil? %) comparisons)))

(defn- query-with
  "[[base-query]] at `unit` with one comparison `cmp1`."
  [unit offsets & {:as more}]
  (let [query (base-query unit)]
    (with-comparisons query (comparison query "cmp1" offsets more))))

(deftest ^:parallel output-column-name-test
  (are [output expected] (= expected (lib.period-comparison/output-column-name "sum" "cmp1" "e2" output))
    :earlier-value  "sum__cmp1_e2"
    :change         "sum__cmp1_e2_change"
    :percent-change "sum__cmp1_e2_pct"))

(deftest ^:parallel returned-columns-test
  (testing "Sum + Count by month, 1 and 2 years ago, earlier value and % change"
    (let [query (query-with :month (years 2 1) :outputs [:percent-change :earlier-value])]
      (is (= [["CREATED_AT"         "Created At: Month"                         :type/DateTimeWithLocalTZ :type/CreationTimestamp]
              ["sum"                "Sum of Total"                              :type/Float               nil]
              ["sum__cmp1_e1"       "Sum of Total (same month last year)"       :type/Float               nil]
              ["sum__cmp1_e1_pct"   "Sum of Total % change vs same month last year" :type/Float           :type/Percentage]
              ["sum__cmp1_e2"       "Sum of Total (2 years ago)"                :type/Float               nil]
              ["sum__cmp1_e2_pct"   "Sum of Total % change vs 2 years ago"      :type/Float               :type/Percentage]
              ["count"              "Count"                                     :type/Integer             :type/Quantity]
              ["count__cmp1_e1"     "Count (same month last year)"              :type/Integer             :type/Quantity]
              ["count__cmp1_e1_pct" "Count % change vs same month last year"    :type/Float               :type/Percentage]
              ["count__cmp1_e2"     "Count (2 years ago)"                       :type/Integer             :type/Quantity]
              ["count__cmp1_e2_pct" "Count % change vs 2 years ago"             :type/Float               :type/Percentage]]
             (mapv (juxt :name :display-name :effective-type :semantic-type)
                   (lib/returned-columns query))))
      (testing "comparison columns have their own source and say what they are"
        (is (=? [{:lib/source            :source/period-comparison
                  :lib/period-comparison {:comparison-name  "cmp1"
                                          :period           {:name "e1", :n 1, :unit :year}
                                          :aggregation-uuid (lib.options/uuid (first (lib/aggregations query)))
                                          :aggregation-name "sum"
                                          :output           :earlier-value}}
                 {:lib/period-comparison {:period {:n 1}, :output :percent-change}}
                 {:lib/period-comparison {:period {:n 2}, :output :earlier-value}}
                 {:lib/period-comparison {:period {:n 2}, :output :percent-change}}
                 {:lib/period-comparison {:aggregation-name "count"}}
                 {} {} {}]
                (lib.period-comparison/period-comparison-columns (lib/returned-columns query)))))
      (testing "the query without the clause returns the same other columns"
        (is (= (mapv :name (lib/returned-columns (base-query :month)))
               (mapv :name (remove :lib/period-comparison (lib/returned-columns query)))))))))

(deftest ^:parallel all-outputs-three-periods-test
  (is (= ["CREATED_AT"
          "sum" "sum__cmp1_e1" "sum__cmp1_e1_change" "sum__cmp1_e1_pct"
          "sum__cmp1_e2" "sum__cmp1_e2_change" "sum__cmp1_e2_pct"
          "sum__cmp1_e3" "sum__cmp1_e3_change" "sum__cmp1_e3_pct"
          "count" "count__cmp1_e1" "count__cmp1_e1_change" "count__cmp1_e1_pct"
          "count__cmp1_e2" "count__cmp1_e2_change" "count__cmp1_e2_pct"
          "count__cmp1_e3" "count__cmp1_e3_change" "count__cmp1_e3_pct"]
         (mapv :name (lib/returned-columns (query-with :year (years 3 1 2)))))))

(deftest ^:parallel display-names-follow-the-grain-test
  (are [unit offsets expected] (= expected
                                  (mapv :display-name
                                        (lib.period-comparison/period-comparison-columns
                                         (lib/returned-columns
                                          (query-with unit offsets :outputs [:earlier-value])))))
    :month   (years 1)     ["Sum of Total (same month last year)" "Count (same month last year)"]
    :quarter (years 1)     ["Sum of Total (same quarter last year)" "Count (same quarter last year)"]
    :year    (years 1)     ["Sum of Total (previous year)" "Count (previous year)"]
    :quarter (years 3)     ["Sum of Total (3 years ago)" "Count (3 years ago)"]
    :month   (periods 1)   ["Sum of Total (previous month)" "Count (previous month)"]
    :quarter (periods 1 2) ["Sum of Total (previous quarter)" "Sum of Total (2 quarters ago)"
                            "Count (previous quarter)" "Count (2 quarters ago)"]
    :week    (periods 1)   ["Sum of Total (previous week)" "Count (previous week)"])
  (testing "names don't change with the grain"
    (is (= (mapv :name (lib/returned-columns (query-with :month (years 1))))
           (mapv :name (lib/returned-columns (query-with :quarter (years 1))))))))

(deftest ^:parallel compared-aggregations-test
  (let [query        (-> (base-query :month)
                         (lib/aggregate (lib/cum-sum (meta/field-metadata :orders :total))))
        [sum _ cum]  (lib/aggregations query)
        names        (fn [& {:as more}]
                       (mapv :name (lib/returned-columns
                                    (with-comparisons query (comparison query "cmp1" (years 1)
                                                                        (assoc more :outputs [:change]))))))]
    (testing "without a list: every aggregation except window aggregations"
      (is (= ["CREATED_AT" "sum" "sum__cmp1_e1_change" "count" "count__cmp1_e1_change" "sum_2"]
             (names))))
    (testing "an explicit list"
      (is (= ["CREATED_AT" "sum" "sum__cmp1_e1_change" "count" "sum_2"]
             (names :aggregations [(lib.options/uuid sum)])))
      (testing "may include a window aggregation; its columns use the deduplicated aggregation name"
        (is (= ["CREATED_AT" "sum" "count" "sum_2" "sum_2__cmp1_e1_change"]
               (names :aggregations [(lib.options/uuid cum)])))))))

(deftest ^:parallel two-comparisons-test
  (let [query (base-query :month)
        query (with-comparisons query
                (comparison query "cmp1" (periods 1) :outputs [:earlier-value])
                (comparison query "cmp2" (years 1 2) :outputs [:percent-change]
                            :aggregations [(lib.options/uuid (first (lib/aggregations query)))]))]
    (is (= ["CREATED_AT"
            "sum" "sum__cmp1_e1" "sum__cmp2_e1_pct" "sum__cmp2_e2_pct"
            "count" "count__cmp1_e1"]
           (mapv :name (lib/returned-columns query))))
    (is (= [[] []]
           (mapv #(lib.period-comparison/problems query -1 %) (lib.period-comparison/period-comparisons query))))))

(defn- problem-reasons [query]
  (mapv #(mapv :reason (lib.period-comparison/problems query -1 %))
        (lib.period-comparison/period-comparisons query)))

(deftest ^:parallel problems-test
  (testing "no problems at day, week, month, quarter and year grain"
    (doseq [unit [:day :week :month :quarter :year]]
      (is (= [[]] (problem-reasons (query-with unit (years 1 2 3)))))))
  (testing "anchor missing"
    (let [query (query-with :month (years 1) :anchor (str (random-uuid)))]
      (is (= [[:anchor-missing]] (problem-reasons query)))
      (testing "the columns are still returned, with generic labels"
        (is (= ["Sum of Total (same period last year)" "Sum of Total change vs same period last year"
                "Sum of Total % change vs same period last year"]
               (->> (lib/returned-columns query)
                    lib.period-comparison/period-comparison-columns
                    (take 3)
                    (mapv :display-name)))))))
  (testing "unsupported grain"
    (doseq [unit [:minute :hour :month-of-year]]
      (let [query (query-with unit (years 1))]
        (is (= [[:unsupported-grain]] (problem-reasons query)))
        (is (= 6 (count (lib.period-comparison/period-comparison-columns (lib/returned-columns query))))))))
  (testing "more than 3 earlier periods in the stage"
    (let [query (base-query :month)]
      (is (= [[:too-many-periods] [:too-many-periods]]
             (problem-reasons (with-comparisons query
                                (comparison query "cmp1" (years 1 2))
                                (comparison query "cmp2" (periods 1 2))))))))
  (testing "more than 2 comparisons in the stage"
    (let [query (base-query :month)]
      (is (= (repeat 3 [:too-many-comparisons])
             (problem-reasons (with-comparisons query
                                (comparison query "cmp1" (years 1))
                                (comparison query "cmp2" (periods 1))
                                (comparison query "cmp3" (periods 2))))))))
  (testing "unknown aggregation"
    (is (= [[:unknown-aggregation :no-aggregations]]
           (problem-reasons (query-with :month (years 1) :aggregations [(str (random-uuid))])))))
  (testing "a window aggregation listed explicitly"
    (let [query (-> (base-query :month)
                    (lib/aggregate (lib/cum-count)))
          cum   (last (lib/aggregations query))]
      (is (= [[]]
             (problem-reasons (with-comparisons query (comparison query "cmp1" (years 1))))))
      (is (= [[:window-aggregation]]
             (problem-reasons (with-comparisons query (comparison query "cmp1" (years 1)
                                                                  :aggregations [(lib.options/uuid cum)]))))))))

;;; ------------------------------------------------- cascades ----------------------------------------------------

(deftest ^:parallel replace-anchor-breakout-test
  (testing "changing the unit of the anchor breakout, the way the time series footer does, keeps the comparison"
    (let [query    (query-with :month (years 1))
          breakout (first (lib/breakouts query))
          query'   (lib/replace-clause query breakout (lib/with-temporal-bucket breakout :quarter))
          [cmp]    (lib.period-comparison/period-comparisons query')]
      (is (some? cmp))
      (is (= (lib.options/uuid (first (lib/breakouts query')))
             (:anchor cmp)))
      (is (= :quarter (lib.period-comparison/effective-grain query' -1 cmp)))
      (is (= [] (lib.period-comparison/problems query' -1 cmp)))
      (testing "labels follow the new unit; names don't change"
        (is (= ["Sum of Total (same quarter last year)" "Sum of Total change vs same quarter last year"]
               (->> (lib/returned-columns query')
                    lib.period-comparison/period-comparison-columns
                    (take 2)
                    (mapv :display-name))))
        (is (= (mapv :name (lib/returned-columns query))
               (mapv :name (lib/returned-columns query')))))))
  (testing "replacing it with a fresh clause (new :lib/uuid) re-points the anchor"
    (let [query    (query-with :month (years 1))
          breakout (first (lib/breakouts query))
          fresh    (lib/with-temporal-bucket (lib/ref (meta/field-metadata :orders :created-at)) :year)
          query'   (lib/replace-clause query breakout fresh)
          [cmp]    (lib.period-comparison/period-comparisons query')]
      (is (not= (lib.options/uuid breakout) (:anchor cmp)))
      (is (= (lib.options/uuid (first (lib/breakouts query'))) (:anchor cmp)))
      (is (= [] (lib.period-comparison/problems query' -1 cmp)))))
  (testing "replacing it with something that can't be compared doesn't fail: the comparison stays, with a problem"
    (let [query    (query-with :month (years 1))
          breakout (first (lib/breakouts query))]
      (doseq [replacement [(lib/with-temporal-bucket breakout :month-of-year)
                           (lib/ref (meta/field-metadata :orders :user-id))]]
        (let [query' (lib/replace-clause query breakout replacement)
              [cmp]  (lib.period-comparison/period-comparisons query')]
          (is (= (lib.options/uuid (first (lib/breakouts query'))) (:anchor cmp)))
          (is (= [:unsupported-grain] (mapv :reason (lib.period-comparison/problems query' -1 cmp))))
          (is (= 6 (count (lib.period-comparison/period-comparison-columns (lib/returned-columns query'))))))))))

(deftest ^:parallel remove-anchor-breakout-test
  (testing "removing the anchor breakout removes the comparison"
    (let [query  (query-with :month (years 1))
          query' (lib/remove-clause query (first (lib/breakouts query)))]
      (is (nil? (lib.period-comparison/period-comparisons query')))
      (is (not (contains? (lib.util/query-stage query' -1) :period-comparisons)))
      (is (= ["sum" "count"] (mapv :name (lib/returned-columns query'))))))
  (testing "removing another breakout doesn't"
    (let [query  (-> (base-query :month)
                     (lib/breakout (meta/field-metadata :orders :user-id)))
          query  (with-comparisons query (comparison query "cmp1" (years 1)))
          query' (lib/remove-clause query (second (lib/breakouts query)))]
      (is (= (lib.period-comparison/period-comparisons query)
             (lib.period-comparison/period-comparisons query'))))))

(deftest ^:parallel replace-and-remove-aggregation-test
  (let [query       (base-query :month)
        [sum cnt]   (lib/aggregations query)
        listed      (fn [aggregations]
                      (with-comparisons query (comparison query "cmp1" (years 1)
                                                          :outputs [:change]
                                                          :aggregations (mapv lib.options/uuid aggregations))))
        aggregation (fn [query] (:aggregations (first (lib.period-comparison/period-comparisons query))))]
    (testing "replacing a listed aggregation re-points the list"
      (let [query' (lib/replace-clause (listed [sum]) sum (lib/avg (meta/field-metadata :orders :total)))]
        (is (= [(lib.options/uuid (first (lib/aggregations query')))]
               (aggregation query')))
        (is (= ["CREATED_AT" "avg" "avg__cmp1_e1_change" "count"]
               (mapv :name (lib/returned-columns query'))))))
    (testing "removing one of several listed aggregations drops it from the list"
      (let [query' (lib/remove-clause (listed [sum cnt]) sum)]
        (is (= [(lib.options/uuid cnt)] (aggregation query')))
        (is (= ["CREATED_AT" "count" "count__cmp1_e1_change"]
               (mapv :name (lib/returned-columns query'))))))
    (testing "removing the only listed aggregation removes the comparison"
      (let [query' (lib/remove-clause (listed [sum]) sum)]
        (is (nil? (lib.period-comparison/period-comparisons query')))
        (is (= ["CREATED_AT" "count"] (mapv :name (lib/returned-columns query'))))))
    (testing "without a list, removing an aggregation leaves the comparison alone"
      (let [query  (with-comparisons query (comparison query "cmp1" (years 1) :outputs [:change]))
            query' (lib/remove-clause query sum)]
        (is (= ["CREATED_AT" "count" "count__cmp1_e1_change"]
               (mapv :name (lib/returned-columns query'))))))))

;;; ------------------------------------------- lib operations (notebook) ------------------------------------------

(deftest ^:parallel anchor-candidates-test
  (testing "only truncation breakouts can anchor a comparison"
    (is (= 1 (count (lib.period-comparison/anchor-candidates (base-query :month) -1))))
    (is (= [] (lib.period-comparison/anchor-candidates (base-query :month-of-year) -1)))
    (is (not (lib.period-comparison/can-add-period-comparison? (base-query :month-of-year) -1)))))

(deftest ^:parallel add-update-remove-test
  (let [q0     (base-query :month)
        anchor (first (lib/breakouts q0))
        q1     (lib.period-comparison/add-period-comparison
                q0 -1 {:anchor anchor, :offsets [{:n 1 :unit :year}], :outputs [:percent-change :earlier-value]})
        c1     (first (lib.period-comparison/period-comparisons q1))]
    (testing "add names the comparison and its periods, and orders outputs"
      (is (=? {:name    "cmp1"
               :anchor  (lib.options/uuid anchor)
               :offsets [{:name "e1", :n 1, :unit :year}]
               :outputs [:earlier-value :percent-change]}
              c1))
      (is (not (contains? c1 :aggregations)))
      (is (= "Same month last year · Earlier value, % change"
             (lib.period-comparison/comparison-label q1 -1 c1))))
    (testing "a second comparison gets the next name and can list aggregations"
      (let [q2 (lib.period-comparison/add-period-comparison
                q1 -1 {:anchor anchor, :offsets [{:n 1 :unit :period}], :outputs [:change]
                       :aggregations [(second (lib/aggregations q1))]})]
        (is (=? [{:name "cmp1"}
                 {:name "cmp2", :aggregations [(lib.options/uuid (second (lib/aggregations q1)))]}]
                (lib.period-comparison/period-comparisons q2)))
        (is (not (lib.period-comparison/can-add-period-comparison? q2 -1)) "two comparisons is the cap")))
    (testing "update keeps the comparison's name and uuid, and reuses period names"
      (let [q2 (lib.period-comparison/update-period-comparison
                q1 -1 "cmp1" {:anchor anchor, :offsets [{:n 3 :unit :year} {:n 1 :unit :year} {:n 2 :unit :year}]
                              :outputs [:percent-change]})
            c2 (first (lib.period-comparison/period-comparisons q2))]
        (is (=? {:name     "cmp1"
                 :lib/uuid (:lib/uuid c1)
                 :offsets  [{:name "e1", :n 1} {:name "e2", :n 2} {:name "e3", :n 3}]}
                c2))
        (is (= "Each of the last 3 years · % change" (lib.period-comparison/comparison-label q2 -1 c2)))
        (is (= 0 (lib.period-comparison/earlier-periods-left q2 -1 nil)))
        (is (= 3 (lib.period-comparison/earlier-periods-left q2 -1 "cmp1")))))
    (testing "changing a single period's n keeps its name, so its column settings follow"
      (is (=? [{:name "e1", :n 2}]
              (:offsets (first (lib.period-comparison/period-comparisons
                                (lib.period-comparison/update-period-comparison
                                 q1 -1 "cmp1" {:anchor anchor, :offsets [{:n 2 :unit :year}], :outputs [:change]})))))))
    (testing "a comparison can mix units; periods are ordered nearest first and keep their names by :n and :unit"
      (let [q2 (lib.period-comparison/update-period-comparison
                q1 -1 "cmp1" {:anchor anchor, :offsets [{:n 1 :unit :year} {:n 1 :unit :period}], :outputs [:change]})
            c2 (first (lib.period-comparison/period-comparisons q2))]
        (is (=? [{:name "e2", :n 1, :unit :period} {:name "e1", :n 1, :unit :year}] (:offsets c2)))
        (is (= "Previous month and same month last year · Change" (lib.period-comparison/comparison-label q2 -1 c2)))))
    (testing "remove drops the key when the last comparison goes"
      (is (not (contains? (lib.util/query-stage (lib.period-comparison/remove-period-comparison q1 -1 "cmp1") -1)
                          :period-comparisons))))))

(deftest ^:parallel offsets-label-test
  (are [grain offsets expected] (= expected (lib.period-comparison/offsets-label grain offsets))
    :month   [{:n 1 :unit :year}]                                       "same month last year"
    :month   [{:n 1 :unit :year} {:n 2 :unit :year} {:n 3 :unit :year}] "each of the last 3 years"
    :quarter [{:n 1 :unit :period} {:n 2 :unit :period}]                "each of the last 2 quarters"
    :month   [{:n 3 :unit :year} {:n 1 :unit :year}]                    "1 and 3 years ago"
    :month   [{:n 2 :unit :period} {:n 4 :unit :period}]                "2 and 4 months ago"
    :day     [{:n 1 :unit :year} {:n 1 :unit :period}]                  "previous day and same day last year"
    :month   [{:n 1 :unit :period} {:n 1 :unit :year} {:n 2 :unit :year}] "previous month and each of the last 2 years"
    :month   [{:n 1 :unit :range}]                                      "previous period"
    nil      [{:n 1 :unit :range} {:n 1 :unit :year}]                   "previous period and same period last year"
    :week    [{:n 1 :unit :range} {:n 1 :unit :period} {:n 1 :unit :year}]
    "previous period, previous week and same week last year")
  (testing "with the length of the date filter's range"
    (are [range-len expected] (= expected (lib.period-comparison/offsets-label :day [{:n 1 :unit :range}] range-len))
      {:n 30 :unit :day}  "previous 30 days"
      {:n 1 :unit :month} "previous month"
      {:n 6 :unit :month} "previous 6 months")))

(deftest ^:parallel range-comparison-test
  (let [date      (meta/field-metadata :orders :created-at)
        range-cmp [{:name "e1", :n 1, :unit :range}]]
    (testing "the label names the date filter's range when it is relative"
      (are [f expected] (= expected
                           (mapv :display-name
                                 (lib.period-comparison/period-comparison-columns
                                  (lib/returned-columns
                                   (-> (base-query :week)
                                       (lib/filter (f date))
                                       (as-> q (with-comparisons q (comparison q "cmp1" range-cmp
                                                                                :outputs [:earlier-value]))))))))
        #(lib/time-interval % -30 :day)       ["Sum of Total (previous 30 days)" "Count (previous 30 days)"]
        #(lib/time-interval % :current :month) ["Sum of Total (previous month)" "Count (previous month)"]
        #(lib/between % "2024-01-01" "2024-03-31") ["Sum of Total (previous period)" "Count (previous period)"]))
    (testing "without a date grouping (a KPI)"
      (let [query (-> (lib/query meta/metadata-provider (meta/table-metadata :orders))
                      (lib/aggregate (lib/sum (meta/field-metadata :orders :total)))
                      (lib/filter (lib/time-interval date -7 :day)))]
        (is (lib.period-comparison/can-add-period-comparison? query -1))
        (let [query (lib.period-comparison/add-period-comparison
                     query -1 {:offsets [{:n 1 :unit :range} {:n 1 :unit :year}] :outputs [:percent-change]})
              [cmp] (lib.period-comparison/period-comparisons query)]
          (is (not (contains? cmp :anchor)))
          (is (= [] (lib.period-comparison/problems query -1 cmp)))
          (is (= "Previous 7 days and same period last year · % change"
                 (lib.period-comparison/comparison-label query -1 cmp)))
          (is (= ["Sum of Total" "Sum of Total % change vs previous 7 days"
                  "Sum of Total % change vs same period last year"]
                 (mapv :display-name (lib/returned-columns query)))))
        (testing "a period of the grain needs a date grouping"
          (let [query (lib.period-comparison/add-period-comparison
                       query -1 {:offsets [{:n 1 :unit :period}] :outputs [:percent-change]})]
            (is (= [:anchor-missing]
                   (map :reason (lib.period-comparison/problems
                                 query -1 (first (lib.period-comparison/period-comparisons query))))))))))))
