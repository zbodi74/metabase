(ns ^:mb/driver-tests metabase.query-processor.middleware.period-comparisons-test
  (:require
   [clojure.test :refer :all]
   [medley.core :as m]
   [metabase.lib.core :as lib]
   [metabase.lib.metadata :as lib.metadata]
   [metabase.lib.options :as lib.options]
   [metabase.lib.test-metadata :as meta]
   [metabase.lib.util :as lib.util]
   [metabase.query-processor :as qp]
   [metabase.query-processor.compile :as qp.compile]
   [metabase.query-processor.middleware.period-comparisons :as period-comparisons]
   [metabase.query-processor.period-comparison-oracle :as oracle]
   [metabase.query-processor.preprocess :as qp.preprocess]
   [metabase.test :as mt]
   [metabase.util :as u]))

(set! *warn-on-reflection* true)

(defn- with-comparison
  "Add a comparison `cmp1`, anchored to the first breakout, to the last stage of `query`."
  [query offsets & {:as more}]
  (lib.util/update-query-stage
   query -1 assoc :period-comparisons
   [(merge {:lib/type :mbql/period-comparison
            :lib/uuid (str (random-uuid))
            :name     "cmp1"
            :anchor   (lib.options/uuid (first (lib/breakouts query)))
            :offsets  offsets
            :outputs  [:earlier-value :percent-change]}
           more)]))

(def ^:private one-year-ago [{:name "e1", :n 1, :unit :year}])

;;; ------------------------------------------------- expansion ---------------------------------------------------

(deftest ^:parallel no-op-test
  (let [query (-> (lib/query meta/metadata-provider (meta/table-metadata :orders))
                  (lib/aggregate (lib/count)))]
    (is (= query (period-comparisons/expand query)))))

(deftest ^:parallel disabled-comparison-skeleton-test
  (let [query    (-> (lib/query meta/metadata-provider (meta/table-metadata :orders))
                     (lib/aggregate (lib/sum (meta/field-metadata :orders :total)))
                     (lib/aggregate (lib/count))
                     ;; week grain is not supported, so the comparison is disabled: its columns are NULL
                     (lib/breakout (lib/with-temporal-bucket (meta/field-metadata :orders :created-at) :week))
                     (lib/order-by (meta/field-metadata :orders :created-at) :desc)
                     (lib/limit 5)
                     (with-comparison one-year-ago))
        expanded (period-comparisons/expand query)
        null     (fn [expression-name value]
                   [:case {:lib/expression-name expression-name} [[[:= {} 1 0] value]]])]
    (is (=? {:stages [{:source-table (meta/id :orders)
                       :aggregation  [[:sum {} [:field {} (meta/id :orders :total)]]
                                      [:count {}]]
                       :breakout     [[:field {:temporal-unit :week} (meta/id :orders :created-at)]]}
                      {:expressions [(null "sum__cmp1_e1" [:field {} "sum"])
                                     (null "sum__cmp1_e1_pct" 0.0)
                                     (null "count__cmp1_e1" [:field {} "count"])
                                     (null "count__cmp1_e1_pct" 0.0)]
                       :fields      [[:field {:inherited-temporal-unit :week} "CREATED_AT"]
                                     [:field {} "sum"]
                                     [:expression {} "sum__cmp1_e1"]
                                     [:expression {} "sum__cmp1_e1_pct"]
                                     [:field {} "count"]
                                     [:expression {} "count__cmp1_e1"]
                                     [:expression {} "count__cmp1_e1_pct"]]
                       :order-by    [[:asc {} [:field {} "CREATED_AT"]]]
                       :limit       5}]
             ::period-comparisons/original-metadata
             [{:name "CREATED_AT"}
              {:name "sum"}
              {:name "sum__cmp1_e1", :display_name "Sum of Total (same week last year)"}
              {:name "sum__cmp1_e1_pct", :semantic_type :type/Percentage}
              {:name "count"}
              {:name "count__cmp1_e1"}
              {:name "count__cmp1_e1_pct"}]}
            expanded))
    (is (= 2 (count (:stages expanded))))
    (testing "a disabled comparison adds no join"
      (is (not (contains? (second (:stages expanded)) :joins))))
    (testing "the clause, the sort and the limit are gone from the summarizing stage"
      (is (= #{:lib/type :source-table :aggregation :breakout}
             (set (keys (first (:stages expanded)))))))))

;;; ---------------------------------------------- on real drivers ------------------------------------------------

(defn- orders-query
  "Orders in 2019: Sum of Total and Count by Created At at `unit`."
  [unit]
  (let [mp         (mt/metadata-provider)
        created-at (lib.metadata/field mp (mt/id :orders :created_at))]
    (-> (lib/query mp (lib.metadata/table mp (mt/id :orders)))
        (lib/aggregate (lib/sum (lib.metadata/field mp (mt/id :orders :total))))
        (lib/aggregate (lib/count))
        (lib/breakout (lib/with-temporal-bucket created-at unit))
        (lib/filter (lib/between created-at "2019-01-01" "2019-12-31")))))

(deftest ^:parallel expected-cols-match-lib-test
  (mt/test-drivers #{:sqlite :postgres}
    (mt/dataset test-data
      (testing "the preprocessed query is expected to return exactly the columns lib says the query returns"
        (doseq [[message query] {"one year ago"
                                 (with-comparison (orders-query :month) one-year-ago)

                                 "three periods, all outputs"
                                 (with-comparison (orders-query :quarter)
                                   [{:name "a", :n 1, :unit :period}
                                    {:name "b", :n 2, :unit :period}
                                    {:name "c", :n 3, :unit :period}]
                                   :outputs [:earlier-value :change :percent-change])

                                 "two sums: names are deduplicated (sum_2)"
                                 (-> (orders-query :month)
                                     (lib/aggregate (lib/sum (lib.metadata/field (mt/metadata-provider)
                                                                                 (mt/id :orders :subtotal))))
                                     (with-comparison one-year-ago))}]
          (testing message
            (let [lib-cols (lib/returned-columns query)]
              (is (= (map (juxt :name :display-name) lib-cols)
                     (map (juxt :name :display_name) (qp.preprocess/query->expected-cols query))))
              (is (= (map (juxt :name :display-name) lib-cols)
                     (map (juxt :name :display_name) (mt/cols (qp/process-query query))))))))
        (testing "the deduplicated name really is used"
          (is (some #{"sum_2__cmp1_e1_pct"}
                    (map :name (qp.preprocess/query->expected-cols
                                (-> (orders-query :month)
                                    (lib/aggregate (lib/sum (lib.metadata/field (mt/metadata-provider)
                                                                                (mt/id :orders :subtotal))))
                                    (with-comparison one-year-ago)))))))))))

(deftest ^:parallel null-columns-test
  (mt/test-drivers #{:sqlite :postgres}
    (mt/dataset test-data
      (let [plain   (orders-query :week)
            query   (with-comparison plain one-year-ago)
            results (qp/process-query query)]
        (testing "the comparison columns are there, empty; the other columns are those of the query without the clause"
          (let [plain-rows (mt/rows (qp/process-query plain))]
            (is (< 50 (count plain-rows)))
            (is (= (for [[month sum cnt] plain-rows]
                     [month sum nil nil cnt nil nil])
                   (mt/rows results)))))
        (testing "metadata"
          (is (=? [{:name "sum", :display_name "Sum of Total", :source :aggregation, :field_ref [:aggregation 0]}
                   {:name          "sum__cmp1_e1"
                    :display_name  "Sum of Total (same week last year)"
                    :base_type     :type/Float
                    :source        :aggregation}
                   {:name          "sum__cmp1_e1_pct"
                    :display_name  "Sum of Total % change vs same week last year"
                    :base_type     :type/Float
                    :semantic_type :type/Percentage}
                   {:name "count", :field_ref [:aggregation 1]}
                   {:name "count__cmp1_e1", :display_name "Count (same week last year)", :base_type :type/Integer}
                   {:name "count__cmp1_e1_pct", :base_type :type/Float, :semantic_type :type/Percentage}]
                  (rest (mt/cols results))))
          (testing "the breakout column is the same as without the clause"
            (is (= (select-keys (first (mt/cols (qp/process-query plain))) [:name :display_name :source :field_ref :unit])
                   (select-keys (first (mt/cols results)) [:name :display_name :source :field_ref :unit])))))))))

(deftest ^:parallel grain-change-keeps-the-shape-test
  (mt/test-drivers #{:sqlite :postgres}
    (mt/dataset test-data
      (testing "switching the anchor to another grain, as a dashboard's time grouping parameter does"
        (let [query (with-comparison (orders-query :month) one-year-ago)]
          (doseq [unit [:quarter :year :week :day]
                  :let [query'  (lib.util/update-query-stage
                                 query -1 update-in [:breakout 0] lib/with-temporal-bucket unit)
                        results (qp/process-query query')]]
            (testing unit
              (testing "the anchor still resolves"
                (is (= (lib.options/uuid (first (lib/breakouts query)))
                       (lib.options/uuid (first (lib/breakouts query'))))))
              (is (= ["created_at" "sum" "sum__cmp1_e1" "sum__cmp1_e1_pct" "count" "count__cmp1_e1"
                      "count__cmp1_e1_pct"]
                     (map (comp u/lower-case-en :name) (mt/cols results))))
              (is (pos? (count (mt/rows results))))
              (if (#{:quarter :year} unit)
                (testing "supported grain: every bucket of 2019 has a 2018 counterpart"
                  (is (every? (fn [[_ _ e pct _ e2 pct2]] (every? some? [e pct e2 pct2]))
                              (mt/rows results))))
                (testing "unsupported grain: the columns are there, empty"
                  (is (every? (fn [[_ _ e pct _ e2 pct2]] (every? nil? [e pct e2 pct2]))
                              (mt/rows results))))))))))))

(deftest ^:parallel limit-moves-to-the-comparison-stage-test
  (mt/test-drivers #{:sqlite :postgres}
    (mt/dataset test-data
      (let [query (-> (orders-query :month)
                      (lib/limit 3)
                      (with-comparison one-year-ago))]
        (is (= 3 (count (mt/rows (qp/process-query query)))))
        (is (= [nil 3]
               (map :limit (:stages (qp.preprocess/preprocess query)))))
        (is (some? (m/find-first #(= (:name %) "sum__cmp1_e1") (mt/cols (qp/process-query query)))))))))

;;; ------------------------------------------- the self-join expansion -------------------------------------------

(deftest ^:parallel expansion-golden-test
  (mt/test-drivers #{:sqlite :postgres}
    (mt/dataset test-data
      (doseq [case-key [:c1 :c4]]
        (testing (str case-key " " (get-in oracle/cases [case-key :doc]))
          (let [expanded (period-comparisons/expand (oracle/unexpanded-query case-key))]
            (testing "the expansion is the query built by hand in step 0"
              (is (=? ((oracle/expanded-queries case-key))
                      expanded)))
            (testing "it compiles"
              (is (string? (:query (qp.compile/compile expanded)))))))))))

(deftest ^:parallel copied-stages-have-fresh-uuids-test
  (mt/test-drivers #{:sqlite :postgres}
    (mt/dataset test-data
      (let [expanded (period-comparisons/expand (oracle/unexpanded-query :c4))
            uuids    (keep :lib/uuid (tree-seq coll? seq (:stages expanded)))]
        (is (= 3 (count (get-in expanded [:stages 1 :joins]))))
        (is (apply distinct? uuids))))))

(deftest end-to-end-test
  (mt/test-drivers #{:sqlite :postgres}
    (mt/dataset test-data
      (mt/with-report-timezone-id! "UTC"
        ;; absolute date ranges only: relative filters (c2, c6) and attribute filters (c5) need step 6
        (doseq [case-key [:c1 :c3 :c4 :c7]]
          (testing (str case-key " " (get-in oracle/cases [case-key :doc]))
            (is (= (get @oracle/expected-rows case-key)
                   (vec (oracle/middleware-rows case-key))))))))))

(deftest unsupported-filter-disables-the-comparison-test
  (mt/test-drivers #{:sqlite :postgres}
    (mt/dataset test-data
      (testing "until step 6, any other filter on the anchor column gives empty comparison columns, not wrong ones"
        (doseq [case-key [:c2 :c5 :c6a]]
          (testing case-key
            (let [rows (oracle/do-with-case-clock case-key #(vec (oracle/middleware-rows case-key)))]
              (is (= (map (juxt :bucket :sum :count) (get @oracle/expected-rows case-key))
                     (map (juxt :bucket :sum :count) rows)))
              (is (every? (fn [row]
                            (every? nil? (mapcat (juxt :sum-earlier :sum-change :sum-pct :count-earlier :count-change :count-pct)
                                                 (:periods row))))
                          rows)))))))))

(deftest two-comparisons-test
  (mt/test-drivers #{:sqlite :postgres}
    (mt/dataset test-data
      (mt/with-report-timezone-id! "UTC"
        (let [plain    (update (oracle/unexpanded-query :c1) :stages
                               (fn [[stage]] [(dissoc stage :period-comparisons)]))
              [sum]    (lib/aggregations plain)
              anchor   (lib.options/uuid (first (lib/breakouts plain)))
              query    (lib.util/update-query-stage
                        plain -1 assoc :period-comparisons
                        [{:lib/type :mbql/period-comparison, :lib/uuid (str (random-uuid)), :name "cmp1"
                          :anchor   anchor
                          :offsets  [{:name "e1", :n 1, :unit :period}]
                          :outputs  [:earlier-value]}
                         {:lib/type     :mbql/period-comparison, :lib/uuid (str (random-uuid)), :name "cmp2"
                          :anchor       anchor
                          :offsets      [{:name "e1", :n 1, :unit :year}]
                          :outputs      [:percent-change]
                          :aggregations [(lib.options/uuid sum)]}])
              expanded (period-comparisons/expand query)]
          (testing "one join per comparison and period; earlier values that only feed a % change are not returned"
            (is (=? {:joins       [{:alias      "__cmp1_e1"
                                    :stages     [{:filters     [[:between {} [:field {} (mt/id :orders :created_at)]
                                                                 "2018-12-01" "2019-11-30"]]
                                                  :aggregation [[:sum {} [:field {} (mt/id :orders :total)]]
                                                                [:count {}]
                                                                [:count {:name "__n"}]]}
                                                 {:expressions [[:+ {:lib/expression-name "__key"}
                                                                 [:* {} [:get-year {} [:field {} string?]] 12]
                                                                 [:get-month {} [:field {} string?]]
                                                                 1]]}]
                                    :conditions [[:= {} [:+ {} some? some? 0] [:field {:join-alias "__cmp1_e1"} "__key"]]]}
                                   {:alias  "__cmp2_e1"
                                    :stages [{:filters [[:between {} some? "2018-01-01" "2018-12-31"]]}
                                             {:expressions [[:+ {:lib/expression-name "__key"} some? some? 12]]}]}]
                     :expressions [[:case {:lib/expression-name "sum__cmp1_e1"} some?]
                                   [:case {:lib/expression-name "sum__cmp2_e1"} some?]
                                   [:case {:lib/expression-name "sum__cmp2_e1_pct"} some? some?]
                                   [:coalesce {:lib/expression-name "count__cmp1_e1"} some? 0]]
                     :fields      [[:field {} string?]
                                   [:field {} "sum"]
                                   [:expression {} "sum__cmp1_e1"]
                                   [:expression {} "sum__cmp2_e1_pct"]
                                   [:field {} "count"]
                                   [:expression {} "count__cmp1_e1"]]}
                    (get-in expanded [:stages 1]))))
          (testing "values: each comparison against the oracle for its own period"
            (let [rows      (mt/rows (qp/process-query query))
                  round     (fn [x] (when x (/ (Math/round (* (double x) 10000.0)) 10000.0)))
                  previous  (oracle/oracle-rows {:grain :month, :window ["2019-01-01" "2020-01-01"]
                                                 :periods [{:n 1, :unit :period}]})
                  last-year (:c1 @oracle/expected-rows)]
              (is (= (for [[p y] (map vector previous last-year)]
                       [(:sum p)
                        (get-in p [:periods 0 :sum-earlier])
                        (get-in y [:periods 0 :sum-pct])
                        (:count p)
                        (get-in p [:periods 0 :count-earlier])])
                     (for [[_ sum sum-previous sum-pct cnt count-previous] rows]
                       [(round sum) (round sum-previous) (round sum-pct) cnt count-previous]))))))))))
