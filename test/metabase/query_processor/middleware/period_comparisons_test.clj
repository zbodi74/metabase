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
   [metabase.query-processor.middleware.period-comparisons :as period-comparisons]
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

(deftest ^:parallel skeleton-test
  (let [query    (-> (lib/query meta/metadata-provider (meta/table-metadata :orders))
                     (lib/aggregate (lib/sum (meta/field-metadata :orders :total)))
                     (lib/aggregate (lib/count))
                     (lib/breakout (lib/with-temporal-bucket (meta/field-metadata :orders :created-at) :month))
                     (lib/order-by (meta/field-metadata :orders :created-at) :desc)
                     (lib/limit 5)
                     (with-comparison one-year-ago))
        expanded (period-comparisons/expand query)
        null     (fn [expression-name value]
                   [:case {:lib/expression-name expression-name} [[[:= {} 1 0] value]]])]
    (is (=? {:stages [{:source-table (meta/id :orders)
                       :aggregation  [[:sum {} [:field {} (meta/id :orders :total)]]
                                      [:count {}]]
                       :breakout     [[:field {:temporal-unit :month} (meta/id :orders :created-at)]]}
                      {:expressions [(null "sum__cmp1_e1" [:field {} "sum"])
                                     (null "sum__cmp1_e1_pct" 0.0)
                                     (null "count__cmp1_e1" [:field {} "count"])
                                     (null "count__cmp1_e1_pct" 0.0)]
                       :fields      [[:field {:inherited-temporal-unit :month} "CREATED_AT"]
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
              {:name "sum__cmp1_e1", :display_name "Sum of Total (same month last year)"}
              {:name "sum__cmp1_e1_pct", :semantic_type :type/Percentage}
              {:name "count"}
              {:name "count__cmp1_e1"}
              {:name "count__cmp1_e1_pct"}]}
            expanded))
    (is (= 2 (count (:stages expanded))))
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
      (let [plain   (orders-query :month)
            query   (with-comparison plain one-year-ago)
            results (qp/process-query query)]
        (testing "the comparison columns are there, empty; the other columns are those of the query without the clause"
          (let [plain-rows (mt/rows (qp/process-query plain))]
            (is (= 12 (count plain-rows)))
            (is (= (for [[month sum cnt] plain-rows]
                     [month sum nil nil cnt nil nil])
                   (mt/rows results)))))
        (testing "metadata"
          (is (=? [{:name "sum", :display_name "Sum of Total", :source :aggregation, :field_ref [:aggregation 0]}
                   {:name          "sum__cmp1_e1"
                    :display_name  "Sum of Total (same month last year)"
                    :base_type     :type/Float
                    :source        :aggregation}
                   {:name          "sum__cmp1_e1_pct"
                    :display_name  "Sum of Total % change vs same month last year"
                    :base_type     :type/Float
                    :semantic_type :type/Percentage}
                   {:name "count", :field_ref [:aggregation 1]}
                   {:name "count__cmp1_e1", :display_name "Count (same month last year)", :base_type :type/Integer}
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
          (doseq [unit [:quarter :week :day]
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
              (is (every? (fn [[_ _ e pct _ e2 pct2]] (every? nil? [e pct e2 pct2]))
                          (mt/rows results))))))))))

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
