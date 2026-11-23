(ns ^:mb/driver-tests metabase.query-processor.period-comparison-api-test
  "Step 4 of the period-comparison prototype (local only): the `:period-comparisons` clause survives the REST API, the
  application database and dashboard parameters."
  (:require
   [clojure.test :refer :all]
   [metabase.lib.core :as lib]
   [metabase.lib.metadata :as lib.metadata]
   [metabase.test :as mt]
   [metabase.util :as u]
   [toucan2.core :as t2]))

(set! *warn-on-reflection* true)

(defn- plain-query
  "Orders: Sum of Total and Count by Created At: Month, as the JSON-ready MBQL 5 a client would send."
  []
  (let [mp         (mt/metadata-provider)
        created-at (lib.metadata/field mp (mt/id :orders :created_at))]
    (-> (lib/query mp (lib.metadata/table mp (mt/id :orders)))
        (lib/aggregate (lib/sum (lib.metadata/field mp (mt/id :orders :total))))
        (lib/aggregate (lib/count))
        (lib/breakout (lib/with-temporal-bucket created-at :month))
        lib/prepare-for-serialization)))

(defn- json-clause
  "The clause the way a REST client sends it: string keys and string values."
  [anchor-uuid]
  {"lib/type" "mbql/period-comparison"
   "lib/uuid" (str (random-uuid))
   "name"     "cmp1"
   "anchor"   anchor-uuid
   "offsets"  [{"name" "e1", "n" 1, "unit" "year"}]
   "to-date"  false
   "outputs"  ["earlier-value" "percent-change"]})

(def ^:private comparison-names
  ["sum__cmp1_e1" "sum__cmp1_e1_pct" "count__cmp1_e1" "count__cmp1_e1_pct"])

(defn- comparison-cols [cols]
  (filter (comp (set comparison-names) :name) cols))

(defn- first-stage [card]
  (first (get-in card [:dataset_query :stages])))

(defn- clause-uuid [[_tag options]]
  (:lib/uuid options))

(defn- wait-for-result-metadata
  "Card result metadata may be computed asynchronously after a PUT."
  [card-id]
  (u/poll {:thunk       #(mt/user-http-request :crowberto :get 200 (str "card/" card-id))
           :done?       #(seq (comparison-cols (:result_metadata %)))
           :timeout-ms  5000
           :interval-ms 100}))

(deftest api-round-trip-test
  (mt/test-drivers #{:sqlite :postgres}
    (mt/dataset test-data
      (let [card (mt/user-http-request :crowberto :post 200 "card"
                                       {:name                   "Period comparison prototype"
                                        :display                "table"
                                        :visualization_settings {}
                                        :dataset_query          (plain-query)})]
        (try
          (let [card-id     (:id card)
                stage       (first-stage (mt/user-http-request :crowberto :get 200 (str "card/" card-id)))
                anchor-uuid (clause-uuid (first (:breakout stage)))
                agg-uuids   (map clause-uuid (:aggregation stage))
                clause      (json-clause anchor-uuid)]
            (is (string? anchor-uuid))
            (testing "PUT the clause"
              (let [updated (mt/user-http-request
                             :crowberto :put 200 (str "card/" card-id)
                             {:dataset_query (update (:dataset_query card) :stages
                                                     (fn [[stage]]
                                                       [(assoc stage :period-comparisons [clause])]))})]
                (is (=? [{:lib/uuid (get clause "lib/uuid"), :anchor anchor-uuid}]
                        (:period-comparisons (first-stage updated))))))
            (testing "GET: the clause and every UUID are unchanged"
              (let [card'  (wait-for-result-metadata card-id)
                    stage' (first-stage card')]
                (is (=? [{:lib/type "mbql/period-comparison"
                          :lib/uuid (get clause "lib/uuid")
                          :name     "cmp1"
                          :anchor   anchor-uuid
                          :offsets  [{:name "e1", :n 1, :unit "year"}]
                          :to-date  false
                          :outputs  ["earlier-value" "percent-change"]}]
                        (:period-comparisons stage')))
                (is (= anchor-uuid (clause-uuid (first (:breakout stage')))))
                (is (= agg-uuids (map clause-uuid (:aggregation stage'))))
                (testing "result_metadata has the comparison columns, labelled"
                  (is (= [["sum__cmp1_e1" "Sum of Total (same month last year)"]
                          ["sum__cmp1_e1_pct" "Sum of Total % change vs same month last year"]
                          ["count__cmp1_e1" "Count (same month last year)"]
                          ["count__cmp1_e1_pct" "Count % change vs same month last year"]]
                         (map (juxt :name :display_name) (comparison-cols (:result_metadata card')))))
                  (is (= 7 (count (:result_metadata card')))))))
            (testing "the stored query in the application database has the clause"
              (is (=? [{:lib/type :mbql/period-comparison, :anchor anchor-uuid, :offsets [{:unit :year}]}]
                      (-> (t2/select-one-fn :dataset_query :model/Card :id card-id) :stages first :period-comparisons))))
            (testing "POST /api/card/:id/query"
              (let [results (mt/user-http-request :crowberto :post 202 (format "card/%d/query" card-id))]
                (is (= "completed" (:status results)))
                (is (= comparison-names
                       (map :name (comparison-cols (mt/cols results)))))
                (is (= "Sum of Total (same month last year)"
                       (:display_name (first (comparison-cols (mt/cols results))))))
                (is (= 49 (count (mt/rows results))))))
            (testing "on a dashboard with a time grouping parameter"
              (let [target [:dimension [:field (mt/id :orders :created_at) {:temporal-unit :month}]]]
                (mt/with-temp [:model/Dashboard     {dashboard-id :id} {:parameters [{:name      "Time grouping"
                                                                                      :slug      "unit"
                                                                                      :id        "_unit_"
                                                                                      :type      :temporal-unit
                                                                                      :sectionId "temporal-unit"}]}
                               :model/DashboardCard {dashcard-id :id}  {:card_id            card-id
                                                                        :dashboard_id       dashboard-id
                                                                        :parameter_mappings [{:parameter_id "_unit_"
                                                                                              :card_id      card-id
                                                                                              :target       target}]}]
                  (let [run (fn [unit]
                              (mt/user-http-request
                               :crowberto :post 202
                               (format "dashboard/%d/dashcard/%d/card/%d/query" dashboard-id dashcard-id card-id)
                               {:parameters (when unit
                                              [{:id "_unit_", :type "temporal-unit", :value unit, :target target}])}))]
                    (doseq [[unit n-rows label] [[nil       49 "Sum of Total (same month last year)"]
                                                 ["quarter" 17 "Sum of Total (same quarter last year)"]
                                                 ["year"    5  "Sum of Total (previous year)"]
                                                 ;; not supported yet: the columns stay, empty
                                                 ["week"    nil "Sum of Total (same week last year)"]]]
                      (testing (str "unit = " (pr-str unit))
                        (let [results (run unit)]
                          (is (= "completed" (:status results)))
                          (when n-rows
                            (is (= n-rows (count (mt/rows results)))))
                          (is (= comparison-names
                                 (map :name (comparison-cols (mt/cols results)))))
                          (testing "the anchor still resolves after parameter substitution: the label follows the grain"
                            (is (= label
                                   (:display_name (first (comparison-cols (mt/cols results)))))))))))))))
          (finally
            (t2/delete! :model/Card :id (:id card))))))))
