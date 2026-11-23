(ns ^:mb/driver-tests metabase.query-processor.period-comparison-test
  "Step 7 of the period-comparison prototype (local only): integration tests on SQLite and Postgres. The cases c1-c8
  against the SQL oracle are in [[metabase.query-processor.middleware.period-comparisons-test]]; this namespace has
  the dashboard flow and the SQLite-specific checks."
  (:require
   [clojure.test :refer :all]
   [java-time.api :as t]
   [metabase.lib.core :as lib]
   [metabase.lib.metadata :as lib.metadata]
   [metabase.lib.options :as lib.options]
   [metabase.lib.period-comparison :as lib.period-comparison]
   [metabase.lib.util :as lib.util]
   [metabase.query-processor :as qp]
   [metabase.query-processor.period-comparison-oracle :as oracle]
   [metabase.query-processor.timezone :as qp.timezone]
   [metabase.test :as mt])
  (:import
   (java.time Instant)))

(set! *warn-on-reflection* true)

(defn- comparison-query
  "`table`: Sum of `amount-column` and Count by `date-column`: Month, compared with `offsets`, all three outputs."
  [table date-column amount-column offsets & {:keys [filters]}]
  (let [mp    (mt/metadata-provider)
        date  (lib.metadata/field mp (mt/id table date-column))
        query (as-> (lib/query mp (lib.metadata/table mp (mt/id table))) query
                (lib/aggregate query (lib/sum (lib.metadata/field mp (mt/id table amount-column))))
                (lib/aggregate query (lib/count))
                (lib/breakout query (lib/with-temporal-bucket date :month))
                (reduce lib/filter query (for [f filters] (f date))))]
    (lib.util/update-query-stage
     query -1 assoc :period-comparisons
     [{:lib/type :mbql/period-comparison
       :lib/uuid (str (random-uuid))
       :name     "cmp1"
       :anchor   (lib.options/uuid (first (lib/breakouts query)))
       :offsets  offsets
       :outputs  [:earlier-value :change :percent-change]}])))

(def ^:private one-year-ago [{:name "e1", :n 1, :unit :year}])

;;; -------------------------------------------------- dashboard --------------------------------------------------

(deftest dashboard-date-filter-and-time-grouping-test
  (mt/test-drivers #{:sqlite :postgres}
    (mt/dataset test-data
      (mt/with-report-timezone-id! "UTC"
        (let [created-at  (mt/id :orders :created_at)
              date-target [:dimension [:field created-at nil]]
              unit-target [:dimension [:field created-at {:temporal-unit :month}]]]
          (mt/with-temp [:model/Card          {card-id :id}      {:dataset_query (comparison-query
                                                                                  :orders :created_at :total
                                                                                  one-year-ago)}
                         :model/Dashboard     {dashboard-id :id} {:parameters [{:name "Date"
                                                                                :slug "date"
                                                                                :id   "_date_"
                                                                                :type :date/all-options}
                                                                               {:name      "Time grouping"
                                                                                :slug      "unit"
                                                                                :id        "_unit_"
                                                                                :type      :temporal-unit
                                                                                :sectionId "temporal-unit"}]}
                         :model/DashboardCard {dashcard-id :id}  {:card_id            card-id
                                                                  :dashboard_id       dashboard-id
                                                                  :parameter_mappings [{:parameter_id "_date_"
                                                                                        :card_id      card-id
                                                                                        :target       date-target}
                                                                                       {:parameter_id "_unit_"
                                                                                        :card_id      card-id
                                                                                        :target       unit-target}]}]
            (let [run    (fn [date unit]
                           (let [results (mt/user-http-request
                                          :crowberto :post 202
                                          (format "dashboard/%d/dashcard/%d/card/%d/query"
                                                  dashboard-id dashcard-id card-id)
                                          {:parameters
                                           (cond-> []
                                             date (conj {:id "_date_", :type "date/all-options", :value date
                                                         :target date-target})
                                             unit (conj {:id "_unit_", :type "temporal-unit", :value unit
                                                         :target unit-target}))})]
                             (is (= "completed" (:status results)))
                             {:rows   (vec (oracle/rows->oracle-shape 1 (mt/rows results)))
                              :labels (mapv :display_name (take 3 (drop 2 (mt/cols results))))}))
                  labels (fn [period]
                           [(str "Sum of Total (" period ")")
                            (str "Sum of Total change vs " period)
                            (str "Sum of Total % change vs " period)])]
              (testing "date filter 2019-01-01~2019-12-31"
                (is (= {:rows (:c1 @oracle/expected-rows), :labels (labels "same month last year")}
                       (run "2019-01-01~2019-12-31" nil))))
              (testing "date filter past12months~: the comparison follows the relative filter"
                (qp.timezone/with-pinned-now (Instant/parse "2019-11-15T12:00:00Z")
                  (is (= {:rows   (vec (oracle/oracle-rows {:grain   :month
                                                            :window  ["2018-11-01" "2019-12-01"]
                                                            :periods one-year-ago}))
                          :labels (labels "same month last year")}
                         (run "past12months~" nil)))))
              (testing "time grouping quarter: values and labels follow"
                (is (= {:rows (:c3 @oracle/expected-rows), :labels (labels "same quarter last year")}
                       (run "2019-01-01~2019-12-31" "quarter"))))
              (testing "time grouping year"
                (is (= {:rows   (vec (oracle/oracle-rows {:grain   :year
                                                          :window  ["2019-01-01" "2020-01-01"]
                                                          :periods one-year-ago}))
                        :labels (labels "previous year")}
                       (run "2019-01-01~2019-12-31" "year"))))
              (testing "time grouping week: weeks 52 weeks back, so weekdays line up"
                (let [{:keys [rows labels]} (run "2019-01-01~2019-12-31" "week")]
                  (is (= ["Sum of Total (same week last year)"] (take 1 labels)))
                  (is (< 50 (count rows)))
                  (is (every? (fn [{[period] :periods}]
                                (every? some? (vals period)))
                              rows)))))))))))

;;; ------------------------------------ relative day bounds at the end of a month --------------------------------

(defn- window-totals
  "Sum of TOTAL and count of ORDERS in the half-open window, from the oracle."
  [start end]
  (let [rows (oracle/oracle-rows {:grain :year, :window [start end], :periods []})]
    (assert (= 1 (count rows)))
    ((juxt :sum :count) (first rows))))

(deftest relative-day-bounds-at-month-end-test
  (mt/test-drivers #{:sqlite :postgres}
    (mt/dataset test-data
      (mt/with-report-timezone-id! "UTC"
        ;; `past7days` on 2019-03-31 is 2019-03-24 .. 2019-03-30
        (qp.timezone/with-pinned-now (Instant/parse "2019-03-31T12:00:00Z")
          (let [past-7-days #(lib/time-interval % -7 :day)
                earlier     (fn [offsets]
                              (let [rows (oracle/rows->oracle-shape
                                          1
                                          (mt/rows (qp/process-query
                                                    (comparison-query :orders :created_at :total offsets
                                                                      :filters [past-7-days]))))]
                                (is (= [["2019-03-01" (window-totals "2019-03-24" "2019-03-31")]]
                                       (map (juxt :bucket (juxt :sum :count)) rows)))
                                ((juxt :sum-earlier :count-earlier) (get-in (first rows) [:periods 0]))))]
            (testing "a year back: 2018-03-24 .. 2018-03-30 on both drivers"
              (is (= (window-totals "2018-03-24" "2018-03-31")
                     (earlier one-year-ago))))
            (testing "a month back: the end bound, 2019-03-31 minus 1 month, is clamped to 2019-02-28 on both drivers"
              ;; SQLite used to overflow it to 2019-03-03 (plan risk R13), which counted 2019-02-28 as well; the
              ;; driver now adds months and years with the `floor` modifier.
              (is (= (window-totals "2019-02-24" "2019-02-28")
                     (earlier [{:name "e1", :n 1, :unit :period}]))))))))))

;;; --------------------------------------- ISO text timestamps on SQLite -----------------------------------------

(def ^:private iso-text-events
  "Timestamps the way the bundled Sample Database stores them on SQLite: ISO-8601 text with `T`, milliseconds and `Z`.
  The rows sit on the edges of the 2019 window and of the 2018 window it is compared with."
  (mt/dataset-definition
   "period-comparison-iso-text"
   [["events"
     [{:field-name "created_at", :base-type :type/DateTime}
      {:field-name "total", :base-type :type/Float}]
     [["2017-12-31T23:59:59.999Z" 1.0]    ; before the earlier window
      ["2018-01-01T00:00:00.000Z" 2.0]    ; its first moment
      ["2018-01-31T23:59:59.999Z" 4.0]
      ["2018-12-01T00:00:00.000Z" 8.0]
      ["2018-12-31T23:59:59.999Z" 16.0]   ; its last moment
      ["2019-01-01T00:00:00.000Z" 32.0]   ; first moment of the current window
      ["2019-01-15T12:00:00.000Z" 64.0]
      ["2019-12-31T23:59:59.999Z" 128.0]  ; its last moment
      ["2020-01-01T00:00:00.000Z" 256.0]]]])) ; after it

(deftest sqlite-iso-text-timestamps-test
  (mt/test-driver :sqlite
    (mt/dataset iso-text-events
      (testing "the column really holds ISO text"
        (is (= [["2017-12-31T23:59:59.999Z" "text"]]
               (mt/rows (qp/process-query
                         (mt/native-query {:query (str "SELECT created_at, typeof(created_at) FROM events"
                                                       " ORDER BY created_at LIMIT 1")}))))))
      (let [in-2019 #(lib/between (lib/with-temporal-bucket % :day) "2019-01-01" "2019-12-31")]
        (testing "absolute bounds: rows on the first and last moments land in the right window and bucket"
          (is (= [{:bucket "2019-01-01", :sum 96.0, :count 2
                   :periods [{:sum-earlier 6.0, :sum-change 90.0, :sum-pct 15.0
                              :count-earlier 2, :count-change 0, :count-pct 0.0}]}
                  {:bucket "2019-12-01", :sum 128.0, :count 1
                   :periods [{:sum-earlier 24.0, :sum-change 104.0, :sum-pct 4.3333
                              :count-earlier 2, :count-change -1, :count-pct -0.5}]}]
                 (oracle/rows->oracle-shape
                  1
                  (mt/rows (qp/process-query
                            (comparison-query :events :created_at :total one-year-ago :filters [in-2019])))))))
        (testing "relative bounds"
          (qp.timezone/with-pinned-now (Instant/parse "2019-06-15T12:00:00Z")
            (is (= [["2019-01-01" 96.0 6.0] ["2019-12-01" 128.0 24.0]]
                   (map (juxt :bucket :sum (comp :sum-earlier first :periods))
                        (oracle/rows->oracle-shape
                         1
                         (mt/rows (qp/process-query
                                   (comparison-query :events :created_at :total one-year-ago
                                                     :filters [#(lib/time-interval % :current :year)])))))))))))))

;;; ------------------------------------------------ week and day grain -------------------------------------------

(deftest week-and-day-grain-test
  (mt/test-drivers #{:h2 :sqlite :postgres}
    (mt/dataset test-data
      (testing "each earlier value is the plain query's value for the shifted bucket"
        (doseq [[grain offsets shift] [[:week [{:n 1 :unit :period}] #(t/minus % (t/weeks 1))]
                                       ;; a year back at week grain is 52 weeks, so weekdays line up
                                       [:week [{:n 1 :unit :year}]   #(t/minus % (t/weeks 52))]
                                       [:day  [{:n 1 :unit :period}] #(t/minus % (t/days 1))]
                                       ;; a year back at day grain is the same date; 29 Feb has no counterpart
                                       [:day  [{:n 1 :unit :year}]   #(let [d (t/minus % (t/years 1))]
                                                                        (when (= (t/month-day d) (t/month-day %))
                                                                          d))]]]
          (testing [grain offsets]
            (let [mp     (mt/metadata-provider)
                  plain  (-> (lib/query mp (lib.metadata/table mp (mt/id :orders)))
                             (lib/aggregate (lib/sum (lib.metadata/field mp (mt/id :orders :total))))
                             (lib/breakout (lib/with-temporal-bucket
                                             (lib.metadata/field mp (mt/id :orders :created_at)) grain)))
                  query  (lib.period-comparison/add-period-comparison
                          plain -1 {:anchor (first (lib/breakouts plain)), :offsets offsets, :outputs [:earlier-value]})
                  ->date #(t/local-date (subs (str %) 0 10))
                  oracle (into {} (map (fn [[d v]] [(->date d) v])) (mt/rows (qp/process-query plain)))
                  rows   (mt/rows (qp/process-query query))]
              (is (= (count oracle) (count rows)))
              (is (every? (fn [[d _ earlier]]
                            (let [expected (some-> (shift (->date d)) oracle)]
                              (if (and expected earlier)
                                (< (abs (- (double expected) (double earlier))) 0.01)
                                (= expected earlier))))
                          rows))
              (is (< 0.5 (/ (count (filter #(some? (nth % 2)) rows)) (count rows))))))))
      (testing "one comparison can mix the previous period and the same period last year"
        (let [mp     (mt/metadata-provider)
              plain  (-> (lib/query mp (lib.metadata/table mp (mt/id :orders)))
                         (lib/aggregate (lib/sum (lib.metadata/field mp (mt/id :orders :total))))
                         (lib/breakout (lib/with-temporal-bucket
                                         (lib.metadata/field mp (mt/id :orders :created_at)) :week)))
              query  (lib.period-comparison/add-period-comparison
                      plain -1 {:anchor  (first (lib/breakouts plain))
                                :offsets [{:n 1 :unit :year} {:n 1 :unit :period}]
                                :outputs [:earlier-value]})
              ->date #(t/local-date (subs (str %) 0 10))
              oracle (into {} (map (fn [[d v]] [(->date d) v])) (mt/rows (qp/process-query plain)))
              result (qp/process-query query)
              rows   (mt/rows result)
              close? (fn [expected actual]
                       (if (and expected actual)
                         (< (abs (- (double expected) (double actual))) 0.01)
                         (= expected actual)))]
          (testing "columns come nearest first: previous week, then 52 weeks back"
            (is (= 4 (count (mt/cols result))))
            (is (=? [{} {} {:display_name #"(?i).*previous week.*"} {:display_name #"(?i).*same week last year.*"}]
                    (mt/cols result))))
          (is (every? (fn [[d _ prev last-year]]
                        (let [d (->date d)]
                          (and (close? (oracle (t/minus d (t/weeks 1))) prev)
                               (close? (oracle (t/minus d (t/weeks 52))) last-year))))
                      rows)))))))
