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
  (mt/test-drivers #{:sqlite :postgres}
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

;;; ------------------------------------- the date filter's range (steps 10a-10c) ---------------------------------

(defn- range-query
  "Orders: Sum of Total and Count, by Created At at `grain` (or ungrouped when nil), filtered with `filters` (fns of
  the Created At column), compared with `offsets` (earlier value only)."
  [grain offsets & {:keys [filters]}]
  (let [mp    (mt/metadata-provider)
        date  (lib.metadata/field mp (mt/id :orders :created_at))
        query (as-> (lib/query mp (lib.metadata/table mp (mt/id :orders))) query
                (lib/aggregate query (lib/sum (lib.metadata/field mp (mt/id :orders :total))))
                (lib/aggregate query (lib/count))
                (cond-> query grain (lib/breakout (lib/with-temporal-bucket date grain)))
                (reduce lib/filter query (for [f filters] (f date))))]
    (lib.util/update-query-stage
     query -1 assoc :period-comparisons
     [(cond-> {:lib/type :mbql/period-comparison
               :lib/uuid (str (random-uuid))
               :name     "cmp1"
               :offsets  offsets
               :outputs  [:earlier-value]}
        grain (assoc :anchor (lib.options/uuid (first (lib/breakouts query)))))])))

(defn- run-range-query [query]
  (let [results (qp/process-query query)]
    {:labels (mapv :display_name (mt/cols results))
     :rows   (mt/rows results)}))

(defn- sum-and-count
  "`[sum count]` of orders in the half-open date window, `[nil 0]` when there are none."
  [start end]
  (let [[s c] (window-totals start end)]
    (if (zero? c) [nil 0] [s c])))

(defn- bucket-start [grain ^java.time.LocalDate d]
  (case grain
    :day   d
    :week  (t/adjust d :previous-or-same-day-of-week :sunday)
    :month (t/adjust d :first-day-of-month)))

(defn- plus-buckets [grain d i]
  (t/plus d (case grain :day (t/days i), :week (t/weeks i), :month (t/months i))))

(defn- positional-expectation
  "Expected `[bucket sum count sum-earlier count-earlier]` rows for a range `[lo hi)` compared with `[elo ehi)` at
  `grain`: bucket i of the current range goes with bucket i of the earlier one, each cut to its range."
  [grain [lo hi] [elo ehi]]
  (let [[lo hi elo ehi] (map t/local-date [lo hi elo ehi])
        clip            (fn [start end from to]
                          [(if (t/after? from start) from start) (if (t/before? to end) to end)])]
    (for [i     (range)
          :let  [b (plus-buckets grain (bucket-start grain lo) i)
                 e (plus-buckets grain (bucket-start grain elo) i)]
          :while (t/before? b hi)
          :let  [[cs ce] (clip lo hi b (plus-buckets grain b 1))
                 [es ee] (clip elo ehi e (plus-buckets grain e 1))
                 [s c]   (sum-and-count (str cs) (str ce))
                 [ps pc] (if (t/before? es ee) (sum-and-count (str es) (str ee)) [nil 0])]
          :when (pos? c)]
      [(str b) s c ps pc])))

(defn- result-rows
  "Query rows as `[bucket sum count sum-earlier count-earlier]`, rounded like the oracle."
  [rows]
  (for [[m s c ps pc] rows]
    [(subs (str m) 0 10) (oracle/round (double s)) c (some-> ps double oracle/round) pc]))

(deftest range-comparison-test
  (mt/test-drivers #{:sqlite :postgres}
    (mt/dataset test-data
      (mt/with-report-timezone-id! "UTC"
        (let [previous-range [{:name "e1", :n 1, :unit :range}]
              between        (fn [from to] #(lib/between % from to))]
          (testing "month grain, fixed 2019-04-01~2019-06-30: calendar quarter, so three months back (Jan-Mar)"
            (let [{:keys [labels rows]} (run-range-query (range-query :month previous-range
                                                                      :filters [(between "2019-04-01" "2019-06-30")]))]
              (is (= ["Created At: Month" "Sum of Total" "Sum of Total (previous period)"
                      "Count" "Count (previous period)"]
                     labels))
              (is (= (positional-expectation :month ["2019-04-01" "2019-07-01"] ["2019-01-01" "2019-04-01"])
                     (result-rows (map (fn [[m s ps c pc]] [m s c ps pc]) rows))))))
          (testing "week grain, fixed 30 days 2019-05-05~2019-06-03: weeks line up by position from the range start"
            (let [{:keys [rows]} (run-range-query (range-query :week previous-range
                                                               :filters [(between "2019-05-05" "2019-06-03")]))]
              (is (= (positional-expectation :week ["2019-05-05" "2019-06-04"] ["2019-04-05" "2019-05-05"])
                     (result-rows (map (fn [[m s ps c pc]] [m s c ps pc]) rows))))))
          (testing "day grain, relative past30days pinned to 2019-06-15: each day against the day 30 days earlier"
            (qp.timezone/with-pinned-now (Instant/parse "2019-06-15T12:00:00Z")
              (let [{:keys [labels rows]} (run-range-query (range-query :day previous-range
                                                                        :filters [#(lib/time-interval % -30 :day)]))]
                (is (= "Sum of Total (previous 30 days)" (nth labels 2)))
                (is (= (positional-expectation :day ["2019-05-16" "2019-06-15"] ["2019-04-16" "2019-05-16"])
                       (result-rows (map (fn [[m s ps c pc]] [m s c ps pc]) rows)))))))
          (testing "no date filter: the range step falls back to the previous bucket"
            (let [query (fn [offsets] (-> (range-query :month offsets) (lib/limit 200) run-range-query :rows))]
              (is (= (query [{:name "e1", :n 1, :unit :period}])
                     (query previous-range))))))))))

(deftest ungrouped-range-comparison-test
  (mt/test-drivers #{:sqlite :postgres}
    (mt/dataset test-data
      (mt/with-report-timezone-id! "UTC"
        (testing "a KPI: one row, compared with the previous 30 days and the same 30 days last year"
          (qp.timezone/with-pinned-now (Instant/parse "2019-06-15T12:00:00Z")
            (let [{:keys [labels rows]} (run-range-query
                                         (range-query nil [{:name "e1", :n 1, :unit :range}
                                                           {:name "e2", :n 1, :unit :year}]
                                                      :filters [#(lib/time-interval % -30 :day)]))
                  [[s ps1 ps2 c pc1 pc2]] rows
                  [cs cc] (sum-and-count "2019-05-16" "2019-06-15")
                  [s1 c1] (sum-and-count "2019-04-16" "2019-05-16")
                  [s2 c2] (sum-and-count "2018-05-16" "2018-06-15")]
              (is (= ["Sum of Total" "Sum of Total (previous 30 days)" "Sum of Total (same period last year)"
                      "Count" "Count (previous 30 days)" "Count (same period last year)"]
                     labels))
              (is (= 1 (count rows)))
              (is (= [cs s1 s2 cc c1 c2]
                     [(oracle/round (double s)) (oracle/round (double ps1)) (oracle/round (double ps2)) c pc1 pc2])))))
        (testing "a fixed range, 2019-03-01~2019-03-30: the 30 days before"
          (let [{:keys [rows]} (run-range-query
                                (range-query nil [{:name "e1", :n 1, :unit :range}]
                                             :filters [#(lib/between % "2019-03-01" "2019-03-30")]))]
            (is (= [(second (sum-and-count "2019-01-30" "2019-03-01"))]
                   (map #(nth % 3) rows)))))
        (testing "without a date filter the comparison columns are empty"
          (let [{:keys [labels rows]} (run-range-query (range-query nil [{:name "e1", :n 1, :unit :range}]))]
            (is (= 4 (count labels)))
            (is (= [nil nil] ((juxt second #(nth % 3)) (first rows))))))))))

(deftest compare-to-dashboard-filter-test
  (mt/test-drivers #{:sqlite :postgres}
    (mt/dataset test-data
      (mt/with-report-timezone-id! "UTC"
        (let [created-at  (mt/id :orders :created_at)
              date-target [:dimension [:field created-at nil]]
              cmp-target  [:dimension [:field created-at nil]]]
          (mt/with-temp [:model/Card          {card-id :id}      {:dataset_query (range-query
                                                                                  :month
                                                                                  [{:name "e1", :n 1, :unit :range}])}
                         :model/Dashboard     {dashboard-id :id} {:parameters [{:name "Date", :slug "date", :id "_date_"
                                                                                :type :date/all-options}
                                                                               {:name "Compare to", :slug "compare"
                                                                                :id   "_cmp_", :type :period-comparison}]}
                         :model/DashboardCard {dashcard-id :id}  {:card_id            card-id
                                                                  :dashboard_id       dashboard-id
                                                                  :parameter_mappings [{:parameter_id "_date_"
                                                                                        :card_id      card-id
                                                                                        :target       date-target}
                                                                                       {:parameter_id "_cmp_"
                                                                                        :card_id      card-id
                                                                                        :target       cmp-target}]}]
            (let [run (fn [compare-to]
                        (let [results (mt/user-http-request
                                       :crowberto :post 202
                                       (format "dashboard/%d/dashcard/%d/card/%d/query"
                                               dashboard-id dashcard-id card-id)
                                       {:parameters
                                        (cond-> [{:id "_date_", :type "date/all-options"
                                                  :value "2019-04-01~2019-06-30", :target date-target}]
                                          compare-to (conj {:id "_cmp_", :type "period-comparison"
                                                            :value compare-to, :target cmp-target}))})]
                          (is (= "completed" (:status results)))
                          {:labels (mapv :display_name (mt/cols results))
                           :rows   (mt/rows results)}))
                  earlier (fn [{:keys [rows]}] (mapv #(nth % 2) rows))]
              (testing "no value: the card's own comparison, the 3 months before"
                (let [r (run nil)]
                  (is (= "Sum of Total (previous period)" (nth (:labels r) 2)))
                  (is (= (mapv #(nth % 3) (positional-expectation :month ["2019-04-01" "2019-07-01"]
                                                                  ["2019-01-01" "2019-04-01"]))
                         (mapv #(some-> % double oracle/round) (earlier r))))))
              (testing "same period last year: same columns, a year back"
                (let [r (run "same-period-last-year")]
                  (is (= "Sum of Total (same month last year)" (nth (:labels r) 2)))
                  (is (= 5 (count (:labels r))))
                  (is (= (mapv #(nth % 3) (positional-expectation :month ["2019-04-01" "2019-07-01"]
                                                                  ["2018-04-01" "2018-07-01"]))
                         (mapv #(some-> % double oracle/round) (earlier r))))))
              (testing "none: the columns stay, empty"
                (let [r (run "none")]
                  (is (= 5 (count (:labels r))))
                  (is (every? nil? (earlier r))))))))))))
