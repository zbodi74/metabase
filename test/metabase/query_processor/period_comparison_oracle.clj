(ns metabase.query-processor.period-comparison-oracle
  "Hand-written SQL oracle for the period-comparison prototype (local only, never pushed).

  Deliberately a *different formulation* from the implementation: windows are explicit literal dates computed
  here, and earlier buckets are matched to current buckets by **date arithmetic** (`earlier bucket + shift =
  current bucket`), not by the integer labels the middleware uses. Works on test-data ORDERS for :postgres and
  :sqlite."
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.string :as str]
   [java-time.api :as t]
   [metabase.driver :as driver]
   [metabase.driver.sql.query-processor :as sql.qp]
   [metabase.lib.core :as lib]
   [metabase.lib.metadata :as lib.metadata]
   [metabase.query-processor :as qp]
   [metabase.query-processor.timezone :as qp.timezone]
   [metabase.test :as mt])
  (:import
   (java.time Instant LocalDate LocalDateTime)))

(set! *warn-on-reflection* true)

;;; --------------------------------------------- pinned clock on SQLite -------------------------------------------

;; Step 0 finding (R5): `qp.timezone/with-pinned-now` does reach SQL compilation in a full QP run, but on SQLite the
;; pinned moment is inlined with the generic `timestamp '...'` literal, which SQLite cannot parse (the driver has no
;; `inline-value` methods for temporal values). Test-only fix, so that relative-filter cases can run on SQLite: write
;; the text form SQLite's `datetime()` produces.
(defmethod sql.qp/inline-value [:sqlite LocalDateTime]
  [_driver t]
  (format "'%s'" (t/format "yyyy-MM-dd HH:mm:ss" t)))

;;; ------------------------------------------------ windows ------------------------------------------------------

(defn- plus ^LocalDate [^LocalDate d n unit]
  (case unit
    :month   (.plusMonths d n)
    :quarter (.plusMonths d (* 3 n))
    :year    (.plusYears d n)))

(defn shift-months
  "Months to shift for an earlier period `{:n n :unit u}` at `grain`."
  [grain {:keys [n unit]}]
  (case unit
    :year   (* 12 n)
    :period (* n (case grain :month 1 :quarter 3 :year 12))))

(defn shifted-window
  "Half-open window `[start end)` shifted back by the period."
  [grain [start end] period]
  (let [m (- (shift-months grain period))]
    [(plus (LocalDate/parse start) m :month) (plus (LocalDate/parse end) m :month)]))

;;; ------------------------------------------------- SQL ----------------------------------------------------------

(defmulti ^:private bucket-sql (fn [driver _grain _col] driver))

(defmethod bucket-sql :postgres [_ grain col]
  (format "CAST(date_trunc('%s', %s) AS date)" (name grain) col))

(defmethod bucket-sql :sqlite [_ grain col]
  (case grain
    :month   (format "date(%s, 'start of month')" col)
    :year    (format "date(%s, 'start of year')" col)
    :quarter (format "date(%s, 'start of month', '-' || ((CAST(strftime('%%m', %s) AS INTEGER) - 1) %% 3) || ' months')"
                     col col)))

(defmulti ^:private month-of-year-sql (fn [driver _col] driver))
(defmethod month-of-year-sql :postgres [_ col] (format "CAST(extract(month FROM %s) AS integer)" col))
(defmethod month-of-year-sql :sqlite [_ col] (format "CAST(strftime('%%m', %s) AS INTEGER)" col))

(defmulti ^:private shifted-bucket-sql
  "SQL for `bucket + months` on an aggregated bucket column (always the 1st of a month, so no overflow)."
  (fn [driver _col _months] driver))
(defmethod shifted-bucket-sql :postgres [_ col months] (format "CAST(%s + interval '%d months' AS date)" col months))
(defmethod shifted-bucket-sql :sqlite [_ col months] (format "date(%s, '+%d months')" col months))

(defmulti ^:private ts-literal (fn [driver _d] driver))
(defmethod ts-literal :postgres [_ d] (format "timestamp '%s 00:00:00'" d))
;; SQLite test-data stores timestamps as text; compare through datetime() so the format doesn't matter.
(defmethod ts-literal :sqlite [_ d] (format "datetime('%s')" d))

(defmulti ^:private col-sql (fn [driver _col] driver))
(defmethod col-sql :postgres [_ col] col)
(defmethod col-sql :sqlite [_ col] (format "datetime(%s)" col))

(defn- agg-cte [driver grain [start end] {:keys [exclude-month]}]
  (let [c (col-sql driver "created_at")]
    (str "SELECT " (bucket-sql driver grain c) " AS m, SUM(total) AS s, COUNT(*) AS c FROM orders"
         " WHERE " c " >= " (ts-literal driver start) " AND " c " < " (ts-literal driver end)
         (when exclude-month (str " AND " (month-of-year-sql driver c) " <> " exclude-month))
         " GROUP BY 1")))

(defn oracle-sql
  "SQL returning, per current bucket: m, s, c, then per period (in the order given): earlier sum, earlier count.
  Earlier values are NULL when the earlier bucket has no rows."
  [driver {:keys [grain window periods] :as opts}]
  (let [ctes (cons (str "cur AS (" (agg-cte driver grain window opts) ")")
                   (map-indexed (fn [i p]
                                  (let [[s e] (shifted-window grain window p)]
                                    (str "p" i " AS (" (agg-cte driver grain [(str s) (str e)] opts) ")")))
                                periods))]
    (str "WITH " (str/join ", " ctes)
         " SELECT cur.m, cur.s, cur.c"
         (apply str (map-indexed (fn [i _] (format ", p%d.s, p%d.c" i i)) periods))
         " FROM cur"
         (apply str (map-indexed (fn [i p]
                                   (format " LEFT JOIN p%d ON %s = cur.m" i
                                           (shifted-bucket-sql driver (format "p%d.m" i) (shift-months grain p))))
                                 periods))
         " ORDER BY cur.m")))

;;; ---------------------------------------------- expectations ----------------------------------------------------

(defn- pct [cur prev]
  (cond
    (nil? prev)                     nil
    (and (zero? prev) (zero? cur))  0.0
    (zero? prev)                    nil
    :else                           (double (/ (- cur prev) (Math/abs (double prev))))))

(defn round "Rounded to 4 decimals, nil stays nil." [x] (when x (/ (Math/round (* (double x) 10000.0)) 10000.0)))

(defn oracle-rows
  "Run the oracle on the current driver (inside `mt/test-driver`/`mt/dataset test-data`). Returns maps:

    {:bucket \"2019-01-01\", :sum 123.45, :count 10,
     :periods [{:sum-earlier .. :sum-change .. :sum-pct .. :count-earlier .. :count-change .. :count-pct ..} ...]}

  `:count-earlier` is COALESCEd to 0 (count-like), `:sum-earlier` stays NULL when there's no earlier data."
  [opts]
  (let [driver driver/*driver*
        rows   (mt/rows (qp/process-query (mt/native-query {:query (oracle-sql driver opts)})))]
    (for [[m s c & earlier] rows
          :let [s (double s), c (long c)]]
      {:bucket  (subs (str m) 0 10)
       :sum     (round s)
       :count   c
       :periods (vec (for [[ps pc] (partition 2 earlier)
                           :let [ps (some-> ps double)
                                 pc (if pc (long pc) 0)]]
                       {:sum-earlier   (round ps)
                        :sum-change    (round (some->> ps (- s)))
                        :sum-pct       (round (pct s ps))
                        :count-earlier pc
                        :count-change  (- c pc)
                        :count-pct     (round (pct c pc))}))})))

;;; ------------------------------------------------- cases --------------------------------------------------------

(def cases
  "Step 0 cases. Windows are half-open `[start end)` and written out by hand from the dashboard values they stand
  for; `:pinned-now` is the clock for the relative cases."
  {:c1 {:doc "month, 1 year ago, absolute 2019-01-01~2019-12-31"
        :grain :month, :window ["2019-01-01" "2020-01-01"], :periods [{:n 1 :unit :year}]}
   :c2 {:doc "month, previous period, past12months~ (incl. current) pinned to 2019-11-15; overlapping windows"
        ;; `past12months~` is the 12 previous months plus the current one: 13 buckets, 2018-11 .. 2019-11.
        :grain :month, :window ["2018-11-01" "2019-12-01"], :periods [{:n 1 :unit :period}]
        :pinned-now "2019-11-15T12:00:00Z"}
   :c3 {:doc "quarter, 1 year ago, same window as c1 (time grouping switched to quarter)"
        :grain :quarter, :window ["2019-01-01" "2020-01-01"], :periods [{:n 1 :unit :year}]}
   :c4 {:doc "year, 1/2/3 years ago, 2017..2019; earlier coverage is partial (2016) or empty (2014, 2015)"
        :grain :year, :window ["2017-01-01" "2020-01-01"]
        :periods [{:n 1 :unit :year} {:n 2 :unit :year} {:n 3 :unit :year}]}
   :c5 {:doc "month, previous period, 2017, excluding March: April's earlier value must be NULL (not February)"
        :grain :month, :window ["2017-01-01" "2018-01-01"], :periods [{:n 1 :unit :period}], :exclude-month 3}
   :c6a {:doc "month, 1 year ago, thisyear pinned to 2019-06-15"
         :grain :month, :window ["2019-01-01" "2020-01-01"], :periods [{:n 1 :unit :year}]
         :pinned-now "2019-06-15T12:00:00Z"}
   :c6b {:doc "month, 1 year ago, lastmonth pinned to 2019-06-15"
         :grain :month, :window ["2019-05-01" "2019-06-01"], :periods [{:n 1 :unit :year}]
         :pinned-now "2019-06-15T12:00:00Z"}
   :c7 {:doc "month, 1 year ago, absolute 2020-02-01~2020-02-29 (leap day end; JVM-shifted bound)"
        :grain :month, :window ["2020-02-01" "2020-03-01"], :periods [{:n 1 :unit :year}]}
   :c8 {:doc "month, 1 year ago, past3months-from-1years ('starting from') pinned to 2019-11-15"
        :grain :month, :window ["2018-08-01" "2018-11-01"], :periods [{:n 1 :unit :year}]
        :pinned-now "2019-11-15T12:00:00Z"}})

(def expected-rows
  "Case -> expected rows in the [[oracle-rows]] shape, saved from the oracle in step 0 (report timezone UTC). The
  same on SQLite and Postgres."
  (delay (edn/read-string (slurp (io/resource "metabase/query_processor/period_comparison_oracle.edn")))))

(defn do-with-case-clock
  "Call `thunk` with the clock pinned to the case's `:pinned-now`, if it has one."
  [case-key thunk]
  (if-let [now (get-in cases [case-key :pinned-now])]
    (qp.timezone/with-pinned-now (Instant/parse now) (thunk))
    (thunk)))

;;; ------------------------------------- step 0b: hand-built expanded MBQL ---------------------------------------

;;; The target shape of the period-comparisons middleware, written out by hand. `:lib/uuid`s are left out (lib
;;; normalization adds them), so these maps double as `=?` expectations for the step 5 golden tests.
;;;
;;; All three outputs (earlier value, change, % change) are emitted for both aggregations, i.e. the equivalent
;;; clause has `:outputs [:earlier-value :change :percent-change]`.

(defn- orders-ids
  "Ids, names and types the hand-built queries need, for the current driver's test-data."
  []
  (let [mp  (mt/metadata-provider)
        col (lib.metadata/field mp (mt/id :orders :created_at))]
    {:database        (mt/id)
     :orders          (mt/id :orders)
     :created-at      (mt/id :orders :created_at)
     :total           (mt/id :orders :total)
     :created-at-name (:name col)
     :created-at-type (:base-type col)}))

(defn label-key
  "Integer calendar label of temporal expression `x` at `grain`, plus offset `k` (in grain units)."
  [grain x k]
  (case grain
    :month   [:+ {} [:* {} [:get-year {} x] 12] [:get-month {} x] k]
    :quarter [:+ {} [:* {} [:get-year {} x] 4] [:get-quarter {} x] k]
    :year    [:+ {} [:get-year {} x] k]))

(defn key-offset
  "Offset of an earlier period in units of `grain`."
  [grain {:keys [n unit]}]
  (case unit
    :period n
    :year   (* n (case grain :month 12 :quarter 4 :year 1))))

(defn- current-stage [{:keys [orders created-at total]} grain filters]
  {:lib/type     :mbql.stage/mbql
   :source-table orders
   :filters      filters
   :breakout     [[:field {:temporal-unit grain} created-at]]
   :aggregation  [[:sum {} [:field {} total]]
                  [:count {}]]})

(defn- earlier-join
  [{:keys [created-at-name created-at-type] :as ids} grain alias period shifted-filters]
  (let [anchor [:field {:base-type created-at-type, :inherited-temporal-unit grain} created-at-name]]
    {:lib/type   :mbql/join
     :alias      alias
     :strategy   :left-join
     :fields     :none
     :stages     [(update (current-stage ids grain shifted-filters) :aggregation conj [:count {:name "__n"}])
                  {:lib/type    :mbql.stage/mbql
                   :expressions [(assoc-in (label-key grain anchor (key-offset grain period))
                                           [1 :lib/expression-name] "__key")]}]
     :conditions [[:= {}
                   (label-key grain anchor 0)
                   [:field {:join-alias alias, :base-type :type/Integer} "__key"]]]}))

(defn- output-expressions
  "The three output expressions for aggregation column `agg-name` against join `alias`."
  [alias agg-name agg-type count-like?]
  (let [out-name (str agg-name alias)
        agg      [:field {:base-type agg-type} agg-name]
        earlier  [:expression {} out-name]
        matched  [:case {}
                  [[[:> {} [:field {:join-alias alias, :base-type :type/Integer} "__n"] 0]
                    [:field {:join-alias alias, :base-type agg-type} agg-name]]]]]
    [(assoc-in (if count-like? [:coalesce {} matched 0] matched)
               [1 :lib/expression-name] out-name)
     [:- {:lib/expression-name (str out-name "_change")} agg earlier]
     [:case {:lib/expression-name (str out-name "_pct")}
      [[[:and {} [:= {} earlier 0] [:= {} agg 0]] 0]]
      [:/ {} [:- {} agg earlier] [:abs {} earlier]]]]))

(defn expanded-query
  "Hand-built expansion. `filters` are the current stage's filters; `shifted-filters` has one filter vector per
  period, in the order of `periods`."
  [grain periods filters shifted-filters]
  (let [{:keys [created-at-name created-at-type] :as ids} (orders-ids)
        aliases (map #(str "__cmp1_e" (inc %)) (range (count periods)))
        outputs (fn [agg-name agg-type count-like?]
                  (mapcat #(output-expressions % agg-name agg-type count-like?) aliases))
        anchor  [:field {:base-type created-at-type, :inherited-temporal-unit grain} created-at-name]]
    {:lib/type :mbql/query
     :database (:database ids)
     :stages   [(current-stage ids grain filters)
                {:lib/type    :mbql.stage/mbql
                 :joins       (mapv #(earlier-join ids grain %1 %2 %3) aliases periods shifted-filters)
                 :expressions (vec (concat (outputs "sum" :type/Float false)
                                           (outputs "count" :type/Integer true)))
                 :fields      (vec (concat
                                    [anchor
                                     [:field {:base-type :type/Float} "sum"]]
                                    (for [e (outputs "sum" :type/Float false)]
                                      [:expression {} (get-in e [1 :lib/expression-name])])
                                    [[:field {:base-type :type/Integer} "count"]]
                                    (for [e (outputs "count" :type/Integer true)]
                                      [:expression {} (get-in e [1 :lib/expression-name])])))
                 :order-by    [[:asc {} anchor]]}]}))

(defn- created-at-ref [unit]
  [:field {:temporal-unit unit} (mt/id :orders :created_at)])

(defn- absolute [start end]
  [[:between {} (created-at-ref :day) start end]])

(defn- relative
  "Half-open relative window on the raw column: from the start of unit `from` to the start of unit `to` (relative
  to now), shifted by `amount` `interval-unit`s."
  [unit from to amount interval-unit]
  [[:>= {} (created-at-ref :default) [:+ {} [:relative-datetime {} from unit] [:interval {} amount interval-unit]]]
   [:< {} (created-at-ref :default) [:+ {} [:relative-datetime {} to unit] [:interval {} amount interval-unit]]]])

(def expanded-queries
  "Case -> thunk returning the hand-built expanded query for the current driver (ids differ per driver). Absolute
  bounds are shifted here by hand, the way the JVM shift of plan step 6 would (inclusive end = (end + 1 day)
  shifted, - 1 day, so 2020-02-29 - 1 year = 2019-02-28)."
  {:c1 #(expanded-query :month [{:n 1 :unit :year}]
                        (absolute "2019-01-01" "2019-12-31")
                        [(absolute "2018-01-01" "2018-12-31")])
   :c2 #(expanded-query :month [{:n 1 :unit :period}]
                        [[:time-interval {:include-current true} (created-at-ref :default) -12 :month]]
                        [(relative :month -12 1 -1 :month)])
   :c3 #(expanded-query :quarter [{:n 1 :unit :year}]
                        (absolute "2019-01-01" "2019-12-31")
                        [(absolute "2018-01-01" "2018-12-31")])
   :c4 #(expanded-query :year [{:n 1 :unit :year} {:n 2 :unit :year} {:n 3 :unit :year}]
                        (absolute "2017-01-01" "2019-12-31")
                        [(absolute "2016-01-01" "2018-12-31")
                         (absolute "2015-01-01" "2017-12-31")
                         (absolute "2014-01-01" "2016-12-31")])
   :c5 #(expanded-query :month [{:n 1 :unit :period}]
                        (conj (absolute "2017-01-01" "2017-12-31") [:!= {} (created-at-ref :month-of-year) 3])
                        [(conj (absolute "2016-12-01" "2017-11-30") [:!= {} (created-at-ref :month-of-year) 3])])
   :c6a #(expanded-query :month [{:n 1 :unit :year}]
                         [[:time-interval {} (created-at-ref :default) :current :year]]
                         [(relative :year 0 1 -1 :year)])
   :c6b #(expanded-query :month [{:n 1 :unit :year}]
                         [[:time-interval {} (created-at-ref :default) :last :month]]
                         [(relative :month -1 0 -1 :year)])
   :c7 #(expanded-query :month [{:n 1 :unit :year}]
                        (absolute "2020-02-01" "2020-02-29")
                        [(absolute "2019-02-01" "2019-02-28")])
   :c8 #(expanded-query :month [{:n 1 :unit :year}]
                        [[:relative-time-interval {} (created-at-ref :default) -3 :month -1 :year]]
                        [(let [bound (fn [n]
                                       [:+ {} [:relative-datetime {} n :month]
                                        [:interval {} -1 :year] [:interval {} -1 :year]])]
                           [[:>= {} (created-at-ref :default) (bound -3)]
                            [:< {} (created-at-ref :default) (bound 0)]])])})

(defn rows->oracle-shape
  "Rows of a query returning bucket, sum, count and all three outputs for `n-periods` earlier periods, in lib's column
  order, as maps in the [[oracle-rows]] shape."
  [n-periods rows]
  (let [num (fn [x] (when (some? x) (double x)))]
    (for [row  rows
          :let [[bucket s & more] row
                sum-outs          (partition 3 (take (* 3 n-periods) more))
                [c & more]        (drop (* 3 n-periods) more)
                count-outs        (partition 3 more)]]
      {:bucket  (subs (str bucket) 0 10)
       :sum     (round s)
       :count   (long c)
       :periods (mapv (fn [[se sc sp] [ce cc cp]]
                        {:sum-earlier   (round (num se))
                         :sum-change    (round (num sc))
                         :sum-pct       (round (num sp))
                         :count-earlier (some-> ce long)
                         :count-change  (some-> cc long)
                         :count-pct     (round (num cp))})
                      sum-outs count-outs)})))

(defn expanded-rows
  "Run the hand-built expanded query for `case-key` on the current driver; rows in the [[oracle-rows]] shape."
  [case-key]
  (rows->oracle-shape
   (count (get-in cases [case-key :periods]))
   (mt/rows (qp/process-query (lib/query (mt/metadata-provider) ((expanded-queries case-key)))))))

(defn unexpanded-query
  "The query for `case-key` the way it would be stored: the current stage of the hand-built expansion plus a
  `:period-comparisons` clause named cmp1, with periods named e1, e2, ... and all three outputs."
  [case-key]
  (let [expanded (lib/query (mt/metadata-provider) ((expanded-queries case-key)))
        query    (update expanded :stages subvec 0 1)]
    (assoc-in query [:stages 0 :period-comparisons]
              [{:lib/type :mbql/period-comparison
                :lib/uuid (str (random-uuid))
                :name     "cmp1"
                :anchor   (get-in query [:stages 0 :breakout 0 1 :lib/uuid])
                :offsets  (vec (map-indexed (fn [i period] (assoc period :name (str "e" (inc i))))
                                            (get-in cases [case-key :periods])))
                :outputs  [:earlier-value :change :percent-change]}])))

(defn middleware-rows
  "Run [[unexpanded-query]] for `case-key` through the query processor; rows in the [[oracle-rows]] shape."
  [case-key]
  (rows->oracle-shape
   (count (get-in cases [case-key :periods]))
   (mt/rows (qp/process-query (unexpanded-query case-key)))))
