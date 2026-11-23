(ns ^:mb/driver-tests metabase.query-processor.period-comparison-step0-test
  "Step 0 of the period-comparison prototype (local only): the SQL oracle, the saved expected rows and the hand-built
  expanded MBQL all agree, on SQLite and Postgres."
  (:require
   [clojure.test :refer :all]
   [metabase.query-processor.period-comparison-oracle :as oracle]
   [metabase.test :as mt]))

(set! *warn-on-reflection* true)

(deftest oracle-matches-saved-rows-test
  (mt/test-drivers #{:sqlite :postgres}
    (mt/dataset test-data
      (mt/with-report-timezone-id! "UTC"
        (doseq [[case-key opts] oracle/cases]
          (testing (str case-key " " (:doc opts))
            (is (= (get @oracle/expected-rows case-key)
                   (vec (oracle/oracle-rows opts))))))))))

(deftest hand-built-expansion-matches-oracle-test
  (mt/test-drivers #{:sqlite :postgres}
    (mt/dataset test-data
      (mt/with-report-timezone-id! "UTC"
        (doseq [[case-key opts] oracle/cases]
          (testing (str case-key " " (:doc opts))
            (is (= (get @oracle/expected-rows case-key)
                   (oracle/do-with-case-clock case-key #(vec (oracle/expanded-rows case-key)))))))))))

(deftest ^:parallel by-date-not-by-position-test
  (testing "c5: with March excluded, April has no previous period (row position would give February)"
    (let [april (some #(when (= (:bucket %) "2017-04-01") %) (:c5 @oracle/expected-rows))]
      (is (=? {:periods [{:sum-earlier nil, :sum-change nil, :sum-pct nil, :count-earlier 0, :count-pct nil}]}
              april))))
  (testing "c4: earlier years without data are empty"
    (is (= [[false true true] [false false true] [false false false]]
           (for [row (:c4 @oracle/expected-rows)]
             (mapv (comp nil? :sum-earlier) (:periods row)))))))
