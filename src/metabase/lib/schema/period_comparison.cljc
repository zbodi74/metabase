(ns metabase.lib.schema.period-comparison
  "Malli schema for the `:period-comparisons` stage clause: compare each aggregation of a stage with the same
  aggregation over one or more earlier periods (prototype of #54699).

  No grain is stored. The earlier periods are relative to the effective temporal unit of the `:anchor` breakout at run
  time, so `{:n 1, :unit :period}` is the previous month at month grain and the previous quarter at quarter grain."
  (:require
   [metabase.lib.schema.common :as common]
   [metabase.util.malli.registry :as mr]))

(mr/def ::unit
  "`:period` is one bucket of the anchor's grain; `:year` is a calendar year whatever the grain; `:range` is the length
  of the range the stage's date filter puts the compared column in, as it is at run time (after dashboard parameters
  are applied). Without a bounded date filter a `:range` step falls back to a `:period` step."
  [:enum {:decode/normalize common/normalize-keyword} :period :year :range])

(mr/def ::output
  [:enum {:decode/normalize common/normalize-keyword} :earlier-value :change :percent-change])

(mr/def ::earlier-period
  [:map
   {:closed true, :decode/normalize common/normalize-map}
   ;; short and stable, unique within a comparison: "e1", "e2". Result column names are built from it.
   [:name ::common/non-blank-string]
   [:n    [:int {:min 1}]]
   [:unit [:ref ::unit]]])

(defn- distinct-by? [f xs]
  (= (count xs)
     (count (into #{} (map f) xs))))

(mr/def ::offsets
  [:and
   [:sequential {:min 1, :max 3} [:ref ::earlier-period]]
   [:fn
    {:error/message "Earlier periods in a period comparison must have distinct :name values"}
    (partial distinct-by? :name)]
   ;; units can be mixed, e.g. the previous month and the same month last year
   [:fn
    {:error/message "Earlier periods in a period comparison must have distinct :n and :unit pairs"}
    (partial distinct-by? (juxt :n :unit))]])

(mr/def ::period-comparison
  [:map
   {:closed true, :decode/normalize common/normalize-map}
   [:lib/type       [:= {:decode/normalize common/normalize-keyword} :mbql/period-comparison]]
   [:lib/uuid       ::common/uuid]
   ;; short and stable, unique within a stage: "cmp1", "cmp2". Result column names are built from it.
   [:name           ::common/non-blank-string]
   ;; `:lib/uuid` of a breakout in the same stage. Absent for a comparison of a stage without a date breakout (a KPI):
   ;; it then compares with the range of the stage's date filter, so its periods can only be `:range` and `:year`.
   [:anchor         {:optional true} ::common/uuid]
   [:offsets        [:ref ::offsets]]
   ;; accepted but not used at month, quarter and year grain
   [:align          {:optional true} [:enum {:decode/normalize common/normalize-keyword}
                                      :same-dates :same-weekdays :same-week-number]]
   [:week-numbering {:optional true} [:enum {:decode/normalize common/normalize-keyword} :instance :iso]]
   ;; deliberately no `:default`: normalization would then store it on every query
   [:to-date        {:optional true} :boolean]
   ;; set by a dashboard "Compare to" filter set to None: the columns stay, empty
   [:disabled       {:optional true} :boolean]
   [:outputs        [:and
                     [:sequential {:min 1} [:ref ::output]]
                     [:fn
                      {:error/message "Period comparison :outputs must be distinct"}
                      (partial distinct-by? identity)]]]
   ;; `:lib/uuid`s of aggregations in the same stage. Absent = every aggregation except window aggregations.
   [:aggregations   {:optional true} [:sequential {:min 1} ::common/uuid]]])

(mr/def ::period-comparisons
  [:and
   [:sequential {:min 1} [:ref ::period-comparison]]
   [:fn
    {:error/message "Period comparisons in a stage must have distinct :name values"}
    (partial distinct-by? :name)]])
