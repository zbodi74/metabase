/* eslint-disable @typescript-eslint/no-unsafe-call, @typescript-eslint/no-unsafe-return -- FIXME: any-typed values */
// Prototype of #54699: "Compare to an earlier period" on a summarized stage.
import * as ML from "cljs/metabase.lib.js";

import type { AggregationClause, BreakoutClause, Query } from "./types";

export type PeriodComparisonUnit = "period" | "year";
export type PeriodComparisonOutput =
  | "earlier-value"
  | "change"
  | "percent-change";

export type EarlierPeriod = {
  n: number;
  unit: PeriodComparisonUnit;
  /** assigned by lib, stable per period */
  name?: string;
};

export type PeriodComparisonParts = {
  anchor: BreakoutClause;
  offsets: EarlierPeriod[];
  outputs: PeriodComparisonOutput[];
  toDate?: boolean;
  /** null = every comparable aggregation, including ones added later */
  aggregations: AggregationClause[] | null;
};

export type PeriodComparison = Omit<PeriodComparisonParts, "anchor"> & {
  name: string;
  /** null when the anchor breakout is gone */
  anchor: BreakoutClause | null;
  offsets: Required<EarlierPeriod>[];
  label: string;
  problems: string[];
};

export function periodComparisons(
  query: Query,
  stageIndex: number,
): PeriodComparison[] {
  return ML.period_comparisons(query, stageIndex);
}

export function periodComparisonAnchors(
  query: Query,
  stageIndex: number,
): BreakoutClause[] {
  return ML.period_comparison_anchors(query, stageIndex);
}

export function canAddPeriodComparison(
  query: Query,
  stageIndex: number,
): boolean {
  return ML.can_add_period_comparison(query, stageIndex);
}

/** How many earlier periods the comparison (or a new one, when null) may have. */
export function periodComparisonPeriodsLeft(
  query: Query,
  stageIndex: number,
  comparisonName: string | null,
): number {
  return ML.period_comparison_periods_left(query, stageIndex, comparisonName);
}

export function periodComparisonLabel(
  query: Query,
  stageIndex: number,
  parts: PeriodComparisonParts,
): string {
  return ML.period_comparison_label(query, stageIndex, parts);
}

export function addPeriodComparison(
  query: Query,
  stageIndex: number,
  parts: PeriodComparisonParts,
): Query {
  return ML.add_period_comparison(query, stageIndex, parts);
}

export function updatePeriodComparison(
  query: Query,
  stageIndex: number,
  comparisonName: string,
  parts: PeriodComparisonParts,
): Query {
  return ML.update_period_comparison(query, stageIndex, comparisonName, parts);
}

export function removePeriodComparison(
  query: Query,
  stageIndex: number,
  comparisonName: string,
): Query {
  return ML.remove_period_comparison(query, stageIndex, comparisonName);
}

/** e.g. "same month last year", "each of the last 3 years", at the anchor's grain */
export function periodComparisonOffsetsLabel(
  anchor: BreakoutClause,
  offsets: EarlierPeriod[],
): string {
  return ML.period_comparison_offsets_label(anchor, offsets);
}
