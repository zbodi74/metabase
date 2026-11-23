// Prototype of #54699: the values of a dashboard "Compare to" (`period-comparison`) parameter.
// The backend maps each value to the earlier periods of the query's `period-comparisons`.
import { t } from "ttag";

export type PeriodComparisonChoice =
  | "previous-period"
  | "same-period-last-year"
  | "previous-period-and-last-year"
  | "none";

export function getPeriodComparisonChoices(): {
  value: PeriodComparisonChoice;
  label: string;
}[] {
  return [
    { value: "previous-period", label: t`Previous period` },
    { value: "same-period-last-year", label: t`Same period last year` },
    {
      value: "previous-period-and-last-year",
      label: t`Previous period and last year`,
    },
    { value: "none", label: t`None` },
  ];
}

export function isPeriodComparisonChoice(
  value: unknown,
): value is PeriodComparisonChoice {
  return getPeriodComparisonChoices().some((choice) => choice.value === value);
}

export function getPeriodComparisonChoiceLabel(value: unknown) {
  const choice = getPeriodComparisonChoices().find(
    (choice) => choice.value === value,
  );
  return choice?.label ?? null;
}
