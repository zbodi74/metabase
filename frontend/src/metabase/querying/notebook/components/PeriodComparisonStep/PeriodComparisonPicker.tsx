// Prototype of #54699: popover for adding or editing one period comparison.
import { useMemo, useState } from "react";
import { t } from "ttag";

import {
  Button,
  Checkbox,
  Flex,
  Group,
  Icon,
  NumberInput,
  Select,
  Stack,
  Text,
} from "metabase/ui";
import * as Lib from "metabase-lib";

const OUTPUTS: { value: Lib.PeriodComparisonOutput; label: () => string }[] = [
  { value: "earlier-value", label: () => t`Earlier value` },
  { value: "change", label: () => t`Change` },
  { value: "percent-change", label: () => t`% change` },
];

type Offset = Pick<Lib.EarlierPeriod, "n" | "unit">;

// The "Compare to" choices. Each one is a single earlier period; several can be
// ticked at once, e.g. the previous day and the same day last year.
type Choice = {
  unit: Lib.PeriodComparisonUnit;
  // a fixed n (1), or a user-editable n of at least 2
  editable: boolean;
};

const CHOICES: Choice[] = [
  { unit: "range", editable: false },
  { unit: "period", editable: false },
  { unit: "period", editable: true },
  { unit: "year", editable: false },
  { unit: "year", editable: true },
];

const sameOffset = (a: Offset, b: Offset) => a.n === b.n && a.unit === b.unit;

// The offset a choice stands for in `offsets`, if it is ticked
function choiceOffset(choice: Choice, offsets: Offset[]) {
  return offsets.find(
    (o) => o.unit === choice.unit && (choice.editable ? o.n >= 2 : o.n === 1),
  );
}

function range(from: number, to: number) {
  return Array.from({ length: to - from + 1 }, (_, i) => from + i);
}

function sortOffsets(offsets: Offset[]) {
  const rank = (o: Offset) =>
    o.unit === "range" ? 0 : o.unit === "period" ? 1 : 2;
  return [...offsets].sort((a, b) => rank(a) - rank(b) || a.n - b.n);
}

interface PeriodComparisonPickerProps {
  query: Lib.Query;
  stageIndex: number;
  comparison: Lib.PeriodComparison | undefined;
  onSubmit: (parts: Lib.PeriodComparisonParts) => void;
}

export function PeriodComparisonPicker({
  query,
  stageIndex,
  comparison,
  onSubmit,
}: PeriodComparisonPickerProps) {
  const anchors = useMemo(
    () => Lib.periodComparisonAnchors(query, stageIndex),
    [query, stageIndex],
  );
  const aggregations = useMemo(
    () => Lib.aggregations(query, stageIndex),
    [query, stageIndex],
  );
  const periodsLeft = Lib.periodComparisonPeriodsLeft(
    query,
    stageIndex,
    comparison?.name ?? null,
  );

  // null: a summary without a date grouping, compared with its date filter's range
  const [anchor, setAnchor] = useState<Lib.BreakoutClause | null>(
    comparison ? comparison.anchor : (anchors[0] ?? null),
  );
  const [offsets, setOffsets] = useState<Offset[]>(
    comparison?.offsets.map(({ n, unit }) => ({ n, unit })) ?? [
      anchor ? { n: 1, unit: "year" } : { n: 1, unit: "range" },
    ],
  );
  const [outputs, setOutputs] = useState<Lib.PeriodComparisonOutput[]>(
    comparison?.outputs ?? ["earlier-value", "percent-change"],
  );
  const [selectedAggregations, setSelectedAggregations] = useState<
    Lib.AggregationClause[] | null
  >(comparison?.aggregations ?? null);

  const grain = useMemo(() => {
    const bucket = anchor ? Lib.temporalBucket(anchor) : null;
    return bucket
      ? Lib.displayInfo(query, stageIndex, bucket).shortName
      : undefined;
  }, [query, stageIndex, anchor]);
  // at year grain, "same year last year" is the previous year; without a date
  // grouping there are no rows' periods to step back from
  const choices = CHOICES.filter(
    (c) =>
      !(grain === "year" && c.unit === "year") &&
      !(anchor == null && c.unit === "period"),
  );

  const [amounts, setAmounts] = useState<
    Record<Lib.PeriodComparisonUnit, number>
  >(() => ({
    range: 2,
    period: choiceOffset(CHOICES[2], offsets)?.n ?? 2,
    year: choiceOffset(CHOICES[4], offsets)?.n ?? 2,
  }));

  const label = (o: Offset[]) =>
    Lib.periodComparisonChoiceLabel(query, stageIndex, anchor, o);
  // "2 years ago" without its number, for the text after the number input
  const suffix = (o: Offset) =>
    label([o])
      .replace(new RegExp(`^\\s*${o.n}\\s*`), "")
      .trim();
  const capitalized = (s: string) => s.charAt(0).toUpperCase() + s.slice(1);

  const offsetFor = (choice: Choice): Offset => ({
    unit: choice.unit,
    n: choice.editable ? amounts[choice.unit] : 1,
  });

  const toggleChoice = (choice: Choice) => {
    const current = choiceOffset(choice, offsets);
    setOffsets(
      current
        ? offsets.filter((o) => o !== current)
        : sortOffsets([...offsets, offsetFor(choice)]),
    );
  };

  const changeAmount = (choice: Choice, n: number) => {
    setAmounts({ ...amounts, [choice.unit]: n });
    const current = choiceOffset(choice, offsets);
    if (current) {
      const next = { unit: choice.unit, n };
      setOffsets(
        sortOffsets([
          ...offsets.filter((o) => o !== current && !sameOffset(o, next)),
          next,
        ]),
      );
    }
  };

  // periods ticked beyond what the choices show, e.g. a third year
  const extraOffsets = offsets.filter(
    (o) => !choices.some((c) => choiceOffset(c, offsets) === o),
  );

  const isAggregationSelected = (aggregation: Lib.AggregationClause) =>
    selectedAggregations == null || selectedAggregations.includes(aggregation);

  const toggleAggregation = (aggregation: Lib.AggregationClause) => {
    const current = selectedAggregations ?? aggregations;
    const next = current.includes(aggregation)
      ? current.filter((a) => a !== aggregation)
      : aggregations.filter((a) => a === aggregation || current.includes(a));
    setSelectedAggregations(next.length === aggregations.length ? null : next);
  };

  const toggleOutput = (output: Lib.PeriodComparisonOutput) =>
    setOutputs((current) =>
      current.includes(output)
        ? current.filter((o) => o !== output)
        : [...current, output],
    );

  const addAnotherPeriod = () => {
    const unit: Lib.PeriodComparisonUnit = grain === "year" ? "period" : "year";
    const taken = new Set(
      offsets.filter((o) => o.unit === unit).map((o) => o.n),
    );
    const n = range(1, 99).find((n) => !taken.has(n)) ?? 1;
    setOffsets(sortOffsets([...offsets, { n, unit }]));
  };

  const parts: Lib.PeriodComparisonParts = {
    anchor,
    offsets,
    outputs,
    aggregations: selectedAggregations,
  };
  const tooManyPeriods = offsets.length > periodsLeft;
  const isValid =
    (anchor != null || offsets.every((o) => o.unit !== "period")) &&
    offsets.length > 0 &&
    !tooManyPeriods &&
    outputs.length > 0 &&
    (selectedAggregations == null || selectedAggregations.length > 0);

  const numberInput = (
    value: number,
    max: number,
    onChange: (n: number) => void,
  ) => (
    <NumberInput
      size="sm"
      w="4rem"
      min={2}
      max={max}
      value={value}
      onChange={(v) => {
        const n = Math.max(2, Math.min(max, Number(v) || 2));
        onChange(n);
      }}
      onClick={(e) => e.stopPropagation()}
    />
  );

  return (
    <Stack p="md" gap="md" w="24rem" data-testid="period-comparison-picker">
      {anchors.length > 1 && (
        <Select
          label={t`Based on`}
          data={anchors.map((a, i) => ({
            value: String(i),
            label: Lib.displayInfo(query, stageIndex, a).longDisplayName,
          }))}
          value={String(Math.max(0, anchor ? anchors.indexOf(anchor) : 0))}
          onChange={(value) => value != null && setAnchor(anchors[+value])}
        />
      )}

      <Stack gap="sm" data-testid="period-comparison-choices">
        <Text fw="bold" size="sm">{t`Compare to`}</Text>
        {choices.map((choice) => {
          const ticked = choiceOffset(choice, offsets);
          const atCap = !ticked && offsets.length >= periodsLeft;
          const offset = offsetFor(choice);
          if (!choice.editable) {
            return (
              <Stack key={`${choice.unit}-fixed`} gap={2}>
                <Checkbox
                  checked={ticked != null}
                  disabled={atCap}
                  label={capitalized(label([offset]))}
                  onChange={() => toggleChoice(choice)}
                />
                {choice.unit === "range" && (
                  <Text size="xs" c="text-secondary" pl="1.75rem">
                    {anchor
                      ? t`The range before the date filter's, e.g. Last 30 days → the 30 days before. Without a date filter: the previous row's period.`
                      : t`The range before the date filter's, e.g. Last 30 days → the 30 days before.`}
                  </Text>
                )}
              </Stack>
            );
          }
          // "[ ] [2] years ago": the number is part of the label
          return (
            <Group
              key={`${choice.unit}-editable`}
              gap="xs"
              wrap="nowrap"
              data-testid={`period-comparison-choice-${choice.unit}-n`}
            >
              <Checkbox
                checked={ticked != null}
                disabled={atCap}
                aria-label={label([offset])}
                onChange={() => toggleChoice(choice)}
              />
              {numberInput(amounts[choice.unit], 99, (n) =>
                changeAmount(choice, Math.max(2, n)),
              )}
              <Text
                size="md"
                c={atCap ? "text-disabled" : undefined}
                style={{ cursor: atCap ? "default" : "pointer" }}
                onClick={() => !atCap && toggleChoice(choice)}
              >
                {suffix(offset)}
              </Text>
            </Group>
          );
        })}
      </Stack>

      {extraOffsets.length > 0 && (
        <Flex gap="xs" wrap="wrap" data-testid="period-comparison-periods">
          {extraOffsets.map((o) => (
            <Button
              key={`${o.unit}-${o.n}`}
              size="compact-sm"
              variant="default"
              rightSection={<Icon name="close" size={10} />}
              onClick={() => setOffsets(offsets.filter((x) => x !== o))}
            >
              {label([o])}
            </Button>
          ))}
        </Flex>
      )}
      <Button
        variant="subtle"
        size="compact-sm"
        justify="flex-start"
        leftSection={<Icon name="add" />}
        disabled={offsets.length >= periodsLeft}
        title={
          offsets.length >= periodsLeft
            ? t`Up to 3 earlier periods per question`
            : undefined
        }
        onClick={addAnotherPeriod}
      >
        {t`Add another earlier period`}
      </Button>

      <Stack gap="xs">
        <Text fw="bold" size="sm">{t`Show`}</Text>
        <Group gap="md">
          {OUTPUTS.map(({ value, label }) => (
            <Checkbox
              key={value}
              label={label()}
              checked={outputs.includes(value)}
              onChange={() => toggleOutput(value)}
            />
          ))}
        </Group>
      </Stack>

      {aggregations.length > 1 && (
        <Stack gap="xs">
          <Text fw="bold" size="sm">{t`Metrics`}</Text>
          {aggregations.map((aggregation, i) => (
            <Checkbox
              key={i}
              label={
                Lib.displayInfo(query, stageIndex, aggregation).displayName
              }
              checked={isAggregationSelected(aggregation)}
              onChange={() => toggleAggregation(aggregation)}
            />
          ))}
        </Stack>
      )}

      {comparison && comparison.problems.length > 0 && (
        <Text c="feedback-warning" size="sm">
          {comparison.problems.join(" ")}
        </Text>
      )}
      {tooManyPeriods && (
        <Text c="feedback-negative" size="sm">
          {t`Up to 3 earlier periods per question`}
        </Text>
      )}

      <Stack gap="xs" align="stretch">
        <Text
          c="text-secondary"
          size="sm"
          data-testid="period-comparison-summary"
        >
          {isValid ? Lib.periodComparisonLabel(query, stageIndex, parts) : ""}
        </Text>
        <Button
          variant="filled"
          disabled={!isValid}
          onClick={() => onSubmit(parts)}
        >
          {comparison ? t`Update` : t`Add comparison`}
        </Button>
      </Stack>
    </Stack>
  );
}
