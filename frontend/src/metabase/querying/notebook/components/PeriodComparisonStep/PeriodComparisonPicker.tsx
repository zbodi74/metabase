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
  Radio,
  Select,
  Stack,
  Text,
} from "metabase/ui";
import * as Lib from "metabase-lib";

type Mode =
  | "previous"
  | "last-year"
  | "periods-ago"
  | "years-ago"
  | "last-n-years"
  | "custom";

const OUTPUTS: { value: Lib.PeriodComparisonOutput; label: () => string }[] = [
  { value: "earlier-value", label: () => t`Earlier value` },
  { value: "change", label: () => t`Change` },
  { value: "percent-change", label: () => t`% change` },
];

type Offset = Pick<Lib.EarlierPeriod, "n" | "unit">;

function range(from: number, to: number) {
  return Array.from({ length: to - from + 1 }, (_, i) => from + i);
}

function modeOf(offsets: Offset[]): Mode {
  if (offsets.length === 1) {
    const [{ n, unit }] = offsets;
    if (unit === "period") {
      return n === 1 ? "previous" : "periods-ago";
    }
    return n === 1 ? "last-year" : "years-ago";
  }
  const ns = offsets.map((o) => o.n).sort((a, b) => a - b);
  const consecutive = ns.every((n, i) => n === i + 1);
  return consecutive && offsets[0].unit === "year" ? "last-n-years" : "custom";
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

  const [anchor, setAnchor] = useState<Lib.BreakoutClause>(
    comparison?.anchor ?? anchors[0],
  );
  const [offsets, setOffsets] = useState<Offset[]>(
    comparison?.offsets.map(({ n, unit }) => ({ n, unit })) ?? [
      { n: 1, unit: "year" },
    ],
  );
  const [outputs, setOutputs] = useState<Lib.PeriodComparisonOutput[]>(
    comparison?.outputs ?? ["earlier-value", "percent-change"],
  );
  const [selectedAggregations, setSelectedAggregations] = useState<
    Lib.AggregationClause[] | null
  >(comparison?.aggregations ?? null);

  const mode = modeOf(offsets);
  const [periodsAgo, setPeriodsAgo] = useState(
    mode === "periods-ago" ? offsets[0].n : 3,
  );
  const [yearsAgo, setYearsAgo] = useState(
    mode === "years-ago" ? offsets[0].n : 2,
  );
  const [lastNYears, setLastNYears] = useState(
    mode === "last-n-years" ? offsets.length : Math.min(3, periodsLeft),
  );

  const label = (o: Offset[]) =>
    anchor ? Lib.periodComparisonOffsetsLabel(anchor, o) : "";
  const capitalized = (s: string) => s.charAt(0).toUpperCase() + s.slice(1);

  const offsetsFor = (m: Mode, n?: number): Offset[] => {
    switch (m) {
      case "previous":
        return [{ n: 1, unit: "period" }];
      case "last-year":
        return [{ n: 1, unit: "year" }];
      case "periods-ago":
        return [{ n: n ?? periodsAgo, unit: "period" }];
      case "years-ago":
        return [{ n: n ?? yearsAgo, unit: "year" }];
      case "last-n-years":
        return range(1, n ?? lastNYears).map((n) => ({ n, unit: "year" }));
      default:
        return offsets;
    }
  };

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
    const unit = offsets[0]?.unit ?? "year";
    const taken = new Set(offsets.map((o) => o.n));
    const n = range(1, 99).find((n) => !taken.has(n)) ?? 1;
    setOffsets([...offsets, { n, unit }].sort((a, b) => a.n - b.n));
  };

  const parts: Lib.PeriodComparisonParts = {
    anchor,
    offsets,
    outputs,
    aggregations: selectedAggregations,
  };
  const tooManyPeriods = offsets.length > periodsLeft;
  const isValid =
    anchor != null &&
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
      size="xs"
      w="4rem"
      min={1}
      max={max}
      value={value}
      onChange={(v) => {
        const n = Math.max(1, Math.min(max, Number(v) || 1));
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
          value={String(Math.max(0, anchors.indexOf(anchor)))}
          onChange={(value) => value != null && setAnchor(anchors[+value])}
        />
      )}

      <Radio.Group
        label={t`Compare to`}
        value={mode}
        // Radio.Group values are the Mode strings rendered below
        onChange={(value) => setOffsets(offsetsFor(value as Mode))}
      >
        <Stack gap="sm" mt="xs">
          <Radio
            value="previous"
            label={capitalized(label(offsetsFor("previous")))}
          />
          <Radio
            value="last-year"
            label={capitalized(label(offsetsFor("last-year")))}
          />
          <Group gap="xs" wrap="nowrap">
            <Radio
              value="periods-ago"
              label={capitalized(label(offsetsFor("periods-ago")))}
            />
            {numberInput(periodsAgo, 99, (n) => {
              setPeriodsAgo(n);
              setOffsets(offsetsFor("periods-ago", n));
            })}
          </Group>
          <Group gap="xs" wrap="nowrap">
            <Radio
              value="years-ago"
              label={capitalized(label(offsetsFor("years-ago")))}
            />
            {numberInput(yearsAgo, 99, (n) => {
              setYearsAgo(n);
              setOffsets(offsetsFor("years-ago", n));
            })}
          </Group>
          <Group gap="xs" wrap="nowrap">
            <Radio
              value="last-n-years"
              disabled={periodsLeft < 2}
              label={capitalized(label(offsetsFor("last-n-years")))}
            />
            {periodsLeft >= 2 &&
              numberInput(lastNYears, periodsLeft, (n) => {
                setLastNYears(n);
                setOffsets(offsetsFor("last-n-years", n));
              })}
          </Group>
          {mode === "custom" && (
            <Radio value="custom" label={capitalized(label(offsets))} />
          )}
        </Stack>
      </Radio.Group>

      {offsets.length > 1 && (
        <Flex gap="xs" wrap="wrap" data-testid="period-comparison-periods">
          {offsets.map((o) => (
            <Button
              key={o.n}
              size="compact-xs"
              variant="default"
              rightSection={<Icon name="close" size={10} />}
              onClick={() => setOffsets(offsets.filter((x) => x.n !== o.n))}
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
        <Text c="warning" size="sm">
          {comparison.problems.join(" ")}
        </Text>
      )}
      {tooManyPeriods && (
        <Text c="error" size="sm">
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
