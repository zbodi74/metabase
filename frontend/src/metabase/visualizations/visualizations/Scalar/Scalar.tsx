/* eslint-disable @typescript-eslint/no-unsafe-assignment, @typescript-eslint/no-unsafe-return -- FIXME: any-typed values */
import { useRef } from "react";
import _ from "underscore";

import DashboardS from "metabase/css/dashboard.module.css";
import { Box, Stack, Text, Tooltip } from "metabase/ui";
import { useIsTruncated } from "metabase/ui/hooks/use-is-truncated";
import {
  ScalarCardShell,
  useScalarCardShell,
} from "metabase/visualizations/components/ScalarValue/ScalarCardShell";
import { ScalarDescription } from "metabase/visualizations/components/ScalarValue/ScalarDescription";
import { ScalarLabel } from "metabase/visualizations/components/ScalarValue/ScalarLabel";
import { ScalarValue } from "metabase/visualizations/components/ScalarValue/ScalarValue";
import { getScalarValueFontSize } from "metabase/visualizations/components/ScalarValue/sizing";
import { TransformedVisualization } from "metabase/visualizations/components/TransformedVisualization";
import {
  compactifyValue,
  getColor,
  getTooltipContent,
} from "metabase/visualizations/lib/scalar_utils";
import type {
  VisualizationPassThroughProps,
  VisualizationProps,
} from "metabase/visualizations/types";
import { BarChart } from "metabase/visualizations/visualizations/BarChart";
import {
  type ComputedVisualizationSettings,
  segmentIsValid,
} from "metabase/viz-core";
import { isString } from "metabase-lib/v1/types/utils/isa";
import type { DatasetColumn, RowValue } from "metabase-types/api";

import { ScalarValueContainer } from "./ScalarValueContainer";
import { SCALAR_CHART_DEFINITION } from "./definition";
import { scalarToBarTransform } from "./scalars-bar-transform";

// convert legacy `scalar.*` visualization settings to format options
function legacyScalarSettingsToFormatOptions(
  settings: ComputedVisualizationSettings,
) {
  return _.chain(settings)
    .pairs()
    .filter(([key, value]) => key.startsWith("scalar.") && value !== undefined)
    .map(([key, value]) => [key.replace(/^scalar\./, ""), value])
    .object()
    .value();
}

// Scalar visualization shows a single number; multiseries is transformed to a bar chart
function ScalarComponent(
  props: VisualizationProps & VisualizationPassThroughProps,
) {
  const scalarRef = useRef<HTMLDivElement>(null);
  const { isTruncated: isValueTruncated, ref: valueRef } =
    useIsTruncated<HTMLHeadingElement>({ ignoreHeightTruncation: true });

  const {
    series: [
      {
        data: { cols, rows },
      },
    ],
    settings,
    visualizationIsClickable,
    onVisualizationClick,
    rawSeries,
    actionButtons,
  } = props;

  const label = settings["scalar.label"];
  const sublabel = settings["scalar.sublabel"];
  const isMetricsViewer = label !== undefined;

  const { tier, availableWidth, titleElement, description } =
    useScalarCardShell(props, {
      hideTitle: isMetricsViewer,
    });
  const descriptionFooter =
    tier.size === 100 && description ? (
      <ScalarDescription description={description} />
    ) : null;

  if (rawSeries.length > 1) {
    return (
      <TransformedVisualization
        transformSeries={scalarToBarTransform}
        originalProps={props}
        VisualizationComponent={BarChart}
      />
    );
  }

  // clamp the -1 of a missing "scalar.field" to the first column
  const columnIndex = Math.max(
    0,
    cols.findIndex((col) => col.name === settings["scalar.field"]),
  );
  const value = rows[0] && rows[0][columnIndex];
  const column = cols[columnIndex];

  const formatOptions = {
    ...legacyScalarSettingsToFormatOptions(settings),
    ...settings.column?.(column),
    jsx: true,
  };

  const segments = settings["scalar.segments"]?.filter((segment) =>
    segmentIsValid(segment, { allowOpenEnded: true }),
  );

  const color = getColor(value, segments);
  const tooltipContent = getTooltipContent(segments);

  const { displayValue, fullScalarValue } = compactifyValue(
    value,
    availableWidth,
    tier.valueFontSize,
    formatOptions,
  );
  const fontSize = isString(column)
    ? getScalarValueFontSize(displayValue, availableWidth, tier.valueFontSize)
    : tier.valueFontSize;

  const isClickable = onVisualizationClick != null && !isMetricsViewer;

  const handleClick = () => {
    const element = scalarRef.current;
    if (element == null) {
      return;
    }

    const clickData = {
      value,
      column,
      data: rows[0]?.map((value, index) => ({ value, col: cols[index] })),
      settings,
      element,
    };

    if (onVisualizationClick && visualizationIsClickable(clickData)) {
      onVisualizationClick(clickData);
    }
  };

  // Prototype of #54699: "▲ 8.3% vs previous 30 days" for each % change column
  // a period comparison adds after the value's column
  const comparisonLines = getPeriodComparisonLines(cols, rows[0], column);

  const showsFullValueTooltip =
    fullScalarValue !== displayValue || isValueTruncated;

  return (
    <ScalarCardShell
      tier={tier}
      actionButtons={actionButtons}
      footer={descriptionFooter}
    >
      <Box maw="100%">
        <ScalarValueContainer
          className={DashboardS.fullscreenNormalText}
          tooltip={fullScalarValue}
          alwaysShowTooltip={showsFullValueTooltip}
          isClickable={isClickable}
        >
          <Tooltip
            label={tooltipContent}
            position="bottom"
            px="0.375rem"
            py="xxs"
            disabled={!tooltipContent}
          >
            <Stack onClick={handleClick} ref={scalarRef} align="center" gap={0}>
              <ScalarValue
                ref={valueRef}
                color={color}
                disableHover={isMetricsViewer}
                fontSize={fontSize}
                // Unjustified type cast. FIXME
                value={displayValue as string}
              />
              {label && (
                <Text fz={14} lh="1rem" c="text-primary" mt="lg" ta="center">
                  {label}
                </Text>
              )}
              {sublabel && (
                <Text fz={12} lh="1rem" c="text-secondary" mt="xxs" ta="center">
                  {sublabel}
                </Text>
              )}
              {comparisonLines.map(({ key, text, tone }) => (
                <Text
                  key={key}
                  fz={14}
                  lh="1.25rem"
                  mt="xs"
                  ta="center"
                  c={tone}
                  data-testid="scalar-period-comparison"
                >
                  {text}
                </Text>
              ))}
            </Stack>
          </Tooltip>
        </ScalarValueContainer>
      </Box>
      {titleElement && (
        <ScalarLabel description={descriptionFooter ? null : description}>
          {titleElement}
        </ScalarLabel>
      )}
    </ScalarCardShell>
  );
}

type ComparisonLine = {
  key: string;
  text: string;
  tone: "feedback-positive" | "feedback-negative" | "text-secondary";
};

function getPeriodComparisonLines(
  cols: DatasetColumn[],
  row: RowValue[] | undefined,
  column: DatasetColumn | undefined,
): ComparisonLine[] {
  if (!row || !column) {
    return [];
  }
  return cols.flatMap((col, index) => {
    const suffix = col.name.slice(column.name.length);
    if (
      !col.name.startsWith(column.name) ||
      !/^__cmp\d+_e\d+_pct$/.test(suffix)
    ) {
      return [];
    }
    const pct = row[index];
    const vs = col.display_name.split(" % change vs ").pop() ?? "";
    if (typeof pct !== "number") {
      return [{ key: col.name, text: `— vs ${vs}`, tone: "text-secondary" }];
    }
    const arrow = pct > 0 ? "▲" : pct < 0 ? "▼" : "";
    const amount = `${Math.abs(pct * 100).toFixed(1)}%`;
    return [
      {
        key: col.name,
        text: `${arrow} ${amount} vs ${vs}`.trim(),
        tone: pct > 0 ? "feedback-positive" : pct < 0 ? "feedback-negative" : "text-secondary",
      },
    ];
  });
}

export const Scalar = Object.assign(ScalarComponent, SCALAR_CHART_DEFINITION);
