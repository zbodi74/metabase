// Prototype of #54699: the "Compare to" row of the Summarize step.
import { t } from "ttag";

import { Box, Flex } from "metabase/ui";
import * as Lib from "metabase-lib";

import type { NotebookStepProps } from "../../types";
import { ClauseStep } from "../ClauseStep";

import { PeriodComparisonPicker } from "./PeriodComparisonPicker";

export function hasPeriodComparisonRow(query: Lib.Query, stageIndex: number) {
  // a date grouping to compare by, or a summary without groupings (a KPI),
  // compared with its date filter's range
  return (
    Lib.periodComparisonAnchors(query, stageIndex).length > 0 ||
    Lib.periodComparisons(query, stageIndex).length > 0 ||
    Lib.canAddPeriodComparison(query, stageIndex)
  );
}

export function PeriodComparisonStep({
  query,
  step,
  color,
  readOnly,
  updateQuery,
}: NotebookStepProps) {
  const { stageIndex } = step;
  const comparisons = Lib.periodComparisons(query, stageIndex);
  const canAdd = Lib.canAddPeriodComparison(query, stageIndex);

  if (!hasPeriodComparisonRow(query, stageIndex)) {
    return null;
  }

  return (
    <Flex align="center" gap="sm" data-testid="period-comparison-row">
      <Box c={color} fw="bold" style={{ whiteSpace: "nowrap" }}>
        {t`Compare to`}
      </Box>
      <Box flex="1 1 auto">
        <ClauseStep
          items={comparisons}
          color={color}
          readOnly={readOnly}
          initialAddText={t`Compare to an earlier period`}
          hasAddButton={!readOnly && canAdd}
          renderName={(comparison) =>
            comparison.problems.length > 0
              ? `${comparison.label} ⚠`
              : comparison.label
          }
          renderPopover={({ item: comparison, onClose }) =>
            readOnly ? null : (
              <PeriodComparisonPicker
                query={query}
                stageIndex={stageIndex}
                comparison={comparison}
                onSubmit={(parts) => {
                  updateQuery(
                    comparison
                      ? Lib.updatePeriodComparison(
                          query,
                          stageIndex,
                          comparison.name,
                          parts,
                        )
                      : Lib.addPeriodComparison(query, stageIndex, parts),
                  );
                  onClose();
                }}
              />
            )
          }
          onRemove={(comparison) =>
            updateQuery(
              Lib.removePeriodComparison(query, stageIndex, comparison.name),
            )
          }
          onReorder={() => {}}
          data-testid="period-comparison-step"
        />
      </Box>
    </Flex>
  );
}
