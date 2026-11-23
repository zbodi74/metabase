// Prototype of #54699: the dropdown of a dashboard "Compare to" (`period-comparison`) parameter,
// modelled on TemporalUnitWidget.
import {
  type PeriodComparisonChoice,
  getPeriodComparisonChoices,
} from "metabase/parameters/utils/period-comparison";
import { Box, DefaultSelectItem } from "metabase/ui";

interface PeriodComparisonWidgetProps {
  value: unknown;
  setValue: (value: PeriodComparisonChoice) => void;
  onClose: () => void;
}

export function PeriodComparisonWidget({
  value,
  setValue,
  onClose,
}: PeriodComparisonWidgetProps) {
  const selected = Array.isArray(value) ? value[0] : value;

  return (
    <Box p="sm" miw={220}>
      {getPeriodComparisonChoices().map((choice) => (
        <DefaultSelectItem
          key={choice.value}
          value={choice.value}
          label={choice.label}
          selected={choice.value === selected}
          onClick={() => {
            setValue(choice.value);
            onClose();
          }}
          role="option"
        />
      ))}
    </Box>
  );
}
