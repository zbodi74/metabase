import _ from "underscore";

import { FIELD_FILTER_PARAMETER_TYPES } from "metabase-lib/v1/parameters/constants";
import type { Parameter, ParameterType } from "metabase-types/api";

export function getParameterType(parameter: Parameter | string) {
  return typeof parameter === "string"
    ? splitType(parameter)[0]
    : parameter.sectionId || splitType(parameter)[0];
}

export function getParameterSubType(parameter: Parameter | string) {
  const [, subtype] = splitType(parameter);
  return subtype;
}

function splitType(parameterOrType: Parameter | string) {
  const parameterType = _.isString(parameterOrType)
    ? parameterOrType
    : parameterOrType?.type || "";

  return parameterType.split("/");
}

export function isIdParameter(parameter: Parameter | string) {
  const type = getParameterType(parameter);
  return type === "id";
}

export function isDateParameter(parameter: Parameter | string) {
  const type = getParameterType(parameter);
  return type === "date";
}

export function isNumberParameter(parameter: Parameter) {
  const type = getParameterType(parameter);
  return type === "number";
}

export function isStringParameter(parameter: Parameter) {
  const type = getParameterType(parameter);
  return type === "string";
}

export function isFilterParameter(parameter: Parameter) {
  return (
    !isTemporalUnitParameter(parameter) &&
    !isPeriodComparisonParameter(parameter)
  );
}

// Prototype of #54699: a "Compare to" parameter picks the earlier periods of a query's
// `period-comparisons`; like a temporal-unit parameter it is not a filter.
export function isPeriodComparisonParameter(
  parameter: Parameter | ParameterType,
) {
  const type = getParameterType(parameter);
  return type === "period-comparison";
}

export function isTemporalUnitParameter(parameter: Parameter | ParameterType) {
  const type = getParameterType(parameter);
  return type === "temporal-unit";
}

export function isBooleanParameter(parameter: Parameter | ParameterType) {
  const type = getParameterType(parameter);
  return type === "boolean";
}

// TODO this must be wrong because it returns true
// for parameters without fields
export function isFieldFilterParameter(parameter: Parameter) {
  const type = getParameterType(parameter);
  return FIELD_FILTER_PARAMETER_TYPES.includes(type);
}
