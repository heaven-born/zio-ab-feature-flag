package org.bvakulenko.zio.abff

/** The rule model and checks shared with the server (module scala-rules-validator), available from the SDK package. */
export org.bvakulenko.abff.rules.{
  Bucketing,
  CheckedFlag,
  CheckedRule,
  CheckedServe,
  CheckedTarget,
  CheckedWeight,
  Evaluation,
  FeatureCompatibility,
  FlagEvaluator,
  FlagSnapshot,
  Segment,
  StringOp,
  Target,
  Versions,
  CompareOp,
  ExpressionParser,
  FeatureDescription,
  FieldDescriptor,
  FieldType,
  FlagChecker,
  FlagConfig,
  FlagRule,
  Literal,
  Publication,
  PublishMode,
  PublishResult,
  RawExpr,
  Rollout,
  Serve,
  TypeChecker,
  Variation,
  VariationDescription,
  VariationTypeName,
  WeightedVariation,
  EventBatch,
  ExposureEvent,
  MetricDescription,
  MetricEvent,
  MetricPublication,
  MetricValueType,
  MetricBetter,
  KindKey,
  RuleRef
}

// The names of the server, as aliases rather than exports: an exported opaque type is widened to String by type
// inference (Scala 3.10: `FeatureName("A") -> 1` is a (String, Int)), an alias is not.
type ProjectName = org.bvakulenko.abff.rules.ProjectName
val ProjectName: org.bvakulenko.abff.rules.ProjectName.type = org.bvakulenko.abff.rules.ProjectName
type EnvironmentName = org.bvakulenko.abff.rules.EnvironmentName
val EnvironmentName: org.bvakulenko.abff.rules.EnvironmentName.type = org.bvakulenko.abff.rules.EnvironmentName
type FeatureName = org.bvakulenko.abff.rules.FeatureName
val FeatureName: org.bvakulenko.abff.rules.FeatureName.type = org.bvakulenko.abff.rules.FeatureName
type RuleId = org.bvakulenko.abff.rules.RuleId
val RuleId: org.bvakulenko.abff.rules.RuleId.type = org.bvakulenko.abff.rules.RuleId
type KindName = org.bvakulenko.abff.rules.KindName
val KindName: org.bvakulenko.abff.rules.KindName.type = org.bvakulenko.abff.rules.KindName
type MetricName = org.bvakulenko.abff.rules.MetricName
val MetricName: org.bvakulenko.abff.rules.MetricName.type = org.bvakulenko.abff.rules.MetricName
type UnitKey = org.bvakulenko.abff.rules.UnitKey
val UnitKey: org.bvakulenko.abff.rules.UnitKey.type = org.bvakulenko.abff.rules.UnitKey
type VariationIndex = org.bvakulenko.abff.rules.VariationIndex
val VariationIndex: org.bvakulenko.abff.rules.VariationIndex.type = org.bvakulenko.abff.rules.VariationIndex
type VariantKey = org.bvakulenko.abff.rules.VariantKey
val VariantKey: org.bvakulenko.abff.rules.VariantKey.type = org.bvakulenko.abff.rules.VariantKey
type Weight = org.bvakulenko.abff.rules.Weight
val Weight: org.bvakulenko.abff.rules.Weight.type = org.bvakulenko.abff.rules.Weight
