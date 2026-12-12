package org.bvakulenko.abff.rules

import zio.json.{DeriveJsonCodec, JsonCodec}
import zio.json.ast.Json

/** What a flag serves for a context, and why: the variation, by its index and its key, and its value. `reason`: Off,
  * TargetMatch, RuleMatch (with ruleIndex, from 0) or Fallthrough. */
final case class Evaluation(variation: Int, variant: VariantKey, value: Json, reason: String, ruleIndex: Option[Int], inExperiment: Boolean) derives CanEqual

object Evaluation:
  given JsonCodec[Evaluation] = DeriveJsonCodec.gen

/** Evaluates a checked flag on a context given as JSON values by field (`kind.name`): what a UI previews before
  * saving a flag. The SDK compiles flags instead; both follow the same semantics:
  * off → off variation; a target listing the key → its variation; the first matching rule (turned on) → what it serves;
  * else the fallthrough. A missing (or null) value matches no condition and falls into the first rollout bucket. */
object FlagEvaluator:

  def evaluate(feature: FeatureName, flag: CheckedFlag, context: Map[String, Json]): Evaluation =
    def result(variation: VariationIndex, reason: String, rule: Option[Int] = None, inExperiment: Boolean = false) =
      Evaluation(variation.value, flag.keys(variation.value), flag.variations(variation.value), reason, rule, inExperiment)

    def serve(served: CheckedServe): (VariationIndex, Boolean) =
      served match
        case CheckedServe.Fixed(variation) => variation -> false
        case CheckedServe.Percentage(bucketBy, weights, seed, experiment) =>
          val bucket = keyOf(context.get(bucketBy.qualifiedName)).filter(_.nonEmpty) match
            case Some(value) => Bucketing.bucket(Bucketing.prefix(feature, seed), value)
            case None        => 0.0
          weights(Bucketing.pick(bucket, weights.map(_.weight).scanLeft(0)(_ + _).tail.toArray)).variation -> experiment

    if !flag.on then result(flag.offVariation, "Off")
    else
      flag.targets.find(t => keyOf(context.get(t.field.qualifiedName)).exists(t.values.contains)) match
        case Some(target) => result(target.variation, "TargetMatch")
        case None =>
          flag.rules.zipWithIndex.indexWhere { case ((rule, _), i) => !flag.disabled(i) && matches(rule, context) } match
            case -1 =>
              val (variation, experiment) = serve(flag.fallthrough)
              result(variation, "Fallthrough", inExperiment = experiment)
            case index =>
              val (variation, experiment) = serve(flag.rules(index)._2)
              result(variation, "RuleMatch", Some(index), experiment)

  def matches(rule: CheckedRule, context: Map[String, Json]): Boolean =
    def value(field: FieldDescriptor): Option[Json] = context.get(field.qualifiedName).filter(_ != Json.Null)
    def string(field: FieldDescriptor): Option[String] = value(field).collect { case Json.Str(s) => s }

    rule match
      case CheckedRule.And(l, r) => matches(l, context) && matches(r, context)
      case CheckedRule.Or(l, r)  => matches(l, context) || matches(r, context)
      case CheckedRule.Compare(field, op, literal) =>
        value(field).flatMap(compare(_, literal)).exists(op.holds)
      case CheckedRule.In(field, literals) =>
        value(field).exists(v => literals.exists(l => compare(v, l).contains(0)))
      case CheckedRule.Contains(field, literal) =>
        value(field).exists {
          case Json.Arr(elements) => elements.exists(e => compare(e, literal).contains(0))
          case Json.Str(s)        => literal match
                                       case Literal.StringValue(sub) => s.contains(sub)
                                       case _                        => false
          case _                  => false
        }
      case CheckedRule.StringMatch(field, op, text) =>
        string(field).exists { s =>
          op match
            case StringOp.StartsWith => s.startsWith(text)
            case StringOp.EndsWith   => s.endsWith(text)
            case StringOp.Matches    => java.util.regex.Pattern.compile(text).matcher(s).find()
        }
      case CheckedRule.VersionCompare(field, op, version) =>
        string(field).flatMap(Versions.compare(_, version)).exists(op.holds)
      case CheckedRule.InSegment(_, field, values) =>
        keyOf(value(field)).exists(values.contains)

  /** A string or int key as a string, as targets and segments list them. */
  private def keyOf(value: Option[Json]): Option[String] =
    value.collect {
      case Json.Str(s)                                => s
      case Json.Num(n) if n.stripTrailingZeros.scale <= 0 => n.toBigInteger.toString
    }

  private def compare(value: Json, literal: Literal): Option[Int] =
    (value, literal) match
      case (Json.Num(n), Literal.IntValue(i))      => Some(BigDecimal(n).compare(BigDecimal(i)))
      case (Json.Num(n), Literal.DoubleValue(d))   => Some(n.doubleValue.compare(d))
      case (Json.Str(s), Literal.StringValue(t))   => Some(s.compareTo(t))
      case (Json.Str(s), Literal.DateValue(date))  =>
        scala.util.Try(java.time.LocalDate.parse(s)).toOption.map(_.compareTo(date))
      case _                                       => None
