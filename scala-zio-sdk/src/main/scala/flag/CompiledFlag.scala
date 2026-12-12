package org.bvakulenko.zio.abff
package flag

import codegen.ContextValues
import predicate.CompiledPredicate

/** What a rule or the fallthrough serves, compiled: a variation index, and whether the evaluation is in an experiment. */
sealed trait CompiledServe:
  def serve(context: AnyRef): (Int, Boolean)
  /** A rollout with a share for several variations: the bucket of the context picks the one served. */
  def split: Boolean = false
  /** A rollout that finds no value to bucket the context by (null or empty): it serves the first bucket. */
  def keyMissing(context: AnyRef): Boolean = false
  /** For an experiment: the unit the context is (the kind and value of the field it buckets by), for its exposure.
    * None when not an experiment, or the context has no value there. */
  def experimentUnit(context: AnyRef): Option[(KindName, String)] = None

object CompiledServe:

  final case class Fixed(variation: Int) extends CompiledServe:
    def serve(context: AnyRef): (Int, Boolean) = variation -> false

  /** A percentage rollout: the bucket of the value of the context field at `fieldIndex` picks the variation.
    * A missing (null) or empty value falls into the first bucket, as in LaunchDarkly. `unitKind`: the kind of that
    * field, the unit of an experiment. */
  final case class Rollout(
    fieldIndex: Int,
    prefix: String,
    variations: Array[Int],
    cumulativeWeights: Array[Int],
    experiment: Boolean,
    unitKind: Option[KindName] = None
  ) extends CompiledServe:
    override val split: Boolean =
      cumulativeWeights.indices.count(i => cumulativeWeights(i) > (if i == 0 then 0 else cumulativeWeights(i - 1))) > 1

    override def keyMissing(context: AnyRef): Boolean =
      context.asInstanceOf[ContextValues].valueAt(fieldIndex) match
        case null                   => true
        case s: String if s.isEmpty => true
        case _                      => false

    override def experimentUnit(context: AnyRef): Option[(KindName, String)] =
      if !experiment || unitKind.isEmpty then None
      else
        context.asInstanceOf[ContextValues].valueAt(fieldIndex) match
          case null                   => None
          case s: String if s.isEmpty => None
          case value                  => Some(unitKind.get -> value.toString)

    def serve(context: AnyRef): (Int, Boolean) =
      val bucket = context.asInstanceOf[ContextValues].valueAt(fieldIndex) match
        case null                  => 0.0
        case s: String if s.isEmpty => 0.0
        case value                 => Bucketing.bucket(prefix, value.toString)
      variations(Bucketing.pick(bucket, cumulativeWeights)) -> experiment

/** Individual targets on one field (by its index in the context): its value (as a string) -> variation. */
final case class CompiledTargets(fieldIndex: Int, variations: Map[String, Int])

/** A flag ready to evaluate: variation values decoded (by index, `keys` theirs), targets by field, rules compiled to
  * predicates, each with what it serves; `ruleIds`: the stable ids of the rules, in their order. */
final case class CompiledFlag(
  on: Boolean,
  variations: Vector[Any],
  keys: Vector[VariantKey],
  rules: Vector[(CompiledPredicate, CompiledServe)],
  fallthrough: CompiledServe,
  offVariation: Int,
  targets: Vector[CompiledTargets] = Vector.empty,
  ruleIds: Vector[Option[RuleId]] = Vector.empty
):

  private def targeted(context: AnyRef): Option[Int] =
    if targets.isEmpty then None
    else
      val values = context.asInstanceOf[ContextValues]
      targets.iterator.flatMap { t =>
        values.valueAt(t.fieldIndex) match
          case null  => None
          case value => t.variations.get(value.toString)
      }.nextOption()

  /** What served an evaluation that reported this reason, if a rule or the fallthrough did. */
  def servedBy(reason: EvaluationReason): Option[CompiledServe] = reason match
    case EvaluationReason.RuleMatch(index, _, _, _, _) => Some(rules(index)._2)
    case EvaluationReason.Fallthrough(_, _, _)         => Some(fallthrough)
    case _                                    => None

  /** The variation index and why. The context is only created when the flag is on. */
  def evaluate(context: => AnyRef): (Int, EvaluationReason) =
    if !on then offVariation -> EvaluationReason.Off
    else
      val target = context
      targeted(target) match
        case Some(variation) => return variation -> EvaluationReason.TargetMatch
        case None            => ()
      rules.indexWhere(_._1.test(target)) match
        case -1 =>
          val (variation, inExperiment) = fallthrough.serve(target)
          val split = fallthrough.split
          variation -> EvaluationReason.Fallthrough(inExperiment, split, split && fallthrough.keyMissing(target))
        case index =>
          val served = rules(index)._2
          val (variation, inExperiment) = served.serve(target)
          val split = served.split
          variation -> EvaluationReason.RuleMatch(index, ruleIds.lift(index).flatten, inExperiment, split, split && served.keyMissing(target))
