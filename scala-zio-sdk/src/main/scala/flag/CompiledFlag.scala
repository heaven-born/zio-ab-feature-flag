package org.bvakulenko.zio.abff
package flag

import codegen.ContextValues
import predicate.CompiledPredicate

/** What a rule or the fallthrough serves, compiled: a variation index, and whether the evaluation is in an experiment. */
sealed trait CompiledServe:
  def serve(context: AnyRef): (Int, Boolean)

object CompiledServe:

  final case class Fixed(variation: Int) extends CompiledServe:
    def serve(context: AnyRef): (Int, Boolean) = variation -> false

  /** A percentage rollout: the bucket of the value of the context field at `fieldIndex` picks the variation.
    * A missing (null) or empty value falls into the first bucket, as in LaunchDarkly. */
  final case class Rollout(
    fieldIndex: Int,
    prefix: String,
    variations: Array[Int],
    cumulativeWeights: Array[Int],
    experiment: Boolean
  ) extends CompiledServe:
    def serve(context: AnyRef): (Int, Boolean) =
      val bucket = context.asInstanceOf[ContextValues].valueAt(fieldIndex) match
        case null                  => 0.0
        case s: String if s.isEmpty => 0.0
        case value                 => Bucketing.bucket(prefix, value.toString)
      variations(Bucketing.pick(bucket, cumulativeWeights)) -> experiment

/** Individual targets on one field (by its index in the context): its value (as a string) -> variation. */
final case class CompiledTargets(fieldIndex: Int, variations: Map[String, Int])

/** A flag ready to evaluate: variation values decoded, targets by field, rules compiled to predicates, each with what
  * it serves. */
final case class CompiledFlag(
  on: Boolean,
  variations: Vector[Any],
  rules: Vector[(CompiledPredicate, CompiledServe)],
  fallthrough: CompiledServe,
  offVariation: Int,
  targets: Vector[CompiledTargets] = Vector.empty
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
          variation -> EvaluationReason.Fallthrough(inExperiment)
        case index =>
          val (variation, inExperiment) = rules(index)._2.serve(target)
          variation -> EvaluationReason.RuleMatch(index, inExperiment)
