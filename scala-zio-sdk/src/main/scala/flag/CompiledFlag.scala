package org.bvakulenko.zio.abff
package flag

import predicate.CompiledPredicate

/** A flag ready to evaluate: variation values decoded, rules compiled to predicates (rule -> variation index). */
final case class CompiledFlag(
  on: Boolean,
  variations: Vector[Any],
  rules: Vector[(CompiledPredicate, Int)],
  fallthrough: Int,
  offVariation: Int
):

  /** The variation index and why. The context is only created when the flag is on. */
  def evaluate(context: => AnyRef): (Int, EvaluationReason) =
    if !on then offVariation -> EvaluationReason.Off
    else
      val target = context
      rules.indexWhere(_._1.test(target)) match
        case -1    => fallthrough -> EvaluationReason.Fallthrough
        case index => rules(index)._2 -> EvaluationReason.RuleMatch(index)
