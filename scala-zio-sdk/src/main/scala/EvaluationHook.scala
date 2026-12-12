package org.bvakulenko.zio.abff

import zio.json.ast.Json
import zio.{UIO, ZIO}

import scala.util.Try

/** Runs around every evaluation of a FeatureService: to log, count or trace evaluations, or record them elsewhere.
  * Shaped as OpenFeature's hooks (before, after, error, finally), so that an adapter can run OpenFeature hooks (its
  * OpenTelemetry hook, say) on these evaluations, and these hooks on a provider's:
  *  - `before`, in the order the hooks are given, before the flag is evaluated;
  *  - then, in the reverse order: `after` when the flag served a variation, or `error` when the fallback was served
  *    because it could not be evaluated (EvaluationReason.Error);
  *  - `finallyAfter`, in the reverse order, always, with what was served.
  * Unlike OpenFeature's, a hook cannot change the context (it is typed: what the code passed) nor the result, and its
  * failures never reach the evaluation: a hook that dies is logged and skipped. Override what you need. */
trait EvaluationHook:
  def before(context: HookContext): UIO[Unit] = ZIO.unit
  def after(context: HookContext, detail: EvaluationDetail[?]): UIO[Unit] = ZIO.unit
  def error(context: HookContext, error: ErrorKind): UIO[Unit] = ZIO.unit
  def finallyAfter(context: HookContext, detail: EvaluationDetail[?]): UIO[Unit] = ZIO.unit

object EvaluationHook:

  /** Calls `f` after every evaluation (served or fallback), the simplest hook. */
  def onEvaluation(f: (HookContext, EvaluationDetail[?]) => UIO[Unit]): EvaluationHook =
    new EvaluationHook:
      override def finallyAfter(context: HookContext, detail: EvaluationDetail[?]): UIO[Unit] = f(context, detail)

  /** `evaluation` with the hooks around it, as EvaluationHook tells. */
  private[abff] def around[V](hooks: Vector[EvaluationHook], context: HookContext)(
    evaluation: UIO[EvaluationDetail[V]]
  ): UIO[EvaluationDetail[V]] =
    def each(hooks: Iterable[EvaluationHook], stage: String)(call: EvaluationHook => UIO[Unit]): UIO[Unit] =
      ZIO.foreachDiscard(hooks)(hook =>
        ZIO.suspendSucceed(call(hook)).catchAllDefect(defect =>
          ZIO.logWarningCause(s"Evaluation hook ${hook.getClass.getName} failed in $stage of ${context.feature}", zio.Cause.die(defect))
        )
      )
    val reversed = hooks.reverse
    each(hooks, "before")(_.before(context)) *>
      evaluation.tap { detail =>
        val outcome = detail.reason match
          case EvaluationReason.Error(kind) => each(reversed, "error")(_.error(context, kind))
          case _                            => each(reversed, "after")(_.after(context, detail))
        outcome *> each(reversed, "finallyAfter")(_.finallyAfter(context, detail))
      }

/** What a hook sees of an evaluation, as OpenFeature's HookContext has it:
  *  - `feature`: the flag key; `valueType`: the type of its variations (VariationTypeName: boolean, string, int,
  *    double, enum, json); `fallback`: what the code serves when the flag cannot be evaluated (the default value);
  *  - `provider`: where the flags come from;
  *  - `attributes`: the values of the context of the evaluation, by field (`kind.name`), as the rules see them
  *    (OpenFeature's evaluation context); `targetingKey`: the value of the feature's key attribute, when it has
  *    exactly one (what rollouts bucket by by default). Both are computed on first use only: a hook that does not read
  *    them costs nothing for them;
  *  - `json(value)`: a value of the feature (its fallback, or a detail's value) as JSON, as the server has it. */
final class HookContext private[abff] (
  val feature: FeatureName,
  val valueType: String,
  val fallback: Any,
  val provider: String,
  encode: Any => Json,
  values: () => Map[String, Any],
  keyField: Option[String]
):
  lazy val attributes: Map[String, Any] = Try(values()).getOrElse(Map.empty)

  lazy val targetingKey: Option[String] =
    keyField.flatMap(attributes.get).collect { case v if v != null && v.toString.nonEmpty => v.toString }

  def json(value: Any): Json = encode(value)

  override def toString: String = s"HookContext($feature, $valueType, provider $provider)"
