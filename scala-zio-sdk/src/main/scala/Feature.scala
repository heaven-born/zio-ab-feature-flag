package org.bvakulenko.zio.abff

import zio.json.JsonCodec
import zio.json.ast.Json

import scala.compiletime.{constValueTuple, summonAll}
import scala.deriving.Mirror

/** A feature evaluated on contexts of type T (a type, a union of types of one kind, or a tuple) that serves a value
  * of type V. A feature family is an enum whose cases are features, the fallback given with each case:
  * {{{
  * enum ShopFeatures[T, V](val fallback: V) extends Feature[T, V]:
  *   case NewCheckout  extends ShopFeatures[Customer, Boolean](false)
  *   case Layout       extends ShopFeatures[Customer, String]("list")
  *   case Shipping     extends ShopFeatures[(Customer, Order), ShippingOffer](ShippingOffer.standard)
  * }}} */
trait Feature[T, V]:
  /** Served when the flag cannot be evaluated: there is no flag for the feature (or no flags yet), its flag does not
    * fit the feature, or evaluation failed. Make it the safe value: what the code should do if the flag system is down.
    * It is published to the server, so the UI shows what the code falls back to. */
  def fallback: V

/** A type of variation values: how they are named, encoded for the server and decoded from a flag config.
  * Given for Boolean, String, Int, Double and, as JSON, for any type with a JsonCodec (a case class, say).
  * An enum whose cases have no parameters derives one, served as the names of its cases: the UI then offers exactly
  * its values.
  * {{{
  * enum Recommender derives VariationType:
  *   case Off, Popular, Personal
  * }}} */
trait VariationType[V]:
  def name: VariationTypeName
  def encode(value: V): Json
  def decode(json: Json): Either[String, V]
  /** The values a variation may have, for an enum: the names of its cases. Empty: any value of the type. */
  def values: List[String] = Nil

object VariationType extends JsonVariationTypes:

  given VariationType[Boolean] = VariationType.of(VariationTypeName.BooleanType)
  given VariationType[String] = VariationType.of(VariationTypeName.StringType)
  given VariationType[Int] = VariationType.of(VariationTypeName.IntType)
  given VariationType[Double] = VariationType.of(VariationTypeName.DoubleType)

  /** For `derives VariationType` on an enum whose cases have no parameters. */
  inline def derived[V](using m: Mirror.SumOf[V]): VariationType[V] =
    val names = constValueTuple[m.MirroredElemLabels].toList.map(_.toString)
    val cases = summonAll[Tuple.Map[m.MirroredElemTypes, ValueOf]].toList.map(_.asInstanceOf[ValueOf[V]].value)
    enumeration(names, cases, m.ordinal)

  private def enumeration[V](names: List[String], cases: List[V], ordinal: V => Int): VariationType[V] =
    val byName = names.zip(cases).toMap
    new VariationType[V]:
      def name: VariationTypeName = VariationTypeName.EnumType
      override def values: List[String] = names
      def encode(value: V): Json = Json.Str(names(ordinal(value)))
      def decode(json: Json): Either[String, V] = json match
        case Json.Str(s) => byName.get(s).toRight(s"'$s' is not one of ${names.mkString(", ")}")
        case other       => Left(s"Expected one of ${names.mkString(", ")}, got $other")

  private[abff] def of[V](typeName: VariationTypeName)(using codec: JsonCodec[V]): VariationType[V] =
    new VariationType[V]:
      def name: VariationTypeName = typeName
      def encode(value: V): Json =
        codec.encoder.toJsonAST(value).fold(error => throw IllegalArgumentException(error), identity)
      def decode(json: Json): Either[String, V] = json.as[V](using codec.decoder)

/** Lower priority than the plain types, which have JsonCodecs too. */
trait JsonVariationTypes:
  given json[V](using JsonCodec[V]): VariationType[V] = VariationType.of(VariationTypeName.JsonType)

/** What a feature served and why, as LaunchDarkly's variationDetail. `variant`: the key of the variation served
  * (Variation.key, OpenFeature's variant); none when the fallback was served. `experiment`: for an evaluation in an
  * experiment, the unit it exposed (what Analytics records). `flags`: where the flags it was evaluated with stood
  * (up to date, from the cache, possibly out of date, none yet). */
final case class EvaluationDetail[V](
  value: V,
  variant: Option[VariantKey],
  reason: EvaluationReason,
  experiment: Option[ExperimentUnit] = None,
  flags: FlagState = FlagState.Live
)

/** Where the flags of a FlagStore stand, as of an evaluation. Next to the reason, not part of it: an evaluation with
  * cached flags still matched a rule. (OpenFeature folds it into its reason: CACHED, STALE.) */
enum FlagState:
  /** Up to date: streamed from the flag server while connected to it, or set in code (FlagStoreLive, TestFlags). */
  case Live
  /** From the FlagCache: the app started without reaching the server, which may have other flags by now. */
  case Cached
  /** Received from the server, but the connection is lost: they may be out of date until it is back. */
  case Stale
  /** None yet: the server not reached and nothing cached (RemoteConfig.withoutFlags = ServeFallbacks). Every
    * feature serves its fallback, with ErrorKind.NotReady. */
  case NotReady

/** The unit an evaluation in an experiment exposed to its variation: the experiment's rule (by id, or the
  * fallthrough), and the kind and value (unhashed) of the field its rollout buckets by. */
final case class ExperimentUnit(rule: RuleRef, unitKind: KindName, unitKey: String)

enum EvaluationReason:
  /** The flag is off: its off variation. */
  case Off
  /** The context is listed in the flag's individual targets. */
  case TargetMatch
  /** The rule at this index (of the flag's rules) matched first; `ruleId` is its stable id. `inExperiment`: the rule
    * serves a rollout marked as an experiment, so this evaluation belongs to the experiment's analytics. `split`: the
    * rule serves a rollout of several variations, so the bucket of the context picked the one served
    * (OpenFeature's SPLIT), not the rule alone. `keyMissing`: in such a rollout, the context had no value (null or
    * empty) in the field it buckets by, so it fell into the first bucket, whoever it is: every context without one gets
    * that variation (OpenFeature's TARGETING_KEY_MISSING; here the variation is still served). */
  case RuleMatch(
    ruleIndex: Int,
    ruleId: Option[RuleId] = None,
    inExperiment: Boolean = false,
    split: Boolean = false,
    keyMissing: Boolean = false
  )
  /** No rule matched: what the fallthrough serves. `inExperiment`, `split` and `keyMissing` as in RuleMatch. */
  case Fallthrough(inExperiment: Boolean = false, split: Boolean = false, keyMissing: Boolean = false)
  /** The flag could not be evaluated: the fallback of the feature. */
  case Error(kind: ErrorKind)

  /** The evaluation belongs to an experiment: its rule (or the fallthrough) serves a rollout marked as one. */
  def experiment: Boolean = this match
    case RuleMatch(_, _, in, _, _) => in
    case Fallthrough(in, _, _)     => in
    case _                         => false

  /** The bucket of the context picked the variation: a rollout of several variations served it. */
  def isSplit: Boolean = this match
    case RuleMatch(_, _, _, s, _) => s
    case Fallthrough(_, s, _)     => s
    case _                        => false

  /** A rollout of several variations served the first bucket for want of a value to bucket by (`keyMissing`). */
  def isKeyMissing: Boolean = this match
    case RuleMatch(_, _, _, _, m) => m
    case Fallthrough(_, _, m)     => m
    case _                        => false

enum ErrorKind:
  /** No flag config for the feature (not created on the server yet, or not loaded). */
  case FlagNotFound
  /** No flags yet (FlagState.NotReady): the server not reached and nothing cached. OpenFeature's PROVIDER_NOT_READY. */
  case NotReady
  /** Evaluation threw, e.g. an attribute getter (an Attribute) failed. */
  case Exception(message: String)
