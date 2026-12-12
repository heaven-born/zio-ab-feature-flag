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
  def name: String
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
      def name: String = VariationTypeName.EnumType
      override def values: List[String] = names
      def encode(value: V): Json = Json.Str(names(ordinal(value)))
      def decode(json: Json): Either[String, V] = json match
        case Json.Str(s) => byName.get(s).toRight(s"'$s' is not one of ${names.mkString(", ")}")
        case other       => Left(s"Expected one of ${names.mkString(", ")}, got $other")

  private[abff] def of[V](typeName: String)(using codec: JsonCodec[V]): VariationType[V] =
    new VariationType[V]:
      def name: String = typeName
      def encode(value: V): Json =
        codec.encoder.toJsonAST(value).fold(error => throw IllegalArgumentException(error), identity)
      def decode(json: Json): Either[String, V] = json.as[V](using codec.decoder)

/** Lower priority than the plain types, which have JsonCodecs too. */
trait JsonVariationTypes:
  given json[V](using JsonCodec[V]): VariationType[V] = VariationType.of(VariationTypeName.JsonType)

/** What a feature served and why, as LaunchDarkly's variationDetail. `variant`: the key of the variation served
  * (Variation.key, OpenFeature's variant); none when the fallback was served. */
final case class EvaluationDetail[V](value: V, variant: Option[VariantKey], reason: EvaluationReason)

enum EvaluationReason:
  /** The flag is off: its off variation. */
  case Off
  /** The context is listed in the flag's individual targets. */
  case TargetMatch
  /** The rule at this index (of the flag's rules) matched first; `ruleId` is its stable id. `inExperiment`: the rule
    * serves a rollout marked as an experiment, so this evaluation belongs to the experiment's analytics. */
  case RuleMatch(ruleIndex: Int, ruleId: Option[RuleId] = None, inExperiment: Boolean = false)
  /** No rule matched: what the fallthrough serves. `inExperiment` as in RuleMatch. */
  case Fallthrough(inExperiment: Boolean = false)
  /** The flag could not be evaluated: the fallback of the feature. */
  case Error(kind: ErrorKind)

  /** The evaluation belongs to an experiment: its rule (or the fallthrough) serves a rollout marked as one. */
  def experiment: Boolean = this match
    case RuleMatch(_, _, in) => in
    case Fallthrough(in)  => in
    case _                => false

enum ErrorKind:
  /** No flag config for the feature (not created on the server yet, or not loaded). */
  case FlagNotFound
  /** Evaluation threw, e.g. an attribute getter (an Attribute) failed. */
  case Exception(message: String)
