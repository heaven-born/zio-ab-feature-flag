package org.bvakulenko.zio.abff

import zio.json.JsonCodec
import zio.json.ast.Json

/** A feature evaluated on contexts of type T (a type, a union of types of one kind, or a tuple) that serves a value
  * of type V. A feature family is an enum whose cases are features, the default given with each case:
  * {{{
  * enum ShopFeatures[T, V](val default: V) extends Feature[T, V]:
  *   case NewCheckout  extends ShopFeatures[Customer, Boolean](false)
  *   case Layout       extends ShopFeatures[Customer, String]("list")
  *   case Shipping     extends ShopFeatures[(Customer, Order), ShippingOffer](ShippingOffer.standard)
  * }}} */
trait Feature[T, V]:
  /** Served when the flag cannot be evaluated: there is no flag config for the feature, or evaluation failed.
    * It is also published to the server, so the UI shows what the code falls back to. */
  def default: V

/** A type of variation values: how they are named, encoded for the server and decoded from a flag config.
  * Given for Boolean, String, Int, Double and, as JSON, for any type with a JsonCodec (a case class, say). */
trait VariationType[V]:
  def name: String
  def encode(value: V): Json
  def decode(json: Json): Either[String, V]

object VariationType extends JsonVariationTypes:

  given VariationType[Boolean] = VariationType.of(VariationTypeName.BooleanType)
  given VariationType[String] = VariationType.of(VariationTypeName.StringType)
  given VariationType[Int] = VariationType.of(VariationTypeName.IntType)
  given VariationType[Double] = VariationType.of(VariationTypeName.DoubleType)

  private[abff] def of[V](typeName: String)(using codec: JsonCodec[V]): VariationType[V] =
    new VariationType[V]:
      def name: String = typeName
      def encode(value: V): Json =
        codec.encoder.toJsonAST(value).fold(error => throw IllegalArgumentException(error), identity)
      def decode(json: Json): Either[String, V] = json.as[V](using codec.decoder)

/** Lower priority than the plain types, which have JsonCodecs too. */
trait JsonVariationTypes:
  given json[V](using JsonCodec[V]): VariationType[V] = VariationType.of(VariationTypeName.JsonType)

/** What a feature served and why, as LaunchDarkly's variationDetail. */
final case class EvaluationDetail[V](value: V, variationIndex: Option[Int], reason: EvaluationReason)

enum EvaluationReason:
  /** The flag is off: its off variation. */
  case Off
  /** The context is listed in the flag's individual targets. */
  case TargetMatch
  /** The rule at this index (of the flag's rules) matched first. `inExperiment`: the rule serves a rollout marked
    * as an experiment, so this evaluation belongs to the experiment's analytics. */
  case RuleMatch(ruleIndex: Int, inExperiment: Boolean = false)
  /** No rule matched: what the fallthrough serves. `inExperiment` as in RuleMatch. */
  case Fallthrough(inExperiment: Boolean = false)
  /** The flag could not be evaluated: the default of the feature. */
  case Error(kind: ErrorKind)

enum ErrorKind:
  /** No flag config for the feature (not created on the server yet, or not loaded). */
  case FlagNotFound
  /** Evaluation threw, e.g. an attribute getter (an Attribute) failed. */
  case Exception(message: String)
