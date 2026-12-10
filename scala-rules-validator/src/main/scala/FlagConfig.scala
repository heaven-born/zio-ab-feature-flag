package org.bvakulenko.abff.rules

import zio.json.{DeriveJsonCodec, JsonCodec}
import zio.json.ast.Json

/** The variations of a feature, as the SDK describes them: the type of every variation value and the default the
  * code serves when the flag cannot be evaluated (no flag config, an error). */
final case class VariationDescription(`type`: String, default: Json)

object VariationDescription:
  given JsonCodec[VariationDescription] = DeriveJsonCodec.gen

/** The variation type names of VariationDescription.`type`, and which JSON values fit them. */
object VariationTypeName:

  val BooleanType = "boolean"
  val StringType = "string"
  val IntType = "int"
  val DoubleType = "double"
  /** Any JSON value; its shape is checked by the SDK when it decodes the value. */
  val JsonType = "json"

  def fits(variationType: String, value: Json): Either[String, Unit] =
    (variationType, value) match
      case (BooleanType, _: Json.Bool)                                         => Right(())
      case (BooleanType, _)                                                    => Left("Expected Boolean")
      case (StringType, _: Json.Str)                                           => Right(())
      case (StringType, _)                                                     => Left("Expected String")
      case (IntType, Json.Num(n)) if scala.util.Try(n.intValueExact).isSuccess => Right(())
      case (IntType, _)                                                        => Left("Expected Int")
      case (DoubleType, _: Json.Num)                                           => Right(())
      case (DoubleType, _)                                                     => Left("Expected Double")
      case (JsonType, _)                                                       => Right(())
      case (other, _)                                                          => Left(s"Unknown variation type '$other'")

/** A rule of a flag: when its condition matches, the flag serves the variation at index `variation`. */
final case class FlagRule(rule: String, variation: Int)

object FlagRule:
  given JsonCodec[FlagRule] = DeriveJsonCodec.gen

/** The flag of one feature, as a server stores it and sends it to the SDK.
  * Evaluation: when off, `offVariation`; else the variation of the first rule that matches; else `fallthrough`.
  * Variations are referenced by their index in `variations`. */
final case class FlagConfig(
  feature: String,
  on: Boolean,
  variations: List[Json],
  rules: List[FlagRule],
  fallthrough: Int,
  offVariation: Int
)

object FlagConfig:
  given JsonCodec[FlagConfig] = DeriveJsonCodec.gen

/** A FlagConfig whose rules are type-checked and whose variations fit the feature's variation type. */
final case class CheckedFlag(
  on: Boolean,
  variations: List[Json],
  rules: List[(CheckedRule, Int)],
  fallthrough: Int,
  offVariation: Int
)

/** Checks a whole flag against the description of its feature: what a server does before it stores a flag
  * from the UI, and the SDK before it compiles one. Reports every problem, not only the first. */
object FlagChecker:

  def check(config: FlagConfig, feature: FeatureDescription): Either[List[String], CheckedFlag] =
    val variationType = feature.variation.`type`

    def variation(index: Int, what: String): List[String] =
      if config.variations.indices.contains(index) then Nil
      else List(s"$what: no variation $index (there are ${config.variations.size})")

    val featureErrors =
      if config.feature == feature.feature then Nil
      else List(s"The flag is for '${config.feature}', not '${feature.feature}'")

    val variationErrors =
      if config.variations.isEmpty then List("A flag needs at least one variation")
      else
        config.variations.zipWithIndex.flatMap { (value, index) =>
          VariationTypeName.fits(variationType, value).left.toOption.map(e => s"Variation $index ($variationType): $e")
        }

    val rules = config.rules.zipWithIndex.map { (flagRule, index) =>
      val checked = TypeChecker.check(flagRule.rule, feature).left.map(e => List(s"Rule $index '${flagRule.rule}': $e"))
      val target = variation(flagRule.variation, s"Rule $index")
      checked.flatMap(rule => if target.isEmpty then Right(rule -> flagRule.variation) else Left(target))
    }

    val errors =
      featureErrors ++ variationErrors ++ rules.flatMap(_.left.toOption.toList.flatten) ++
        variation(config.fallthrough, "Fallthrough") ++ variation(config.offVariation, "Off variation")

    if errors.nonEmpty then Left(errors)
    else
      Right(
        CheckedFlag(config.on, config.variations, rules.collect { case Right(r) => r }, config.fallthrough, config.offVariation)
      )
