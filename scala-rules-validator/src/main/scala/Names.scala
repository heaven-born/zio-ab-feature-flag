package org.bvakulenko.abff.rules

import zio.json.{JsonCodec, JsonFieldDecoder, JsonFieldEncoder}

/** Names that address things on a server: a project, an environment, a feature, a rule. Each is its own type (a
  * String underneath, at no cost), so one cannot be passed for another: `flags(environment, project)` does not compile.
  * Comparing one with a String does not compile either. `apply` checks the name and throws on an invalid one (for names in code); `parse` checks it into an Either (for
  * names from outside). `.value` is the String. */

/** A project: the features of a product, with their flags and segments, whichever apps use them. */
opaque type ProjectName = String

object ProjectName:
  def parse(name: String): Either[String, ProjectName] = Names.parse("project", name)
  def apply(name: String): ProjectName = Names.orThrow(parse(name))
  extension (name: ProjectName) def value: String = name
  given JsonCodec[ProjectName] = JsonCodec.string.transformOrFail(parse, identity)
  given JsonFieldEncoder[ProjectName] = JsonFieldEncoder.string
  given JsonFieldDecoder[ProjectName] = JsonFieldDecoder.string.mapOrFail(parse)
  given Ordering[ProjectName] = Ordering.String
  given CanEqual[ProjectName, ProjectName] = CanEqual.derived

/** An environment (development, production...): every project has its own features, flags and segments in each. */
opaque type EnvironmentName = String

object EnvironmentName:
  def parse(name: String): Either[String, EnvironmentName] = Names.parse("environment", name)
  def apply(name: String): EnvironmentName = Names.orThrow(parse(name))
  extension (name: EnvironmentName) def value: String = name
  given JsonCodec[EnvironmentName] = JsonCodec.string.transformOrFail(parse, identity)
  given JsonFieldEncoder[EnvironmentName] = JsonFieldEncoder.string
  given JsonFieldDecoder[EnvironmentName] = JsonFieldDecoder.string.mapOrFail(parse)
  given Ordering[EnvironmentName] = Ordering.String
  given CanEqual[EnvironmentName, EnvironmentName] = CanEqual.derived

/** A feature of a project: the name of its case in the code (NewCheckout). It also seeds the buckets of rollouts. */
opaque type FeatureName = String

object FeatureName:
  private val Pattern = "[A-Za-z_][A-Za-z0-9_]{0,127}".r
  def parse(name: String): Either[String, FeatureName] =
    Either.cond(Pattern.matches(name), name, s"'$name' is not a valid feature name: a Scala identifier")
  def apply(name: String): FeatureName = Names.orThrow(parse(name))
  extension (name: FeatureName) def value: String = name
  given JsonCodec[FeatureName] = JsonCodec.string.transformOrFail(parse, identity)
  given JsonFieldEncoder[FeatureName] = JsonFieldEncoder.string
  given JsonFieldDecoder[FeatureName] = JsonFieldDecoder.string.mapOrFail(parse)
  given Ordering[FeatureName] = Ordering.String
  given CanEqual[FeatureName, FeatureName] = CanEqual.derived

/** The stable id of a rule of a flag (FlagRule.id): it stays while the rule lives, wherever the rule moves. */
opaque type RuleId = String

object RuleId:
  private val Pattern = "[A-Za-z0-9_-]{1,64}".r
  def parse(id: String): Either[String, RuleId] =
    if id == RuleRef.FallthroughName then Left(s"'$id' names the fallthrough, not a rule")
    else Either.cond(Pattern.matches(id), id, s"'$id' is not a valid rule id: letters, digits, '_' and '-'")
  def apply(id: String): RuleId = Names.orThrow(parse(id))
  /** A new random id. */
  def random(): RuleId = java.util.UUID.randomUUID().toString.take(8)
  extension (id: RuleId) def value: String = id
  given JsonCodec[RuleId] = JsonCodec.string.transformOrFail(parse, identity)
  given Ordering[RuleId] = Ordering.String
  given CanEqual[RuleId, RuleId] = CanEqual.derived

/** The stable key of a variation of a flag (Variation.key): what rules, targets, rollouts, experiments and their
  * analytics name it by, whatever its position or value. Like OpenFeature's variant. Never reused for another
  * variation of the flag: results stay with the variation they measured. */
opaque type VariantKey = String

object VariantKey:
  private val Pattern = "[A-Za-z0-9_-]{1,64}".r
  def parse(key: String): Either[String, VariantKey] =
    Either.cond(Pattern.matches(key), key, s"'$key' is not a valid variation key: letters, digits, '_' and '-'")
  def apply(key: String): VariantKey = Names.orThrow(parse(key))
  /** A new random key. */
  def random(): VariantKey = java.util.UUID.randomUUID().toString.take(8)
  extension (key: VariantKey) def value: String = key
  given JsonCodec[VariantKey] = JsonCodec.string.transformOrFail(parse, identity)
  given JsonFieldEncoder[VariantKey] = JsonFieldEncoder.string
  given JsonFieldDecoder[VariantKey] = JsonFieldDecoder.string.mapOrFail(parse)
  given Ordering[VariantKey] = Ordering.String
  given CanEqual[VariantKey, VariantKey] = CanEqual.derived

/** What served an evaluation in an experiment: a rule, by its id, or the fallthrough. In JSON: the rule id, or
  * "fallthrough". */
enum RuleRef derives CanEqual:
  case Rule(id: RuleId)
  case Fallthrough

  def value: String = this match
    case Rule(id)    => id.value
    case Fallthrough => RuleRef.FallthroughName

object RuleRef:
  val FallthroughName = "fallthrough"
  def parse(text: String): Either[String, RuleRef] =
    if text == FallthroughName then Right(Fallthrough) else RuleId.parse(text).map(Rule(_))
  given JsonCodec[RuleRef] = JsonCodec.string.transformOrFail(parse, _.value)

private object Names:
  /** Projects and environments: lowercase, as in URLs. */
  private val Lowercase = "[a-z][a-z0-9-]{0,39}".r

  def parse(what: String, name: String): Either[String, String] =
    Either.cond(Lowercase.matches(name), name, s"'$name' is not a valid $what name: lowercase letters, digits and '-'")

  def orThrow[A](parsed: Either[String, A]): A = parsed.fold(e => throw IllegalArgumentException(e), identity)
