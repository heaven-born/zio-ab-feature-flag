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

/** A kind of context (customer, account): the KIND of `ContextKind[T, KIND]`, defined once for the organization. */
opaque type KindName = String

object KindName:
  private val Pattern = "[A-Za-z_][A-Za-z0-9_]{0,63}".r
  def parse(name: String): Either[String, KindName] =
    Either.cond(Pattern.matches(name), name, s"'$name' is not a valid kind: letters, digits and '_'")
  def apply(name: String): KindName = Names.orThrow(parse(name))
  extension (name: KindName) def value: String = name
  given JsonCodec[KindName] = JsonCodec.string.transformOrFail(parse, identity)
  given JsonFieldEncoder[KindName] = JsonFieldEncoder.string
  given JsonFieldDecoder[KindName] = JsonFieldDecoder.string.mapOrFail(parse)
  given Ordering[KindName] = Ordering.String
  given CanEqual[KindName, KindName] = CanEqual.derived

/** A metric (Revenue, CheckoutCompleted): the name of its case in the code, local to a project or global. */
opaque type MetricName = String

object MetricName:
  private val Pattern = "[A-Za-z_][A-Za-z0-9_]{0,127}".r
  def parse(name: String): Either[String, MetricName] =
    Either.cond(Pattern.matches(name), name, s"'$name' is not a valid metric name: a Scala identifier")
  def apply(name: String): MetricName = Names.orThrow(parse(name))
  extension (name: MetricName) def value: String = name
  given JsonCodec[MetricName] = JsonCodec.string.transformOrFail(parse, identity)
  given JsonFieldEncoder[MetricName] = JsonFieldEncoder.string
  given JsonFieldDecoder[MetricName] = JsonFieldDecoder.string.mapOrFail(parse)
  given Ordering[MetricName] = Ordering.String
  given CanEqual[MetricName, MetricName] = CanEqual.derived

/** The key of a unit as analytics carry it: hashed from its kind and key by the SDK (or the raw key, when the
  * organization does not hash them). Never the raw key by mistake: only `UnitKey.of` makes one. */
opaque type UnitKey = String

object UnitKey:
  /** The unit key of a kind and a key: their hash (the first 16 bytes of `sha256(kind|key)`, hex), or the key itself
    * unless `hashed`. */
  def of(kind: KindName, key: String, hashed: Boolean): UnitKey =
    if !hashed then key
    else
      val digest = java.security.MessageDigest.getInstance("SHA-256").digest(s"$kind|$key".getBytes(java.nio.charset.StandardCharsets.UTF_8))
      digest.iterator.take(16).map(b => f"${b & 0xff}%02x").mkString
  /** A unit key as received (events, the server). */
  def received(key: String): UnitKey = key
  extension (key: UnitKey) def value: String = key
  given JsonCodec[UnitKey] = JsonCodec.string
  given CanEqual[UnitKey, UnitKey] = CanEqual.derived

/** A variation of a checked flag by its position in CheckedFlag.variations: only FlagChecker makes one, from a key the
  * flag has, so it always points at a variation (a plain Int could be any number, or a rule's index). */
opaque type VariationIndex = Int

object VariationIndex:
  private[rules] def apply(index: Int): VariationIndex = index
  extension (index: VariationIndex) def value: Int = index
  given Ordering[VariationIndex] = Ordering.Int
  given CanEqual[VariationIndex, VariationIndex] = CanEqual.derived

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

/** JSON values (variations, fallbacks, context values) compare by value; with strict equality (the build's), this
  * says so. Elsewhere: `import org.bvakulenko.abff.rules.jsonEquality`. */
given jsonEquality: CanEqual[zio.json.ast.Json, zio.json.ast.Json] = CanEqual.derived
