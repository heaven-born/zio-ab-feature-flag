package org.bvakulenko.abff.rules

import zio.json.{DeriveJsonCodec, JsonCodec}
import zio.json.ast.Json

/** The variations of a feature, as the SDK describes them: the type of every variation value and the fallback the
  * code serves when the flag cannot be evaluated (no flag, a flag that does not fit, an error). `values`: for an enum, its values (the
  * names of its cases, in their order); the only values its variations may have. */
final case class VariationDescription(`type`: VariationTypeName, fallback: Json, values: List[String] = Nil) derives CanEqual

object VariationDescription:
  given JsonCodec[VariationDescription] = DeriveJsonCodec.gen

/** The type of the variations of a feature. In JSON its name: "boolean", "string", "int", "double", "json" (any JSON
  * value; its shape is checked by the SDK when it decodes it), "enum" (one of a fixed list of strings: the cases of a
  * Scala enum, VariationDescription.values). */
enum VariationTypeName derives CanEqual:
  case BooleanType, StringType, IntType, DoubleType, JsonType, EnumType

  def name: String = this match
    case BooleanType => "boolean"
    case StringType  => "string"
    case IntType     => "int"
    case DoubleType  => "double"
    case JsonType    => "json"
    case EnumType    => "enum"

  override def toString: String = name

object VariationTypeName:

  def parse(name: String): Either[String, VariationTypeName] =
    values.find(_.name == name).toRight(s"Unknown variation type '$name': ${values.map(_.name).mkString(", ")}")

  given JsonCodec[VariationTypeName] = JsonCodec.string.transformOrFail(parse, _.name)

  /** Whether a JSON value is one of the type; `values`: the values of an enum type. */
  def fits(variationType: VariationTypeName, value: Json, values: List[String] = Nil): Either[String, Unit] =
    (variationType, value) match
      case (EnumType, Json.Str(s)) if values.contains(s)                       => Right(())
      case (EnumType, _)                                                       => Left(s"Expected one of ${values.mkString(", ")}")
      case (BooleanType, _: Json.Bool)                                         => Right(())
      case (BooleanType, _)                                                    => Left("Expected Boolean")
      case (StringType, _: Json.Str)                                           => Right(())
      case (StringType, _)                                                     => Left("Expected String")
      case (IntType, Json.Num(n)) if scala.util.Try(n.intValueExact).isSuccess => Right(())
      case (IntType, _)                                                        => Left("Expected Int")
      case (DoubleType, _: Json.Num)                                           => Right(())
      case (DoubleType, _)                                                     => Left("Expected Double")
      case (JsonType, _)                                                       => Right(())

/** A variation of a flag: its stable `key` (what everything else names it by), its `value` (of the feature's
  * variation type) and `color`, how the UI marks it (#rrggbb, or "" for one it picks): for people only, no
  * evaluation reads it. */
final case class Variation(key: VariantKey, value: Json, color: String = "") derives CanEqual

object Variation:
  given JsonCodec[Variation] = DeriveJsonCodec.gen

/** What a rule or the fallthrough serves: a fixed variation (its key), or a percentage rollout; never both, never
  * neither. In JSON: `{"variation": "a1b2c3d4"}` or `{"rollout": {...}}`. */
enum Serve derives CanEqual:
  case Fixed(key: VariantKey)
  case Percentage(of: Rollout)

  /** The variation it serves, when fixed. */
  def variation: Option[VariantKey] = this match
    case Fixed(key)    => Some(key)
    case Percentage(_) => None

  /** Its rollout, when it is one. */
  def rollout: Option[Rollout] = this match
    case Fixed(_)      => None
    case Percentage(r) => Some(r)

  /** Its rollout changed by `f`; a fixed variation as it is. */
  def mapRollout(f: Rollout => Rollout): Serve = this match
    case Percentage(r) => Percentage(f(r))
    case fixed         => fixed

object Serve:
  def variation(key: VariantKey): Serve = Fixed(key)
  def rollout(rollout: Rollout): Serve = Percentage(rollout)

  /** The JSON shape: both optional, exactly one given. Shared with FlagRule, which has them at its own level. */
  private[rules] final case class Wire(variation: Option[VariantKey] = None, rollout: Option[Rollout] = None)
  private[rules] object Wire:
    given JsonCodec[Wire] = DeriveJsonCodec.gen

  private[rules] def fromWire(w: Wire): Either[String, Serve] = w match
    case Wire(Some(key), None)     => Right(Fixed(key))
    case Wire(None, Some(rollout)) => Right(Percentage(rollout))
    case Wire(Some(_), Some(_))    => Left("serves a variation or a rollout, not both")
    case Wire(None, None)          => Left("serves nothing: give it a variation or a rollout")

  private[rules] def toWire(serve: Serve): Wire = Wire(serve.variation, serve.rollout)

  given JsonCodec[Serve] = summon[JsonCodec[Wire]].transformOrFail(fromWire, toWire)

/** A percentage rollout, configured in the UI: every context lands in a stable bucket, a hash of the feature name
  * (or of `seed`, when set) and the value of the `bucketBy` field. Weights are in thousandths of a percent and sum to
  * 100000 (100%), so 80% / 20% is 80000 / 20000. Raising a weight only moves contexts into its variation: the others
  * keep theirs.
  *  - `bucketBy`: a string or int field (`kind.name`, or a bare name when unambiguous); by default the key attribute
  *    of the feature, when it has exactly one.
  *  - `seed`: set it to reshuffle every bucket, e.g. when an experiment restarts.
  *  - `experiment`: the rollout is an experiment, so its evaluations report `inExperiment` (for analytics);
  *  - `control`: the variation the others of the experiment are compared with (what was served before); by default
  *    the first variation the rollout serves. It must have a share of the rollout;
  *  - `startedAt`: when the experiment started (epoch ms), set by the server (FlagConfig.withExperimentStarts): its
  *    results count from then. */
final case class Rollout(
  weights: List[WeightedVariation],
  bucketBy: Option[String] = None,
  seed: Option[Long] = None,
  experiment: Boolean = false,
  control: Option[VariantKey] = None,
  startedAt: Option[Long] = None
) derives CanEqual:
  /** Who gets which variation is the same in both: same weights, bucketing field and seed. */
  def assignsLike(other: Rollout): Boolean = weights == other.weights && bucketBy == other.bucketBy && seed == other.seed

  /** The control of the experiment: `control`, else the first variation with a share. */
  def controlVariation: Option[VariantKey] =
    control.orElse(weights.find(_.weight > 0).orElse(weights.headOption).map(_.variation))

object Rollout:
  // An experiment's start is only ever set on an experiment (FlagConfig.withExperimentStarts)
  given JsonCodec[Rollout] = DeriveJsonCodec.gen[Rollout].transformOrFail(
    r => Either.cond(r.experiment || r.startedAt.isEmpty, r, "a rollout that is not an experiment has no start (startedAt)"),
    identity
  )

final case class WeightedVariation(variation: VariantKey, weight: Int) derives CanEqual

object WeightedVariation:
  given JsonCodec[WeightedVariation] = DeriveJsonCodec.gen

/** A rule of a flag: when its condition matches, the flag serves a `variation` (its key) or a `rollout`.
  * `id`: stable while the rule lives, whatever its position (rules move, others come and go), so the analytics of an
  * experiment stay with its rule. The server gives one to a rule that has none.
  * `description`: a name for people ("EU customers"), shown in the UI and in the experiments of the rule.
  * `disabled`: turned off for now, kept: evaluation skips it (it matches nothing), and so do the rules below it. */
final case class FlagRule(
  rule: String,
  serve: Serve,
  id: Option[RuleId] = None,
  description: Option[String] = None,
  disabled: Boolean = false
) derives CanEqual:
  def variation: Option[VariantKey] = serve.variation
  def rollout: Option[Rollout] = serve.rollout

object FlagRule:
  def apply(rule: String, variation: VariantKey): FlagRule = FlagRule(rule, Serve.Fixed(variation))
  def apply(rule: String, rollout: Rollout): FlagRule = FlagRule(rule, Serve.Percentage(rollout))

  /** In JSON what it serves is at its own level: `{"rule": ..., "variation": ...}` or `{"rule": ..., "rollout": ...}`. */
  private final case class Wire(
    rule: String,
    variation: Option[VariantKey] = None,
    rollout: Option[Rollout] = None,
    id: Option[RuleId] = None,
    description: Option[String] = None,
    disabled: Boolean = false
  )
  private given JsonCodec[Wire] = DeriveJsonCodec.gen
  given JsonCodec[FlagRule] = summon[JsonCodec[Wire]].transformOrFail(
    w => Serve.fromWire(Serve.Wire(w.variation, w.rollout)).left.map(e => s"Rule '${w.rule}' $e")
      .map(serve => FlagRule(w.rule, serve, w.id, w.description, w.disabled)),
    r => Wire(r.rule, r.variation, r.rollout, r.id, r.description, r.disabled)
  )

/** Individual targeting: contexts whose key attribute is one of `values` get `variation` ("anna and bob see grid").
  * `attribute` is the field (`kind.name`, or a bare name when unambiguous) whose values these are; by default the key
  * attribute of the feature, when it has exactly one. Int keys are written as strings ("42"). */
final case class Target(variation: VariantKey, values: List[String], attribute: Option[String] = None) derives CanEqual

object Target:
  given JsonCodec[Target] = DeriveJsonCodec.gen

/** The flag of one feature, as the UI configures it, a server stores it and the SDK receives it.
  * Evaluation: when off, `offVariation`; else the variation of the target listing the context; else what the first
  * rule that matches serves; else `fallthrough`. Variations are referenced by their key (Variation.key), never by
  * their position: they may be reordered, and removed when nothing serves them. */
final case class FlagConfig(
  feature: FeatureName,
  on: Boolean,
  variations: List[Variation],
  rules: List[FlagRule],
  fallthrough: Serve,
  offVariation: VariantKey,
  targets: List[Target] = Nil
) derives CanEqual:
  /** The position of the variation of this key, if the flag has it. */
  def indexOf(key: VariantKey): Option[Int] = Some(variations.indexWhere(_.key == key)).filter(_ >= 0)
  def variation(key: VariantKey): Option[Variation] = variations.find(_.key == key)

object FlagConfig:
  given JsonCodec[FlagConfig] = DeriveJsonCodec.gen

  /** The flag with an id on every rule: rules without one, or with the id of an earlier rule (a copy), get a new one. */
  def withRuleIds(config: FlagConfig, newId: () => RuleId = () => RuleId.random()): FlagConfig =
    val (rules, _) = config.rules.foldLeft((Vector.empty[FlagRule], Set.empty[RuleId])) { case ((done, taken), rule) =>
      val id = rule.id.filterNot(taken).getOrElse(Iterator.continually(newId()).find(!taken(_)).get)
      (done :+ rule.copy(id = Some(id)), taken + id)
    }
    config.copy(rules = rules.toList)

  /** The flag with the start of each of its experiments (Rollout.startedAt), for a server saving it over `previous`
    * (the flag as stored). An experiment keeps its start while who gets which variation stays the same: the same
    * rule (by id) with the same condition, and a rollout that assigns alike (weights, bucketBy, seed). Turning it on,
    * or changing any of these, starts it again at `now`; other changes (its control, other rules, targets) do not.
    * `storedSince`: the start of an experiment stored without one. Rules need their ids (withRuleIds). */
  def withExperimentStarts(config: FlagConfig, previous: Option[FlagConfig], now: Long, storedSince: Long): FlagConfig =
    def before(rule: RuleRef): Option[(Option[String], Rollout)] = previous.flatMap { p =>
      rule match
        case RuleRef.Fallthrough => p.fallthrough.rollout.map(None -> _)
        case RuleRef.Rule(id)    => p.rules.find(_.id.contains(id)).flatMap(r => r.rollout.map(Some(r.rule) -> _))
    }
    def started(rule: Option[RuleRef], condition: Option[String], rollout: Rollout): Rollout =
      if !rollout.experiment then rollout.copy(startedAt = None)
      else
        val kept = rule.flatMap(before).collect {
          case (c, old) if old.experiment && c == condition && old.assignsLike(rollout) => old.startedAt.getOrElse(storedSince)
        }
        rollout.copy(startedAt = Some(kept.getOrElse(now)))
    config.copy(
      rules = config.rules.map(r => r.copy(serve = r.serve.mapRollout(started(r.id.map(RuleRef.Rule(_)), Some(r.rule), _)))),
      fallthrough = config.fallthrough.mapRollout(started(Some(RuleRef.Fallthrough), None, _))
    )

/** A share of a checked rollout: the variation by its index in CheckedFlag.variations. */
final case class CheckedWeight(variation: VariationIndex, weight: Int) derives CanEqual

/** A checked Serve: a variation (its index in CheckedFlag.variations), or a rollout whose field is resolved and whose
  * weights are valid. */
enum CheckedServe derives CanEqual:
  case Fixed(variation: VariationIndex)
  case Percentage(bucketBy: FieldDescriptor, weights: List[CheckedWeight], seed: Option[Long], experiment: Boolean)

/** A target with its field resolved; its variation by index. */
final case class CheckedTarget(variation: VariationIndex, field: FieldDescriptor, values: Set[String]) derives CanEqual

/** A FlagConfig whose targets and rules are type-checked, whose rollouts are valid and whose variations fit the
  * feature's variation type. Variations by index: `variations` (values) and `keys` are in the flag's order, and the
  * keys of the config resolved to their indexes. */
final case class CheckedFlag(
  on: Boolean,
  variations: List[Json],
  keys: List[VariantKey],
  rules: List[(CheckedRule, CheckedServe)],
  fallthrough: CheckedServe,
  offVariation: VariationIndex,
  targets: List[CheckedTarget] = Nil,
  disabled: Set[Int] = Set.empty // the indexes of the rules turned off: still checked, never matching
) derives CanEqual

/** Bucketing of percentage rollouts, shared by the SDK and anyone previewing a rollout (a server, a UI):
  * the same as LaunchDarkly's. The bucket of a value is the first 15 hex digits of SHA-1("prefix.value") over
  * 0xFFFFFFFFFFFFFFF, in [0, 1); the prefix is the feature name, or the seed when the rollout has one. */
object Bucketing:

  /** 100% in weight units: weights are thousandths of a percent. */
  val TotalWeight = 100000

  private val Max = java.lang.Long.parseLong("FFFFFFFFFFFFFFF", 16).toDouble

  def prefix(feature: FeatureName, seed: Option[Long]): String = seed.fold(feature.value)(_.toString)

  def bucket(prefix: String, value: String): Double =
    val digest = java.security.MessageDigest.getInstance("SHA-1").digest(s"$prefix.$value".getBytes("UTF-8"))
    val hex = digest.iterator.map(b => f"${b & 0xff}%02x").mkString.take(15)
    java.lang.Long.parseLong(hex, 16) / Max

  /** The index (in `weights`) of the bucket of the value: the first whose cumulative weight is above it;
    * the last one when rounding leaves the value above all of them. */
  def pick(bucket: Double, cumulativeWeights: Array[Int]): Int =
    val scaled = bucket * TotalWeight
    var i = 0
    while i < cumulativeWeights.length - 1 && scaled >= cumulativeWeights(i) do i += 1
    i

/** Checks a whole flag against the description of its feature: what a server does before it stores a flag
  * from the UI, and the SDK before it compiles one. Reports every problem, not only the first. */
object FlagChecker:

  def check(config: FlagConfig, feature: FeatureDescription): Either[List[String], CheckedFlag] =
    check(config, feature, Nil)

  /** With the segments of the flag's environment, which its rules may use. */
  def check(config: FlagConfig, feature: FeatureDescription, segments: List[Segment]): Either[List[String], CheckedFlag] =
    val variationType = feature.variation.`type`

    val indexes = config.variations.map(_.key).zipWithIndex.map((key, i) => key -> VariationIndex(i)).toMap

    def variation(key: VariantKey, what: String): Either[List[String], VariationIndex] =
      indexes.get(key).toRight(List(s"$what: no variation '${key.value}'"))

    def serve(value: Serve, what: String): Either[List[String], CheckedServe] =
      value match
        case Serve.Fixed(key)         => variation(key, what).map(CheckedServe.Fixed(_))
        case Serve.Percentage(rollout) => checkRollout(rollout, s"$what rollout")

    /** A string or int field: given, or the feature's single key attribute. */
    def keyLike(named: Option[String], what: String, purpose: String): Either[String, FieldDescriptor] =
      val field = named match
        case Some(name) =>
          FieldDescriptor.resolve(name, feature.fields)(_.kind.value, _.name).left.map(e => s"$what: $e")
        case None =>
          feature.fields.filter(_.key) match
            case List(key) => Right(key)
            case Nil       => Left(s"$what: no $purpose, and the feature has no key attribute")
            case keys =>
              Left(s"$what: no $purpose, and the feature has several key attributes: ${keys.map(_.qualifiedName).mkString(", ")}")
      field.flatMap { f =>
        if KindKey.Type.of(f.`type`).nonEmpty then Right(f)
        else Left(s"$what: ${f.qualifiedName} is ${f.`type`}, not string or int")
      }

    def checkRollout(rollout: Rollout, what: String): Either[List[String], CheckedServe] =
      val field = keyLike(rollout.bucketBy, what, "bucketBy")
      val fieldErrors = field.left.toOption.toList
      val weightErrors =
        if rollout.weights.isEmpty then List(s"$what: no weights")
        else
          rollout.weights.zipWithIndex.flatMap { (w, i) =>
            variation(w.variation, s"$what weight $i").left.toOption.toList.flatten ++
              (if w.weight < 0 then List(s"$what weight $i: negative weight ${w.weight}") else Nil)
          } ++ {
            val total = rollout.weights.map(_.weight.toLong).sum
            if total == Bucketing.TotalWeight then Nil
            else List(s"$what: weights sum to $total, not ${Bucketing.TotalWeight} (100%)")
          }
      val controlErrors = rollout.control.toList.flatMap { c =>
        if !rollout.weights.exists(w => w.variation == c && w.weight > 0) then
          List(s"$what: the control, variation '${c.value}', has no share of the rollout")
        else Nil
      }
      // Metric events identify a unit by the key of its kind: an experiment bucketing by another field would never join
      val unitErrors = field.toOption.filter(f => rollout.experiment && !f.key).map { f =>
        val key = feature.fields.find(k => k.kind == f.kind && k.key)
        s"$what: an experiment splits units by the key of their kind (metrics identify units by it), not by ${f.qualifiedName}: " +
          key.fold(s"${f.kind} has no key here")(k => s"bucket by ${k.qualifiedName}")
      }.toList
      val duplicateErrors = rollout.weights.groupBy(_.variation).collect {
        case (v, ws) if ws.size > 1 => s"$what: variation '${v.value}' has several weights"
      }.toList
      val errors = fieldErrors ++ weightErrors ++ controlErrors ++ unitErrors ++ duplicateErrors
      if errors.nonEmpty then Left(errors)
      else
        val weights = rollout.weights.map(w => CheckedWeight(indexes(w.variation), w.weight))
        Right(CheckedServe.Percentage(field.toOption.get, weights, rollout.seed, rollout.experiment))

    val featureErrors =
      if config.feature == feature.feature then Nil
      else List(s"The flag is for '${config.feature}', not '${feature.feature}'")

    val variationErrors =
      if config.variations.isEmpty then List("A flag needs at least one variation")
      else
        config.variations.zipWithIndex.flatMap { (v, index) =>
          VariationTypeName.fits(variationType, v.value, feature.variation.values).left.toOption
            .map(e => s"Variation $index ($variationType): $e")
        } ++ config.variations.groupBy(_.key).collect {
          case (key, same) if same.size > 1 => s"Several variations have the key '${key.value}'"
        }

    val targets = config.targets.zipWithIndex.map { (target, index) =>
      val what = s"Target ${index + 1}"
      val field = keyLike(target.attribute, what, "attribute").left.map(List(_))
      val served = variation(target.variation, what)
      val misfits = field.toOption.flatMap(f => KindKey.misfits(f.`type`, target.values.filter(_.trim.nonEmpty)).map(m => s"$what: $m, as ${f.qualifiedName}"))
      val errors = served.left.toOption.toList.flatten ++
        Option.when(target.values.exists(_.trim.isEmpty))(s"$what: empty values").toList ++ misfits.toList
      field.flatMap(f => if errors.isEmpty then Right(CheckedTarget(served.toOption.get, f, target.values.toSet)) else Left(errors))
    }
    val checkedTargets = targets.collect { case Right(t) => t }
    val targetConflicts = checkedTargets.groupBy(_.field).toList.flatMap { (field, sameField) =>
      sameField.flatMap(t => t.values.map(_ -> t.variation)).groupMap(_._1)(_._2).collect {
        case (value, variations) if variations.distinct.size > 1 =>
          s"Targets: ${field.qualifiedName} '$value' is in the targets of variations ${variations.distinct.sorted.map(i => s"'${config.variations(i.value).key.value}'").mkString(" and ")}"
      }
    }

    val rules = config.rules.zipWithIndex.map { (flagRule, index) =>
      val checked = TypeChecker.check(flagRule.rule, feature, segments).left.map(e => List(s"Rule ${index + 1} '${flagRule.rule}': $e"))
      val served = serve(flagRule.serve, s"Rule ${index + 1}")
      (checked, served) match
        case (Right(rule), Right(s)) => Right(rule -> s)
        case _                       => Left(checked.left.toOption.toList.flatten ++ served.left.toOption.toList.flatten)
    }
    val fallthrough = serve(config.fallthrough, "Fallthrough")

    val errors =
      featureErrors ++ variationErrors ++ targets.flatMap(_.left.toOption.toList.flatten) ++ targetConflicts ++
        rules.flatMap(_.left.toOption.toList.flatten) ++
        fallthrough.left.toOption.toList.flatten ++ variation(config.offVariation, "Off variation").left.toOption.toList.flatten

    if errors.nonEmpty then Left(errors)
    else
      Right(
        CheckedFlag(
          config.on,
          config.variations.map(_.value),
          config.variations.map(_.key),
          rules.collect { case Right(r) => r },
          fallthrough.toOption.get,
          indexes(config.offVariation),
          checkedTargets,
          config.rules.zipWithIndex.collect { case (r, i) if r.disabled => i }.toSet
        )
      )
