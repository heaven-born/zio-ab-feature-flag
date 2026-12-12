package org.bvakulenko.abff.rules

import zio.json.{DeriveJsonCodec, JsonCodec}
import zio.json.ast.Json

/** The variations of a feature, as the SDK describes them: the type of every variation value and the fallback the
  * code serves when the flag cannot be evaluated (no flag, a flag that does not fit, an error). `values`: for an enum, its values (the
  * names of its cases, in their order); the only values its variations may have. */
final case class VariationDescription(`type`: String, fallback: Json, values: List[String] = Nil)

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
  /** One of a fixed list of strings: the cases of a Scala enum (VariationDescription.values). */
  val EnumType = "enum"

  /** `values`: the values of an enum type. */
  def fits(variationType: String, value: Json, values: List[String] = Nil): Either[String, Unit] =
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
      case (other, _)                                                          => Left(s"Unknown variation type '$other'")

/** A variation of a flag: its stable `key` (what everything else names it by), its `value` (of the feature's
  * variation type) and `color`, how the UI marks it (#rrggbb, or "" for one it picks): for people only, no
  * evaluation reads it. */
final case class Variation(key: VariantKey, value: Json, color: String = "")

object Variation:
  given JsonCodec[Variation] = DeriveJsonCodec.gen

/** What a rule or the fallthrough serves: exactly one of a fixed `variation` (its key) or a percentage `rollout`.
  * In JSON: `{"variation": "a1b2c3d4"}` or `{"rollout": {...}}`. */
final case class Serve(variation: Option[VariantKey] = None, rollout: Option[Rollout] = None)

object Serve:
  given JsonCodec[Serve] = DeriveJsonCodec.gen
  def variation(key: VariantKey): Serve = Serve(variation = Some(key))
  def rollout(rollout: Rollout): Serve = Serve(rollout = Some(rollout))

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
):
  /** Who gets which variation is the same in both: same weights, bucketing field and seed. */
  def assignsLike(other: Rollout): Boolean = weights == other.weights && bucketBy == other.bucketBy && seed == other.seed

  /** The control of the experiment: `control`, else the first variation with a share. */
  def controlVariation: Option[VariantKey] =
    control.orElse(weights.find(_.weight > 0).orElse(weights.headOption).map(_.variation))

object Rollout:
  given JsonCodec[Rollout] = DeriveJsonCodec.gen

final case class WeightedVariation(variation: VariantKey, weight: Int)

object WeightedVariation:
  given JsonCodec[WeightedVariation] = DeriveJsonCodec.gen

/** A rule of a flag: when its condition matches, the flag serves a `variation` (its key) or a `rollout`.
  * `id`: stable while the rule lives, whatever its position (rules move, others come and go), so the analytics of an
  * experiment stay with its rule. The server gives one to a rule that has none.
  * `description`: a name for people ("EU customers"), shown in the UI and in the experiments of the rule.
  * `disabled`: turned off for now, kept: evaluation skips it (it matches nothing), and so do the rules below it. */
final case class FlagRule(
  rule: String,
  variation: Option[VariantKey] = None,
  rollout: Option[Rollout] = None,
  id: Option[RuleId] = None,
  description: Option[String] = None,
  disabled: Boolean = false
):
  def serve: Serve = Serve(variation, rollout)

object FlagRule:
  given JsonCodec[FlagRule] = DeriveJsonCodec.gen
  def apply(rule: String, variation: VariantKey): FlagRule = FlagRule(rule, Some(variation))
  def apply(rule: String, rollout: Rollout): FlagRule = FlagRule(rule, rollout = Some(rollout))

/** Individual targeting: contexts whose key attribute is one of `values` get `variation` ("anna and bob see grid").
  * `attribute` is the field (`kind.name`, or a bare name when unambiguous) whose values these are; by default the key
  * attribute of the feature, when it has exactly one. Int keys are written as strings ("42"). */
final case class Target(variation: VariantKey, values: List[String], attribute: Option[String] = None)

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
):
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
      rules = config.rules.map(r => r.copy(rollout = r.rollout.map(started(r.id.map(RuleRef.Rule(_)), Some(r.rule), _)))),
      fallthrough = config.fallthrough.copy(rollout = config.fallthrough.rollout.map(started(Some(RuleRef.Fallthrough), None, _)))
    )

/** A share of a checked rollout: the variation by its index in CheckedFlag.variations. */
final case class CheckedWeight(variation: Int, weight: Int)

/** A checked Serve: a variation (its index in CheckedFlag.variations), or a rollout whose field is resolved and whose
  * weights are valid. */
enum CheckedServe:
  case Fixed(variation: Int)
  case Percentage(bucketBy: FieldDescriptor, weights: List[CheckedWeight], seed: Option[Long], experiment: Boolean)

/** A target with its field resolved; its variation by index. */
final case class CheckedTarget(variation: Int, field: FieldDescriptor, values: Set[String])

/** A FlagConfig whose targets and rules are type-checked, whose rollouts are valid and whose variations fit the
  * feature's variation type. Variations by index: `variations` (values) and `keys` are in the flag's order, and the
  * keys of the config resolved to their indexes. */
final case class CheckedFlag(
  on: Boolean,
  variations: List[Json],
  keys: List[VariantKey],
  rules: List[(CheckedRule, CheckedServe)],
  fallthrough: CheckedServe,
  offVariation: Int,
  targets: List[CheckedTarget] = Nil,
  disabled: Set[Int] = Set.empty // the indexes of the rules turned off: still checked, never matching
)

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

    val indexes = config.variations.map(_.key).zipWithIndex.toMap

    def variation(key: VariantKey, what: String): Either[List[String], Int] =
      indexes.get(key).toRight(List(s"$what: no variation '${key.value}'"))

    def serve(value: Serve, what: String): Either[List[String], CheckedServe] =
      value match
        case Serve(Some(key), None) => variation(key, what).map(CheckedServe.Fixed(_))
        case Serve(None, Some(rollout)) => checkRollout(rollout, s"$what rollout")
        case _                          => Left(List(s"$what: serves either a variation or a rollout"))

    /** A string or int field: given, or the feature's single key attribute. */
    def keyLike(named: Option[String], what: String, purpose: String): Either[String, FieldDescriptor] =
      val field = named match
        case Some(name) =>
          FieldDescriptor.resolve(name, feature.fields)(_.kind, _.name).left.map(e => s"$what: $e")
        case None =>
          feature.fields.filter(_.key) match
            case List(key) => Right(key)
            case Nil       => Left(s"$what: no $purpose, and the feature has no key attribute")
            case keys =>
              Left(s"$what: no $purpose, and the feature has several key attributes: ${keys.map(_.qualifiedName).mkString(", ")}")
      field.flatMap { f =>
        if f.`type` == FieldType.StringType || f.`type` == FieldType.IntType then Right(f)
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
      val errors = fieldErrors ++ weightErrors ++ controlErrors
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
      val errors = served.left.toOption.toList.flatten ++
        Option.when(target.values.exists(_.trim.isEmpty))(s"$what: empty values").toList
      field.flatMap(f => if errors.isEmpty then Right(CheckedTarget(served.toOption.get, f, target.values.toSet)) else Left(errors))
    }
    val checkedTargets = targets.collect { case Right(t) => t }
    val targetConflicts = checkedTargets.groupBy(_.field).toList.flatMap { (field, sameField) =>
      sameField.flatMap(t => t.values.map(_ -> t.variation)).groupMap(_._1)(_._2).collect {
        case (value, variations) if variations.distinct.size > 1 =>
          s"Targets: ${field.qualifiedName} '$value' is in the targets of variations ${variations.distinct.sorted.map(i => s"'${config.variations(i).key.value}'").mkString(" and ")}"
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
