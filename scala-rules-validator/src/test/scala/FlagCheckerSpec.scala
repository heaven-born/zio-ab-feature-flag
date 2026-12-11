package org.bvakulenko.abff.rules

import zio.json.ast.Json
import zio.test.{Spec, ZIOSpecDefault, assertTrue, suite, test}

/** What a server does with a flag from the UI: check it against the feature's description before storing it. */
object FlagCheckerSpec extends ZIOSpecDefault:

  private val feature = FeatureDescription(
    FeatureName("Layout"),
    VariationDescription(VariationTypeName.StringType, Json.Str("list")),
    List(
      FieldDescriptor("customer", "id", "string", key = true),
      FieldDescriptor("customer", "age", "int"),
      FieldDescriptor("customer", "country", "string")
    )
  )

  private val good = FlagConfig(
    feature = FeatureName("Layout"),
    on = true,
    variations = List(Json.Str("list"), Json.Str("grid")),
    rules = List(FlagRule("age >= 18", 1)),
    fallthrough = Serve.variation(0),
    offVariation = 0
  )

  def spec: Spec[Any, Nothing] = suite("FlagChecker")(
    test("accepts a valid flag, with its rules type-checked") {
      val checked = FlagChecker.check(good, feature)
      assertTrue(checked.map(_.rules.map(_._2)) == Right(List(CheckedServe.Fixed(1))))
    },
    test("reports every problem: variation types, rules, variation indices") {
      val bad = good.copy(
        variations = List(Json.Str("list"), Json.Num(2)),
        rules = List(FlagRule("""age = "old"""", 0), FlagRule("age > 1", 5)),
        fallthrough = Serve.variation(7)
      )
      assertTrue(
        FlagChecker.check(bad, feature) == Left(
          List(
            "Variation 1 (string): Expected String",
            "Rule 1 'age = \"old\"': Field customer.age (int): Expected Int",
            "Rule 2: no variation 5 (there are 2)",
            "Fallthrough: no variation 7 (there are 2)"
          )
        )
      )
    },
    test("checks rollouts: weights, variations, bucketBy; bucketBy defaults to the key attribute") {
      def rollout(weights: (Int, Int)*) = Rollout(weights.toList.map(WeightedVariation(_, _)))
      val byKey = good.copy(fallthrough = Serve.rollout(rollout(0 -> 50000, 1 -> 50000)))
      val bad = good.copy(
        rules = List(
          FlagRule("age >= 18", rollout(0 -> 50000, 3 -> 40000)),
          FlagRule("age >= 18", rollout(0 -> 100000).copy(bucketBy = Some("age"))),
          FlagRule("age >= 18", rollout(0 -> 100000).copy(bucketBy = Some("nope"))),
          FlagRule("age >= 18", rollout(0 -> 100000, 1 -> 0).copy(experiment = true, control = Some(1)))
        ),
        fallthrough = Serve(Some(0), Some(rollout(0 -> 100000)))
      )
      assertTrue(
        FlagChecker.check(byKey, feature).map(_.fallthrough) ==
          Right(CheckedServe.Percentage(feature.fields.head, rollout(0 -> 50000, 1 -> 50000).weights, None, false)),
        FlagChecker.check(bad, feature) == Left(
          List(
            "Rule 1 rollout weight 1: no variation 3 (there are 2)",
            "Rule 1 rollout: weights sum to 90000, not 100000 (100%)",
            "Rule 3 rollout: Unknown field 'nope'",
            "Rule 4 rollout: the control, variation 1, has no share of the rollout",
            "Fallthrough: serves either a variation or a rollout"
          )
        )
      )
    },
    test("buckets as LaunchDarkly does") {
      // LaunchDarkly's reference values for hash key "hashKey", salt "saltyA"
      val buckets = List("userKeyA", "userKeyB", "userKeyC").map(Bucketing.bucket("hashKey.saltyA", _))
      assertTrue(
        buckets.zip(List(0.42157587, 0.6708485, 0.10343106)).forall((b, expected) => math.abs(b - expected) < 1e-7)
      )
    },
    test("checks targets: variations, and a key in the targets of two variations") {
      val bad = good.copy(targets = List(Target(1, List("anna", "bob")), Target(0, List("bob")), Target(4, List("x"))))
      assertTrue(
        FlagChecker.check(bad, feature) == Left(
          List(
            "Target 3: no variation 4 (there are 2)",
            "Targets: customer.id 'bob' is in the targets of variations 0 and 1"
          )
        )
      )
    },
    test("evaluates as the SDK: off, targets, rules (with segments and new operators), fallthrough") {
      val staff = Segment("staff", "customer", List("carl"))
      val flag = good.copy(
        rules = List(FlagRule("""segment "staff"""", 0), FlagRule("""country startsWith "D" and age >= 18""", 1)),
        targets = List(Target(1, List("bob")))
      )
      val checked = FlagChecker.check(flag, feature, List(staff)).toOption.get
      def eval(id: String, country: String, age: Int) =
        val e = FlagEvaluator.evaluate(FeatureName("Layout"), checked, Map(
          "customer.id" -> Json.Str(id), "customer.country" -> Json.Str(country), "customer.age" -> Json.Num(age)
        ))
        (e.value, e.reason, e.ruleIndex)
      assertTrue(
        eval("bob", "US", 10) == (Json.Str("grid"), "TargetMatch", None),
        eval("carl", "DE", 30) == (Json.Str("list"), "RuleMatch", Some(0)),
        eval("anna", "DE", 30) == (Json.Str("grid"), "RuleMatch", Some(1)),
        eval("dora", "US", 30) == (Json.Str("list"), "Fallthrough", None),
        FlagEvaluator.evaluate(FeatureName("Layout"), checked.copy(on = false), Map.empty).reason == "Off",
        FlagChecker.check(flag, feature).left.toOption.exists(_.exists(_.contains("Unknown segment 'staff'")))
      )
    },
    test("the code fits the server's description if it has all of it: type, enum values, fields") {
      val server = feature.copy(fields = feature.fields.take(2))
      val enumFeature = FeatureDescription(FeatureName("Look"), VariationDescription("enum", Json.Str("Light"), List("Light", "Dark")), Nil)
      val (problems, unpublished) = FeatureCompatibility.check(List(feature, enumFeature.copy(feature = FeatureName("New"))), List(server))
      assertTrue(
        problems.isEmpty, // the code has a field more
        unpublished == List(FeatureName("New")),
        FeatureCompatibility.problems(feature.copy(variation = VariationDescription("int", Json.Num(1))), server) ==
          List("Layout: its variations are string on the server, int in the code"),
        FeatureCompatibility.problems(feature.copy(fields = feature.fields.drop(1)), server) ==
          List("Layout: the code has no field customer.id (string)"),
        FeatureCompatibility.problems(enumFeature.copy(variation = enumFeature.variation.copy(values = List("Light"))), enumFeature) ==
          List("Look: the enum in the code has no Dark")
      )
    },
    test("compares versions") {
      assertTrue(
        Versions.compare("2.10", "2.9").contains(1),
        Versions.compare("2.0", "2.0.0").contains(0),
        Versions.compare("1.0.0-rc.1", "1.0.0").contains(-1),
        Versions.compare("1.0.0-alpha", "1.0.0-beta").contains(-1),
        Versions.compare("v3", "2.99").contains(1),
        Versions.compare("two", "1").isEmpty
      )
    },
    test("checks variation values by type") {
      assertTrue(
        VariationTypeName.fits("int", Json.Num(3)).isRight,
        VariationTypeName.fits("int", Json.Num(3.5)).isLeft,
        VariationTypeName.fits("double", Json.Num(3)).isRight,
        VariationTypeName.fits("boolean", Json.Str("true")).isLeft,
        VariationTypeName.fits("json", Json.Obj("a" -> Json.Num(1))).isRight
      )
    },
    test("an experiment keeps its start until who gets which variation changes") {
      val split = Rollout(List(WeightedVariation(0, 50000), WeightedVariation(1, 50000)), experiment = true)
      val stored = FlagConfig.withExperimentStarts(good.copy(fallthrough = Serve.rollout(split)), None, now = 100, storedSince = 0)
      def save(f: Rollout => Rollout) =
        FlagConfig.withExperimentStarts(stored.copy(fallthrough = Serve.rollout(f(split))), Some(stored), now = 200, storedSince = 0)
          .fallthrough.rollout.flatMap(_.startedAt)
      assertTrue(
        stored.fallthrough.rollout.flatMap(_.startedAt) == Some(100L),
        save(_.copy(control = Some(1))) == Some(100L),
        save(_.copy(weights = List(WeightedVariation(0, 10000), WeightedVariation(1, 90000)))) == Some(200L),
        save(_.copy(seed = Some(7))) == Some(200L),
        save(_.copy(experiment = false)) == None
      )
    }
  )
