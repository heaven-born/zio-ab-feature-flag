package org.bvakulenko.abff.rules

import zio.json.ast.Json
import zio.test.{Spec, ZIOSpecDefault, assertTrue, suite, test}

/** What a server does with a flag from the UI: check it against the feature's description before storing it. */
object FlagCheckerSpec extends ZIOSpecDefault:

  private val feature = FeatureDescription(
    "Layout",
    VariationDescription(VariationTypeName.StringType, Json.Str("list")),
    List(FieldDescriptor("customer", "age", "int"), FieldDescriptor("customer", "country", "string"))
  )

  private val good = FlagConfig(
    feature = "Layout",
    on = true,
    variations = List(Json.Str("list"), Json.Str("grid")),
    rules = List(FlagRule("age >= 18", 1)),
    fallthrough = 0,
    offVariation = 0
  )

  def spec: Spec[Any, Nothing] = suite("FlagChecker")(
    test("accepts a valid flag, with its rules type-checked") {
      val checked = FlagChecker.check(good, feature)
      assertTrue(checked.map(_.rules.map(_._2)) == Right(List(1)))
    },
    test("reports every problem: variation types, rules, variation indices") {
      val bad = good.copy(
        variations = List(Json.Str("list"), Json.Num(2)),
        rules = List(FlagRule("""age = "old"""", 0), FlagRule("age > 1", 5)),
        fallthrough = 7
      )
      assertTrue(
        FlagChecker.check(bad, feature) == Left(
          List(
            "Variation 1 (string): Expected String",
            "Rule 0 'age = \"old\"': Field customer.age (int): Expected Int",
            "Rule 1: no variation 5 (there are 2)",
            "Fallthrough: no variation 7 (there are 2)"
          )
        )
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
    }
  )
