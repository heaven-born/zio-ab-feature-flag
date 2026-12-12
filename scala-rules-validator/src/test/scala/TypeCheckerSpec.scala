package org.bvakulenko.abff.rules

import zio.json.DecoderOps
import org.bvakulenko.abff.rules.TestSyntax.given
import scala.language.implicitConversions
import zio.test.{Spec, ZIOSpecDefault, assertTrue, suite, test}

/** What a server does: it gets the feature descriptions (JSON) published by the SDK and checks rules a UI sends. */
object TypeCheckerSpec extends ZIOSpecDefault:

  /** A tuple feature over (account, cart) and a merchant, plus the ambient context `request`, as the SDK describes it. */
  private val json =
    """[
      |  { "feature": "CrossBorder", "variation": { "type": "boolean", "fallback": false }, "fields": [
      |    { "kind": "account",  "name": "country", "type": "string" },
      |    { "kind": "account",  "name": "age",     "type": "int" },
      |    { "kind": "merchant", "name": "country", "type": "string" },
      |    { "kind": "merchant", "name": "rating",  "type": "double" },
      |    { "kind": "device",   "name": "apps",    "type": "list[string]" },
      |    { "kind": "request",  "name": "region",  "type": "string" }
      |  ] }
      |]""".stripMargin

  private val feature: FeatureDescription =
    json.fromJson[List[FeatureDescription]].fold(error => throw IllegalStateException(error), _.head)

  private def field(kind: String, name: String): FieldDescriptor =
    feature.fields.find(f => f.kind.value == kind && f.name == name).get

  private def error(rule: String): String =
    TypeChecker.check(rule, feature).fold(identity, _ => "the rule was accepted")

  def spec: Spec[Any, Nothing] = suite("TypeChecker")(
    suite("accepted rules")(
      test("resolve fields, qualified or bare when unambiguous") {
        assertTrue(
          TypeChecker.check("""merchant.country = "FR" and age >= 18""", feature) == Right(
            CheckedRule.And(
              CheckedRule.Compare(field("merchant", "country"), CompareOp.Eq, Literal.StringValue("FR")),
              CheckedRule.Compare(field("account", "age"), CompareOp.Gte, Literal.IntValue(18))
            )
          )
        )
      },
      test("widen an int literal for a double field") {
        assertTrue(
          TypeChecker.check("rating > 4", feature) ==
            Right(CheckedRule.Compare(field("merchant", "rating"), CompareOp.Gt, Literal.DoubleValue(4.0)))
        )
      },
      test("check every value of `in`") {
        assertTrue(
          TypeChecker.check("""region in ["eu", "us"]""", feature) ==
            Right(CheckedRule.In(field("request", "region"), List(Literal.StringValue("eu"), Literal.StringValue("us"))))
        )
      },
      test("allow every operator on int, double and string fields") {
        val operators = List("=", "!=", ">", ">=", "<", "<=")
        assertTrue(
          operators.forall(op => TypeChecker.check(s"age $op 18", feature).isRight),
          operators.forall(op => TypeChecker.check(s"rating $op 4.5", feature).isRight),
          operators.forall(op => TypeChecker.check(s"""region $op "eu"""", feature).isRight)
        )
      },
      test("keep or / and structure") {
        assertTrue(
          TypeChecker.check("""(age > 18 and region = "eu") or (age > 21 and region = "us")""", feature).isRight
        )
      }
    ),
    suite("rejected rules")(
      test("an unknown field, with or without a kind") {
        assertTrue(
          error("sku = \"x\"") == "Unknown field 'sku'",
          error("cart.total > 1") == "Unknown field 'cart.total'"
        )
      },
      test("a name several kinds have, without a kind") {
        assertTrue(
          error("""country = "DE"""") ==
            "Ambiguous field 'country', qualify it with its kind: account.country, merchant.country"
        )
      },
      test("a literal of another type") {
        assertTrue(
          error("""age = "old"""") == "Field account.age (int): Expected Int",
          error("""rating > "high"""") == "Field merchant.rating (double): Expected Double",
          error("""region in ["eu", 1]""") == "Field request.region (string): Expected String"
        )
      },
      test("any comparison of a list") {
        assertTrue(
          error("""apps = "wallet"""") ==
            "Field device.apps (list[string]): a list cannot be compared with a value: use contains"
        )
      },
      test("a field type the validator does not know is refused when the description is read") {
        assertTrue(
          FieldType.parse("duration").isLeft,
          """{"kind":"account","name":"since","type":"duration"}""".fromJson[FieldDescriptor].isLeft
        )
      },
      test("a syntax error") {
        assertTrue(error("age >") != "the rule was accepted", error("age > 18 and") != "the rule was accepted")
      }
    )
  )
