package org.bvakulenko.abff.rules

import io.github.iltotore.iron.autoRefine
import zio.json.ast.Json
import org.bvakulenko.abff.rules.TestSyntax.given
import scala.language.implicitConversions
import zio.test.{Spec, ZIOSpecDefault, assertTrue, suite, test}

/** The key a kind declares: features, segments and targets are checked against it. */
object KindKeySpec extends ZIOSpecDefault:

  private def feature(fields: FieldDescriptor*) =
    FeatureDescription(FeatureName("Layout"), VariationDescription(VariationTypeName.StringType, Json.Str("list")), fields.toList)

  private val keys: Map[KindName, Option[KindKey]] = Map(KindName("customer") -> Some(KindKey("id", "int")), KindName("order") -> None)

  def spec: Spec[Any, Nothing] = suite("KindKey")(
    test("a feature marking the declared key passes") {
      assertTrue(FeatureDescription.check(feature(FieldDescriptor("customer", "id", "int", key = true)), keys).isEmpty)
    },
    test("another key, its type, a key of a kind declaring none, or the key unmarked are refused") {
      val errors = List(
        FieldDescriptor("customer", "number", "int", key = true),
        FieldDescriptor("customer", "id", "string", key = true),
        FieldDescriptor("order", "id", "string", key = true),
        FieldDescriptor("customer", "id", "int")
      ).map(f => FeatureDescription.check(feature(f), keys))
      assertTrue(errors.forall(_.size == 1))
    },
    test("a segment lists keys of its kind's type, and needs a key") {
      assertTrue(
        Segment.check(Segment("staff", "customer", List("1", "42")), Some(KindKey("id", "int"))).isEmpty,
        Segment.check(Segment("staff", "customer", List("1", "anna")), Some(KindKey("id", "int"))).size == 1,
        Segment.check(Segment("staff", "order", List("a")), None).size == 1
      )
    },
    test("an experiment buckets by the key of a kind, a plain rollout by any string or int field") {
      val f = feature(FieldDescriptor("customer", "id", "int", key = true), FieldDescriptor("customer", "email", "string"))
      val list = VariantKey("list")
      def flag(experiment: Boolean) = FlagConfig(FeatureName("Layout"), on = true, List(Variation(list, Json.Str("list"))), Nil,
        Serve.rollout(Rollout(List(WeightedVariation(list, 100000)), bucketBy = Some("customer.email"), experiment = experiment)), list)
      assertTrue(
        FlagChecker.check(flag(false), f).isRight,
        FlagChecker.check(flag(true), f).left.exists(_.exists(_.contains("bucket by customer.id")))
      )
    },
    test("a description is checked: its fallback, enum values and fields") {
      val bad = FeatureDescription(FeatureName("Look"), VariationDescription("enum", Json.Str("Blue"), List("Light", "Light")),
        List(FieldDescriptor("customer", "id", "string"), FieldDescriptor("customer", "id", "string")))
      assertTrue(FeatureDescription.check(bad, keys).size == 3, FeatureDescription.check(feature(FieldDescriptor("customer", "id", "int", key = true)), keys).isEmpty)
    },
    test("targets list values of their attribute's type") {
      val f = feature(FieldDescriptor("customer", "id", "int", key = true))
      val list = VariantKey("list")
      val config = FlagConfig(FeatureName("Layout"), on = true, List(Variation(list, Json.Str("list"))), Nil, Serve.variation(list), list,
        targets = List(Target(list, List("7", "anna"))))
      assertTrue(FlagChecker.check(config, f).left.exists(_.exists(_.contains("'anna' is not int"))))
    }
  )
