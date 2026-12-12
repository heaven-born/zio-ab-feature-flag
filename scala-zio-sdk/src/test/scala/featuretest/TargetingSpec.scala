package org.bvakulenko.zio.abff.featuretest

import io.github.iltotore.iron.autoRefine
import org.bvakulenko.zio.abff.featuretest.TestSyntax.given
import scala.language.implicitConversions
import org.bvakulenko.zio.abff.FeatureName
import org.bvakulenko.zio.abff.{Attribute, ContextKind, EvaluationReason, Feature, FeatureService, FeatureServiceLive, FlagChecker, FlagConfig, FlagRule, Key, Segment, Serve, Target, VariationType}
import org.bvakulenko.zio.abff.flag.{FlagStoreLive, TestFlags}
import org.bvakulenko.zio.abff.schema.{FeatureFamily, FeatureSchemas}
import ShopFixtures.requestContext

import zio.ZIO
import zio.json.ast.Json
import zio.test.{Spec, ZIOSpecDefault, assertTrue, suite, test}

import java.time.LocalDate
import scala.language.implicitConversions
import ShopFixtures.{keyed, given}

final case class Visitor(id: String, email: String, tags: List[String], appVersion: String, since: LocalDate)
object Visitor:
  given ContextKind[Visitor, "visitor"] = ContextKind[Visitor, "visitor"](
    "id"         -> Key(_.id),
    "email"      -> Attribute(_.email),
    "tags"       -> Attribute(_.tags),
    "appVersion" -> Attribute(_.appVersion),
    "since"      -> Attribute(_.since)
  )

enum Theme derives VariationType:
  case Light, Dark, Contrast

enum VisitorFeatures[T, V](val fallback: V) extends Feature[T, V]:
  case Beta extends VisitorFeatures[Visitor, Boolean](false)
  case Layout extends VisitorFeatures[Visitor, String]("list")
  case Look extends VisitorFeatures[Visitor, Theme](Theme.Light)

object VisitorFeatures:
  given FeatureFamily[VisitorFeatures] = FeatureFamily.derived

/** Operators beyond comparisons, individual targets, segments and TestFlags. */
object TargetingSpec extends ZIOSpecDefault:

  import VisitorFeatures.*

  private val schemas = FeatureSchemas[VisitorFeatures, RequestContext]

  private val anna = Visitor("anna", "anna@acme.com", List("vip", "early"), "2.4.1", LocalDate.of(2024, 3, 1))
  private val bob = Visitor("bob", "bob@mail.org", Nil, "2.0.0-beta.3", LocalDate.of(2025, 6, 15))

  private val staff = Segment("staff", "visitor", List("bob", "carl"))

  private def service(flags: FlagConfig*)(segments: Segment*): FeatureService[VisitorFeatures, RequestContext] =
    val compiled = flags.map(f => schemas.compileFlag(f, segments.toList).fold(e => throw IllegalArgumentException(e.mkString("; ")), identity))
    FeatureServiceLive[VisitorFeatures, RequestContext](schemas, FlagStoreLive[VisitorFeatures](compiled.toMap))

  /** Beta serves true when the rule matches. */
  private def beta(rule: String) =
    service(FlagConfig(FeatureName("Beta"), on = true, keyed(Json.Bool(false), Json.Bool(true)), List(FlagRule(rule, 1)), Serve.variation(0), 0))(staff)

  private def matches(rule: String) =
    for
      a <- beta(rule)(Beta).variation(anna)
      b <- beta(rule)(Beta).variation(bob)
    yield (a, b)

  def spec: Spec[Any, Any] = suite("targeting")(
    test("contains, startsWith, endsWith, matches, version and date comparisons") {
      for
        tags     <- matches("""tags contains "vip"""")
        domain   <- matches("""email endsWith "@acme.com"""")
        prefix   <- matches("""email startsWith "bo"""")
        regex    <- matches("""email matches "^[a-z]+@mail\\.org$"""")
        version  <- matches("""version(appVersion) >= "2.1"""")
        preview  <- matches("""version(appVersion) < "2.0.0"""")
        date     <- matches("""since < "2025-01-01"""")
        segment  <- matches("""segment "staff"""")
      yield assertTrue(
        tags == (true, false),
        domain == (true, false),
        prefix == (false, true),
        regex == (false, true),
        version == (true, false),
        preview == (false, true), // a pre-release comes before its release
        date == (true, false),
        segment == (false, true)
      )
    },
    test("operators are type-checked") {
      assertTrue(
        schemas.compile(0, """age contains 1""").isLeft,
        schemas.compile(0, """since startsWith "2"""").left.toOption.exists(_.contains("works on strings")),
        schemas.compile(0, """since > "yesterday"""").left.toOption.exists(_.contains("Expected a date")),
        schemas.compile(0, """version(appVersion) > "two"""").left.toOption.exists(_.contains("is not a version")),
        schemas.compile(0, """segment "nope"""").left.toOption.contains("Unknown segment 'nope'")
      )
    },
    test("targets come before rules; segments are used by rules") {
      val layout = FlagConfig(
        FeatureName("Layout"),
        on = true,
        keyed(Json.Str("list"), Json.Str("grid"), Json.Str("cards")),
        rules = List(FlagRule("""segment "staff"""", 2)),
        fallthrough = Serve.variation(0),
        offVariation = 0,
        targets = List(Target(1, List("anna", "bob")))
      )
      val features = service(layout)(staff)
      val carl = bob.copy(id = "carl")
      for
        a <- features(Layout).variationDetail(anna)
        b <- features(Layout).variationDetail(bob)
        c <- features(Layout).variationDetail(carl)
        d <- features(Layout).variationDetail(carl.copy(id = "dora"))
      yield assertTrue(
        a.value == "grid" && a.reason == EvaluationReason.TargetMatch,
        b.value == "grid" && b.reason == EvaluationReason.TargetMatch, // bob is staff, but targeted first
        c.value == "cards" && c.reason == EvaluationReason.RuleMatch(0),
        d.value == "list"
      )
    },
    test("an enum serves its cases by name, and no other value") {
      val look = schemas.descriptions.find(_.feature == FeatureName("Look")).get
      def flag(values: String*) =
        FlagConfig(FeatureName("Look"), on = true, keyed(values.map(Json.Str(_))*), List(FlagRule("""tags contains "vip"""", 1)), Serve.variation(0), 0)
      val wrong = FlagChecker.check(flag("Light", "Blue"), look)
      for
        a <- service(flag("Light", "Dark"))()(Look).variation(anna)
        b <- service(flag("Light", "Dark"))()(Look).variation(bob)
      yield assertTrue(
        look.variation.`type`.name == "enum",
        look.variation.values == List("Light", "Dark", "Contrast"),
        look.variation.fallback == Json.Str("Light"),
        a == Theme.Dark,
        b == Theme.Light,
        wrong == Left(List("Variation 1 (enum): a variation is a value of the feature's type (Expected one of Light, Dark, Contrast)"))
      )
    },
    test("TestFlags set typed values from code, for everyone or by key") {
      type Flags = TestFlags[VisitorFeatures, RequestContext]
      type Features = FeatureService[VisitorFeatures, RequestContext]
      val program =
        for
          before <- ZIO.serviceWithZIO[Features](_(Beta).variation(anna))
          _      <- ZIO.serviceWithZIO[Flags](_.set(Beta, true))
          _      <- ZIO.serviceWithZIO[Flags](_.set(Layout, "grid", "bob"))
          beta   <- ZIO.serviceWithZIO[Features](_(Beta).variation(anna))
          annas  <- ZIO.serviceWithZIO[Features](_(Layout).variation(anna))
          bobs   <- ZIO.serviceWithZIO[Features](_(Layout).variation(bob))
          _      <- ZIO.serviceWithZIO[Flags](_.clear(Beta))
          after  <- ZIO.serviceWithZIO[Features](_(Beta).variation(anna))
        yield assertTrue(!before, beta, annas == "list", bobs == "grid", !after)
      program.provideSome[RequestContext](
        zio.ZLayer.succeed(schemas),
        TestFlags.layer[VisitorFeatures, RequestContext],
        FeatureServiceLive.layer[VisitorFeatures, RequestContext]()
      )
    }
  ).provideLayer(requestContext)
