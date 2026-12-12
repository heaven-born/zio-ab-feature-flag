package org.bvakulenko.zio.abff.featuretest

import org.bvakulenko.zio.abff.featuretest.TestSyntax.given
import scala.language.implicitConversions
import org.bvakulenko.zio.abff.FeatureName
import org.bvakulenko.zio.abff.{VariantKey, ContextKind, ErrorKind, EvaluationDetail, EvaluationReason, FeatureDescription, FieldDescriptor, FlagConfig, FlagRule, Key, Rollout, Serve, VariationDescription, Weight, WeightedVariation}
import zio.json.ast.Json
import org.bvakulenko.zio.abff.schema.FeatureSchemas
import ShopFeatures.*
import ShopFixtures.*

import org.bvakulenko.zio.abff.{EvaluationHook, ExperimentUnit, FeatureServiceLive, HookContext, KindName, MetricDescription, MetricName, RuleId, RuleRef}
import org.bvakulenko.zio.abff.analytics.Analytics
import org.bvakulenko.zio.abff.flag.FlagStoreLive

import zio.{Ref, UIO, ZIO, ZLayer}
import zio.json.DecoderOps
import zio.test.{Spec, ZIOSpecDefault, assertTrue, suite, test}
import scala.language.implicitConversions
import ShopFixtures.given

/** Rules come as text (as from a server), are checked against the feature's context and choose the variation.
  * The shop features are Boolean: a flag of the fixtures serves true when one of its rules matches, else false.
  * Context fields are named `kind.name`; a rule may drop the kind when only one kind has that name (as in SQL).
  * Every context also has the fields of the ambient context RequestContext (kind "request"). */
object VariationSpec extends ZIOSpecDefault:

  private def rejected(feature: ShopFeatures[?, ?], text: String): String =
    rule(feature, text).fold(identity, _ => "the rule was accepted")

  def spec: Spec[Any, Any] = suite("variation")(
    suite("single type: Checkout over Account")(
      test("the context has the attributes of the type and of the ambient context, qualified by KIND") {
        assertTrue(
          fieldsOf(Checkout) == Map(
            "account.id" -> "string",
            "account.country" -> "string",
            "account.age" -> "int",
            "request.region" -> "string"
          )
        )
      },
      test("rules see every attribute of the value") {
        val feature = service(Checkout -> """age >= 18 and country in ["DE", "AT"]""")
        for
          matching  <- feature(Checkout).variation(adult)
          tooYoung  <- feature(Checkout).variation(teen)
          elsewhere <- feature(Checkout).variation(french)
        yield assertTrue(matching == true, tooYoung == false, elsewhere == false)
      },
      test("a field can be named with or without its kind") {
        val qualified = service(Checkout -> "account.age >= 18")
        val bare = service(Checkout -> "age >= 18")
        for
          q1 <- qualified(Checkout).variation(adult)
          q2 <- qualified(Checkout).variation(teen)
          b1 <- bare(Checkout).variation(adult)
          b2 <- bare(Checkout).variation(teen)
        yield assertTrue(q1 == true, q2 == false, b1 == q1, b2 == q2)
      }
    ),
    suite("key attribute")(
      test("is an ordinary attribute, marked as the key in the descriptions") {
        val checkout = schemas.descriptions.find(_.feature == FeatureName("Checkout")).toList.flatMap(_.fields)
        assertTrue(
          checkout.filter(_.key) == List(FieldDescriptor("account", "id", "string", key = true)),
          fieldsOf(Checkout).get("account.id").contains("string")
        )
      },
      test("of a union, when every member marks the same attribute") {
        val payments = schemas.descriptions.find(_.feature == FeatureName("Payments")).toList.flatMap(_.fields)
        assertTrue(payments.filter(_.key).map(_.qualifiedName) == List("account.id"))
      },
      test("a union whose members mark different attributes is rejected") {
        ZIO.attempt(FeatureSchemas[KeyConflictFeatures, RequestContext]).either.map { result =>
          assertTrue(
            result.left.map(_.getMessage) ==
              Left("Union members of kind 'account' have different key attributes: id, sessionId")
          )
        }
      },
      test("a kind has at most one key") {
        ZIO.attempt(ContextKind[Cart, "cart"]("total" -> Key(_.items), "items" -> Key(_.items))).either.map {
          result => assertTrue(result.left.map(_.getMessage) == Left("requirement failed: Kind 'cart' has several key attributes: total, items"))
        }
      }
    ),
    suite("union: Payments over Account | GuestAccount")(
      test("the context has only the attributes common to all members, under their common KIND") {
        assertTrue(
          fieldsOf(Payments) == Map("account.id" -> "string", "account.country" -> "string", "request.region" -> "string")
        )
      },
      test("one rule applies to a value of either member") {
        val feature = service(Payments -> """country = "DE"""")
        for
          account    <- feature(Payments).variation(adult)
          guest      <- feature(Payments).variation(germanGuest)
          otherAcc   <- feature(Payments).variation(french)
          otherGuest <- feature(Payments).variation(frenchGuest)
        yield assertTrue(account == true, guest == true, otherAcc == false, otherGuest == false)
      },
      test("the common KIND qualifies the fields for every member") {
        val feature = service(Payments -> """account.country = "DE"""")
        for
          account <- feature(Payments).variation(adult)
          guest   <- feature(Payments).variation(germanGuest)
        yield assertTrue(account == true, guest == true)
      },
      test("a rule on an attribute that only one member has is rejected") {
        assertTrue(
          rejected(Payments, "age >= 18") == "Unknown field 'age'",
          rejected(Payments, """account.sessionId = "s-1"""") == "Unknown field 'account.sessionId'"
        )
      }
    ),
    suite("tuple: Upsell over (Account, Cart)")(
      test("the context has the attributes of every element, qualified by KIND") {
        assertTrue(
          fieldsOf(Upsell) == Map(
            "account.id" -> "string",
            "account.country" -> "string",
            "account.age" -> "int",
            "cart.total" -> "double",
            "cart.items" -> "int",
            "request.region" -> "string"
          )
        )
      },
      test("a rule can combine attributes of different elements") {
        val feature = service(Upsell -> "account.age >= 18 and cart.total > 100.0")
        for
          both     <- feature(Upsell).variation(adult, bigCart)
          tooYoung <- feature(Upsell).variation(teen, bigCart)
          tooSmall <- feature(Upsell).variation(adult, smallCart)
        yield assertTrue(both == true, tooYoung == false, tooSmall == false)
      },
      test("names that only one element has can drop the kind; an int literal fits a double field") {
        val feature = service(Upsell -> "age >= 18 and total > 100")
        for
          both     <- feature(Upsell).variation(adult, bigCart)
          tooSmall <- feature(Upsell).variation(adult, smallCart)
        yield assertTrue(both == true, tooSmall == false)
      },
      test("a tuple value works like separate arguments") {
        val feature = service(Upsell -> "cart.total > 100.0")
        val pair: (Account, Cart) = (adult, bigCart)
        feature(Upsell).variation(pair).map(r => assertTrue(r == true))
      }
    ),
    suite("tuple with a shared attribute name: CrossBorder over (Account, Merchant)")(
      test("each qualified name reads its own element") {
        val feature = service(CrossBorder -> """account.country = "DE" and merchant.country = "FR"""")
        for
          deToFr <- feature(CrossBorder).variation(adult, frenchShop)
          frToDe <- feature(CrossBorder).variation(french, germanShop)
          deToDe <- feature(CrossBorder).variation(adult, germanShop)
        yield assertTrue(deToFr == true, frToDe == false, deToDe == false)
      },
      test("the shared name without a kind is rejected as ambiguous") {
        assertTrue(
          rejected(CrossBorder, """country = "DE"""") ==
            "Ambiguous field 'country', qualify it with its kind: account.country, merchant.country"
        )
      },
      test("a name only one element has still works without a kind") {
        val feature = service(CrossBorder -> "rating > 4.0")
        for
          good <- feature(CrossBorder).variation(adult, germanShop)
          bad  <- feature(CrossBorder).variation(adult, frenchShop)
        yield assertTrue(good == true, bad == false)
      }
    ),
    suite("tuple of three: Mobile over (Account, Device, Cart)")(
      test("a rule can use all three elements") {
        val feature = service(Mobile -> """device.os = "ios" and (account.country != "FR" and cart.items >= 2)""")
        for
          all3       <- feature(Mobile).variation(adult, iphone, bigCart)
          otherOs    <- feature(Mobile).variation(adult, android, bigCart)
          fromFrance <- feature(Mobile).variation(french, iphone, bigCart)
          fewItems   <- feature(Mobile).variation(adult, iphone, smallCart)
        yield assertTrue(all3 == true, otherOs == false, fromFrance == false, fewItems == false)
      }
    ),
    suite("subtype: Staff over the trait Person")(
      test("the context is the trait's kind") {
        assertTrue(fieldsOf(Staff) == Map("person.name" -> "string", "request.region" -> "string"))
      },
      test("a subtype with a ContextKind of its own is read with the trait's ContextKind") {
        val feature = service(Staff -> """person.name = "ann"""")
        for
          employee <- feature(Staff).variation(ann)
          other    <- feature(Staff).variation(Employee("bob", "ops"))
        yield assertTrue(employee == true, other == false)
      },
      test("the subtype's own attributes are not part of the context") {
        assertTrue(rejected(Staff, """team = "ops"""") == "Unknown field 'team'")
      }
    ),
    suite("several features over one type")(
      test("each feature has its own rules") {
        val feature = service(Checkout -> "age >= 18", CheckoutV2 -> "age >= 40")
        for
          v1 <- feature(Checkout).variation(adult)
          v2 <- feature(CheckoutV2).variation(adult)
        yield assertTrue(v1 == true, v2 == false)
      }
    ),
    suite("one type per attribute of a kind, in all features")(
      test("an attribute of a kind with different types in different features is rejected") {
        ZIO.attempt(FeatureSchemas[AgeConflictFeatures, RequestContext]).either.map { result =>
          assertTrue(
            result.left.map(_.getMessage) == Left(
              "An attribute of a kind must have one type in all features: account.age is int in Current but string in Legacy. " +
                "Give it one type, e.g. by converting the value in its Attribute."
            )
          )
        }
      },
      test("types of one kind converting the value in their Attribute to one type are accepted") {
        val ages = FeatureSchemas[ConvertedAgeFeatures, RequestContext].descriptions
          .map(_.fields.find(_.qualifiedName == "account.age"))
        assertTrue(ages == List(Some(FieldDescriptor("account", "age", "int")), Some(FieldDescriptor("account", "age", "int"))))
      }
    ),
    suite("ambient context: RequestContext")(
      test("rules see its attributes, taken from the environment") {
        val feature = service(Checkout -> """region = "eu" and age >= 18""")
        val checked = feature(Checkout).variation(adult)
        for
          inEu <- checked.provideLayer(ZLayer.succeed(eu))
          inUs <- checked.provideLayer(ZLayer.succeed(us))
        yield assertTrue(inEu == true, inUs == false)
      },
      test("its fields are qualified by its kind in every feature, tuples included") {
        val feature = service(Upsell -> """request.region = "us" and cart.items >= 2""")
        val checked = feature(Upsell).variation(adult, bigCart)
        for
          inEu <- checked.provideLayer(ZLayer.succeed(eu))
          inUs <- checked.provideLayer(ZLayer.succeed(us))
        yield assertTrue(inEu == false, inUs == true)
      }
    ),
    suite("rule checking")(
      test("an unknown field is rejected, with or without a kind") {
        assertTrue(
          rejected(Checkout, """rating > 4.0""") == "Unknown field 'rating'",
          rejected(Checkout, """merchant.country = "DE"""") == "Unknown field 'merchant.country'"
        )
      },
      test("a literal of the wrong type is rejected") {
        assertTrue(
          rejected(Checkout, """age = "old"""") == "Field account.age (int): Expected Int",
          rejected(Checkout, """country in ["DE", 1]""") == "Field account.country (string): Expected String"
        )
      },
      test("a list field cannot be compared with a literal") {
        val message = "Field device.apps (list[string]): a list cannot be compared with a value: use contains"
        assertTrue(
          rejected(Mobile, """apps = "wallet"""") == message,
          rejected(Mobile, """apps > "a"""") == message,
          rejected(Mobile, """apps in ["wallet"]""") == message
        )
      },
      test("a syntax error is rejected") {
        assertTrue(rejected(Checkout, "age >") != "the rule was accepted")
      }
    ),
    suite("feature descriptions, for a server or UI to check rules")(
      test("describe every field of every case, the ambient context included") {
        val upsell = schemas.descriptions.find(_.feature == FeatureName("Upsell"))
        assertTrue(
          schemas.descriptions.map(_.feature) == ShopFeatures.values.toList.map(_.toString),
          upsell.exists(_.fields.contains(FieldDescriptor("account", "age", "int"))),
          upsell.exists(_.fields.contains(FieldDescriptor("request", "region", "string"))),
          schemas.descriptions
            .find(_.feature == FeatureName("Mobile"))
            .exists(_.fields.contains(FieldDescriptor("device", "apps", "list[string]")))
        )
      },
      test("round-trip through JSON") {
        assertTrue(schemas.descriptionsJson.fromJson[List[FeatureDescription]] == Right(schemas.descriptions))
      },
      test("name features, not their index: the index stays inside the SDK") {
        assertTrue(
          !schemas.descriptionsJson.contains("index"),
          ShopFeatures.values.toList.forall(f => schemas.indexOf(FeatureName(f.toString)).contains(f.ordinal)),
          schemas.indexOf(FeatureName("NoSuchFeature")).isEmpty
        )
      }
    ),
    suite("rules")(
      test("without a flag the feature serves its fallback") {
        service()(Checkout).variationDetail(adult).map { detail =>
          assertTrue(detail == EvaluationDetail(false, None, EvaluationReason.Error(ErrorKind.FlagNotFound)))
        }
      },
      test("any one of several rules is enough") {
        val feature = service(Checkout -> """country = "FR"""", Checkout -> "age >= 18")
        for
          firstOnly  <- feature(Checkout).variation(Account("x", "FR", 10))
          secondOnly <- feature(Checkout).variation(adult)
          neither    <- feature(Checkout).variation(teen)
        yield assertTrue(firstOnly == true, secondOnly == true, neither == false)
      },
      test("or inside one rule works like several rules") {
        val feature = service(Checkout -> """(country = "FR") or (age >= 18)""")
        for
          firstOnly <- feature(Checkout).variation(Account("x", "FR", 10))
          neither   <- feature(Checkout).variation(teen)
        yield assertTrue(firstOnly == true, neither == false)
      },
      test("only the rules of the checked feature case are used") {
        // Checkout and Payments both see `country`, but the rule belongs to Payments only
        val feature = service(Payments -> """country = "DE"""")
        for
          checkout <- feature(Checkout).variation(adult)
          payments <- feature(Payments).variation(adult)
        yield assertTrue(checkout == false, payments == true)
      }
    ),
    suite("flags")(
      test("serve variations of every type, by rule") {
        val offers = offerService(
          flag("Layout", List(Json.Str("list"), Json.Str("grid")), FlagRule("age >= 18", 1)),
          flag("MaxItems", List(Json.Num(10), Json.Num(25)), FlagRule("cart.total > 100", 1)),
          flag("Discount", List(Json.Num(0), Json.Num(0.15)), FlagRule("""country = "DE"""", 1)),
          flag("Promo", List(promoJson("none", 0), promoJson("spring", 20)), FlagRule("age >= 18", 1))
        )
        for
          layout   <- offers(OfferFeatures.Layout).variation(adult)
          max      <- offers(OfferFeatures.MaxItems).variation(adult, bigCart)
          discount <- offers(OfferFeatures.Discount).variation(germanGuest)
          promo    <- offers(OfferFeatures.Promo).variation(adult)
        yield assertTrue(layout == "grid", max == 25, discount == 0.15, promo == PromoBanner("spring", 20))
      },
      test("the first matching rule wins; without a match, the fallthrough") {
        val offers = offerService(
          flag("Layout", List(Json.Str("list"), Json.Str("grid"), Json.Str("cards")),
            FlagRule("""country = "FR"""", 2), FlagRule("age >= 18", 1))
        )
        for
          french <- offers(OfferFeatures.Layout).variationDetail(french)
          adult  <- offers(OfferFeatures.Layout).variationDetail(adult)
          teen   <- offers(OfferFeatures.Layout).variationDetail(teen)
        yield assertTrue(
          french == EvaluationDetail("cards", Some[VariantKey](2), EvaluationReason.RuleMatch(0)),
          adult == EvaluationDetail("grid", Some[VariantKey](1), EvaluationReason.RuleMatch(1)),
          teen == EvaluationDetail("list", Some[VariantKey](0), EvaluationReason.Fallthrough())
        )
      },
      test("an off flag serves its off variation, whatever the rules") {
        val offers = offerService(
          flag("Layout", List(Json.Str("list"), Json.Str("grid")), FlagRule("age >= 18", 1))
            .copy(on = false, offVariation = 1, fallthrough = Serve.variation(0))
        )
        offers(OfferFeatures.Layout).variationDetail(teen).map { detail =>
          assertTrue(detail == EvaluationDetail("grid", Some[VariantKey](1), EvaluationReason.Off))
        }
      },
      test("a failing evaluation serves the fallback, with the error as the reason") {
        val offers = offerService(flag("Layout", List(Json.Str("list"), Json.Str("grid")), FlagRule("""country = "DE"""", 1)))
        offers(OfferFeatures.Layout).variationDetail(Account("x", null, 30)).map { detail =>
          assertTrue(
            detail.value == "list",
            detail.variant.isEmpty,
            detail.reason.isInstanceOf[EvaluationReason.Error]
          )
        }
      },
      test("hooks run around evaluations: before in order, then after or error, and finallyAfter, in reverse") {
        val schemas = FeatureSchemas[OfferFeatures, RequestContext]
        val layout = schemas.compileFlag(flag("Layout", List(Json.Str("list"), Json.Str("grid")), FlagRule("age >= 18", 1))).toOption.get
        for
          log <- Ref.make(Vector.empty[String])
          dying = EvaluationHook.onEvaluation((_, _) => ZIO.die(RuntimeException("a broken hook")))
          offers = FeatureServiceLive[OfferFeatures, RequestContext](
                     schemas, FlagStoreLive(Map(layout)), hooks = List(recording(log, "A"), dying, recording(log, "B"))
                   )
          served <- offers(OfferFeatures.Layout).variation(adult)
          fallback <- offers(OfferFeatures.MaxItems).variation(adult, bigCart) // no flag
          calls <- log.get
        yield assertTrue(
          served == "grid",
          fallback == 10,
          calls == Vector(
            "A before Layout", "B before Layout",
            "B after 1 key a-1 country DE", "A after 1 key a-1 country DE",
            "B finally grid", "A finally grid",
            "A before MaxItems", "B before MaxItems",
            "B error FlagNotFound", "A error FlagNotFound",
            "B finally 10", "A finally 10"
          )
        )
      },
      test("an evaluation in an experiment reports its unit, which the Analytics hook records as an exposure") {
        val schemas = FeatureSchemas[OfferFeatures, RequestContext]
        val rule = FlagRule("age >= 18", split(0, 100000).copy(experiment = true)).copy(id = Some(RuleId("r1")))
        val layout = schemas.compileFlag(layoutRollout(split(100000, 0), rule)).toOption.get
        for
          exposures <- Ref.make(Vector.empty[String])
          recorder = new Analytics:
                       def exposure(feature: FeatureName, rule: RuleRef, variant: VariantKey, unitKind: KindName, unitKey: String) =
                         exposures.update(_ :+ s"$feature ${rule.value} ${variant.value} $unitKind $unitKey")
                       def metric(metric: MetricName, unitKind: KindName, unitKey: String, value: Option[Double]) = ZIO.unit
                       def publishMetrics(metrics: List[MetricDescription]) = ZIO.unit
          offers = FeatureServiceLive[OfferFeatures, RequestContext](schemas, FlagStoreLive(Map(layout)), hooks = List(Analytics.hook(recorder)))
          adult <- offers(OfferFeatures.Layout).variationDetail(adult)
          teen  <- offers(OfferFeatures.Layout).variationDetail(teen) // the fallthrough: not an experiment
          sent  <- exposures.get
        yield assertTrue(
          adult.experiment == Some(ExperimentUnit(RuleRef.Rule(RuleId("r1")), "account", "a-1")),
          teen.experiment.isEmpty,
          sent == Vector("Layout r1 1 account a-1")
        )
      },
      test("a flag that does not fit its feature is rejected with every problem") {
        val schemas = FeatureSchemas[OfferFeatures, RequestContext]
        assertTrue(
          schemas.compileFlag(flag("Layout", List(Json.Str("list"), Json.Bool(true)), FlagRule("age > 1", 3))) ==
            Left(List("Rule 1: what it names is one of its variations (no variation '3')", "Variation 1 (string): a variation is a value of the feature's type (Expected String)")),
          schemas.compileFlag(flag("Promo", List(Json.Obj("title" -> Json.Str("x"))))) ==
            Left(List("Variation 0 (json): .discount(missing)")),
          schemas.compileFlag(flag("Nope", List(Json.Str("x")))) == Left(List("Unknown feature 'Nope'"))
        )
      },
      test("descriptions tell the variation type and the fallback") {
        val promo = FeatureSchemas[OfferFeatures, RequestContext].descriptions.find(_.feature == FeatureName("Promo"))
        assertTrue(promo.map(_.variation) == Some(VariationDescription("json", promoJson("none", 0))))
      }
    ),
    suite("percentage rollouts")(
      test("split contexts by weight, by the key attribute by default, the same way every time") {
        val offers = offerService(layoutRollout(split(30000, 70000)))
        val accounts = (1 to 10000).map(i => Account(s"user-$i", "DE", 30))
        for
          first  <- ZIO.foreach(accounts)(offers(OfferFeatures.Layout).variation(_))
          second <- ZIO.foreach(accounts)(offers(OfferFeatures.Layout).variation(_))
          // Only account.id counts: other attributes do not move a context
          moved <- ZIO.foreach(accounts)(a => offers(OfferFeatures.Layout).variation(a.copy(age = 60)))
          detail <- offers(OfferFeatures.Layout).variationDetail(accounts.head)
          // A rollout giving everything to one variation picks nothing: not a split
          single <- offerService(layoutRollout(split(0, 100000))).apply(OfferFeatures.Layout).variationDetail(accounts.head)
          // No id to bucket by: the first bucket, marked
          noKey  <- offers(OfferFeatures.Layout).variationDetail(Account("", "DE", 30))
          nullKey <- offers(OfferFeatures.Layout).variationDetail(Account(null, "DE", 30))
        yield
          val grid = first.count(_ == "grid")
          assertTrue(
            first == second, first == moved, grid > 6700, grid < 7300,
            detail.reason == EvaluationReason.Fallthrough(split = true),
            single.reason == EvaluationReason.Fallthrough(split = false),
            noKey.value == "list" && noKey.reason == EvaluationReason.Fallthrough(split = true, keyMissing = true),
            nullKey.reason.isKeyMissing,
            !detail.reason.isKeyMissing
          )
      },
      test("raising a weight only moves contexts into its variation; a seed reshuffles them") {
        val accounts = (1 to 2000).map(i => Account(s"user-$i", "DE", 30))
        def served(rollout: Rollout) =
          val offers = offerService(layoutRollout(rollout))
          ZIO.foreach(accounts)(offers(OfferFeatures.Layout).variation(_))
        for
          at20   <- served(split(80000, 20000))
          at50   <- served(split(50000, 50000))
          seeded <- served(split(80000, 20000).copy(seed = Some(42)))
        yield assertTrue(
          at20.zip(at50).forall((before, after) => before == "list" || after == "grid"),
          at20 != seeded
        )
      },
      test("a rule may serve a rollout; an experiment is reported in the reason") {
        val offers = offerService(
          layoutRollout(split(100000, 0), FlagRule("age >= 18", split(0, 100000).copy(experiment = true)))
        )
        for
          adult <- offers(OfferFeatures.Layout).variationDetail(adult)
          teen  <- offers(OfferFeatures.Layout).variationDetail(teen)
        yield assertTrue(
          adult == EvaluationDetail("grid", Some[VariantKey](1), EvaluationReason.RuleMatch(0, inExperiment = true)),
          teen == EvaluationDetail("list", Some[VariantKey](0), EvaluationReason.Fallthrough(inExperiment = false))
        )
      }
    )
  ).provideLayer(requestContext)

  private def flag(feature: String, variations: List[Json], rules: FlagRule*): FlagConfig =
    FlagConfig(FeatureName(feature), on = true, variations, rules.toList, fallthrough = Serve.variation(0), offVariation = 0)

  private def split(list: Int, grid: Int): Rollout =
    Rollout(List(WeightedVariation(0, Weight.unsafe(list)), WeightedVariation(1, Weight.unsafe(grid))))

  /** A Layout flag (list, grid) whose fallthrough is the rollout. */
  private def layoutRollout(rollout: Rollout, rules: FlagRule*): FlagConfig =
    flag("Layout", List(Json.Str("list"), Json.Str("grid")), rules*).copy(fallthrough = Serve.rollout(rollout))

  private def promoJson(title: String, discount: Int): Json =
    Json.Obj("title" -> Json.Str(title), "discount" -> Json.Num(discount))

  /** A hook that logs what it sees, named. */
  private def recording(log: Ref[Vector[String]], name: String): EvaluationHook =
    new EvaluationHook:
      private def add(line: String): UIO[Unit] = log.update(_ :+ s"$name $line")
      override def before(context: HookContext) = add(s"before ${context.feature}")
      override def after(context: HookContext, detail: EvaluationDetail[?]) =
        add(s"after ${detail.variant.fold("-")(_.value)} key ${context.targetingKey.getOrElse("-")} country ${context.attributes.getOrElse("account.country", "-")}")
      override def error(context: HookContext, error: ErrorKind) = add(s"error $error")
      override def finallyAfter(context: HookContext, detail: EvaluationDetail[?]) = add(s"finally ${detail.value}")

  private def offerService(flags: FlagConfig*) =
    serviceOf(FeatureSchemas[OfferFeatures, RequestContext], flags*)
