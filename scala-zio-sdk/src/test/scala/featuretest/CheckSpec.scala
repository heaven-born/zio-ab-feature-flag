package org.bvakulenko.zio.abff.featuretest

import org.bvakulenko.zio.abff.{FeatureDescription, FieldDescriptor}
import org.bvakulenko.zio.abff.schema.FeatureSchemas
import ShopFeatures.*
import ShopFixtures.*

import zio.{Ref, ZIO, ZLayer}
import zio.json.DecoderOps
import zio.test.{Spec, ZIOSpecDefault, assertTrue, suite, test}

/** Rules come as text (as from a server), are checked against the feature's context and decide the branch of `check`.
  * Current rule: some rule of the feature case matches -> control, otherwise treatment.
  * Context fields are named `kind.name`; a rule may drop the kind when only one kind has that name (as in SQL).
  * Every context also has the fields of the ambient context RequestContext (kind "request"). */
object CheckSpec extends ZIOSpecDefault:

  private val control = ZIO.succeed("control")
  private val treatment = ZIO.succeed("treatment")

  private def rejected(feature: ShopFeatures[?], text: String): String =
    rule(feature, text).fold(identity, _ => "the rule was accepted")

  def spec: Spec[Any, Any] = suite("check")(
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
          matching  <- feature(Checkout).check(adult)(control, treatment)
          tooYoung  <- feature(Checkout).check(teen)(control, treatment)
          elsewhere <- feature(Checkout).check(french)(control, treatment)
        yield assertTrue(matching == "control", tooYoung == "treatment", elsewhere == "treatment")
      },
      test("a field can be named with or without its kind") {
        val qualified = service(Checkout -> "account.age >= 18")
        val bare = service(Checkout -> "age >= 18")
        for
          q1 <- qualified(Checkout).check(adult)(control, treatment)
          q2 <- qualified(Checkout).check(teen)(control, treatment)
          b1 <- bare(Checkout).check(adult)(control, treatment)
          b2 <- bare(Checkout).check(teen)(control, treatment)
        yield assertTrue(q1 == "control", q2 == "treatment", b1 == q1, b2 == q2)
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
          account    <- feature(Payments).check(adult)(control, treatment)
          guest      <- feature(Payments).check(germanGuest)(control, treatment)
          otherAcc   <- feature(Payments).check(french)(control, treatment)
          otherGuest <- feature(Payments).check(frenchGuest)(control, treatment)
        yield assertTrue(account == "control", guest == "control", otherAcc == "treatment", otherGuest == "treatment")
      },
      test("the common KIND qualifies the fields for every member") {
        val feature = service(Payments -> """account.country = "DE"""")
        for
          account <- feature(Payments).check(adult)(control, treatment)
          guest   <- feature(Payments).check(germanGuest)(control, treatment)
        yield assertTrue(account == "control", guest == "control")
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
          both     <- feature(Upsell).check(adult, bigCart)(control, treatment)
          tooYoung <- feature(Upsell).check(teen, bigCart)(control, treatment)
          tooSmall <- feature(Upsell).check(adult, smallCart)(control, treatment)
        yield assertTrue(both == "control", tooYoung == "treatment", tooSmall == "treatment")
      },
      test("names that only one element has can drop the kind; an int literal fits a double field") {
        val feature = service(Upsell -> "age >= 18 and total > 100")
        for
          both     <- feature(Upsell).check(adult, bigCart)(control, treatment)
          tooSmall <- feature(Upsell).check(adult, smallCart)(control, treatment)
        yield assertTrue(both == "control", tooSmall == "treatment")
      },
      test("a tuple value works like separate arguments") {
        val feature = service(Upsell -> "cart.total > 100.0")
        val pair: (Account, Cart) = (adult, bigCart)
        feature(Upsell).check(pair)(control, treatment).map(r => assertTrue(r == "control"))
      }
    ),
    suite("tuple with a shared attribute name: CrossBorder over (Account, Merchant)")(
      test("each qualified name reads its own element") {
        val feature = service(CrossBorder -> """account.country = "DE" and merchant.country = "FR"""")
        for
          deToFr <- feature(CrossBorder).check(adult, frenchShop)(control, treatment)
          frToDe <- feature(CrossBorder).check(french, germanShop)(control, treatment)
          deToDe <- feature(CrossBorder).check(adult, germanShop)(control, treatment)
        yield assertTrue(deToFr == "control", frToDe == "treatment", deToDe == "treatment")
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
          good <- feature(CrossBorder).check(adult, germanShop)(control, treatment)
          bad  <- feature(CrossBorder).check(adult, frenchShop)(control, treatment)
        yield assertTrue(good == "control", bad == "treatment")
      }
    ),
    suite("tuple of three: Mobile over (Account, Device, Cart)")(
      test("a rule can use all three elements") {
        val feature = service(Mobile -> """device.os = "ios" and (account.country != "FR" and cart.items >= 2)""")
        for
          all3       <- feature(Mobile).check(adult, iphone, bigCart)(control, treatment)
          otherOs    <- feature(Mobile).check(adult, android, bigCart)(control, treatment)
          fromFrance <- feature(Mobile).check(french, iphone, bigCart)(control, treatment)
          fewItems   <- feature(Mobile).check(adult, iphone, smallCart)(control, treatment)
        yield assertTrue(all3 == "control", otherOs == "treatment", fromFrance == "treatment", fewItems == "treatment")
      }
    ),
    suite("subtype: Staff over the trait Person")(
      test("the context is the trait's kind") {
        assertTrue(fieldsOf(Staff) == Map("person.name" -> "string", "request.region" -> "string"))
      },
      test("a subtype with a ContextKind of its own is read with the trait's ContextKind") {
        val feature = service(Staff -> """person.name = "ann"""")
        for
          employee <- feature(Staff).check(ann)(control, treatment)
          other    <- feature(Staff).check(Employee("bob", "ops"))(control, treatment)
        yield assertTrue(employee == "control", other == "treatment")
      },
      test("the subtype's own attributes are not part of the context") {
        assertTrue(rejected(Staff, """team = "ops"""") == "Unknown field 'team'")
      }
    ),
    suite("several features over one type")(
      test("each feature has its own rules") {
        val feature = service(Checkout -> "age >= 18", CheckoutV2 -> "age >= 40")
        for
          v1 <- feature(Checkout).check(adult)(control, treatment)
          v2 <- feature(CheckoutV2).check(adult)(control, treatment)
        yield assertTrue(v1 == "control", v2 == "treatment")
      }
    ),
    suite("one type per attribute of a kind, in all features")(
      test("an attribute of a kind with different types in different features is rejected") {
        ZIO.attempt(FeatureSchemas[AgeConflictFeatures, RequestContext]).either.map { result =>
          assertTrue(
            result.left.map(_.getMessage) == Left(
              "An attribute of a kind must have one type in all features: account.age is int in Current but string in Legacy. " +
                "Give it one type, e.g. by converting the value in its Call."
            )
          )
        }
      },
      test("types of one kind converting the value in their Call to one type are accepted") {
        val ages = FeatureSchemas[ConvertedAgeFeatures, RequestContext].descriptions
          .map(_.fields.find(_.qualifiedName == "account.age"))
        assertTrue(ages == List(Some(FieldDescriptor("account", "age", "int")), Some(FieldDescriptor("account", "age", "int"))))
      }
    ),
    suite("ambient context: RequestContext")(
      test("rules see its attributes, taken from the environment") {
        val feature = service(Checkout -> """region = "eu" and age >= 18""")
        val checked = feature(Checkout).check(adult)(control, treatment)
        for
          inEu <- checked.provideLayer(ZLayer.succeed(eu))
          inUs <- checked.provideLayer(ZLayer.succeed(us))
        yield assertTrue(inEu == "control", inUs == "treatment")
      },
      test("its fields are qualified by its kind in every feature, tuples included") {
        val feature = service(Upsell -> """request.region = "us" and cart.items >= 2""")
        val checked = feature(Upsell).check(adult, bigCart)(control, treatment)
        for
          inEu <- checked.provideLayer(ZLayer.succeed(eu))
          inUs <- checked.provideLayer(ZLayer.succeed(us))
        yield assertTrue(inEu == "treatment", inUs == "control")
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
        val message = "Field device.apps (list[string]): a list cannot be compared with a value: lists support no operators"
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
        val upsell = schemas.descriptions.find(_.feature == "Upsell")
        assertTrue(
          schemas.descriptions.map(_.feature) == ShopFeatures.values.toList.map(_.toString),
          upsell.exists(_.fields.contains(FieldDescriptor("account", "age", "int"))),
          upsell.exists(_.fields.contains(FieldDescriptor("request", "region", "string"))),
          schemas.descriptions
            .find(_.feature == "Mobile")
            .exists(_.fields.contains(FieldDescriptor("device", "apps", "list[string]")))
        )
      },
      test("round-trip through JSON") {
        assertTrue(schemas.descriptionsJson.fromJson[List[FeatureDescription]] == Right(schemas.descriptions))
      },
      test("name features, not their index: the index stays inside the SDK") {
        assertTrue(
          !schemas.descriptionsJson.contains("index"),
          ShopFeatures.values.toList.forall(f => schemas.indexOf(f.toString).contains(f.ordinal)),
          schemas.indexOf("NoSuchFeature").isEmpty
        )
      }
    ),
    suite("rules")(
      test("without rules -> treatment") {
        service()(Checkout).check(adult)(control, treatment).map(r => assertTrue(r == "treatment"))
      },
      test("any one of several rules is enough") {
        val feature = service(Checkout -> """country = "FR"""", Checkout -> "age >= 18")
        for
          firstOnly  <- feature(Checkout).check(Account("x", "FR", 10))(control, treatment)
          secondOnly <- feature(Checkout).check(adult)(control, treatment)
          neither    <- feature(Checkout).check(teen)(control, treatment)
        yield assertTrue(firstOnly == "control", secondOnly == "control", neither == "treatment")
      },
      test("or inside one rule works like several rules") {
        val feature = service(Checkout -> """(country = "FR") or (age >= 18)""")
        for
          firstOnly <- feature(Checkout).check(Account("x", "FR", 10))(control, treatment)
          neither   <- feature(Checkout).check(teen)(control, treatment)
        yield assertTrue(firstOnly == "control", neither == "treatment")
      },
      test("only the rules of the checked feature case are used") {
        // Checkout and Payments both see `country`, but the rule belongs to Payments only
        val feature = service(Payments -> """country = "DE"""")
        for
          checkout <- feature(Checkout).check(adult)(control, treatment)
          payments <- feature(Payments).check(adult)(control, treatment)
        yield assertTrue(checkout == "treatment", payments == "control")
      }
    ),
    suite("branches")(
      test("only the chosen branch runs") {
        val feature = service(Checkout -> "age >= 18")
        for
          ran <- Ref.make(List.empty[String])
          chosen <- feature(Checkout).check(adult)(
                      ran.update(_ :+ "control").as("control"),
                      ran.update(_ :+ "treatment").as("treatment")
                    )
          branches <- ran.get
        yield assertTrue(chosen == "control", branches == List("control"))
      },
      test("a failure of the chosen branch is returned as is") {
        val feature = service(Checkout -> "age >= 18")
        feature(Checkout)
          .check(adult)(ZIO.fail("boom"), ZIO.succeed(1))
          .flip
          .map(error => assertTrue(error == "boom"))
      },
      test("the branches get the environment they need, next to C") {
        val feature = service(Checkout -> "age >= 18")
        feature(Checkout)
          .check(adult)(ZIO.serviceWith[Cart](_.items), ZIO.succeed(0))
          .provideSome[RequestContext](ZLayer.succeed(bigCart))
          .map(items => assertTrue(items == 5))
      }
    )
  ).provideLayer(requestContext)
