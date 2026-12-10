package org.bvakulenko.zio.abff.featuretest

import org.bvakulenko.zio.abff.Expr
import ShopFeatures.*
import ShopFixtures.*

import zio.{Ref, ZIO, ZLayer}
import zio.test.{Spec, ZIOSpecDefault, assertTrue, suite, test}

/** Which branch `check` runs. Current rule: some rule of the feature case matches -> control, otherwise treatment.
  * Context fields are named `kind.name`; a rule may drop the kind when only one kind has that name (as in SQL). */
object CheckSpec extends ZIOSpecDefault:

  private val control = ZIO.succeed("control")
  private val treatment = ZIO.succeed("treatment")

  /** The error message of storing a rule that the feature's schema rejects. */
  private def compileRule(feature: ShopFeatures[?])(rule: Expr): ZIO[Any, Nothing, String] =
    ZIO.attempt(service(feature -> rule)).either.map(_.fold(_.getMessage, _ => "the rule was accepted"))

  def spec: Spec[Any, Any] = suite("check")(
    suite("single type: Checkout over Account")(
      test("the context has all attributes of the type, qualified by KIND") {
        assertTrue(
          fieldsOf(Checkout) == Map(
            "account.id" -> classOf[String],
            "account.country" -> classOf[String],
            "account.age" -> classOf[Int]
          )
        )
      },
      test("rules see every attribute of the value") {
        val feature = service(Checkout -> and(intAtLeast("age", 18), oneOf("country", "DE", "AT")))
        for
          matching  <- feature(Checkout).check(adult)(control, treatment)
          tooYoung  <- feature(Checkout).check(teen)(control, treatment)
          elsewhere <- feature(Checkout).check(french)(control, treatment)
        yield assertTrue(matching == "control", tooYoung == "treatment", elsewhere == "treatment")
      },
      test("a field can be named with or without its kind") {
        val qualified = service(Checkout -> intAtLeast("account.age", 18))
        val bare = service(Checkout -> intAtLeast("age", 18))
        for
          q1 <- qualified(Checkout).check(adult)(control, treatment)
          q2 <- qualified(Checkout).check(teen)(control, treatment)
          b1 <- bare(Checkout).check(adult)(control, treatment)
          b2 <- bare(Checkout).check(teen)(control, treatment)
        yield assertTrue(q1 == "control", q2 == "treatment", b1 == q1, b2 == q2)
      },
      test("a rule on an unknown field is rejected") {
        for
          bare      <- compileRule(Checkout)(is("rating", "5"))
          qualified <- compileRule(Checkout)(is("merchant.country", "DE"))
        yield assertTrue(bare.contains("Unknown field 'rating'"), qualified.contains("Unknown field 'merchant.country'"))
      }
    ),
    suite("union: Payments over Account | GuestAccount")(
      test("the context has only the attributes common to all members, under their common KIND") {
        assertTrue(fieldsOf(Payments) == Map("account.id" -> classOf[String], "account.country" -> classOf[String]))
      },
      test("one rule applies to a value of either member") {
        val feature = service(Payments -> is("country", "DE"))
        for
          account    <- feature(Payments).check(adult)(control, treatment)
          guest      <- feature(Payments).check(germanGuest)(control, treatment)
          otherAcc   <- feature(Payments).check(french)(control, treatment)
          otherGuest <- feature(Payments).check(frenchGuest)(control, treatment)
        yield assertTrue(
          account == "control",
          guest == "control",
          otherAcc == "treatment",
          otherGuest == "treatment"
        )
      },
      test("the common KIND qualifies the fields for every member") {
        val feature = service(Payments -> is("account.country", "DE"))
        for
          account <- feature(Payments).check(adult)(control, treatment)
          guest   <- feature(Payments).check(germanGuest)(control, treatment)
        yield assertTrue(account == "control", guest == "control")
      },
      test("a rule on an attribute that only one member has is rejected") {
        for
          age     <- compileRule(Payments)(intAtLeast("age", 18))
          session <- compileRule(Payments)(is("account.sessionId", "s-1"))
        yield assertTrue(age.contains("Unknown field 'age'"), session.contains("Unknown field 'account.sessionId'"))
      }
    ),
    suite("tuple: Upsell over (Account, Cart)")(
      test("the context has the attributes of every element, qualified by KIND") {
        assertTrue(
          fieldsOf(Upsell) == Map(
            "account.id" -> classOf[String],
            "account.country" -> classOf[String],
            "account.age" -> classOf[Int],
            "cart.total" -> classOf[Double],
            "cart.items" -> classOf[Int]
          )
        )
      },
      test("a rule can combine attributes of different elements") {
        val feature = service(Upsell -> and(intAtLeast("account.age", 18), doubleAbove("cart.total", 100.0)))
        for
          both     <- feature(Upsell).check(adult, bigCart)(control, treatment)
          tooYoung <- feature(Upsell).check(teen, bigCart)(control, treatment)
          tooSmall <- feature(Upsell).check(adult, smallCart)(control, treatment)
        yield assertTrue(both == "control", tooYoung == "treatment", tooSmall == "treatment")
      },
      test("names that only one element has can drop the kind") {
        val feature = service(Upsell -> and(intAtLeast("age", 18), doubleAbove("total", 100.0)))
        for
          both     <- feature(Upsell).check(adult, bigCart)(control, treatment)
          tooSmall <- feature(Upsell).check(adult, smallCart)(control, treatment)
        yield assertTrue(both == "control", tooSmall == "treatment")
      },
      test("a tuple value works like separate arguments") {
        val feature = service(Upsell -> doubleAbove("cart.total", 100.0))
        val pair: (Account, Cart) = (adult, bigCart)
        feature(Upsell).check(pair)(control, treatment).map(r => assertTrue(r == "control"))
      }
    ),
    suite("tuple with a shared attribute name: CrossBorder over (Account, Merchant)")(
      test("the same name stays two fields, one per KIND") {
        assertTrue(fieldsOf(CrossBorder).keySet.filter(_.endsWith("country")) == Set("account.country", "merchant.country"))
      },
      test("each qualified name reads its own element") {
        val feature = service(CrossBorder -> and(is("account.country", "DE"), is("merchant.country", "FR")))
        for
          deToFr <- feature(CrossBorder).check(adult, frenchShop)(control, treatment)
          frToDe <- feature(CrossBorder).check(french, germanShop)(control, treatment)
          deToDe <- feature(CrossBorder).check(adult, germanShop)(control, treatment)
        yield assertTrue(deToFr == "control", frToDe == "treatment", deToDe == "treatment")
      },
      test("the shared name without a kind is rejected as ambiguous") {
        compileRule(CrossBorder)(is("country", "DE")).map { message =>
          assertTrue(
            message.contains("Ambiguous field 'country'"),
            message.contains("account.country"),
            message.contains("merchant.country")
          )
        }
      },
      test("a name only one element has still works without a kind") {
        val feature = service(CrossBorder -> doubleAbove("rating", 4.0))
        for
          good <- feature(CrossBorder).check(adult, germanShop)(control, treatment)
          bad  <- feature(CrossBorder).check(adult, frenchShop)(control, treatment)
        yield assertTrue(good == "control", bad == "treatment")
      }
    ),
    suite("tuple of three: Mobile over (Account, Device, Cart)")(
      test("the context includes List attributes") {
        assertTrue(fieldsOf(Mobile).get("device.apps").contains(classOf[List[?]]))
      },
      test("a rule can use all three elements") {
        val feature = service(
          Mobile -> and(is("device.os", "ios"), and(isNot("account.country", "FR"), intAtLeast("cart.items", 2)))
        )
        for
          all3       <- feature(Mobile).check(adult, iphone, bigCart)(control, treatment)
          otherOs    <- feature(Mobile).check(adult, android, bigCart)(control, treatment)
          fromFrance <- feature(Mobile).check(french, iphone, bigCart)(control, treatment)
          fewItems   <- feature(Mobile).check(adult, iphone, smallCart)(control, treatment)
        yield assertTrue(all3 == "control", otherOs == "treatment", fromFrance == "treatment", fewItems == "treatment")
      }
    ),
    suite("rules")(
      test("without rules -> treatment") {
        service()(Checkout).check(adult)(control, treatment).map(r => assertTrue(r == "treatment"))
      },
      test("any one of several rules is enough") {
        val feature = service(Checkout -> is("country", "FR"), Checkout -> intAtLeast("age", 18))
        for
          firstOnly  <- feature(Checkout).check(Account("x", "FR", 10))(control, treatment)
          secondOnly <- feature(Checkout).check(adult)(control, treatment)
          neither    <- feature(Checkout).check(teen)(control, treatment)
        yield assertTrue(firstOnly == "control", secondOnly == "control", neither == "treatment")
      },
      test("or inside one rule works like several rules") {
        val feature = service(Checkout -> or(is("country", "FR"), intAtLeast("age", 18)))
        for
          firstOnly <- feature(Checkout).check(Account("x", "FR", 10))(control, treatment)
          neither   <- feature(Checkout).check(teen)(control, treatment)
        yield assertTrue(firstOnly == "control", neither == "treatment")
      },
      test("only the rules of the checked feature case are used") {
        // Checkout and Payments both see `country`, but the rule belongs to Payments only
        val feature = service(Payments -> is("country", "DE"))
        for
          checkout <- feature(Checkout).check(adult)(control, treatment)
          payments <- feature(Payments).check(adult)(control, treatment)
        yield assertTrue(checkout == "treatment", payments == "control")
      }
    ),
    suite("branches")(
      test("only the chosen branch runs") {
        val feature = service(Checkout -> intAtLeast("age", 18))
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
        val feature = service(Checkout -> intAtLeast("age", 18))
        feature(Checkout)
          .check(adult)(ZIO.fail("boom"), ZIO.succeed(1))
          .flip
          .map(error => assertTrue(error == "boom"))
      },
      test("the branches get the environment they need, next to C") {
        val feature = service(Checkout -> intAtLeast("age", 18))
        feature(Checkout)
          .check(adult)(ZIO.serviceWith[Cart](_.items), ZIO.succeed(0))
          .provideSome[RequestContext](ZLayer.succeed(bigCart))
          .map(items => assertTrue(items == 5))
      }
    )
  ).provideLayer(requestContext)
