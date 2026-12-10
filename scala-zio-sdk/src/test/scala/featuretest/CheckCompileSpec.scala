package org.bvakulenko.zio.abff.featuretest

import org.bvakulenko.zio.abff.FeatureService
import org.bvakulenko.zio.abff.`macro`.ContextSchemas
import ShopFeatures.*
import ShopFixtures.*

import zio.{UIO, ZIO}
import zio.test.{Spec, ZIOSpecDefault, assertZIO, suite, test, typeCheck}
import zio.test.Assertion.{containsString, isLeft, isRight}

/** Which `check` calls compile. Every snippet is only type-checked, never run. */
object CheckCompileSpec extends ZIOSpecDefault:

  val feature: FeatureService[ShopFeatures, RequestContext] = service()

  // ZIO.succeed inside a typeCheck snippet does not get its `Unsafe ?=>` lambda inserted, so effects come from here
  val one: UIO[Int] = ZIO.succeed(1)
  val two: UIO[Int] = ZIO.succeed(2)
  val text: UIO[String] = ZIO.succeed("2")

  def spec: Spec[Any, Nothing] = suite("check compiles")(
    suite("single type: Checkout over Account")(
      test("accepts an Account") {
        assertZIO(typeCheck("""feature(Checkout).check(adult)(ZIO.unit, ZIO.unit)"""))(isRight)
      },
      test("rejects another type") {
        assertZIO(typeCheck("""feature(Checkout).check(germanShop)(ZIO.unit, ZIO.unit)"""))(isLeft)
      },
      test("rejects a tuple that contains the type") {
        assertZIO(typeCheck("""feature(Checkout).check(adult, bigCart)(ZIO.unit, ZIO.unit)"""))(isLeft)
      }
    ),
    suite("union: Payments over Account | GuestAccount")(
      test("accepts each member") {
        assertZIO(typeCheck("""
          feature(Payments).check(adult)(ZIO.unit, ZIO.unit)
          feature(Payments).check(germanGuest)(ZIO.unit, ZIO.unit)
        """))(isRight)
      },
      test("rejects a type outside the union, even with a common attribute name") {
        assertZIO(typeCheck("""feature(Payments).check(germanShop)(ZIO.unit, ZIO.unit)"""))(isLeft)
      },
      test("rejects the members together, as a tuple") {
        assertZIO(typeCheck("""feature(Payments).check(adult, germanGuest)(ZIO.unit, ZIO.unit)"""))(isLeft)
      },
      test("rejects a value typed as the whole union, telling to narrow it") {
        assertZIO(typeCheck("""
          val payer: Account | GuestAccount = adult
          feature(Payments).check(payer)(ZIO.unit, ZIO.unit)
        """))(
          isLeft(
            containsString("got a value of the union type Account | GuestAccount") &&
              containsString("to one of: Account, GuestAccount")
          )
        )
      }
    ),
    suite("tuple: Upsell over (Account, Cart)")(
      test("accepts the elements as arguments") {
        assertZIO(typeCheck("""feature(Upsell).check(adult, bigCart)(ZIO.unit, ZIO.unit)"""))(isRight)
      },
      test("accepts a tuple value") {
        assertZIO(typeCheck("""
          val pair: (Account, Cart) = (adult, bigCart)
          feature(Upsell).check(pair)(ZIO.unit, ZIO.unit)
        """))(isRight)
      },
      test("rejects the elements in the wrong order") {
        assertZIO(typeCheck("""feature(Upsell).check(bigCart, adult)(ZIO.unit, ZIO.unit)"""))(isLeft)
      },
      test("rejects a missing element") {
        assertZIO(typeCheck("""feature(Upsell).check(adult)(ZIO.unit, ZIO.unit)"""))(isLeft)
      },
      test("rejects an extra element") {
        assertZIO(typeCheck("""feature(Upsell).check(adult, bigCart, iphone)(ZIO.unit, ZIO.unit)"""))(isLeft)
      },
      test("rejects a wrong element type") {
        assertZIO(typeCheck("""feature(Upsell).check(adult, germanShop)(ZIO.unit, ZIO.unit)"""))(isLeft)
      }
    ),
    suite("tuple of three: Mobile over (Account, Device, Cart)")(
      test("accepts all three") {
        assertZIO(typeCheck("""feature(Mobile).check(adult, iphone, bigCart)(ZIO.unit, ZIO.unit)"""))(isRight)
      },
      test("rejects a prefix of the tuple") {
        assertZIO(typeCheck("""feature(Mobile).check(adult, iphone)(ZIO.unit, ZIO.unit)"""))(isLeft)
      }
    ),
    suite("feature")(
      test("of another feature family is rejected by the service") {
        assertZIO(typeCheck("""feature(OtherFeatures.Banner).check(adult)(ZIO.unit, ZIO.unit)"""))(isLeft)
      },
      test("over a union of different kinds does not compile") {
        assertZIO(typeCheck("""
          given ContextSchemas[MixedKindFeatures] = ContextSchemas.derived
          val mixed: FeatureService[MixedKindFeatures, RequestContext] = null
          mixed(MixedKindFeatures.AccountOrMerchant).check(adult)(ZIO.unit, ZIO.unit)
        """))(
          isLeft(
            containsString("Union members have different attribute kinds") &&
              containsString("Account -> \"account\"") &&
              containsString("Merchant -> \"merchant\"")
          )
        )
      },
      test("over a type without FeatureAttributes is reported by name") {
        assertZIO(typeCheck("""
          val coupons: FeatureService[CouponFeatures, RequestContext] = null
          coupons(CouponFeatures.ByCoupon).check(coupon)(ZIO.unit, ZIO.unit)
        """))(isLeft(containsString("Missing given FeatureAttributes[Coupon, ?]")))
      },
      test("over a tuple whose elements share a KIND does not compile") {
        assertZIO(typeCheck("""
          given ContextSchemas[SameKindFeatures] = ContextSchemas.derived
          val pairs: FeatureService[SameKindFeatures, RequestContext] = null
          pairs(SameKindFeatures.Pair).check(adult, teen)(ZIO.unit, ZIO.unit)
        """))(isLeft(containsString("same attribute kind \"account\"")))
      },
      test("over a tuple with an element without FeatureAttributes does not compile") {
        assertZIO(typeCheck("""
          given ContextSchemas[MissingAttributesFeatures] = ContextSchemas.derived
          val withCoupon: FeatureService[MissingAttributesFeatures, RequestContext] = null
          withCoupon(MissingAttributesFeatures.WithCoupon).check(adult, coupon)(ZIO.unit, ZIO.unit)
        """))(isLeft(containsString("Missing given FeatureAttributes[")))
      }
    ),
    suite("service context C")(
      test("needs FeatureAttributes, as its attributes are part of every feature context") {
        assertZIO(typeCheck("""
          val withCoupon: FeatureService[ShopFeatures, Coupon] = null
          withCoupon(Checkout).check(adult)(ZIO.unit, ZIO.unit)
        """))(isLeft(containsString("Missing given FeatureAttributes[Coupon, ?] for the service context")))
      },
      test("a feature type of C's kind does not compile") {
        assertZIO(typeCheck("""
          val proxies: FeatureService[ProxyFeatures, RequestContext] = null
          proxies(ProxyFeatures.ByProxy).check(ProxyRequest("eu"))(ZIO.unit, ZIO.unit)
        """))(
          isLeft(
            containsString("ProxyRequest has the attribute kind \"request\" of the service context RequestContext")
          )
        )
      },
      test("a tuple element of C's kind does not compile") {
        assertZIO(typeCheck("""
          val proxies: FeatureService[ProxyFeatures, RequestContext] = null
          proxies(ProxyFeatures.WithProxy).check(adult, ProxyRequest("eu"))(ZIO.unit, ZIO.unit)
        """))(isLeft(containsString("ProxyRequest has the attribute kind \"request\"")))
      },
      test("a feature type of C's kind compiles with another service context") {
        assertZIO(typeCheck("""
          val proxies: FeatureService[ProxyFeatures, Account] = null
          proxies(ProxyFeatures.ByProxy).check(ProxyRequest("eu"))(ZIO.unit, ZIO.unit)
        """))(isRight)
      }
    ),
    suite("result type")(
      test("requires the service context C in the environment") {
        assertZIO(typeCheck("""
          val effect: ZIO[RequestContext, Nothing, Int] = feature(Checkout).check(adult)(one, two)
        """))(isRight)
      },
      test("keeps the environment of the branches next to C") {
        assertZIO(typeCheck("""
          val withCart: ZIO[Cart, Nothing, Int] = ZIO.serviceWith[Cart](_.items)
          val effect: ZIO[Cart & RequestContext, Nothing, Int] = feature(Checkout).check(adult)(withCart, withCart)
        """))(isRight)
      },
      test("does not drop C from the environment") {
        assertZIO(typeCheck("""
          val effect: ZIO[Any, Nothing, Int] = feature(Checkout).check(adult)(one, two)
        """))(isLeft)
      },
      test("control and treatment must have the same result type") {
        assertZIO(typeCheck("""
          val effect: ZIO[RequestContext, Nothing, Int] = feature(Checkout).check(adult)(one, text)
        """))(isLeft)
      }
    )
  )
