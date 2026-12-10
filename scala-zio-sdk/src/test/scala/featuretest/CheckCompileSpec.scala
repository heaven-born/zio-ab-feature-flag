package org.bvakulenko.zio.abff.featuretest

import org.bvakulenko.zio.abff.{Call, ContextKind, FeatureService}
import org.bvakulenko.zio.abff.schema.{FeatureFamily, FeatureSchemas}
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
      test("several features over one type compile") {
        assertZIO(typeCheck("""feature(CheckoutV2).check(adult)(ZIO.unit, ZIO.unit)"""))(isRight)
      },
      test("of another feature family is rejected by the service") {
        assertZIO(typeCheck("""feature(OtherFeatures.Banner).check(adult)(ZIO.unit, ZIO.unit)"""))(isLeft)
      },
      test("over a union of different kinds does not compile") {
        assertZIO(typeCheck("""
          given FeatureFamily[MixedKindFeatures] = FeatureFamily.derived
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
      test("over a type without ContextKind is reported by name") {
        assertZIO(typeCheck("""
          val coupons: FeatureService[CouponFeatures, RequestContext] = null
          coupons(CouponFeatures.ByCoupon).check(coupon)(ZIO.unit, ZIO.unit)
        """))(isLeft(containsString("Missing given ContextKind[Coupon, ?]")))
      },
      test("over a tuple whose elements share a KIND does not compile") {
        assertZIO(typeCheck("""
          given FeatureFamily[SameKindFeatures] = FeatureFamily.derived
          val pairs: FeatureService[SameKindFeatures, RequestContext] = null
          pairs(SameKindFeatures.Pair).check(adult, teen)(ZIO.unit, ZIO.unit)
        """))(isLeft(containsString("same attribute kind \"account\"")))
      },
      test("over a tuple with an element without ContextKind does not compile") {
        assertZIO(typeCheck("""
          given FeatureFamily[MissingAttributesFeatures] = FeatureFamily.derived
          val withCoupon: FeatureService[MissingAttributesFeatures, RequestContext] = null
          withCoupon(MissingAttributesFeatures.WithCoupon).check(adult, coupon)(ZIO.unit, ZIO.unit)
        """))(isLeft(containsString("Missing given ContextKind[")))
      }
    ),
    suite("one ContextKind per type, from its companion")(
      test("a ContextKind given outside the companion does not compile, even of the same kind") {
        assertZIO(typeCheck("""
          given ContextKind[Account, "account"] = ContextKind[Account, "account"]("id" -> Call(_.id))
          feature(Checkout).check(adult)(ZIO.unit, ZIO.unit)
        """))(
          isLeft(
            containsString("ContextKind of Account must be given in the companion object of Account") &&
              containsString("but the one in use is")
          )
        )
      },
      test("a ContextKind of another kind given outside the companion does not compile") {
        assertZIO(typeCheck("""
          given ContextKind[Cart, "basket"] = ContextKind[Cart, "basket"]("total" -> Call(_.total))
          feature(Upsell).check(adult, bigCart)(ZIO.unit, ZIO.unit)
        """))(isLeft(containsString("ContextKind of Cart must be given in the companion object of Cart")))
      },
      test("two ContextKinds for one type do not compile") {
        assertZIO(typeCheck("""
          val twoKinds: FeatureService[TwoKindsFeatures, RequestContext] = null
          twoKinds(TwoKindsFeatures.ByTwoKinds).check(TwoKinds("x"))(ZIO.unit, ZIO.unit)
        """))(isLeft(containsString("Several givens ContextKind[TwoKinds, ...]: a type is a context of exactly one kind")))
      },
      test("the ambient context's ContextKind also has to be in its companion") {
        assertZIO(typeCheck("""
          given ContextKind[RequestContext, "request"] = ContextKind[RequestContext, "request"]("region" -> Call(_.region))
          FeatureSchemas[ShopFeatures, RequestContext]
        """))(isLeft(containsString("ContextKind of RequestContext must be given in the companion object of RequestContext")))
      },
      test("a ContextKind can only be made by ContextKind(...), so its kind always matches its type") {
        assertZIO(typeCheck("""new ContextKind[Account, "user"]("account", Map.empty)"""))(isLeft)
      },
      test("a subtype is accepted and read as the feature's type, whatever its own ContextKind") {
        assertZIO(typeCheck("""feature(Staff).check(ann)(ZIO.unit, ZIO.unit)"""))(isRight)
      }
    ),
    suite("ambient context C")(
      test("FeatureSchemas rejects a tuple element of C's kind") {
        assertZIO(typeCheck("""
          given FeatureFamily[TupleProxyFeatures] = FeatureFamily.derived
          FeatureSchemas[TupleProxyFeatures, RequestContext]
        """))(isLeft(containsString("Feature WithProxyOnly: ProxyRequest has the attribute kind \"request\"")))
      },
      test("FeatureSchemas rejects a feature of C's kind even if no code checks it") {
        assertZIO(typeCheck("""
          given FeatureFamily[ProxyFeatures] = FeatureFamily.derived
          FeatureSchemas[ProxyFeatures, RequestContext]
        """))(
          isLeft(
            containsString("Feature ByProxy: ProxyRequest has the attribute kind \"request\" of the ambient context RequestContext")
          )
        )
      },
      test("FeatureSchemas needs ContextKind of the ambient context") {
        assertZIO(typeCheck("""FeatureSchemas[ShopFeatures, Coupon]"""))(
          isLeft(containsString("Missing given ContextKind[Coupon, ?] for the ambient context"))
        )
      },
      test("a feature type of C's kind compiles with another ambient context") {
        assertZIO(typeCheck("""
          given FeatureFamily[ProxyFeatures] = FeatureFamily.derived
          FeatureSchemas[ProxyFeatures, Merchant]
        """))(isRight)
      }
    ),
    suite("result type")(
      test("requires the ambient context C in the environment") {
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
