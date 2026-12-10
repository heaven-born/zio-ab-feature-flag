package org.bvakulenko.zio.abff.featuretest

import org.bvakulenko.zio.abff.{Attribute, ContextKind, EvaluationDetail, FeatureService, Key}
import org.bvakulenko.zio.abff.schema.{FeatureFamily, FeatureSchemas}
import ShopFeatures.*
import ShopFixtures.*

import zio.ZIO
import zio.test.{Spec, ZIOSpecDefault, assertZIO, suite, test, typeCheck}
import zio.test.Assertion.{containsString, isLeft, isRight}

/** Which `variation` calls compile. Every snippet is only type-checked, never run. */
object VariationCompileSpec extends ZIOSpecDefault:

  val feature: FeatureService[ShopFeatures, RequestContext] = service()

  val offers: FeatureService[OfferFeatures, RequestContext] = null

  def spec: Spec[Any, Nothing] = suite("variation compiles")(
    suite("single type: Checkout over Account")(
      test("accepts an Account") {
        assertZIO(typeCheck("""feature(Checkout).variation(adult)"""))(isRight)
      },
      test("rejects another type") {
        assertZIO(typeCheck("""feature(Checkout).variation(germanShop)"""))(isLeft)
      },
      test("rejects a tuple that contains the type") {
        assertZIO(typeCheck("""feature(Checkout).variation(adult, bigCart)"""))(isLeft)
      }
    ),
    suite("union: Payments over Account | GuestAccount")(
      test("accepts each member") {
        assertZIO(typeCheck("""
          feature(Payments).variation(adult)
          feature(Payments).variation(germanGuest)
        """))(isRight)
      },
      test("rejects a type outside the union, even with a common attribute name") {
        assertZIO(typeCheck("""feature(Payments).variation(germanShop)"""))(isLeft)
      },
      test("rejects the members together, as a tuple") {
        assertZIO(typeCheck("""feature(Payments).variation(adult, germanGuest)"""))(isLeft)
      },
      test("rejects a value typed as the whole union, telling to narrow it") {
        assertZIO(typeCheck("""
          val payer: Account | GuestAccount = adult
          feature(Payments).variation(payer)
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
        assertZIO(typeCheck("""feature(Upsell).variation(adult, bigCart)"""))(isRight)
      },
      test("accepts a tuple value") {
        assertZIO(typeCheck("""
          val pair: (Account, Cart) = (adult, bigCart)
          feature(Upsell).variation(pair)
        """))(isRight)
      },
      test("rejects the elements in the wrong order") {
        assertZIO(typeCheck("""feature(Upsell).variation(bigCart, adult)"""))(isLeft)
      },
      test("rejects a missing element") {
        assertZIO(typeCheck("""feature(Upsell).variation(adult)"""))(isLeft)
      },
      test("rejects an extra element") {
        assertZIO(typeCheck("""feature(Upsell).variation(adult, bigCart, iphone)"""))(isLeft)
      },
      test("rejects a wrong element type") {
        assertZIO(typeCheck("""feature(Upsell).variation(adult, germanShop)"""))(isLeft)
      }
    ),
    suite("tuple of three: Mobile over (Account, Device, Cart)")(
      test("accepts all three") {
        assertZIO(typeCheck("""feature(Mobile).variation(adult, iphone, bigCart)"""))(isRight)
      },
      test("rejects a prefix of the tuple") {
        assertZIO(typeCheck("""feature(Mobile).variation(adult, iphone)"""))(isLeft)
      }
    ),
    suite("feature")(
      test("several features over one type compile") {
        assertZIO(typeCheck("""feature(CheckoutV2).variation(adult)"""))(isRight)
      },
      test("of another feature family is rejected by the service") {
        assertZIO(typeCheck("""feature(OtherFeatures.Banner).variation(adult)"""))(isLeft)
      },
      test("over a union of different kinds does not compile") {
        assertZIO(typeCheck("""
          given FeatureFamily[MixedKindFeatures] = FeatureFamily.derived
          val mixed: FeatureService[MixedKindFeatures, RequestContext] = null
          mixed(MixedKindFeatures.AccountOrMerchant).variation(adult)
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
          coupons(CouponFeatures.ByCoupon).variation(coupon)
        """))(isLeft(containsString("Missing given ContextKind[Coupon, ?]")))
      },
      test("over a tuple whose elements share a KIND does not compile") {
        assertZIO(typeCheck("""
          given FeatureFamily[SameKindFeatures] = FeatureFamily.derived
          val pairs: FeatureService[SameKindFeatures, RequestContext] = null
          pairs(SameKindFeatures.Pair).variation(adult, teen)
        """))(isLeft(containsString("same attribute kind \"account\"")))
      },
      test("over a tuple with an element without ContextKind does not compile") {
        assertZIO(typeCheck("""
          given FeatureFamily[MissingAttributesFeatures] = FeatureFamily.derived
          val withCoupon: FeatureService[MissingAttributesFeatures, RequestContext] = null
          withCoupon(MissingAttributesFeatures.WithCoupon).variation(adult, coupon)
        """))(isLeft(containsString("Missing given ContextKind[")))
      }
    ),
    suite("one ContextKind per type, from its companion")(
      test("a ContextKind given outside the companion does not compile, even of the same kind") {
        assertZIO(typeCheck("""
          given ContextKind[Account, "account"] = ContextKind[Account, "account"]("id" -> Attribute(_.id))
          feature(Checkout).variation(adult)
        """))(
          isLeft(
            containsString("ContextKind of Account must be given in the companion object of Account") &&
              containsString("but the one in use is")
          )
        )
      },
      test("a ContextKind of another kind given outside the companion does not compile") {
        assertZIO(typeCheck("""
          given ContextKind[Cart, "basket"] = ContextKind[Cart, "basket"]("total" -> Attribute(_.total))
          feature(Upsell).variation(adult, bigCart)
        """))(isLeft(containsString("ContextKind of Cart must be given in the companion object of Cart")))
      },
      test("two ContextKinds for one type do not compile") {
        assertZIO(typeCheck("""
          val twoKinds: FeatureService[TwoKindsFeatures, RequestContext] = null
          twoKinds(TwoKindsFeatures.ByTwoKinds).variation(TwoKinds("x"))
        """))(isLeft(containsString("Several givens ContextKind[TwoKinds, ...]: a type is a context of exactly one kind")))
      },
      test("the ambient context's ContextKind also has to be in its companion") {
        assertZIO(typeCheck("""
          given ContextKind[RequestContext, "request"] = ContextKind[RequestContext, "request"]("region" -> Attribute(_.region))
          FeatureSchemas[ShopFeatures, RequestContext]
        """))(isLeft(containsString("ContextKind of RequestContext must be given in the companion object of RequestContext")))
      },
      test("a ContextKind can only be made by ContextKind(...), so its kind always matches its type") {
        assertZIO(typeCheck("""new ContextKind[Account, "user"]("account", Map.empty)"""))(isLeft)
      },
      test("a subtype is accepted and read as the feature's type, whatever its own ContextKind") {
        assertZIO(typeCheck("""feature(Staff).variation(ann)"""))(isRight)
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
      test("is the variation type of the feature, with the ambient context C in the environment") {
        assertZIO(typeCheck("""
          val enabled: ZIO[RequestContext, Nothing, Boolean] = feature(Checkout).variation(adult)
          val layout: ZIO[RequestContext, Nothing, String] = offers(OfferFeatures.Layout).variation(adult)
          val max: ZIO[RequestContext, Nothing, Int] = offers(OfferFeatures.MaxItems).variation(adult, bigCart)
          val discount: ZIO[RequestContext, Nothing, Double] = offers(OfferFeatures.Discount).variation(germanGuest)
          val promo: ZIO[RequestContext, Nothing, PromoBanner] = offers(OfferFeatures.Promo).variation(adult)
          val detail: ZIO[RequestContext, Nothing, EvaluationDetail[String]] = offers(OfferFeatures.Layout).variationDetail(adult)
        """))(isRight)
      },
      test("is not another type") {
        assertZIO(typeCheck("""val layout: ZIO[RequestContext, Nothing, Int] = offers(OfferFeatures.Layout).variation(adult)"""))(isLeft)
      },
      test("does not drop C from the environment") {
        assertZIO(typeCheck("""val enabled: ZIO[Any, Nothing, Boolean] = feature(Checkout).variation(adult)"""))(isLeft)
      }
    ),
    suite("key attribute")(
      test("is a String or an Int") {
        assertZIO(typeCheck("""KeyAttribute[Cart, Double](_.total)"""))(
          isLeft(containsString("A key attribute is a String or an Int, not Double"))
        )
      }
    ),
    suite("feature family")(
      test("needs a VariationType for each variation type") {
        assertZIO(typeCheck("""FeatureFamily.derived[NoCodecFeatures]"""))(
          isLeft(containsString("Feature Plain: no VariationType[NoCodec] for its variations"))
        )
      }
    )
  )
