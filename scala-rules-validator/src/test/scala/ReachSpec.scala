package org.bvakulenko.abff.rules

import io.github.iltotore.iron.autoRefine
import org.bvakulenko.abff.rules.TestSyntax.given
import scala.language.implicitConversions
import zio.test.{Spec, ZIOSpecDefault, assertTrue, suite, test}

/** Rules evaluation never gets to: matching nothing, or taken by the rules above. */
object ReachSpec extends ZIOSpecDefault:

  private val fields = List(
    FieldDescriptor("customer", "id", "string", key = true),
    FieldDescriptor("customer", "age", "int"),
    FieldDescriptor("customer", "country", "string"),
    FieldDescriptor("customer", "plan", "string"),
    FieldDescriptor("request", "appVersion", "string")
  )
  private val segments = List(Segment("beta", "customer", List("anna", "bob")))

  private def reach(rules: String*) = Reach.of(rules.toList.map(r => TypeChecker.check(r, fields, segments).toOption))

  def spec: Spec[Any, Nothing] = suite("Reach")(
    test("a rule covered by one above is never reached") {
      assertTrue(
        reach("age >= 18", "age >= 21") == List(Reach.Reached, Reach.Shadowed(List(0))),
        reach("""country in ["DE", "AT"]""", """country = "DE" and plan = "pro"""") == List(Reach.Reached, Reach.Shadowed(List(0))),
        reach("""id startsWith "a"""", """segment "beta" and id != "bob"""") == List(Reach.Reached, Reach.Shadowed(List(0))),
        reach("""version(appVersion) >= "2"""", """version(appVersion) >= "2.1"""") == List(Reach.Reached, Reach.Shadowed(List(0)))
      )
    },
    test("or by several above together") {
      assertTrue(
        reach("""country = "DE"""", """country = "FR"""", """country in ["DE", "FR"]""") ==
          List(Reach.Reached, Reach.Reached, Reach.Shadowed(List(0, 1)))
      )
    },
    test("a condition nothing meets") {
      assertTrue(reach("age < 18 and age >= 18") == List(Reach.Never))
    },
    test("an edit above a rule changes its audience only when the rules above take others") {
      def check(r: String) = TypeChecker.check(r, fields, segments).toOption
      def audience(before: List[String], after: List[String], target: Option[String]) =
        Reach.audience(before.map(check), after.map(check), target.flatMap(check))
      assertTrue(
        audience(Nil, List("""country = "FR""""), Some("""country = "DE"""")).none,
        audience(List("age >= 18"), List("age >= 18", "age >= 21"), None).none,
        audience(List("""plan = "pro"""", "age >= 18"), List("age >= 18", """plan = "pro""""), None).none,
        audience(Nil, List("""plan = "pro""""), Some("""country = "DE"""")) == Reach.AudienceChange(List(0), Nil),
        audience(List("age >= 18"), Nil, None) == Reach.AudienceChange(Nil, List(0)),
        audience(List("""country = "FR""""), Nil, Some("""country = "DE"""")).none
      )
    },
    test("otherwise reached") {
      assertTrue(
        reach("age >= 21", "age >= 18") == List(Reach.Reached, Reach.Reached),
        reach("""plan = "pro"""", """country = "DE"""") == List(Reach.Reached, Reach.Reached),
        reach("""country matches "^D"""", """country matches "E$"""") == List(Reach.Reached, Reach.Reached)
      )
    }
  )
