package org.bvakulenko.zio.abff
package example

import codegen.{ContextBuilder, ExprCompiler}
import predicate.{Expr, ExprBuilder}

import zio.json.EncoderOps

//TIP To <b>Run</b> code, press <shortcut actionId="Run"/> or click the <icon src="AllIcons.Actions.Execute"/> icon in the gutter.
@main
def Main(): Unit = {

  // A rule as it comes from the server
  val expression =
    """
      |(age > 18 and name = "John")
      |or (age > 21 and name = "Alice")
      |""".stripMargin

  val schema = ContextBuilder()
    .addField("user", "age", summon[AttributeType[Int]])
    .addField("user", "name", summon[AttributeType[String]])
    .build()

  // What the server and the UI get to check rules against
  println(schema.descriptors.toJsonPretty)

  val raw = ExpressionParser.parse(expression)
  println(raw)

  val typed: Either[String, Expr] =
    raw.flatMap(ExprBuilder.build(_, schema))
  println(typed)

  val predicate = typed.map(ExprCompiler(schema).compile)

  val context = schema.create(
    "user.age" -> 25,
    "user.name" -> "Alice",
  )

  println(predicate.map(_.test(context))) // Right(true)
}
