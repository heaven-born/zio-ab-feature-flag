package org.bvakulenko.zio.abff

import asm.ContextBuilder


//TIP To <b>Run</b> code, press <shortcut actionId="Run"/> or click the <icon src="AllIcons.Actions.Execute"/> icon in the gutter.
@main
def Main(): Unit = {
  //TIP Press <shortcut actionId="ShowIntentionActions"/> with your caret at the highlighted text

  val expression =
    """
      |(age > 18 and name = "John")
      |or (age > 21 and name = "Alice")
      |""".stripMargin

  val raw = ExpressionParser.parse(expression)

  println(raw)

  val typed: Either[String, Expr] =
    raw.flatMap(TypeChecker.check(_, Schema.user))

  val schema = ContextBuilder()
    .addField("age", summon[AttributeType[Int]])
    .addField("name", summon[AttributeType[String]])
    .addField("tags", summon[AttributeType[List[String]]])
    .build()

  val context = schema.create(
    "age" -> 25,
    "name" -> "John",
    "tags" -> List("scala", "zio"),
  )


  println(typed)

  println(schema.interfaceClass)
  println(context)
  // to see how IntelliJ IDEA suggests fixing it.
}

