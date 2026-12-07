package org.bvakulenko.zio.abff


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

  val typed: Either[String, Expr[User]] =
    raw.flatMap(TypeChecker.check(_, Schema.user))

  println(typed)
  // to see how IntelliJ IDEA suggests fixing it.
}

