package org.bvakulenko.zio.abff

import asm.{ContextBuilder, ContextSchema, ExprCompiler}

import org.bvakulenko.zio.abff.`macro`.{ContextSchemas, FeatureSchemaOf}


//TIP To <b>Run</b> code, press <shortcut actionId="Run"/> or click the <icon src="AllIcons.Actions.Execute"/> icon in the gutter.
@main
def Main(): Unit = {
  //TIP Press <shortcut actionId="ShowIntentionActions"/> with your caret at the highlighted text




  //val com = commonFields(List(summon[FeatureAttributes[Test]],summon[FeatureAttributes[User]]))
  //println(com)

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
    //.addField("tags", summon[AttributeType[List[String]]])
    .build()

  val compiler = new ExprCompiler(schema)

  val age = TypedField[Int]("age")
  val name = TypedField[String]("name")

  val predicate = compiler.compile(
    Expr.And(
      Expr.Compare(age, CompareOp.Gt, 18),
      Expr.Compare(name, CompareOp.Eq, "IT"),
    )
  )

  val context = schema.create(
    "age" -> 25,
    "name" -> "IT",
  )


  val result = predicate.test(context)

  println(result) // true

  println(typed)

  println(schema.fields)
  println(context)


  given schemas: ContextSchemas[Features] =  ContextSchemas.derived
  
  val allSchemas = schemas.all

  println(allSchemas)

  val newUserSchema =
    summon[FeatureSchemaOf[Features, Test | User, User]]

  val user = User("",5)
  val obj = newUserSchema.create(user)

  println(obj)

}

