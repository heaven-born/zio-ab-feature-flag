package org.bvakulenko.zio.abff

case class Schema[S](fields: Map[String, TypedField[?, S]])

object Schema:

  val test = Schema[Test](
    Map(
      "name" -> TypedField[String, Test](
        "name",
        _.name,
        JvmAccessor.virtual[Test]("name", "()Ljava/lang/String;")
      ),
      "list" -> TypedField[List[String], Test](
        "list",
        _.list,
        JvmAccessor.virtual[Test]("list", "()Lscala/collection/immutable/List;")
      )
    )
  )

  val user = Schema[User](
    Map(
      "name" -> TypedField[String, User](
        "name",
        _.name,
        JvmAccessor.virtual[User]("name", "()Ljava/lang/String;")
      ),
      "age" -> TypedField[Int, User](
        "age",
        _.age,
        JvmAccessor.virtual[User]("age", "()I")
      )
    )
  )

  val product = Schema[Product](
    Map(
      "price" -> TypedField[String, Product](
        "price",
        _.price,
        JvmAccessor.virtual[Product]("price", "()Ljava/lang/String;")
      ),
      "sku" -> TypedField[String, Product](
        "sku",
        _.sku,
        JvmAccessor.virtual[Product]("sku", "()Ljava/lang/String;")
      )
    )
  )