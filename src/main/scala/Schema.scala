package org.bvakulenko.zio.abff

case class Schema(fields: Map[String, TypedField[?]])

object Schema:

  val test = Schema(
    Map(
      "name" -> TypedField[String](
        "name",
      ),
      "list" -> TypedField[List[String]](
        "list",
      )
    )
  )

  val user = Schema(
    Map(
      "name" -> TypedField[String](
        "name",
      ),
      "age" -> TypedField[Int](
        "age",
      )
    )
  )

  val product = Schema(
    Map(
      "price" -> TypedField[String](
        "price",
      ),
      "sku" -> TypedField[String](
        "sku",
      )
    )
  )