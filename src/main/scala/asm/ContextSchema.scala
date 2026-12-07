package org.bvakulenko.zio.abff
package asm


class ContextSchema(
                     val fields: List[ContextField],
                     val interfaceClass: Class[?],
                     private val implementationClass: Class[?]
                   ):

  def create(values: (String, Any)*): AnyRef =

    val provided = values.toMap

    require(
      provided.size == values.size,
      "Duplicate context fields"
    )

    val expectedNames = fields.map(_.name).toSet
    val providedNames = provided.keySet

    val missing = expectedNames -- providedNames
    val unknown = providedNames -- expectedNames

    require(
      missing.isEmpty,
      s"Missing context fields: ${missing.mkString(", ")}"
    )

    require(
      unknown.isEmpty,
      s"Unknown context fields: ${unknown.mkString(", ")}"
    )

    val array: Array[Object] =
      fields.map { field =>
        provided(field.name).asInstanceOf[Object]
      }.toArray

    val constructor =
      implementationClass.getConstructor(classOf[Array[Object]])

    constructor
      .newInstance(array)
      .asInstanceOf[AnyRef]

  def field(name: String): ContextField =
    fields.find(_.name == name).getOrElse(
      throw new NoSuchElementException(name)
    )
