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

  /** Resolves a field name of a rule, as in SQL: `kind.name` always; a bare `name` when only one kind has it. */
  def field(name: String): ContextField =
    fields.find(_.name == name).getOrElse {
      if name.contains('.') then
        throw new NoSuchElementException(s"Unknown field '$name'")
      fields.filter(_.name.endsWith("." + name)) match
        case List(single) => single
        case Nil =>
          throw new NoSuchElementException(s"Unknown field '$name'")
        case several =>
          throw new IllegalArgumentException(
            s"Ambiguous field '$name', qualify it with its kind: ${several.map(_.name).mkString(", ")}"
          )
    }
