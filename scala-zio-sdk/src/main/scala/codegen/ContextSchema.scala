package org.bvakulenko.zio.abff
package codegen


class ContextSchema(
                     val fields: List[ContextField],
                     val interfaceClass: Class[?],
                     private val implementationClass: Class[?]
                   ):

  /** Creates a context object from values keyed by qualified field name (`kind.name`). */
  def create(values: (String, Any)*): AnyRef =

    val provided = values.toMap

    require(
      provided.size == values.size,
      "Duplicate context fields"
    )

    val expectedNames = fields.map(_.qualifiedName).toSet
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
        provided(field.qualifiedName).asInstanceOf[Object]
      }.toArray

    val constructor =
      implementationClass.getConstructor(classOf[Array[Object]])

    constructor
      .newInstance(array)
      .asInstanceOf[AnyRef]

  /** What a rule author (UI, server) needs to know about the fields. */
  def descriptors: List[FieldDescriptor] =
    fields.map(_.descriptor)

  /** Resolves a field name of a rule, as in SQL: `kind.name` always; a bare `name` when only one kind has it. */
  def resolve(name: String): Either[String, ContextField] =
    FieldDescriptor.resolve(name, fields)(_.kind, _.name)

  def field(name: String): ContextField =
    resolve(name).fold(error => throw new NoSuchElementException(error), identity)
