package org.bvakulenko.zio.abff
package schema

import codegen.{ContextBuilder, ContextSchema}

/** The fields of one kind in a feature context. */
final case class ContextPart(kind: String, fields: List[(String, AttributeType[?])])

object ContextPart:

  def of(attributes: ContextKind[?, ?]): ContextPart =
    ContextPart(attributes.kind, attributes.fields.toList.map((name, call) => name -> call.attributeType))

  /** One type, or a union of types of one kind: the attributes common to all of them. */
  def common(attributes: List[ContextKind[?, ?]]): ContextPart =

    require(attributes.nonEmpty, "No attributes to build a context from")

    val kinds = attributes.map(_.kind).distinct
    if kinds.size > 1 then
      throw new RuntimeException(s"Union members have different attribute kinds: ${kinds.mkString(", ")}")
    val kind = kinds.head

    val commonNames = attributes.map(_.fields.keySet).reduce(_ intersect _)

    if attributes.size > 1 && commonNames.isEmpty then
      throw new RuntimeException(s"Union members of kind '$kind' have no common attributes")

    val differentTypes = commonNames.toList.sorted.flatMap { name =>
      val types = attributes.map(_.fields(name).attributeType.name).distinct
      Option.when(types.size > 1)(s"$kind.$name: ${types.mkString(" vs ")}")
    }

    if differentTypes.nonEmpty then
      throw new RuntimeException(
        s"Union members declare common attributes with different types: ${differentTypes.mkString("; ")}"
      )

    // keep the declaration order of the first member
    ContextPart(
      kind,
      attributes.head.fields.toList.collect { case (name, call) if commonNames.contains(name) => name -> call.attributeType }
    )

  /** A tuple: all attributes of every element, one kind per element. */
  def tuple(elements: List[ContextKind[?, ?]]): List[ContextPart] =
    val clashing = elements.groupBy(_.kind).collect { case (kind, sharing) if sharing.size > 1 => kind }
    if clashing.nonEmpty then
      throw new RuntimeException(s"Tuple elements share attribute kinds: ${clashing.mkString(", ")}")
    elements.map(of)

  def build(parts: List[ContextPart]): ContextSchema =
    val builder = ContextBuilder()
    parts.foreach { part =>
      part.fields.foreach((name, tpe) => builder.addField(part.kind, name, tpe))
    }
    builder.build()
