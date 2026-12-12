package org.bvakulenko.zio.abff
package schema

import codegen.{ContextBuilder, ContextSchema}

/** The fields of one kind in a feature context, and which of them is the key of the kind (if any). */
final case class ContextPart(kind: String, fields: List[(String, AttributeType[?])], key: Option[String] = None)

object ContextPart:

  def of(attributes: ContextKind[?, ?]): ContextPart =
    ContextPart(attributes.kind, attributes.fields.toList.map((name, call) => name -> call.attributeType), attributes.keyName)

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

    // The union has a key when every member marks the same attribute as its key
    val keys = attributes.map(_.keyName)
    if keys.flatten.distinct.size > 1 then
      throw new RuntimeException(
        s"Union members of kind '$kind' have different key attributes: ${keys.flatten.distinct.mkString(", ")}"
      )
    val key = if keys.forall(_.isDefined) then keys.head else None

    // keep the declaration order of the first member
    ContextPart(
      kind,
      attributes.head.fields.toList.collect { case (name, call) if commonNames.contains(name) => name -> call.attributeType },
      key
    )

  /** A tuple: all attributes of every element, one kind per element. */
  def tuple(elements: List[ContextKind[?, ?]]): List[ContextPart] =
    val clashing = elements.groupBy(_.kind).collect { case (kind, sharing) if sharing.size > 1 => kind }
    if clashing.nonEmpty then
      throw new RuntimeException(s"Tuple elements share attribute kinds: ${clashing.mkString(", ")}")
    elements.map(of)

  /** An attribute of a kind (`account.age`) has one type wherever the kind is used: in every feature
    * (whatever type represents the kind there) and in the ambient context. Otherwise one rule would be valid
    * for one feature and wrong for another. Different types of one kind may convert a value in their Attribute
    * (e.g. `Attribute(_.age.toInt)`) to keep the attribute's type.
    * `uses`: who uses the parts (a feature name, or the ambient context) -> its parts. */
  def checkOneTypePerAttribute(uses: List[(String, List[ContextPart])]): Unit =
    val attributes =
      for
        (user, parts) <- uses
        part          <- parts
        (name, tpe)   <- part.fields
      yield (FieldDescriptor.qualified(part.kind, name), tpe.name.name, user)

    val conflicts =
      attributes
        .groupBy(_._1)
        .toList
        .sortBy(_._1)
        .collect { case (attribute, seen) if seen.map(_._2).distinct.size > 1 =>
          val byType = seen.groupBy(_._2).toList.sortBy(_._1)
          s"$attribute is " + byType.map((tpe, in) => s"$tpe in ${in.map(_._3).distinct.mkString(", ")}").mkString(" but ")
        }

    if conflicts.nonEmpty then
      throw new IllegalArgumentException(
        s"An attribute of a kind must have one type in all features: ${conflicts.mkString("; ")}. " +
          "Give it one type, e.g. by converting the value in its Attribute."
      )

  def build(parts: List[ContextPart]): ContextSchema =
    val builder = ContextBuilder()
    parts.foreach { part =>
      part.fields.foreach((name, tpe) => builder.addField(part.kind, name, tpe, key = part.key.contains(name)))
    }
    builder.build()
