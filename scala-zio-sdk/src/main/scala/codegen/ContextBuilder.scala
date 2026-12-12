package org.bvakulenko.zio.abff
package codegen

import scala.collection.mutable

class ContextBuilder:

  private val fields = mutable.ArrayBuffer.empty[ContextField]

  def addField[A](
                   kind: String,
                   name: String,
                   attributeType: AttributeType[A],
                   key: Boolean = false
                 ): ContextBuilder =
    require(
      !fields.exists(f => f.kind == kind && f.name == name),
      s"Duplicate field: ${FieldDescriptor.qualified(kind, name)}"
    )

    val index = fields.size

    fields += ContextField(
      kind = kind,
      name = name,
      // kind and name are identifiers, so `$` keeps the getter name unique and JVM-legal
      getterName = s"get$$$kind$$$name",
      attributeType = attributeType,
      index = index,
      key = key
    )

    this

  def build(): ContextSchema =
    ContextGenerator.generate(fields.toList)


/** A field of a generated context: attribute `name` of kind `kind`, addressed in rules as `kind.name`. */
case class ContextField(
                         kind: String,
                         name: String,
                         getterName: String,
                         attributeType: AttributeType[?],
                         index: Int,
                         key: Boolean = false
                       ):
  def qualifiedName: String = FieldDescriptor.qualified(kind, name)

  def descriptor: FieldDescriptor =
    FieldDescriptor(KindName(kind), name, attributeType.name, key)
