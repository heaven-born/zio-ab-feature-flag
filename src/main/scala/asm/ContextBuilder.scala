package org.bvakulenko.zio.abff
package asm

import scala.collection.mutable

class ContextBuilder:

  private val fields = mutable.ArrayBuffer.empty[ContextField]

  def addField[A](
                   name: String,
                   attributeType: AttributeType[A]
                 ): ContextBuilder =
    require(!fields.exists(_.name == name), s"Duplicate field: $name")

    val index = fields.size

    fields += ContextField(
      name = name,
      // '.' (as in the qualified name `user.name`) is not allowed in JVM method names
      getterName = s"get$$${name.replace('.', '$')}",
      attributeType = attributeType,
      index = index
    )

    this

  def build(): ContextSchema =
    ContextGenerator.generate(fields.toList)


import org.objectweb.asm.Type

case class ContextField(
                         name: String,
                         getterName: String,
                         attributeType: AttributeType[?],
                         index: Int
                       )