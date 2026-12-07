package org.bvakulenko.zio.abff

case class JvmAccessor(
                        owner: String,
                        methodName: String,
                        descriptor: String,
                        opcode: Int,
                        isInterface: Boolean = false
                      )

import org.objectweb.asm.*

import scala.reflect.ClassTag

object JvmAccessor:

  def virtual[S: ClassTag](
                            methodName: String,
                            descriptor: String
                          ): JvmAccessor =

    JvmAccessor(
      owner = Type.getInternalName(
        summon[ClassTag[S]].runtimeClass
      ),
      methodName = methodName,
      descriptor = descriptor,
      opcode = Opcodes.INVOKEVIRTUAL
    )

trait TypedField[A]:
  def name: String
  def attributeType: AttributeType[A]

object TypedField:

  def apply[A](
                   name: String
                 )(using at: AttributeType[A]): TypedField[A] =

    new TypedField[A]:
      val name: String = name
      val attributeType: AttributeType[A] = at