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

trait TypedField[A, S]:
  def name: String
  def attributeType: AttributeType[A]
  def get: S => A
  def jvm: JvmAccessor

object TypedField:

  def apply[A, S](
                   name: String,
                   accessor: S => A,
                   jvm: JvmAccessor
                 )(using at: AttributeType[A]): TypedField[A, S] =

    new TypedField[A, S]:
      val name: String = name
      val attributeType: AttributeType[A] = at
      val get = accessor
      val jvm = jvm