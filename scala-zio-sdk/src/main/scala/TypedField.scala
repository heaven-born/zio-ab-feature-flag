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

/** A reference of a rule to a context field: attribute `name` of kind `kind`, of type A. */
trait TypedField[A]:
  def kind: String
  def name: String
  def attributeType: AttributeType[A]
  def qualifiedName: String = FieldDescriptor.qualified(kind, name)
  override def toString: String = s"$qualifiedName: ${attributeType.name}"

object TypedField:

  def apply[A](
                   kd: String,
                   nm: String
                 )(using at: AttributeType[A]): TypedField[A] =

    new TypedField[A]:
      val kind: String = kd
      val name: String = nm
      val attributeType: AttributeType[A] = at