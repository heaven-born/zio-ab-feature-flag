package org.bvakulenko.zio.abff

import org.objectweb.asm.{Opcodes, Type}

/** A type an attribute can have, and how the generated context classes and predicates handle it. */
trait AttributeType[A]:
  /** The type's name for rule authors: int, double, string, date, list[...]. */
  def name: FieldType
  /** JVM type of the context getter. */
  def asmType: Type
  /** Return instruction of the context getter. */
  def returnOpcode: Int
  /** Called by compiled predicates (see ExprCompiler). */
  def compare(left: A, right: A): Int

object AttributeType:

  given AttributeType[Int] with
    def name = FieldType.IntType
    def asmType: Type = Type.INT_TYPE
    def returnOpcode: Int = Opcodes.IRETURN
    def compare(a: Int, b: Int): Int = a.compare(b)


  given AttributeType[Double] with
    def name = FieldType.DoubleType
    def asmType: Type = Type.DOUBLE_TYPE
    def returnOpcode: Int = Opcodes.DRETURN
    def compare(a: Double, b: Double): Int = a.compare(b)

  /** A date: rules compare it with literals written as "2025-01-31". */
  given AttributeType[java.time.LocalDate] with
    def name = FieldType.DateType
    def asmType: Type = Type.getType(classOf[java.time.LocalDate])
    def returnOpcode: Int = Opcodes.ARETURN
    def compare(a: java.time.LocalDate, b: java.time.LocalDate): Int = a.compareTo(b)

  given AttributeType[String] with
    def name = FieldType.StringType
    def asmType: Type = Type.getType(classOf[String])
    def returnOpcode: Int = Opcodes.ARETURN
    def compare(a: String, b: String): Int = a.compareTo(b)


  given [A](using elementType: AttributeType[A] ): AttributeType[List[A]] with

    def name = FieldType.listOf(elementType.name)
    def asmType: Type = Type.getType(classOf[List[?]])
    def returnOpcode: Int = Opcodes.ARETURN
    def compare(a: List[A], b: List[A]): Int =
      throw new UnsupportedOperationException(
        "Lists are not comparable"
      )
