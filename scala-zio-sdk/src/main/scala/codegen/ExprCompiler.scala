package org.bvakulenko.zio.abff
package codegen

import predicate.{CompiledPredicate, Expr, TypedField}


import org.objectweb.asm.ClassWriter
import org.objectweb.asm.MethodVisitor
import org.objectweb.asm.Label
import org.objectweb.asm.Type
import org.objectweb.asm.Opcodes.*

import java.util.concurrent.atomic.AtomicLong
import scala.collection.mutable.ArrayBuffer

class ExprCompiler(schema: ContextSchema):

  private val interfaceType =
    Type.getInternalName(schema.interfaceClass)

  private val attributeTypeName =
    Type.getInternalName(classOf[AttributeType[?]])

  private val predicateTypeName =
    Type.getInternalName(classOf[CompiledPredicate])

  private val valueTestTypeName =
    Type.getInternalName(classOf[predicate.ValueTest])

  def compile(expr: Expr): CompiledPredicate =

    val id = ExprCompiler.counter.incrementAndGet()
    val className = s"generated/CompiledPredicate$$$id"

    val constants = ArrayBuffer.empty[AnyRef]

    val cw = new ClassWriter(
      ClassWriter.COMPUTE_FRAMES | ClassWriter.COMPUTE_MAXS
    )

    cw.visit(
      V17,
      ACC_PUBLIC | ACC_FINAL | ACC_SUPER,
      className,
      null,
      "java/lang/Object",
      Array(predicateTypeName)
    )

    cw.visitField(
      ACC_PRIVATE | ACC_FINAL,
      "constants",
      "[Ljava/lang/Object;",
      null,
      null
    ).visitEnd()

    generateConstructor(cw, className)

    val mv = cw.visitMethod(
      ACC_PUBLIC,
      "test",
      "(Ljava/lang/Object;)Z",
      null,
      null
    )

    mv.visitCode()

    emitExpression(mv, expr, constants, className)

    mv.visitInsn(IRETURN)

    mv.visitMaxs(0, 0)
    mv.visitEnd()

    cw.visitEnd()

    val loader = new DynamicClassLoader(
      schema.interfaceClass.getClassLoader
    )

    val generatedClass =
      loader.define(className.replace('/', '.'), cw.toByteArray)

    val instance =
      generatedClass
        .getConstructor(classOf[Array[Object]])
        .newInstance(constants.toArray)

    instance.asInstanceOf[CompiledPredicate]

  private def generateConstructor(
                                   cw: ClassWriter,
                                   className: String
                                 ): Unit =

    val mv = cw.visitMethod(
      ACC_PUBLIC,
      "<init>",
      "([Ljava/lang/Object;)V",
      null,
      null
    )

    mv.visitCode()

    mv.visitVarInsn(ALOAD, 0)

    mv.visitMethodInsn(
      INVOKESPECIAL,
      "java/lang/Object",
      "<init>",
      "()V",
      false
    )

    mv.visitVarInsn(ALOAD, 0)
    mv.visitVarInsn(ALOAD, 1)

    mv.visitFieldInsn(
      PUTFIELD,
      className,
      "constants",
      "[Ljava/lang/Object;"
    )

    mv.visitInsn(RETURN)

    mv.visitMaxs(0, 0)
    mv.visitEnd()

  private def emitExpression(
                              mv: MethodVisitor,
                              expr: Expr,
                              constants: ArrayBuffer[AnyRef],
                              className: String
                            ): Unit =

    expr match

      case Expr.And(left, right) =>

        val falseLabel = new Label
        val endLabel = new Label

        emitExpression(mv, left, constants,className)


        mv.visitJumpInsn(IFEQ, falseLabel)

        emitExpression(mv, right, constants, className)

        mv.visitJumpInsn(IFEQ, falseLabel)

        mv.visitInsn(ICONST_1)
        mv.visitJumpInsn(GOTO, endLabel)

        mv.visitLabel(falseLabel)
        mv.visitInsn(ICONST_0)

        mv.visitLabel(endLabel)

      case Expr.Or(left, right) =>

        val trueLabel = new Label
        val endLabel = new Label

        emitExpression(mv, left, constants, className)

        mv.visitJumpInsn(IFNE, trueLabel)

        emitExpression(mv, right, constants, className)

        mv.visitJumpInsn(IFNE, trueLabel)

        mv.visitInsn(ICONST_0)
        mv.visitJumpInsn(GOTO, endLabel)

        mv.visitLabel(trueLabel)
        mv.visitInsn(ICONST_1)

        mv.visitLabel(endLabel)

      case c: Expr.Compare[?] =>

        emitComparison(
          mv,
          c.field,
          c.value,
          c.op,
          constants,
          className
        )

      case in: Expr.In[?] =>

        emitIn(
          mv,
          in.field,
          in.values,
          constants,
          className
        )

      case Expr.Test(field, test) =>
        // constants[2i]: the ValueTest; constants[2i + 1] unused
        val index = addConstants(constants, test, null)
        val contextField = resolveField(field)
        mv.visitVarInsn(ALOAD, 0)
        mv.visitFieldInsn(GETFIELD, className, "constants", "[Ljava/lang/Object;")
        AsmUtils.pushInt(mv, index * 2)
        mv.visitInsn(AALOAD)
        mv.visitTypeInsn(CHECKCAST, valueTestTypeName)
        mv.visitVarInsn(ALOAD, 1)
        mv.visitTypeInsn(CHECKCAST, interfaceType)
        mv.visitMethodInsn(
          INVOKEINTERFACE,
          interfaceType,
          contextField.getterName,
          s"()${contextField.attributeType.asmType.getDescriptor}",
          true
        )
        box(mv, contextField.attributeType.asmType)
        mv.visitMethodInsn(INVOKEINTERFACE, valueTestTypeName, "test", "(Ljava/lang/Object;)Z", true)

  private def emitComparison(
                              mv: MethodVisitor,
                              field: TypedField[?],
                              value: Any,
                              op: CompareOp,
                              constants: ArrayBuffer[AnyRef],
                              className: String
                            ): Unit =

    val index = addConstants(
      constants,
      field.attributeType.asInstanceOf[AnyRef],
      value.asInstanceOf[AnyRef]
    )

    val contextField = resolveField(field)

    emitCompareCall(
      mv,
      contextField,
      index,
      className
    )

    val falseLabel = new Label
    val endLabel = new Label

    val jumpOpcode = op match
      case CompareOp.Eq    => IFNE
      case CompareOp.NotEq => IFEQ
      case CompareOp.Gt    => IFLE
      case CompareOp.Gte   => IFLT
      case CompareOp.Lt    => IFGE
      case CompareOp.Lte   => IFGT

    mv.visitJumpInsn(jumpOpcode, falseLabel)

    mv.visitInsn(ICONST_1)
    mv.visitJumpInsn(GOTO, endLabel)

    mv.visitLabel(falseLabel)
    mv.visitInsn(ICONST_0)

    mv.visitLabel(endLabel)

  private def emitIn(
                      mv: MethodVisitor,
                      field: TypedField[?],
                      values: Set[?],
                      constants: ArrayBuffer[AnyRef],
                      className: String
                    ): Unit =

    if values.isEmpty then
      mv.visitInsn(ICONST_0)
      return

    val contextField = resolveField(field)

    val matchLabel = new Label
    val endLabel = new Label

    values.foreach { value =>

      val index = addConstants(
        constants,
        field.attributeType.asInstanceOf[AnyRef],
        value.asInstanceOf[AnyRef]
      )

      emitCompareCall(
        mv,
        contextField,
        index,
        className
      )

      mv.visitJumpInsn(IFEQ, matchLabel)
    }

    mv.visitInsn(ICONST_0)
    mv.visitJumpInsn(GOTO, endLabel)

    mv.visitLabel(matchLabel)
    mv.visitInsn(ICONST_1)

    mv.visitLabel(endLabel)

  private def emitCompareCall(
                               mv: MethodVisitor,
                               field: ContextField,
                               index: Int,
                               className: String
              ): Unit =

    val attr = field.attributeType
    val asmType = attr.asmType

    // AttributeType instance
    mv.visitVarInsn(ALOAD, 0)

    mv.visitFieldInsn(
      GETFIELD,
      className,
      "constants",
      "[Ljava/lang/Object;"
    )

    AsmUtils.pushInt(mv, index * 2)

    mv.visitInsn(AALOAD)

    mv.visitTypeInsn(
      CHECKCAST,
      attributeTypeName
    )

    // Context getter
    mv.visitVarInsn(ALOAD, 1)

    mv.visitTypeInsn(
      CHECKCAST,
      interfaceType
    )

    mv.visitMethodInsn(
      INVOKEINTERFACE,
      interfaceType,
      field.getterName,
      s"()${asmType.getDescriptor}",
      true
    )

    box(mv, asmType)

    // Comparison value
    mv.visitVarInsn(ALOAD, 0)

    mv.visitFieldInsn(
      GETFIELD,
      className,
      "constants",
      "[Ljava/lang/Object;"
    )

    AsmUtils.pushInt(mv, index * 2 + 1)

    mv.visitInsn(AALOAD)

    // AttributeType.compare(Object, Object)
    mv.visitMethodInsn(
      INVOKEINTERFACE,
      attributeTypeName,
      "compare",
      "(Ljava/lang/Object;Ljava/lang/Object;)I",
      true
    )

  private def resolveField(
                            field: TypedField[?]
                          ): ContextField =

    val contextField = schema.field(field.qualifiedName)

    require(
      contextField.attributeType.asmType == field.attributeType.asmType,
      s"Attribute type mismatch for field '${field.qualifiedName}'"
    )

    contextField

  private def addConstants(
                            constants: ArrayBuffer[AnyRef],
                            attr: AnyRef,
                            value: AnyRef
                          ): Int =

    val index = constants.size / 2

    constants += attr
    constants += value

    index

  private def box(
                   mv: MethodVisitor,
                   asmType: Type
                 ): Unit =

    val wrapper = asmType.getSort match

      case Type.BOOLEAN => Some("java/lang/Boolean")
      case Type.BYTE    => Some("java/lang/Byte")
      case Type.CHAR    => Some("java/lang/Character")
      case Type.SHORT   => Some("java/lang/Short")
      case Type.INT     => Some("java/lang/Integer")
      case Type.LONG    => Some("java/lang/Long")
      case Type.FLOAT   => Some("java/lang/Float")
      case Type.DOUBLE  => Some("java/lang/Double")

      case _ => None

    wrapper.foreach { name =>

      mv.visitMethodInsn(
        INVOKESTATIC,
        name,
        "valueOf",
        s"(${asmType.getDescriptor})L$name;",
        false
      )
    }


  private class DynamicClassLoader(parent: ClassLoader)
    extends ClassLoader(parent):

    def define(name: String, bytes: Array[Byte]): Class[?] =
      defineClass(name, bytes, 0, bytes.length)


object ExprCompiler:
  private val counter = new AtomicLong()
