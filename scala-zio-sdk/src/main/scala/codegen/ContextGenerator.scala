package org.bvakulenko.zio.abff
package codegen


import org.objectweb.asm.*
import org.objectweb.asm.Opcodes.*

import java.util.concurrent.atomic.AtomicLong

object ContextGenerator:

  private val counter = new AtomicLong()

  private val ObjectArrayDescriptor = "[Ljava/lang/Object;"

  private val ContextValuesName = classOf[ContextValues].getName.replace('.', '/')

  private class DynamicClassLoader(parent: ClassLoader)
    extends ClassLoader(parent):

    def define(name: String, bytes: Array[Byte]): Class[?] =
      defineClass(name, bytes, 0, bytes.length)

  def generate(fields: List[ContextField]): ContextSchema =

    val id = counter.incrementAndGet()
    val packageName = "generated"

    val interfaceName = s"$packageName/Context$$$id"
    val implementationName = s"$packageName/ContextImpl$$$id"

    val loader = new DynamicClassLoader(
      getClass.getClassLoader
    )

    val interfaceBytes =
      generateInterface(interfaceName, fields)

    val implementationBytes =
      generateImplementation(
        interfaceName,
        implementationName,
        fields
      )

    val interfaceClass =
      loader.define(
        interfaceName.replace('/', '.'),
        interfaceBytes
      )

    val implementationClass =
      loader.define(
        implementationName.replace('/', '.'),
        implementationBytes
      )

    new ContextSchema(
      fields,
      interfaceClass,
      implementationClass
    )

  private def generateInterface(
                                 className: String,
                                 fields: List[ContextField]
                               ): Array[Byte] =

    val cw = new ClassWriter(0)

    cw.visit(
      V17,
      ACC_PUBLIC | ACC_ABSTRACT | ACC_INTERFACE,
      className,
      null,
      "java/lang/Object",
      null
    )

    fields.foreach { field =>

      val descriptor =
        field.attributeType.asmType.getDescriptor

      cw.visitMethod(
        ACC_PUBLIC | ACC_ABSTRACT,
        field.getterName,
        s"()$descriptor",
        null,
        null
      ).visitEnd()
    }

    cw.visitEnd()

    cw.toByteArray

  private def generateImplementation(
                                      interfaceName: String,
                                      className: String,
                                      fields: List[ContextField]
                                    ): Array[Byte] =

    val cw = new ClassWriter(ClassWriter.COMPUTE_MAXS)

    cw.visit(
      V17,
      ACC_PUBLIC | ACC_FINAL | ACC_SUPER,
      className,
      null,
      "java/lang/Object",
      Array(interfaceName, ContextValuesName)
    )

    // private final Object[] values
    cw.visitField(
      ACC_PRIVATE | ACC_FINAL,
      "values",
      ObjectArrayDescriptor,
      null,
      null
    ).visitEnd()

    // Constructor: (Object[] values)
    val constructor = cw.visitMethod(
      ACC_PUBLIC,
      "<init>",
      s"($ObjectArrayDescriptor)V",
      null,
      null
    )

    constructor.visitCode()

    constructor.visitVarInsn(ALOAD, 0)
    constructor.visitMethodInsn(
      INVOKESPECIAL,
      "java/lang/Object",
      "<init>",
      "()V",
      false
    )

    constructor.visitVarInsn(ALOAD, 0)
    constructor.visitVarInsn(ALOAD, 1)
    constructor.visitFieldInsn(
      PUTFIELD,
      className,
      "values",
      ObjectArrayDescriptor
    )

    constructor.visitInsn(RETURN)
    constructor.visitMaxs(0, 0)
    constructor.visitEnd()

    // ContextValues.valueAt(int): values[index], boxed
    val valueAt = cw.visitMethod(ACC_PUBLIC, "valueAt", "(I)Ljava/lang/Object;", null, null)
    valueAt.visitCode()
    valueAt.visitVarInsn(ALOAD, 0)
    valueAt.visitFieldInsn(GETFIELD, className, "values", ObjectArrayDescriptor)
    valueAt.visitVarInsn(ILOAD, 1)
    valueAt.visitInsn(AALOAD)
    valueAt.visitInsn(ARETURN)
    valueAt.visitMaxs(0, 0)
    valueAt.visitEnd()

    // Generate getters
    fields.foreach { field =>

      val attr = field.attributeType
      val asmType = attr.asmType

      val mv = cw.visitMethod(
        ACC_PUBLIC,
        field.getterName,
        s"()${asmType.getDescriptor}",
        null,
        null
      )

      mv.visitCode()

      mv.visitVarInsn(ALOAD, 0)

      mv.visitFieldInsn(
        GETFIELD,
        className,
        "values",
        ObjectArrayDescriptor
      )

      pushInt(mv, field.index)

      mv.visitInsn(AALOAD)

      unbox(mv, attr)

      mv.visitInsn(attr.returnOpcode)

      mv.visitMaxs(0, 0)
      mv.visitEnd()
    }

    cw.visitEnd()

    cw.toByteArray

  private def pushInt(mv: MethodVisitor, value: Int): Unit =

    if value >= -1 && value <= 5 then
      mv.visitInsn(ICONST_0 + value)
    else if value <= Byte.MaxValue && value >= Byte.MinValue then
      mv.visitIntInsn(BIPUSH, value)
    else if value <= Short.MaxValue && value >= Short.MinValue then
      mv.visitIntInsn(SIPUSH, value)
    else
      mv.visitLdcInsn(value)

  private def unbox(
                     mv: MethodVisitor,
                     attr: AttributeType[?]
                   ): Unit =

    val asmType = attr.asmType

    val (wrapper, method, descriptor) =
      asmType.getSort match

        case Type.BOOLEAN =>
          ("java/lang/Boolean", "booleanValue", "()Z")

        case Type.BYTE =>
          ("java/lang/Byte", "byteValue", "()B")

        case Type.CHAR =>
          ("java/lang/Character", "charValue", "()C")

        case Type.SHORT =>
          ("java/lang/Short", "shortValue", "()S")

        case Type.INT =>
          ("java/lang/Integer", "intValue", "()I")

        case Type.LONG =>
          ("java/lang/Long", "longValue", "()J")

        case Type.FLOAT =>
          ("java/lang/Float", "floatValue", "()F")

        case Type.DOUBLE =>
          ("java/lang/Double", "doubleValue", "()D")

        case _ =>
          mv.visitTypeInsn(
            CHECKCAST,
            asmType.getInternalName
          )
          return

    mv.visitTypeInsn(CHECKCAST, wrapper)

    mv.visitMethodInsn(
      INVOKEVIRTUAL,
      wrapper,
      method,
      descriptor,
      false
    )
