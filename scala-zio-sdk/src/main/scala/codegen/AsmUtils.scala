package org.bvakulenko.zio.abff
package codegen

import org.objectweb.asm.MethodVisitor
import org.objectweb.asm.Opcodes.*

private[codegen] object AsmUtils:

  val ObjectArrayDescriptor = "[Ljava/lang/Object;"

  def pushInt(mv: MethodVisitor, value: Int): Unit =
    if value >= -1 && value <= 5 then
      mv.visitInsn(ICONST_0 + value)
    else if value >= Byte.MinValue && value <= Byte.MaxValue then
      mv.visitIntInsn(BIPUSH, value)
    else if value >= Short.MinValue && value <= Short.MaxValue then
      mv.visitIntInsn(SIPUSH, value)
    else
      mv.visitLdcInsn(value)
