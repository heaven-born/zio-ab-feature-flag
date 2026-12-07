package org.bvakulenko.zio.abff
package asm

trait CompiledPredicate:
  def test(context: AnyRef): Boolean