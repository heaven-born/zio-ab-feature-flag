package org.bvakulenko.zio.abff
package predicate

/** A rule compiled to bytecode: tests a context object created by its ContextSchema. */
trait CompiledPredicate:
  def test(context: AnyRef): Boolean
