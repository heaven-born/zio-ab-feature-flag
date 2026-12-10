package org.bvakulenko.zio.abff
package codegen

/** Every generated context implements it: the value of a field by its index (ContextField.index), boxed.
  * Rollouts read their bucketBy field with it. */
trait ContextValues:
  def valueAt(index: Int): AnyRef
