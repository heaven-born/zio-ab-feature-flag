package org.bvakulenko.zio.abff

trait Field[A, S]:
  def name: String
  def get: S => A

object Field:

  def apply[A, S](
                   name: String,
                   accessor: S => A
                 ): Field[A, S] =
    new Field[A, S]:
      override val name: String = name
      override val get: S => A = accessor