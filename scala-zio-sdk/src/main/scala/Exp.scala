package org.bvakulenko.zio.abff

sealed trait Expr

object Expr:

  case class And[S](
                     left: Expr,
                     right: Expr
                   ) extends Expr

  case class Or[S](
                    left: Expr,
                    right: Expr
                  ) extends Expr

  case class Compare[A, S](
                            field: TypedField[A],
                            op: CompareOp,
                            value: A
                          ) extends Expr

  case class In[A, S](
                       field: TypedField[A],
                       values: Set[A]
                     ) extends Expr