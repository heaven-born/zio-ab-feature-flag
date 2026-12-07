package org.bvakulenko.zio.abff

enum CompareOp:
  case Eq, NotEq, Gt, Gte, Lt, Lte

sealed trait Expr[S]

object Expr:

  case class And[S](
                     left: Expr[S],
                     right: Expr[S]
                   ) extends Expr[S]

  case class Or[S](
                    left: Expr[S],
                    right: Expr[S]
                  ) extends Expr[S]

  case class Compare[A, S](
                            field: TypedField[A, S],
                            op: CompareOp,
                            value: A
                          ) extends Expr[S]

  case class In[A, S](
                       field: TypedField[A, S],
                       values: Set[A]
                     ) extends Expr[S]