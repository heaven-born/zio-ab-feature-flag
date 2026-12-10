package org.bvakulenko.zio.abff
package predicate

/** A type-checked rule with typed fields, ready for the ExprCompiler. */
sealed trait Expr

object Expr:

  case class And(
                     left: Expr,
                     right: Expr
                   ) extends Expr

  case class Or(
                    left: Expr,
                    right: Expr
                  ) extends Expr

  case class Compare[A](
                            field: TypedField[A],
                            op: CompareOp,
                            value: A
                          ) extends Expr

  case class In[A](
                       field: TypedField[A],
                       values: Set[A]
                     ) extends Expr
