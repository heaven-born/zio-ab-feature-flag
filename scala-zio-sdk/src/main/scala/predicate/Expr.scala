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

  /** A test of the field's (boxed) value: contains, startsWith, endsWith, matches, version comparisons, segments. */
  case class Test(field: TypedField[?], test: ValueTest) extends Expr

/** A condition on one value, called by compiled predicates with the boxed value of a field (null when it has none). */
trait ValueTest:
  def test(value: AnyRef): Boolean
