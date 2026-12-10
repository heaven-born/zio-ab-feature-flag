package org.bvakulenko.abff.rules

/** Comparison operators of rules. */
enum CompareOp:
  case Eq, NotEq, Gt, Gte, Lt, Lte

/** A literal of a rule. */
enum Literal:
  case IntValue(value: Int)
  case DoubleValue(value: Double)
  case StringValue(value: String)

/** A parsed rule, before its fields and literals are checked. */
sealed trait RawExpr

object RawExpr:
  case class And(left: RawExpr, right: RawExpr) extends RawExpr
  case class Or(left: RawExpr, right: RawExpr) extends RawExpr

  case class Compare(
                      field: String,
                      op: CompareOp,
                      value: Literal
                    ) extends RawExpr

  case class In(
                 field: String,
                 values: List[Literal]
               ) extends RawExpr