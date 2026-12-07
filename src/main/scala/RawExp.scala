package org.bvakulenko.zio.abff

enum Literal:
  case IntValue(value: Int)
  case DoubleValue(value: Double)
  case StringValue(value: String)

//enum CompareOpRaw:
 // case Eq, NotEq, Gt, Gte, Lt, Lte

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