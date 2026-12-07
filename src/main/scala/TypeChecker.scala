package org.bvakulenko.zio.abff

object TypeChecker:

  import RawExpr.*
  //import Expr.*

  private def traverse[A](
                           values: List[Literal],
                           decode: Literal => Either[String, A]
                         ): Either[String, List[A]] =
    values.foldLeft(
      Right(List.empty): Either[String, List[A]]
    ) {
      case (acc, value) =>
        for
          xs <- acc
          x  <- decode(value)
        yield xs :+ x
    }

  private def checkCompare[A, S](
                                  field: TypedField[A, S],
                                  op: CompareOp,
                                  literal: Literal
                                ): Either[String, Expr[S]] =

    for
      value <- field.attributeType.decode(literal)

      _ <-
        if Set(
          CompareOp.Gt,
          CompareOp.Gte,
          CompareOp.Lt,
          CompareOp.Lte
        ).contains(op) && field.attributeType.ordering.isEmpty
        then Left(s"Field ${field.name} does not support ordering")
        else Right(())

    yield Expr.Compare(field, op, value)

  private def checkIn[A, S](
                             field: TypedField[A, S],
                             values: List[Literal]
                           ): Either[String, Expr[S]] =

    traverse(values, field.attributeType.decode)
      .map(vs => Expr.In(field, vs.toSet))

  def check[S](
                raw: RawExpr,
                schema: Schema[S]
              ): Either[String, Expr[S]] =

    raw match

      case And(left, right) =>
        for
          l <- check(left, schema)
          r <- check(right, schema)
        yield Expr.And(l, r)

      case Or(left, right) =>
        for
          l <- check(left, schema)
          r <- check(right, schema)
        yield Expr.Or(l, r)

      case Compare(name, op, value) =>
        schema.fields.get(name) match
          case None =>
            Left(s"Unknown field: $name")

          case Some(field) =>
            checkCompare(field, op, value)

      case In(name, values) =>
        schema.fields.get(name) match
          case None =>
            Left(s"Unknown field: $name")

          case Some(field) =>
            checkIn(field, values)