package org.bvakulenko.zio.abff
package `macro`

import scala.quoted.*
//TODO: chack maybe we should move the logic inside other macro
trait AllAttributes[F]:
  def values: List[FeatureAttributes[?, ?]]

object AllAttributes:

  inline given derived[F]: AllAttributes[F] =
    ${ derivedImpl[F] }

  private def derivedImpl[F: Type](using Quotes): Expr[AllAttributes[F]] =

    import quotes.reflect.*

    val emptyTupleSymbol = TypeRepr.of[EmptyTuple].typeSymbol

    val consSymbol =
      TypeRepr.of[Any *: EmptyTuple].dealias match
        case AppliedType(tycon, _) => tycon.typeSymbol
        case _                     => Symbol.noSymbol

    def isTupleN(tycon: TypeRepr): Boolean =
      tycon.typeSymbol.fullName.matches("scala.Tuple[0-9]+")

    def collect(tpe: TypeRepr): List[TypeRepr] =
      tpe.dealias match

        // Union: A | B
        case OrType(left, right) =>
          collect(left) ++ collect(right)

        // Intersection больше не поддерживаем
        case AndType(left, right) =>
          report.errorAndAbort(
            s"""Intersection types are not supported.
               |Found: ${AndType(left, right).show}
               |Use a tuple instead.
               |""".stripMargin
          )

        // EmptyTuple
        case t if t.typeSymbol == emptyTupleSymbol =>
          Nil

        // Tuple cons: A *: B *: EmptyTuple
        case AppliedType(tycon, args)
          if tycon.typeSymbol == consSymbol && args.size == 2 =>
          collect(args.head) ++ collect(args(1))

        // Tuple1, Tuple2, ..., Tuple22
        case AppliedType(tycon, args)
          if isTupleN(tycon) =>
          args.flatMap(collect)

        // Обычный тип
        case other =>
          List(other)

    def distinct(types: List[TypeRepr]): List[TypeRepr] =
      types.foldLeft(List.empty[TypeRepr]) { (acc, tpe) =>
        if acc.exists(_ =:= tpe) then acc
        else acc :+ tpe
      }

    def summonAttributes(tpe: TypeRepr): Expr[FeatureAttributes[?, ?]] =
      tpe.asType match
        case '[t] =>
          Expr.summon[FeatureAttributes[t, ?]] match
            case Some(attribute) =>
              attribute

            case None =>
              report.errorAndAbort(
                s"Missing given FeatureAttributes[${tpe.show}]"
              )

    val attributes =
      Expr.ofList(
        distinct(collect(TypeRepr.of[F]))
          .map(summonAttributes)
      )

    '{
      new AllAttributes[F]:
        val values: List[FeatureAttributes[?, ?]] = $attributes
    }