package org.bvakulenko.zio.abff
package `macro`

import scala.quoted.*
//TODO: chack maybe we should move the logic inside other macro
trait AllAttributes[F]:
  def values: List[FeatureAttributes[?,?]]

object AllAttributes:

  inline given derived[F]: AllAttributes[F] =
    ${ derivedImpl[F] }

  private def derivedImpl[F: Type](using Quotes): Expr[AllAttributes[F]] =
    import quotes.reflect.*

    def collect(tpe: TypeRepr): List[TypeRepr] =
      tpe.dealias match
        case OrType(left, right) =>
          collect(left) ++ collect(right)

        case AndType(left, right) =>
          collect(left) ++ collect(right)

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