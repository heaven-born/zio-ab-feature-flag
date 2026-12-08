package org.bvakulenko.zio.abff
package `macro`

import scala.quoted.*
//TODO: chack maybe we should move the logic inside other macro
trait AllAttributes[F]:
  def values: List[FeatureAttributes[?]]
  
object AllAttributes:

  inline given derived[F]: AllAttributes[F] =
    ${ derivedImpl[F] }

  private def derivedImpl[F: Type](using Quotes): Expr[AllAttributes[F]] =
    import quotes.reflect.*

    def loop(tpe: TypeRepr): List[Expr[FeatureAttributes[?]]] =
      tpe.dealias match

        case OrType(left, right) =>
          loop(left) ++ loop(right)

        case other =>
          other.asType match
            case '[t] =>
              Expr.summon[FeatureAttributes[t]] match
                case Some(attribute) =>
                  List(attribute)
                case None =>
                  report.errorAndAbort(
                    s"Missing given Attributes[${other.show}]"
                  )

    val attributes: Expr[List[FeatureAttributes[?]]] =
      Expr.ofList(loop(TypeRepr.of[F]))

    '{
      new AllAttributes[F]:
        val values: List[FeatureAttributes[?]] = $attributes
    }

