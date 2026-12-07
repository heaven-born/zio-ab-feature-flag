package org.bvakulenko.zio.abff

import scala.quoted.*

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

trait FeatureInfo[K, F]

object FeatureInfo:

  inline given derived[K, F]: FeatureInfo[K, F] =
    ${ derivedImpl[K, F] }

  private def derivedImpl[K: Type, F: Type](using Quotes): Expr[FeatureInfo[K, F]] =
    import quotes.reflect.*

    val base = TypeRepr.of[K]
      .baseType(TypeRepr.of[Features].typeSymbol)

    base match
      case AppliedType(_, List(featureType)) =>
        if !(featureType =:= TypeRepr.of[F]) then
          report.errorAndAbort(
            s"Expected ${featureType.show}, got ${Type.show[F]}"
          )

        '{ new FeatureInfo[K, F] {} }

      case _ =>
        report.errorAndAbort(
          s"${Type.show[K]} is not a Features case"
        )