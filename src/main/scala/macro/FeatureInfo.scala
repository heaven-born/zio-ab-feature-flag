package org.bvakulenko.zio.abff
package `macro`

import scala.quoted.*
import scala.quoted.{Expr, Quotes, Type}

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