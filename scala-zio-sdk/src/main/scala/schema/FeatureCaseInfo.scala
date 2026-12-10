package org.bvakulenko.zio.abff
package schema

import scala.quoted.*

trait FeatureCaseInfo[K, A]:
  def name: String
  def index: Int

object FeatureCaseInfo:

  inline given derived[K, A]: FeatureCaseInfo[K, A] =
    ${ derivedImpl[K, A] }

  private def derivedImpl[K: Type, A: Type](using Quotes): Expr[FeatureCaseInfo[K, A]] =
    import quotes.reflect.*

    val caseType = TypeRepr.of[K]

    val enumSymbol = caseType.baseClasses
      .find(_.flags.is(Flags.Enum))
      .getOrElse {
        report.errorAndAbort(
          s"${Type.show[K]} is not an enum case"
        )
      }

    val base = caseType.baseType(enumSymbol)

    base match
      case AppliedType(_, List(featureType)) =>
        if !(featureType =:= TypeRepr.of[A]) then
          report.errorAndAbort(
            s"Expected ${featureType.show}, got ${Type.show[A]}"
          )

      case _ =>
        report.errorAndAbort(
          s"Expected a single type parameter in ${enumSymbol.name}"
        )

    val cases = enumSymbol.children

    val index_ = cases.indexWhere { symbol =>
      val candidate =
        if symbol.flags.is(Flags.Module) then
          symbol.termRef
        else
          symbol.typeRef

      candidate =:= caseType
    }

    if index_ < 0 then
      report.errorAndAbort(
        s"Cannot find enum case ${caseType.show} in ${enumSymbol.name}"
      )

    '{
      new FeatureCaseInfo[K, A]:
        val name: String = ${ Expr(caseType.show) }
        val index: Int = ${ Expr(index_) }
    }
