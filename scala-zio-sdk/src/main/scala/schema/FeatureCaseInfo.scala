package org.bvakulenko.zio.abff
package schema

import scala.quoted.*

/** The feature case K, of type A: its name and its index in the enum (the index of its rules and schema). */
final class FeatureCaseInfo[K, A, V](val name: String, val index: Int)

object FeatureCaseInfo:

  inline given derived[K, A, V]: FeatureCaseInfo[K, A, V] =
    ${ derivedImpl[K, A, V] }

  private def derivedImpl[K: Type, A: Type, V: Type](using Quotes): Expr[FeatureCaseInfo[K, A, V]] =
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
      case AppliedType(_, List(featureType, variationType)) =>
        if !(featureType =:= TypeRepr.of[A]) then
          report.errorAndAbort(
            s"Expected ${featureType.show}, got ${Type.show[A]}"
          )
        if !(variationType =:= TypeRepr.of[V]) then
          report.errorAndAbort(
            s"Expected variations of ${variationType.show}, got ${Type.show[V]}"
          )

      case _ =>
        report.errorAndAbort(
          s"Expected the type parameters [T, V] in ${enumSymbol.name}"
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

    '{ FeatureCaseInfo[K, A, V](${ Expr(caseType.show) }, ${ Expr(index_) }) }
