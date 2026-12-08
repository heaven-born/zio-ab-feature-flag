package org.bvakulenko.zio.abff
package `macro`

import scala.quoted.*

trait FeatureInfo[K, A]:
  def name: String
  def index: Int

object FeatureInfo:

  inline given derived[K, A]: FeatureInfo[K, A] =
    ${ derivedImpl[K, A] }

  private def derivedImpl[K: Type, A: Type](using Quotes): Expr[FeatureInfo[K, A]] =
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

    val caseSymbol =
      caseType.dealias match
        case TermRef(_, symbol) => symbol
        case _ => caseType.typeSymbol.name

    val name_ = caseSymbol.stripSuffix("$")

    val cases = enumSymbol.children

    val index_ = cases.indexWhere { symbol =>
      symbol == caseSymbol ||
        symbol.name.stripSuffix("$") == name_
    }

    if index_ < 0 then
      report.errorAndAbort(
        s"Cannot find enum case $name_ in ${enumSymbol.name}"
      )

    '{
      new FeatureInfo[K, A]:
        val name: String = ${ Expr(name_) }
        val index: Int = ${ Expr(index_) }
    }