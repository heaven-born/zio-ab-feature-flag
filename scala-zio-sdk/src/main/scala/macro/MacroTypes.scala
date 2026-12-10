package org.bvakulenko.zio.abff
package `macro`

import scala.quoted.*

private[`macro`] object MacroTypes:

  /** Element types of a tuple type (`A *: B *: EmptyTuple` or `TupleN[...]`), or None if it is not a known tuple shape. */
  def tupleElements(using q: Quotes)(tpe: q.reflect.TypeRepr): Option[List[q.reflect.TypeRepr]] =
    import q.reflect.*

    val emptyTupleSymbol = TypeRepr.of[EmptyTuple].typeSymbol
    val consSymbol =
      TypeRepr.of[Any *: EmptyTuple].dealias match
        case AppliedType(tycon, _) => tycon.typeSymbol
        case _                     => Symbol.noSymbol

    def loop(t: TypeRepr): Option[List[TypeRepr]] =
      t.dealias match
        case e if e.typeSymbol == emptyTupleSymbol =>
          Some(Nil)
        case AppliedType(tycon, List(head, tail)) if tycon.typeSymbol == consSymbol =>
          loop(tail).map(head :: _)
        case AppliedType(tycon, args) if tycon.typeSymbol.fullName.matches("scala.Tuple[0-9]+") =>
          Some(args)
        case _ =>
          None

    loop(tpe)

  def summonAttributes(using q: Quotes)(tpe: q.reflect.TypeRepr): Expr[FeatureAttributes[?, ?]] =
    import q.reflect.*
    tpe.asType match
      case '[t] =>
        Expr.summon[FeatureAttributes[t, ?]].getOrElse {
          report.errorAndAbort(s"Missing given FeatureAttributes[${tpe.show}, ?]")
        }

  /** The KIND literal of a summoned FeatureAttributes instance, read from its static type. */
  def kindOf(using q: Quotes)(attributes: Expr[FeatureAttributes[?, ?]], owner: q.reflect.TypeRepr): String =
    import q.reflect.*
    val base = attributes.asTerm.tpe.widen.baseType(TypeRepr.of[FeatureAttributes].typeSymbol)
    base match
      case AppliedType(_, List(_, kind)) =>
        kind.dealias match
          case ConstantType(StringConstant(value)) => value
          case other =>
            report.errorAndAbort(
              s"KIND of FeatureAttributes[${owner.show}, ?] must be a string literal type, got: ${other.show}"
            )
      case other =>
        report.errorAndAbort(s"Unexpected attributes type: ${other.show}")

  /** Attributes of every tuple element; fails compilation if two elements share a KIND. */
  def tupleAttributes(using q: Quotes)(elements: List[q.reflect.TypeRepr]): Expr[List[FeatureAttributes[?, ?]]] =
    import q.reflect.*
    val attributes = elements.map(e => e -> summonAttributes(e))
    attributes
      .groupBy((element, attrs) => kindOf(attrs, element))
      .collect { case (kind, sharing) if sharing.size > 1 => kind -> sharing.map(_._1.show) }
      .foreach { (kind, types) =>
        report.errorAndAbort(
          s"Tuple elements ${types.mkString(", ")} have the same attribute kind \"$kind\"; give them different kinds"
        )
      }
    Expr.ofList(attributes.map(_._2))

  /** Attributes of a type, or of every member of a union; fails compilation if union members differ in KIND. */
  def unionAttributes(using q: Quotes)(tpe: q.reflect.TypeRepr): Expr[List[FeatureAttributes[?, ?]]] =
    import q.reflect.*
    def short(t: TypeRepr): String = t.show(using Printer.TypeReprShortCode)
    def members(t: TypeRepr): List[TypeRepr] = t.dealias match
      case OrType(left, right) => members(left) ++ members(right)
      case AndType(_, _) =>
        report.errorAndAbort(s"Intersection types are not supported: ${short(t)}. Use a tuple instead.")
      case other => List(other)

    val attributes = members(tpe).map(m => m -> summonAttributes(m))
    val kinds = attributes.map((member, attrs) => member -> kindOf(attrs, member))
    if kinds.map(_._2).distinct.size > 1 then
      report.errorAndAbort(
        s"""Union members have different attribute kinds: ${kinds.map((m, k) => s"${short(m)} -> \"$k\"").mkString(", ")}.
           |A union is one entity seen through different types, so its members need the same KIND.""".stripMargin
      )
    Expr.ofList(attributes.map(_._2))
