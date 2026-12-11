package org.bvakulenko.zio.abff
package schema

import scala.quoted.*

private[abff] object MacroTypes:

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

  def short(using q: Quotes)(t: q.reflect.TypeRepr): String =
    t.show(using q.reflect.Printer.TypeReprShortCode)

  /** Members of a union type, or the type itself. */
  def unionMembers(using q: Quotes)(tpe: q.reflect.TypeRepr): List[q.reflect.TypeRepr] =
    import q.reflect.*
    tpe.dealias match
      case OrType(left, right) => unionMembers(left) ++ unionMembers(right)
      case AndType(_, _) =>
        report.errorAndAbort(s"Intersection types are not supported: ${short(tpe)}. Use a tuple instead.")
      case other => List(other)

  /** The one ContextKind of a type: found by implicit search, and given in the companion object of the type.
    * `role` completes the message when it is missing, e.g. " for the ambient context". */
  def contextKind(using q: Quotes)(tpe: q.reflect.TypeRepr, role: String = ""): Expr[ContextKind[?, ?]] =
    import q.reflect.*
    tpe.asType match
      case '[t] =>
        Implicits.search(TypeRepr.of[ContextKind[t, ?]]) match
          case found: ImplicitSearchSuccess =>
            val instance = found.tree.symbol
            val companion = tpe.typeSymbol.companionModule
            val home = if companion.exists then companion.moduleClass else Symbol.noSymbol
            if instance.owner != home then
              report.errorAndAbort(
                s"""ContextKind of ${short(tpe)} must be given in the companion object of ${short(tpe)}, but the one in use is ${instance.fullName}.
                   |A type is a context of one kind with one set of attributes, so its ContextKind has one place that every feature and the ambient context use.""".stripMargin
              )
            found.tree.asExprOf[ContextKind[t, ?]]
          case ambiguous: AmbiguousImplicits =>
            report.errorAndAbort(
              s"""Several givens ContextKind[${short(tpe)}, ...]: a type is a context of exactly one kind.
                 |${ambiguous.explanation}""".stripMargin
            )
          case _ =>
            report.errorAndAbort(
              s"""Missing given ContextKind[${short(tpe)}, ?]$role.
                 |Declare it in the companion object of ${short(tpe)}, e.g.: given ContextKind[${short(tpe)}, "kind"] = ContextKind("field" -> Attribute(_.field))""".stripMargin
            )

  def contextKindOf[T: Type](using Quotes): Expr[ContextKind[T, ?]] =
    contextKind(quotes.reflect.TypeRepr.of[T]).asExprOf[ContextKind[T, ?]]

  /** The KIND literal of a summoned ContextKind instance, read from its static type. */
  def kindOf(using q: Quotes)(attributes: Expr[ContextKind[?, ?]], owner: q.reflect.TypeRepr): String =
    import q.reflect.*
    val base = attributes.asTerm.tpe.widen.baseType(TypeRepr.of[ContextKind].typeSymbol)
    base match
      case AppliedType(_, List(_, kind)) =>
        kind.dealias match
          case ConstantType(StringConstant(value)) => value
          case other =>
            report.errorAndAbort(
              s"KIND of ContextKind[${owner.show}, ?] must be a string literal type, got: ${other.show}"
            )
      case other =>
        report.errorAndAbort(s"Unexpected attributes type: ${other.show}")

  /** Attributes of every tuple element; fails compilation if two elements share a KIND. */
  def tupleAttributes(using q: Quotes)(elements: List[q.reflect.TypeRepr]): Expr[List[ContextKind[?, ?]]] =
    import q.reflect.*
    val attributes = elements.map(e => e -> contextKind(e))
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
  def unionAttributes(using q: Quotes)(tpe: q.reflect.TypeRepr): Expr[List[ContextKind[?, ?]]] =
    import q.reflect.*
    val attributes = unionMembers(tpe).map(m => m -> contextKind(m))
    val kinds = attributes.map((member, attrs) => member -> kindOf(attrs, member))
    if kinds.map(_._2).distinct.size > 1 then
      report.errorAndAbort(
        s"""Union members have different attribute kinds: ${kinds.map((m, k) => s"${short(m)} -> \"$k\"").mkString(", ")}.
           |A union is one entity seen through different types, so its members need the same KIND.""".stripMargin
      )
    Expr.ofList(attributes.map(_._2))

  /** The cases of the feature family F: name and type argument (`case Upsell extends F[(Account, Cart)]`). */
  /** The cases of the feature family F: (case symbol, context type, variation type), e.g. for
    * `case Upsell extends F[(Account, Cart), Boolean](false)`: (Upsell, (Account, Cart), Boolean). */
  def featureCases(using q: Quotes)(family: q.reflect.TypeRepr): List[(q.reflect.Symbol, q.reflect.TypeRepr, q.reflect.TypeRepr)] =
    import q.reflect.*
    val fSymbol = family.typeSymbol
    if !(family.appliedTo(List(TypeRepr.of[Any], TypeRepr.of[Any])) <:< TypeRepr.of[Feature[?, ?]]) then
      report.errorAndAbort(
        s"""${fSymbol.name} must extend Feature, e.g.:
           |enum ${fSymbol.name}[T, V](val fallback: V) extends Feature[T, V]""".stripMargin
      )
    val cases = fSymbol.children
    if cases.isEmpty then
      report.errorAndAbort(s"${fSymbol.name} has no cases")
    cases.map { child =>
      if !child.isTerm then
        report.errorAndAbort(s"Feature ${child.name} must be a case without parameters")
      child.termRef.baseType(fSymbol) match
        case AppliedType(_, List(context, variation)) => (child, context.dealias, variation.dealias)
        case other => report.errorAndAbort(s"Cannot extract the type arguments of ${child.name} from ${other.show}")
    }

  /** The context types of a case type: the elements of a tuple, or the members of a union (or the type itself). */
  def contextTypes(using q: Quotes)(caseType: q.reflect.TypeRepr): List[q.reflect.TypeRepr] =
    import q.reflect.*
    if caseType <:< TypeRepr.of[Tuple] then
      tupleElements(caseType).getOrElse(report.errorAndAbort(s"Cannot read tuple elements of ${caseType.show}"))
    else unionMembers(caseType)

  /** Fails compilation if a context of a case of F has the kind of the ambient context C. */
  inline def ambientKindIsFree[F[_, _], C]: Unit =
    ${ ambientKindIsFreeImpl[F, C] }

  def ambientKindIsFreeImpl[F[_, _]: Type, C: Type](using Quotes): Expr[Unit] =
    import quotes.reflect.*
    val ambientType = TypeRepr.of[C]
    val ambientKind = kindOf(contextKind(ambientType, " for the ambient context"), ambientType)
    for
      (feature, caseType, _) <- featureCases(TypeRepr.of[F])
      contextType            <- contextTypes(caseType)
    do
      if kindOf(contextKind(contextType), contextType) == ambientKind then
        report.errorAndAbort(
          s"""Feature ${feature.name}: ${short(contextType)} has the attribute kind "$ambientKind" of the ambient context ${short(ambientType)}.
             |A feature's contexts and the ambient context need different kinds.""".stripMargin
        )
    '{ () }
