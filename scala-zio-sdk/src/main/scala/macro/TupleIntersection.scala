package org.bvakulenko.zio.abff
package `macro`


import scala.quoted.*

trait TupleIntersection[G <: Tuple, F]

object TupleIntersection:

  inline given derived[G <: Tuple, F]: TupleIntersection[G, F] =
    ${ derivedImpl[G, F] }

  private def derivedImpl[G <: Tuple: Type, F: Type](using Quotes): Expr[TupleIntersection[G, F]] =
    import quotes.reflect.*

    val tupleType = TypeRepr.of[G].dealias
    val targetType = TypeRepr.of[F].dealias

    val emptyTupleSymbol = TypeRepr.of[EmptyTuple].typeSymbol
    val consSymbol =
      TypeRepr.of[Any *: EmptyTuple].dealias match
        case AppliedType(tycon, _) => tycon.typeSymbol
        case _ => Symbol.noSymbol

    def elements(tpe: TypeRepr): List[TypeRepr] =
      tpe.dealias match
        case t if t.typeSymbol == emptyTupleSymbol =>
          Nil

        case AppliedType(tycon, args)
          if tycon.typeSymbol == consSymbol && args.size == 2 =>
          args.head :: elements(args(1))

        case AppliedType(tycon, args)
          if tycon.typeSymbol.fullName.matches("scala.Tuple[0-9]+") =>
          args

        case other =>
          report.errorAndAbort(
            s"Expected a tuple type, got: ${other.show}"
          )

    val intersection =
      elements(tupleType).foldLeft(TypeRepr.of[Any]) {
        case (acc, next) if acc =:= TypeRepr.of[Any] =>
          next
        case (acc, next) =>
          AndType(acc, next)
      }

    val equivalent =
      intersection <:< targetType &&
        targetType <:< intersection


    def tupleElements(tpe: TypeRepr): List[TypeRepr] =
      tpe.dealias match
        case t if t.typeSymbol == emptyTupleSymbol =>
          Nil

        case AppliedType(tycon, args)
          if tycon.typeSymbol == consSymbol && args.size == 2 =>
          args.head :: tupleElements(args(1))

        case AppliedType(tycon, args)
          if tycon.typeSymbol.fullName.matches("scala.Tuple[0-9]+") =>
          args

        case other =>
          report.errorAndAbort(s"Expected a tuple type, got: ${other.show}")

    def intersectionElements(tpe: TypeRepr): List[TypeRepr] =
      tpe.dealias match
        case AndType(left, right) =>
          intersectionElements(left) ++ intersectionElements(right)

        case other =>
          List(other)

    def formatTypes(types: List[TypeRepr], separator: String): String =
      types.map(_.show).mkString(separator)

    if !equivalent then
      report.errorAndAbort(
        s"""Wrong feature context parameter set.
           |Found: ${formatTypes(tupleElements(tupleType), ", ")}
           |Expected: ${formatTypes(intersectionElements(targetType), ", ")}
         """.stripMargin
      )

    //| Intersection: ${intersection.show}
    '{ new TupleIntersection[G, F] {} }
