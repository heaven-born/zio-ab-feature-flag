package org.bvakulenko.zio.abff
package `macro`
import scala.quoted.*

/** The context parts of one case of the feature family F (without the service context). */
case class FeatureSchema[F[_], A](
                                   name: String,
                                   parts: List[ContextPart]
                                 )

/** The context parts of every case of F, in case order (the order of FeatureCaseInfo.index). */
trait ContextSchemas[F[_]]:
  def all: List[FeatureSchema[F, ?]]

object ContextSchemas:

  inline def derived[F[_]]: ContextSchemas[F] =
    ${ derivedImpl[F] }

  private def derivedImpl[F[_]: Type](
                                       using Quotes
                                     ): Expr[ContextSchemas[F]] =

    import quotes.reflect.*

    val fSymbol = TypeRepr.of[F].typeSymbol

    val cases = fSymbol.children

    if cases.isEmpty then
      report.errorAndAbort(
        s"${fSymbol.name} has no cases"
      )

    val entries: List[Expr[FeatureSchema[F, ?]]] =
      cases.map { child =>

        val parentType =
          child.typeRef.baseType(fSymbol)

        val argument = parentType match
          case AppliedType(_, List(arg)) =>
            arg.dealias

          case other =>
            report.errorAndAbort(
              s"Cannot extract type argument from ${other.show}"
            )

        argument.asType match
          case '[a] if argument <:< TypeRepr.of[Tuple] =>

            val elements = MacroTypes.tupleElements(argument).getOrElse {
              report.errorAndAbort(s"Cannot read tuple elements of ${argument.show}")
            }

            val attributes = MacroTypes.tupleAttributes(elements)

            '{
              FeatureSchema[F, a](
                ${Expr(child.name)},
                ContextPart.tuple($attributes)
              ): FeatureSchema[F, ?]
            }

          case '[a] =>

            val attributes = MacroTypes.unionAttributes(argument)

            '{
              FeatureSchema[F, a](
                ${Expr(child.name)},
                List(ContextPart.common($attributes))
              ): FeatureSchema[F, ?]
            }
      }

    val all0 = Expr.ofList(entries)

    '{
      new ContextSchemas[F]:
        val all: List[FeatureSchema[F, ?]] = $all0
    }
