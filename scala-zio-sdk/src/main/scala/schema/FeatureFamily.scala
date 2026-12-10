package org.bvakulenko.zio.abff
package schema
import scala.quoted.*

/** One case of the feature family F over A: its name and the parts of its context (without the ambient context). */
case class FeatureCase[F[_], A](
                                 name: String,
                                 parts: List[ContextPart]
                               )

/** The feature family F (an enum whose cases are features): its cases in order (the order of FeatureCaseInfo.index).
  * Derive it with `given FeatureFamily[MyFeatures] = FeatureFamily.derived`. */
trait FeatureFamily[F[_]]:
  def cases: List[FeatureCase[F, ?]]

object FeatureFamily:

  inline def derived[F[_]]: FeatureFamily[F] =
    ${ derivedImpl[F] }

  private def derivedImpl[F[_]: Type](
                                       using Quotes
                                     ): Expr[FeatureFamily[F]] =

    import quotes.reflect.*

    val fSymbol = TypeRepr.of[F].typeSymbol

    val cases = fSymbol.children

    if cases.isEmpty then
      report.errorAndAbort(
        s"${fSymbol.name} has no cases"
      )

    val entries: List[Expr[FeatureCase[F, ?]]] =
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
              FeatureCase[F, a](
                ${Expr(child.name)},
                ContextPart.tuple($attributes)
              ): FeatureCase[F, ?]
            }

          case '[a] =>

            val attributes = MacroTypes.unionAttributes(argument)

            '{
              FeatureCase[F, a](
                ${Expr(child.name)},
                List(ContextPart.common($attributes))
              ): FeatureCase[F, ?]
            }
      }

    val all0 = Expr.ofList(entries)

    '{
      new FeatureFamily[F]:
        val cases: List[FeatureCase[F, ?]] = $all0
    }
