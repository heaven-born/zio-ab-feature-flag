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

    val entries: List[Expr[FeatureCase[F, ?]]] =
      MacroTypes.featureCases(TypeRepr.of[F]).map { (name, argument) =>

        argument.asType match
          case '[a] if argument <:< TypeRepr.of[Tuple] =>

            val attributes = MacroTypes.tupleAttributes(MacroTypes.contextTypes(argument))

            '{
              FeatureCase[F, a](
                ${Expr(name)},
                ContextPart.tuple($attributes)
              ): FeatureCase[F, ?]
            }

          case '[a] =>

            val attributes = MacroTypes.unionAttributes(argument)

            '{
              FeatureCase[F, a](
                ${Expr(name)},
                List(ContextPart.common($attributes))
              ): FeatureCase[F, ?]
            }
      }

    val all0 = Expr.ofList(entries)

    '{
      new FeatureFamily[F]:
        val cases: List[FeatureCase[F, ?]] = $all0
    }
