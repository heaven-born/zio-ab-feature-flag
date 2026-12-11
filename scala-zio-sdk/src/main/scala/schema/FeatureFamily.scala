package org.bvakulenko.zio.abff
package schema

import scala.quoted.*

/** One case of a feature family: its name, the parts of its context (without the ambient context),
  * the type of its variations and its fallback. */
final case class FeatureCase(
  name: String,
  parts: List[ContextPart],
  variationType: VariationType[Any],
  fallback: Any
):
  def variation: VariationDescription =
    VariationDescription(variationType.name, variationType.encode(fallback), variationType.values)

/** The feature family F (an enum of Features): its cases in order (the order of FeatureCaseInfo.index).
  * Derive it with `given FeatureFamily[MyFeatures] = FeatureFamily.derived`. */
trait FeatureFamily[F[_, _]]:
  def cases: List[FeatureCase]

object FeatureFamily:

  inline def derived[F[_, _]]: FeatureFamily[F] =
    ${ derivedImpl[F] }

  private def derivedImpl[F[_, _]: Type](using Quotes): Expr[FeatureFamily[F]] =
    import quotes.reflect.*

    val entries: List[Expr[FeatureCase]] =
      MacroTypes.featureCases(TypeRepr.of[F]).map { (feature, context, variation) =>
        val parts: Expr[List[ContextPart]] =
          if context <:< TypeRepr.of[Tuple] then
            val attributes = MacroTypes.tupleAttributes(MacroTypes.contextTypes(context))
            '{ ContextPart.tuple($attributes) }
          else
            val attributes = MacroTypes.unionAttributes(context)
            '{ List(ContextPart.common($attributes)) }

        val variationType = variation.asType match
          case '[v] =>
            Expr.summon[VariationType[v]].getOrElse {
              report.errorAndAbort(
                s"""Feature ${feature.name}: no VariationType[${MacroTypes.short(variation)}] for its variations.
                   |Use Boolean, String, Int, Double, an enum that derives VariationType, or a type with a zio.json
                   |JsonCodec (served as JSON).""".stripMargin
              )
            }

        val featureValue = Ref(feature).asExprOf[Feature[?, ?]]

        '{
          FeatureCase(
            ${ Expr(feature.name) },
            $parts,
            $variationType.asInstanceOf[VariationType[Any]],
            $featureValue.fallback
          )
        }
      }

    val all = Expr.ofList(entries)

    '{
      new FeatureFamily[F]:
        val cases: List[FeatureCase] = $all
    }
