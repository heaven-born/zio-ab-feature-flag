package org.bvakulenko.zio.abff
package schema

import codegen.{ContextSchema, ExprCompiler}
import flag.{CompiledFlag, CompiledServe, CompiledTargets}
import predicate.{CompiledPredicate, ExprBuilder}

import zio.{Tag, ULayer, ZLayer}
import zio.json.EncoderOps

import scala.annotation.publicInBinary
import scala.util.Try

/** What the rules of every case of the feature family F see, with C as the ambient context:
  * the attributes of the case's contexts (its type, or the elements of its tuple) + those of C.
  * Rules are compiled against these schemas, evaluations create their context objects with them,
  * and their descriptions tell a server which rules are valid. */
final class FeatureSchemas[F[_, _], C] @publicInBinary private[abff] (family: FeatureFamily[F], ambientContext: ContextKind[C, ?]):

  private val ambientPart = ContextPart.of(ambientContext)

  private val ambientGetters: List[(String, C => Any)] =
    ambientContext.fields.toList.map((name, call) => FieldDescriptor.qualified(ambientContext.kind, name) -> call.function)

  ContextPart.checkOneTypePerAttribute(
    family.cases.map(feature => feature.name -> feature.parts) :+ ("the ambient context" -> List(ambientPart))
  )

  private val cases: Vector[FeatureCase] = family.cases.toVector

  private val features: Vector[(FeatureName, ContextSchema)] =
    family.cases.toVector.map { feature =>
      if feature.parts.exists(_.kind == ambientPart.kind) then
        throw new RuntimeException(
          s"Feature ${feature.name} has fields of kind '${ambientPart.kind}', the kind of the ambient context"
        )
      FeatureName(feature.name) -> ContextPart.build(feature.parts :+ ambientPart)
    }

  private val indexByName: Map[FeatureName, Int] =
    features.map(_._1).zipWithIndex.toMap

  /** The index (FeatureCaseInfo.index) of a case: index-keyed arrays spare evaluations a lookup by name.
    * Flags come from the server by feature name; map them to the index once, when they are loaded. */
  def indexOf(feature: FeatureName): Option[Int] = indexByName.get(feature)

  def schema(index: Int): ContextSchema = features(index)._2

  /** The name of the case with this index. */
  def name(index: Int): FeatureName = features(index)._1

  def descriptions: List[FeatureDescription] =
    features.toList.zip(cases).map { case ((name, schema), feature) =>
      FeatureDescription(name, feature.variation, schema.descriptors)
    }

  def descriptionsJson: String = descriptions.toJsonPretty

  private lazy val keyFields: Vector[Option[String]] =
    descriptions.toVector.map(_.fields.filter(_.key) match
      case List(key) => Some(key.qualifiedName)
      case _         => None
    )

  /** The single key attribute (`kind.name`) of the case with this index, if it has exactly one. */
  def keyField(index: Int): Option[String] = keyFields(index)

  /** The type of the variations of the case with this index. */
  def variationType(index: Int): VariationType[Any] = cases(index).variationType

  /** The values of the context of an evaluation (the checked values plus the ambient context's), by field
    * (`kind.name`): what hooks see. */
  def contextValues(index: Int, values: List[(String, Any)], context: C): Map[String, Any] =
    val all = (values ++ ambientGetters.map((name, get) => name -> get(context))).toMap
    schema(index).fields.map(field => field.qualifiedName -> all.getOrElse(field.qualifiedName, null)).toMap

  /** Parses, type-checks and compiles a rule of the feature case with this index. */
  def compile(index: Int, rule: String, segments: List[Segment] = Nil): Either[String, CompiledPredicate] =
    for
      raw       <- ExpressionParser.parse(rule)
      typed     <- ExprBuilder.build(raw, schema(index), segments)
      predicate <- Try(ExprCompiler(schema(index)).compile(typed)).toEither.left.map(_.getMessage)
    yield predicate

  /** Checks a flag (as a server sends it) against its feature, decodes its variations and compiles its rules.
    * Returns the index of the feature case and the compiled flag, or every problem found. */
  def compileFlag(config: FlagConfig, segments: List[Segment] = Nil): Either[List[String], (Int, CompiledFlag)] =
    for
      index   <- indexOf(config.feature).toRight(List(s"Unknown feature '${config.feature}'"))
      checked <- FlagChecker.check(config, descriptions(index), segments)
      variationType = cases(index).variationType
      decoded = checked.variations.zipWithIndex.map { (json, i) =>
                  variationType.decode(json).left.map(e => s"Variation $i (${variationType.name}): $e")
                }
      variations <- collect(decoded)
      rules <- collect(checked.rules.zipWithIndex.map { case ((rule, served), i) =>
                 // A rule turned off keeps its place (rule indexes and ids stay) and matches nothing
                 if checked.disabled(i) then Right(predicate.CompiledPredicate.Never -> serve(index, served))
                 else Try(ExprCompiler(schema(index)).compile(ExprBuilder.toExpr(rule, schema(index)))).toEither
                   .left.map(e => s"Rule ${i + 1}: ${e.getMessage}")
                   .map(_ -> serve(index, served))
               })
    yield index -> CompiledFlag(
      checked.on,
      variations.toVector,
      checked.keys.toVector,
      rules.toVector,
      serve(index, checked.fallthrough),
      checked.offVariation.value,
      checked.targets.groupBy(_.field).toVector.map { (field, targets) =>
        CompiledTargets(schema(index).field(field.qualifiedName).index, targets.flatMap(t => t.values.map(_ -> t.variation.value)).toMap)
      },
      config.rules.map(_.id).toVector
    )

  private def serve(index: Int, checked: CheckedServe): CompiledServe =
    checked match
      case CheckedServe.Fixed(variation) => CompiledServe.Fixed(variation.value)
      case CheckedServe.Percentage(bucketBy, weights, seed, experiment) =>
        CompiledServe.Rollout(
          fieldIndex = schema(index).field(bucketBy.qualifiedName).index,
          prefix = Bucketing.prefix(features(index)._1, seed),
          variations = weights.map(_.variation.value).toArray,
          cumulativeWeights = weights.map(_.weight).scanLeft(0)(_ + _).tail.toArray,
          experiment = experiment,
          unitKind = Some(bucketBy.kind)
        )

  private def collect[A](results: List[Either[String, A]]): Either[List[String], List[A]] =
    val errors = results.collect { case Left(e) => e }
    if errors.nonEmpty then Left(errors) else Right(results.collect { case Right(a) => a })

  /** The context of an evaluation: the values of the checked value(s) plus those of the ambient context. */
  def create(index: Int, values: List[(String, Any)], context: C): AnyRef =
    val all = (values ++ ambientGetters.map((name, get) => name -> get(context))).toMap
    val target = schema(index)
    target.create(
      target.fields.map { field =>
        field.qualifiedName -> all.getOrElse(
          field.qualifiedName,
          throw new IllegalStateException(s"No value for context field ${field.qualifiedName}")
        )
      }*
    )

object FeatureSchemas:

  /** The schemas of F with the ambient context C, whose ContextKind is the one in C's companion.
    * Everything an evaluation relies on is checked here, at compile time or when the schemas are created,
    * so descriptions published from schemas that were created are valid even for features no code evaluates yet. */
  inline def apply[F[_, _], C](using family: FeatureFamily[F]): FeatureSchemas[F, C] =
    MacroTypes.ambientKindIsFree[F, C]
    new FeatureSchemas(family, ContextKind.of[C])

  inline def layer[F[_, _]: FeatureFamily, C](using Tag[FeatureSchemas[F, C]]): ULayer[FeatureSchemas[F, C]] =
    ZLayer.succeed(FeatureSchemas[F, C])
