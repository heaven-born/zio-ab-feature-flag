package org.bvakulenko.zio.abff
package schema

import codegen.{ContextSchema, ExprCompiler}
import predicate.{CompiledPredicate, ExprBuilder}

import zio.{Tag, TagK, ULayer, ZLayer}
import zio.json.EncoderOps

import scala.annotation.publicInBinary
import scala.util.Try

/** What the rules of every case of the feature family F see, with C as the ambient context:
  * the attributes of the case's contexts (its type, or the elements of its tuple) + those of C.
  * Rules are compiled against these schemas, `check` creates its context objects with them,
  * and their descriptions tell a server which rules are valid. */
final class FeatureSchemas[F[_], C] @publicInBinary private[abff] (family: FeatureFamily[F], ambientContext: ContextKind[C, ?]):

  private val ambientPart = ContextPart.of(ambientContext)

  private val ambientGetters: List[(String, C => Any)] =
    ambientContext.fields.toList.map((name, call) => FieldDescriptor.qualified(ambientContext.kind, name) -> call.function)

  ContextPart.checkOneTypePerAttribute(
    family.cases.map(feature => feature.name -> feature.parts) :+ ("the ambient context" -> List(ambientPart))
  )

  private val features: Vector[(String, ContextSchema)] =
    family.cases.toVector.map { feature =>
      if feature.parts.exists(_.kind == ambientPart.kind) then
        throw new RuntimeException(
          s"Feature ${feature.name} has fields of kind '${ambientPart.kind}', the kind of the ambient context"
        )
      feature.name -> ContextPart.build(feature.parts :+ ambientPart)
    }

  private val indexByName: Map[String, Int] =
    features.map(_._1).zipWithIndex.toMap

  /** The index (FeatureCaseInfo.index) of a case: index-keyed arrays spare `check` a lookup by name.
    * Rules come from the server by feature name; map them to the index once, when they are loaded. */
  def indexOf(feature: String): Option[Int] = indexByName.get(feature)

  def schema(index: Int): ContextSchema = features(index)._2

  def descriptions: List[FeatureDescription] =
    features.toList.map((name, schema) => FeatureDescription(name, schema.descriptors))

  def descriptionsJson: String = descriptions.toJsonPretty

  /** Parses, type-checks and compiles a rule of the feature case with this index. */
  def compile(index: Int, rule: String): Either[String, CompiledPredicate] =
    for
      raw       <- ExpressionParser.parse(rule)
      typed     <- ExprBuilder.build(raw, schema(index))
      predicate <- Try(ExprCompiler(schema(index)).compile(typed)).toEither.left.map(_.getMessage)
    yield predicate

  /** The context of a check: the values of the checked value(s) plus those of the ambient context. */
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
    * Everything `check` relies on is checked here, at compile time or when the schemas are created,
    * so descriptions published from schemas that were created are valid even for features no code checks yet. */
  inline def apply[F[_], C](using family: FeatureFamily[F]): FeatureSchemas[F, C] =
    MacroTypes.ambientKindIsFree[F, C]
    new FeatureSchemas(family, ContextKind.of[C])

  inline def layer[F[_]: {TagK, FeatureFamily}, C: Tag]: ULayer[FeatureSchemas[F, C]] =
    ZLayer.succeed(FeatureSchemas[F, C])
