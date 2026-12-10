package org.bvakulenko.zio.abff

import `macro`.ContextSchemas
import asm.{CompiledPredicate, ContextBuilder, ContextSchema, ExprCompiler}

import zio.{Tag, TagK, ULayer, ZLayer}
import zio.json.EncoderOps

import scala.util.Try

/** The fields of one kind in a feature context. */
final case class ContextPart(kind: String, fields: List[(String, AttributeType[?])])

object ContextPart:

  def of(attributes: FeatureAttributes[?, ?]): ContextPart =
    ContextPart(attributes.kind, attributes.fields.toList.map((name, call) => name -> call.tpe))

  /** One type, or a union of types of one kind: the attributes common to all of them. */
  def common(attributes: List[FeatureAttributes[?, ?]]): ContextPart =

    require(attributes.nonEmpty, "No attributes to build a context from")

    val kinds = attributes.map(_.kind).distinct
    if kinds.size > 1 then
      throw new RuntimeException(s"Union members have different attribute kinds: ${kinds.mkString(", ")}")
    val kind = kinds.head

    val commonNames = attributes.map(_.fields.keySet).reduce(_ intersect _)

    if attributes.size > 1 && commonNames.isEmpty then
      throw new RuntimeException(s"Union members of kind '$kind' have no common attributes")

    val differentTypes = commonNames.toList.sorted.flatMap { name =>
      val types = attributes.map(_.fields(name).tpe.name).distinct
      Option.when(types.size > 1)(s"$kind.$name: ${types.mkString(" vs ")}")
    }

    if differentTypes.nonEmpty then
      throw new RuntimeException(
        s"Union members declare common attributes with different types: ${differentTypes.mkString("; ")}"
      )

    // keep the declaration order of the first member
    ContextPart(
      kind,
      attributes.head.fields.toList.collect { case (name, call) if commonNames.contains(name) => name -> call.tpe }
    )

  /** A tuple: all attributes of every element, one kind per element. */
  def tuple(elements: List[FeatureAttributes[?, ?]]): List[ContextPart] =
    val clashing = elements.groupBy(_.kind).collect { case (kind, sharing) if sharing.size > 1 => kind }
    if clashing.nonEmpty then
      throw new RuntimeException(s"Tuple elements share attribute kinds: ${clashing.mkString(", ")}")
    elements.map(of)

  def build(parts: List[ContextPart]): ContextSchema =
    val builder = ContextBuilder()
    parts.foreach { part =>
      part.fields.foreach((name, tpe) => builder.addField(part.kind, name, tpe))
    }
    builder.build()

/** The contexts of all cases of the feature family F, checked by a service whose context is C.
  * A case's context = the fields of its type (from F's case) + the fields of C.
  * Rules are compiled against these schemas, and `check` creates its contexts with them. */
final class FeatureContexts[F[_], C](schemas: ContextSchemas[F], serviceContext: FeatureAttributes[C, ?]):

  private val contextPart = ContextPart.of(serviceContext)

  private val contextGetters: List[(String, C => Any)] =
    serviceContext.fields.toList.map((name, call) => FieldDescriptor.qualified(serviceContext.kind, name) -> call.function)

  private val features: Vector[(String, ContextSchema)] =
    schemas.all.toVector.map { feature =>
      if feature.parts.exists(_.kind == contextPart.kind) then
        throw new RuntimeException(
          s"Feature ${feature.name} has fields of kind '${contextPart.kind}', the kind of the service context"
        )
      feature.name -> ContextPart.build(feature.parts :+ contextPart)
    }

  def schema(index: Int): ContextSchema = features(index)._2

  def descriptions: List[FeatureDescription] =
    features.toList.zipWithIndex.map { case ((name, schema), index) =>
      FeatureDescription(name, index, schema.descriptors)
    }

  def descriptionsJson: String = descriptions.toJsonPretty

  /** Parses, type-checks and compiles a rule of the feature case with this index. */
  def compile(index: Int, rule: String): Either[String, CompiledPredicate] =
    for
      raw       <- ExpressionParser.parse(rule)
      typed     <- ExprBuilder.build(raw, schema(index))
      predicate <- Try(ExprCompiler(schema(index)).compile(typed)).toEither.left.map(_.getMessage)
    yield predicate

  /** The context of a check: the values of the checked value(s) plus those of the service context. */
  def create(index: Int, values: List[(String, Any)], context: C): AnyRef =
    val all = (values ++ contextGetters.map((name, get) => name -> get(context))).toMap
    val target = schema(index)
    target.create(
      target.fields.map { field =>
        field.qualifiedName -> all.getOrElse(
          field.qualifiedName,
          throw new IllegalStateException(s"No value for context field ${field.qualifiedName}")
        )
      }*
    )

object FeatureContexts:

  def apply[F[_], C](using schemas: ContextSchemas[F], context: FeatureAttributes[C, ?]): FeatureContexts[F, C] =
    new FeatureContexts(schemas, context)

  def layer[F[_]: {TagK, ContextSchemas}, C: Tag](using FeatureAttributes[C, ?]): ULayer[FeatureContexts[F, C]] =
    ZLayer.succeed(FeatureContexts[F, C])
