package org.bvakulenko.zio.abff
package `macro`
import scala.quoted.*

import asm.{ContextBuilder, ContextSchema}

case class FeatureSchema[F[_], A](
                                   name: String,
                                   schema: ContextSchema
                                 )

trait ContextSchemas[F[_]]:
  def all: List[FeatureSchema[F, ?]]

trait FeatureSchemaOf[F[_], A, G<:A]:
  def schema: ContextSchema
  def create(gate: G)(using FeatureAttributes[G,?]): AnyRef



object ContextSchemaBuilder:

  def build(attributes: List[FeatureAttributes[?,?]]): ContextSchema =

    val commonNames =
      attributes
        .map(_.fields.keySet)
        .reduceOption(_ intersect _)
        .getOrElse(Set.empty)

    val differentTypes = commonNames.filter { name =>
      attributes.map(_.fields(name).tpe).distinct.size > 1
    }

    //TODO: add type names
    if differentTypes.nonEmpty then
      throw new RuntimeException(
        s"Attribute can't have different types: ${differentTypes.mkString(", ")}"
      )

    val builder = ContextBuilder()

    commonNames.foreach { name =>
      val field = attributes.head.fields(name)

      builder.addField(name, field.tpe)
    }

    builder.build()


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
          case '[a] =>

            val attributes =
              Expr.summon[AllAttributes[a]].getOrElse {
                report.errorAndAbort(
                  s"Missing AllAttributes[${argument.show}]"
                )
              }

            '{
              FeatureSchema[F, a](
                ${Expr(child.name)},
                ContextSchemaBuilder.build($attributes.values)
              ): FeatureSchema[F, ?]
            }
      }

    val all0 = Expr.ofList(entries)

    '{
      new ContextSchemas[F]:
        val all: List[FeatureSchema[F, ?]] = $all0
    }


object FeatureSchemaOf:

  inline given derived[F[_], A, G<:A]: FeatureSchemaOf[F, A, G] =
    ${ derivedImpl[F, A, G] }

  private def derivedImpl[F[_] : Type, A: Type, G <: A : Type](
                                                 using Quotes
                                               ): Expr[FeatureSchemaOf[F, A, G]] =

    import quotes.reflect.*

    val fSymbol = TypeRepr.of[F].typeSymbol
    val target = TypeRepr.of[A].dealias

    val matchingCases =
      fSymbol.children.filter { child =>
        child.typeRef.baseType(fSymbol) match
          case AppliedType(_, List(arg)) =>
            arg.dealias =:= target

          case _ =>
            false
      }

    if matchingCases.isEmpty then
      report.errorAndAbort(
        s"${target.show} is not a case type of ${fSymbol.name}"
      )

    if matchingCases.size > 1 then
      report.errorAndAbort(
        s"Multiple cases of ${fSymbol.name} have type ${target.show}"
      )

    val caseName = Expr(matchingCases.head.name)

    val schemas =
      Expr.summon[ContextSchemas[F]].getOrElse {
        report.errorAndAbort(
          s"Missing ContextSchemas[${fSymbol.name}]"
        )
      }

    '{
      new FeatureSchemaOf[F, A ,G]:

        val schema: ContextSchema =
          $schemas.all
            .find(_.name == $caseName)
            .map(_.schema)
            .getOrElse {
              throw new IllegalStateException(
                s"Schema not found: ${$caseName}"
              )
            }


        def create(gate: G)(using fa: FeatureAttributes[G,?]): AnyRef = {
          //TODO: performance improvement is needed here. We should avoid the lookup.
          val values = schema.fields.map { field =>
            val call = fa.fields(field.name)
            field.name -> call.function(gate)
          }
          schema.create(values *)
        }
    }