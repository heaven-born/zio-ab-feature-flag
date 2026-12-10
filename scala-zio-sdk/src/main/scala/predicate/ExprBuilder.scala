package org.bvakulenko.zio.abff
package predicate

import codegen.{ContextField, ContextSchema}

/** Builds the Expr of a rule for the ExprCompiler: the rule is type-checked with the server's TypeChecker
  * (so client and server accept the same rules), then its fields are typed with the context's AttributeTypes. */
object ExprBuilder:

  def build(
             raw: RawExpr,
             schema: ContextSchema
           ): Either[String, Expr] =
    TypeChecker.check(raw, schema.descriptors).map(toExpr(_, schema))

  /** A rule the TypeChecker has checked against the descriptors of this schema. */
  def toExpr(rule: CheckedRule, schema: ContextSchema): Expr =
    rule match
      case CheckedRule.And(left, right) => Expr.And(toExpr(left, schema), toExpr(right, schema))
      case CheckedRule.Or(left, right)  => Expr.Or(toExpr(left, schema), toExpr(right, schema))
      case CheckedRule.Compare(field, op, value) =>
        compare(typed(schema.field(field.qualifiedName)), op, value)
      case CheckedRule.In(field, values) =>
        in(typed(schema.field(field.qualifiedName)), values)

  private def typed(field: ContextField): TypedField[?] =
    typedAs(field, field.attributeType)

  private def typedAs[A](field: ContextField, attributeType: AttributeType[A]): TypedField[A] =
    TypedField[A](field.kind, field.name)(using attributeType)

  private def compare[A](field: TypedField[A], op: CompareOp, value: Literal): Expr =
    Expr.Compare(field, op, valueOf[A](value))

  private def in[A](field: TypedField[A], values: List[Literal]): Expr =
    Expr.In(field, values.map(valueOf[A]).toSet)

  /** The validator has already fitted the literal to the field's type. */
  private def valueOf[A](literal: Literal): A =
    val value = literal match
      case Literal.IntValue(v)    => v
      case Literal.DoubleValue(v) => v
      case Literal.StringValue(v) => v
    value.asInstanceOf[A]
