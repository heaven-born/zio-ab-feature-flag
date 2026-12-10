package org.bvakulenko.zio.abff
package predicate

import codegen.{ContextField, ContextSchema}

/** Builds the Expr of a rule for the ExprCompiler: the rule is type-checked with the server's TypeChecker
  * (so client and server accept the same rules), then its fields are typed with the context's AttributeTypes. */
object ExprBuilder:

  def build(
             raw: RawExpr,
             schema: ContextSchema,
             segments: List[Segment] = Nil
           ): Either[String, Expr] =
    TypeChecker.check(raw, schema.descriptors, segments).map(toExpr(_, schema))

  /** A rule the TypeChecker has checked against the descriptors of this schema. */
  def toExpr(rule: CheckedRule, schema: ContextSchema): Expr =
    rule match
      case CheckedRule.And(left, right) => Expr.And(toExpr(left, schema), toExpr(right, schema))
      case CheckedRule.Or(left, right)  => Expr.Or(toExpr(left, schema), toExpr(right, schema))
      case CheckedRule.Compare(field, op, value) =>
        compare(typed(schema.field(field.qualifiedName)), op, value)
      case CheckedRule.In(field, values) =>
        in(typed(schema.field(field.qualifiedName)), values)
      case CheckedRule.Contains(field, literal) =>
        val element = valueOf[AnyRef](literal)
        test(schema, field) {
          case list: List[?] => list.contains(element)
          case s: String     => s.contains(element.asInstanceOf[String])
          case _             => false
        }
      case CheckedRule.StringMatch(field, op, text) =>
        val matches: String => Boolean = op match
          case StringOp.StartsWith => _.startsWith(text)
          case StringOp.EndsWith   => _.endsWith(text)
          case StringOp.Matches =>
            val pattern = java.util.regex.Pattern.compile(text)
            s => pattern.matcher(s).find()
        test(schema, field) {
          case s: String => matches(s)
          case _         => false
        }
      case CheckedRule.VersionCompare(field, op, version) =>
        val expected = Versions.parse(version).getOrElse(throw IllegalArgumentException(s"Not a version: $version"))
        test(schema, field) {
          case s: String => Versions.parse(s).exists(actual => op.holds(Versions.compare(actual, expected)))
          case _         => false
        }
      case CheckedRule.InSegment(_, field, values) =>
        test(schema, field) {
          case null  => false
          case value => values.contains(value.toString)
        }

  private def test(schema: ContextSchema, field: FieldDescriptor)(f: AnyRef => Boolean): Expr =
    Expr.Test(typed(schema.field(field.qualifiedName)), value => value != null && f(value))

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
      case Literal.DateValue(v)   => v
    value.asInstanceOf[A]
