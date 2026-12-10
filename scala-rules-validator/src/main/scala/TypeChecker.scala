package org.bvakulenko.abff.rules

/** A rule whose field names are resolved and whose literals fit the field types (int literals widened for doubles). */
enum CheckedRule:
  case And(left: CheckedRule, right: CheckedRule)
  case Or(left: CheckedRule, right: CheckedRule)
  case Compare(field: FieldDescriptor, op: CompareOp, value: Literal)
  case In(field: FieldDescriptor, values: List[Literal])

/** Type-checks rules against the fields of a feature (the client SDK uses it too, before compiling rules):
  * field names resolve (SQL-like, see FieldDescriptor.resolve) and literals fit the field types.
  * Every type that takes a literal (int, double, string) supports every operator; lists support none. */
object TypeChecker:

  def check(rule: String, feature: FeatureDescription): Either[String, CheckedRule] =
    check(rule, feature.fields)

  def check(rule: String, fields: List[FieldDescriptor]): Either[String, CheckedRule] =
    ExpressionParser.parse(rule).flatMap(check(_, fields))

  def check(rule: RawExpr, fields: List[FieldDescriptor]): Either[String, CheckedRule] =
    rule match
      case RawExpr.And(left, right) =>
        for
          l <- check(left, fields)
          r <- check(right, fields)
        yield CheckedRule.And(l, r)

      case RawExpr.Or(left, right) =>
        for
          l <- check(left, fields)
          r <- check(right, fields)
        yield CheckedRule.Or(l, r)

      case RawExpr.Compare(name, op, value) =>
        for
          field   <- resolve(name, fields)
          literal <- fit(field, value)
        yield CheckedRule.Compare(field, op, literal)

      case RawExpr.In(name, values) =>
        for
          field    <- resolve(name, fields)
          literals <- values.foldLeft(Right(Nil): Either[String, List[Literal]]) { (acc, value) =>
                        acc.flatMap(done => fit(field, value).map(done :+ _))
                      }
        yield CheckedRule.In(field, literals)

  private def resolve(name: String, fields: List[FieldDescriptor]): Either[String, FieldDescriptor] =
    FieldDescriptor.resolve(name, fields)(_.kind, _.name)

  private def fit(field: FieldDescriptor, value: Literal): Either[String, Literal] =
    FieldType.literal(field.`type`, value).left.map(error => s"Field ${describe(field)}: $error")

  private def describe(field: FieldDescriptor): String =
    s"${field.qualifiedName} (${field.`type`})"
