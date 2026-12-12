package org.bvakulenko.abff.rules

/** A rule whose field names are resolved and whose literals fit the field types (int literals widened for doubles,
  * strings parsed for dates). */
enum CheckedRule derives CanEqual:
  case And(left: CheckedRule, right: CheckedRule)
  case Or(left: CheckedRule, right: CheckedRule)
  case Compare(field: FieldDescriptor, op: CompareOp, value: Literal)
  case In(field: FieldDescriptor, values: List[Literal])
  /** An element of a list field, or a substring of a string field. */
  case Contains(field: FieldDescriptor, value: Literal)
  case StringMatch(field: FieldDescriptor, op: StringOp, value: String)
  case VersionCompare(field: FieldDescriptor, op: CompareOp, version: String)
  /** The key attribute of the segment's kind is one of the segment's values. */
  case InSegment(segment: String, field: FieldDescriptor, values: Set[String])

/** Type-checks rules against the fields of a feature (the client SDK uses it too, before compiling rules):
  * field names resolve (SQL-like, see FieldDescriptor.resolve), literals fit the field types and operators fit them:
  *  - int, double, string, date: = != > >= < <= and in;
  *  - string: also contains (a substring), startsWith, endsWith, matches (a regular expression), version(..) op;
  *  - list[...]: contains (an element);
  *  - segment "name": a segment of a kind whose key attribute the feature has. */
object TypeChecker:

  def check(rule: String, feature: FeatureDescription): Either[String, CheckedRule] =
    check(rule, feature.fields)

  def check(rule: String, feature: FeatureDescription, segments: List[Segment]): Either[String, CheckedRule] =
    check(rule, feature.fields, segments)

  def check(rule: String, fields: List[FieldDescriptor]): Either[String, CheckedRule] =
    check(rule, fields, Nil)

  def check(rule: String, fields: List[FieldDescriptor], segments: List[Segment]): Either[String, CheckedRule] =
    ExpressionParser.parse(rule).flatMap(check(_, fields, segments))

  def check(rule: RawExpr, fields: List[FieldDescriptor]): Either[String, CheckedRule] =
    check(rule, fields, Nil)

  def check(rule: RawExpr, fields: List[FieldDescriptor], segments: List[Segment]): Either[String, CheckedRule] =
    rule match
      case RawExpr.And(left, right) =>
        for
          l <- check(left, fields, segments)
          r <- check(right, fields, segments)
        yield CheckedRule.And(l, r)

      case RawExpr.Or(left, right) =>
        for
          l <- check(left, fields, segments)
          r <- check(right, fields, segments)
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

      case RawExpr.Contains(name, value) =>
        resolve(name, fields).flatMap { field =>
          if FieldType.isList(field.`type`) then
            FieldType
              .literal(FieldType.elementOf(field.`type`), value)
              .left.map(e => s"Field ${describe(field)}: elements: $e")
              .map(CheckedRule.Contains(field, _))
          else if field.`type` == FieldType.StringType then
            fit(field, value).map(CheckedRule.Contains(field, _))
          else Left(s"Field ${describe(field)}: contains works on lists and strings")
        }

      case RawExpr.StringMatch(name, op, value) =>
        for
          field <- resolve(name, fields)
          _     <- string(field, op.toString)
          _     <- if op != StringOp.Matches then Right(())
                   else scala.util.Try(java.util.regex.Pattern.compile(value)).toEither.left.map(e =>
                     s"Invalid regular expression \"$value\": ${e.getMessage.linesIterator.next()}"
                   )
        yield CheckedRule.StringMatch(field, op, value)

      case RawExpr.VersionCompare(name, op, version) =>
        for
          field <- resolve(name, fields)
          _     <- string(field, "version(..)")
          _     <- Versions.parse(version).toRight(s"\"$version\" is not a version, as \"2.1\" or \"1.4.0-beta.2\"")
        yield CheckedRule.VersionCompare(field, op, version)

      case RawExpr.InSegment(name) =>
        for
          segment <- segments.find(_.name == name).toRight(s"Unknown segment '$name'")
          key     <- fields.find(f => f.kind == segment.kind && f.key).toRight(
                       s"Segment '$name' groups contexts of kind '${segment.kind}': this feature has no key attribute of that kind"
                     )
        yield CheckedRule.InSegment(name, key, segment.values.toSet)

  private def string(field: FieldDescriptor, operator: String): Either[String, Unit] =
    if field.`type` == FieldType.StringType then Right(())
    else Left(s"Field ${describe(field)}: $operator works on strings")

  private def resolve(name: String, fields: List[FieldDescriptor]): Either[String, FieldDescriptor] =
    FieldDescriptor.resolve(name, fields)(_.kind.value, _.name)

  private def fit(field: FieldDescriptor, value: Literal): Either[String, Literal] =
    FieldType.literal(field.`type`, value).left.map(error => s"Field ${describe(field)}: $error")

  private def describe(field: FieldDescriptor): String =
    s"${field.qualifiedName} (${field.`type`})"
