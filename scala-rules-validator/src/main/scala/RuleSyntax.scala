package org.bvakulenko.abff.rules

import java.time.LocalDate

/** Comparison operators of rules. */
enum CompareOp derives CanEqual:
  case Eq, NotEq, Gt, Gte, Lt, Lte

  def holds(comparison: Int): Boolean =
    this match
      case Eq    => comparison == 0
      case NotEq => comparison != 0
      case Gt    => comparison > 0
      case Gte   => comparison >= 0
      case Lt    => comparison < 0
      case Lte   => comparison <= 0

/** String operators of rules: `name startsWith "a"`, `email endsWith "@acme.com"`, `name matches "^a.*z$"`
  * (a regular expression found anywhere in the value, as in LaunchDarkly). */
enum StringOp derives CanEqual:
  case StartsWith, EndsWith, Matches

/** A literal of a rule. A date is written as a string ("2025-01-31") and becomes a DateValue for a date field. */
enum Literal derives CanEqual:
  case IntValue(value: Int)
  case DoubleValue(value: Double)
  case StringValue(value: String)
  case DateValue(value: LocalDate)

/** A parsed rule, before its fields and literals are checked. */
sealed trait RawExpr

object RawExpr:
  case class And(left: RawExpr, right: RawExpr) extends RawExpr
  case class Or(left: RawExpr, right: RawExpr) extends RawExpr

  case class Compare(
                      field: String,
                      op: CompareOp,
                      value: Literal
                    ) extends RawExpr

  case class In(
                 field: String,
                 values: List[Literal]
               ) extends RawExpr

  /** `tags contains "vip"` (an element of a list) or `name contains "an"` (a substring). */
  case class Contains(field: String, value: Literal) extends RawExpr

  case class StringMatch(field: String, op: StringOp, value: String) extends RawExpr

  /** `version(appVersion) >= "2.1"`: a string field compared as a version (see Versions). */
  case class VersionCompare(field: String, op: CompareOp, version: String) extends RawExpr

  /** `segment "beta"`: the context's key attribute of the segment's kind is one of the segment's values. */
  case class InSegment(segment: String) extends RawExpr

  /** The names of the segments a rule uses. */
  def segments(expr: RawExpr): Set[String] =
    expr match
      case And(l, r)          => segments(l) ++ segments(r)
      case Or(l, r)           => segments(l) ++ segments(r)
      case InSegment(segment) => Set(segment)
      case _                  => Set.empty

/** Versions as `1.2.3`, `2.0`, `1.4.0-beta.2` (a leading `v` is ignored): numeric parts compared as numbers, missing
  * parts are 0 (`2.0` = `2.0.0`), and a pre-release is lower than its release (`1.0.0-rc.1` < `1.0.0`). */
object Versions:

  private val Pattern = """v?(\d+(?:\.\d+)*)(?:-([0-9A-Za-z.-]+))?(?:\+[0-9A-Za-z.-]+)?""".r

  final case class Version(numbers: List[Long], preRelease: Option[String])

  def parse(text: String): Option[Version] =
    text.trim match
      case Pattern(numbers, pre) => scala.util.Try(Version(numbers.split('.').toList.map(_.toLong), Option(pre))).toOption
      case _                     => None

  /** None when either is not a version. */
  def compare(a: String, b: String): Option[Int] =
    for
      x <- parse(a)
      y <- parse(b)
    yield compare(x, y)

  def compare(x: Version, y: Version): Int =
    val length = math.max(x.numbers.size, y.numbers.size)
    val numbers = x.numbers.padTo(length, 0L).zip(y.numbers.padTo(length, 0L)).map(_.compare(_)).find(_ != 0)
    numbers.getOrElse {
      (x.preRelease, y.preRelease) match
        case (None, None)       => 0
        case (Some(_), None)    => -1
        case (None, Some(_))    => 1
        case (Some(a), Some(b)) => comparePreRelease(a.split('.').toList, b.split('.').toList)
    }

  private def comparePreRelease(a: List[String], b: List[String]): Int =
    (a, b) match
      case (Nil, Nil)        => 0
      case (Nil, _)          => -1
      case (_, Nil)          => 1
      case (x :: xs, y :: ys) =>
        val c = (x.toLongOption, y.toLongOption) match
          case (Some(m), Some(n)) => m.compare(n)
          case (Some(_), None)    => -1
          case (None, Some(_))    => 1
          case (None, None)       => x.compareTo(y)
        if c != 0 then c else comparePreRelease(xs, ys)
