package org.bvakulenko.abff.rules

import zio.json.ast.Json

/** Whether evaluation can get to a rule and match it, as the first matching rule wins:
  *  - Reached: some context gets to it and matches it (as far as can be proven otherwise);
  *  - Never: no context matches its condition (`age < 18 and age >= 18`);
  *  - Shadowed: every context it matches is taken by rules above it first (`by`: their indexes, from 0).
  * Never and Shadowed are only said when proven; what cannot be decided (two regular expressions...) is Reached. */
enum Reach derives CanEqual:
  case Reached
  case Never
  case Shadowed(by: List[Int])

object Reach:

  private type Conjunction = List[CheckedRule]

  /** Beyond this, a condition is not analysed: taken as reached, and as covering nothing. */
  private val MaxConjunctions = 64

  /** The reach of each rule, in order; None for a rule that did not type-check (reached, covering nothing). */
  def of(rules: List[Option[CheckedRule]]): List[Reach] =
    val forms = rules.map(_.flatMap(dnf))
    forms.zipWithIndex.map {
      case (None, _) => Reached
      case (Some(conjunctions), i) =>
        val possible = conjunctions.filter(satisfiable)
        if possible.isEmpty then Never
        else
          val above = forms.take(i).zipWithIndex.collect { case (Some(cs), j) => j -> cs }
          val covering = possible.map(covered(_, above))
          if covering.forall(_.isDefined) then Shadowed(covering.flatten.flatten.distinct.sorted) else Reached
    }

  /** The rules above that take every context `b` matches, if they do: one rule alone, or, when `b` lists the values
    * of a field (=, in, a segment), rules taking each value. */
  /** How an edit of the rules above a rule changes who reaches it (its audience), as the first matching rule wins:
    * `takers`, the rules above after the edit (indexes) that take contexts the rules above before did not;
    * `givers`, the rules above before the edit that took contexts no rule above takes after. A rule is left out only
    * when that is proven (it meets no context of the audience, or the other side's rules take all it does); one that
    * did not type-check (None) always counts. `target`: the condition of the rule; None for the default rule. */
  final case class AudienceChange(takers: List[Int], givers: List[Int]) derives CanEqual:
    def none: Boolean = takers.isEmpty && givers.isEmpty

  def audience(before: List[Option[CheckedRule]], after: List[Option[CheckedRule]], target: Option[CheckedRule]): AudienceChange =
    val targets = target.fold(Option(List(Nil: Conjunction)))(dnf)
    val b = before.map(_.flatMap(dnf))
    val a = after.map(_.flatMap(dnf))
    def keeps(rule: Option[List[Conjunction]], others: List[Option[List[Conjunction]]]): Boolean =
      (rule, targets) match
        case (Some(cs), Some(ts)) =>
          val known = others.zipWithIndex.collect { case (Some(os), j) => j -> os }
          cs.forall(c => ts.forall { t =>
            val reached = c ++ t
            !satisfiable(reached) || covered(reached, known).isDefined
          })
        case _ => false
    AudienceChange(
      a.zipWithIndex.collect { case (rule, i) if !keeps(rule, b) => i },
      b.zipWithIndex.collect { case (rule, i) if !keeps(rule, a) => i }
    )

  private def covered(b: Conjunction, above: List[(Int, List[Conjunction])]): Option[List[Int]] =
    above.find((_, cs) => cs.exists(_.forall(implies(b, _)))).map((j, _) => List(j)).orElse {
      b.groupBy(fieldOf(_).qualifiedName).values.iterator.flatMap { atoms =>
        val field = fieldOf(atoms.head)
        candidates(field, atoms).map(_.filter(v => atoms.forall(holds(_, v)))).filter(vs => vs.size > 1 && vs.size <= MaxConjunctions).flatMap { values =>
          val each = values.map(v => equal(field, v).flatMap(eq => above.find((_, cs) => cs.exists(_.forall(implies(b :+ eq, _)))).map(_._1)))
          Option.when(each.forall(_.isDefined))(each.flatten)
        }
      }.nextOption()
    }

  /** `field = value`, as a rule would say it. */
  private def equal(field: FieldDescriptor, value: Json): Option[CheckedRule] =
    val literal = (field.`type`, value) match
      case (FieldType.IntType, Json.Num(n))    => scala.util.Try(Literal.IntValue(n.intValueExact)).toOption
      case (FieldType.DoubleType, Json.Num(n)) => Some(Literal.DoubleValue(n.doubleValue))
      case (FieldType.DateType, Json.Str(t))   => scala.util.Try(Literal.DateValue(java.time.LocalDate.parse(t))).toOption
      case (FieldType.StringType, Json.Str(t)) => Some(Literal.StringValue(t))
      case _                                   => None
    literal.map(CheckedRule.Compare(field, CompareOp.Eq, _))

  /** The condition as alternatives of atoms; None when there are too many. */
  private def dnf(rule: CheckedRule): Option[List[Conjunction]] =
    rule match
      case CheckedRule.And(l, r) =>
        for
          a <- dnf(l)
          b <- dnf(r)
          if a.size * b.size <= MaxConjunctions
        yield for x <- a; y <- b yield x ++ y
      case CheckedRule.Or(l, r) =>
        for
          a <- dnf(l)
          b <- dnf(r)
          if a.size + b.size <= MaxConjunctions
        yield a ++ b
      case atom => Some(List(List(atom)))

  private def fieldOf(atom: CheckedRule): FieldDescriptor =
    atom match
      case CheckedRule.Compare(f, _, _)        => f
      case CheckedRule.In(f, _)                => f
      case CheckedRule.Contains(f, _)          => f
      case CheckedRule.StringMatch(f, _, _)    => f
      case CheckedRule.VersionCompare(f, _, _) => f
      case CheckedRule.InSegment(_, f, _)      => f
      case other                               => throw IllegalArgumentException(s"Not an atom: $other")

  /** Whether some context meets every atom: field by field, as a missing value meets no atom, so each atom only
    * constrains its own field. */
  private def satisfiable(conjunction: Conjunction): Boolean =
    conjunction.groupBy(fieldOf(_).qualifiedName).values.forall(atoms => fieldSatisfiable(fieldOf(atoms.head), atoms))

  private def holds(atom: CheckedRule, value: Json): Boolean =
    FlagEvaluator.matches(atom, Map(fieldOf(atom).qualifiedName -> value))

  /** The values a field may take, when an atom lists them (=, in, a segment). */
  private def candidates(field: FieldDescriptor, atoms: List[CheckedRule]): Option[List[Json]] =
    val listed = atoms.collect {
      case CheckedRule.Compare(_, CompareOp.Eq, literal) => List(json(literal))
      case CheckedRule.In(_, literals)                   => literals.map(json)
      case CheckedRule.InSegment(_, _, keys)             =>
        keys.toList.flatMap(k => if field.`type` == FieldType.IntType then k.toIntOption.map(Json.Num(_)) else Some(Json.Str(k)))
    }
    Option.when(listed.nonEmpty)(listed.flatten.distinct)

  private def fieldSatisfiable(field: FieldDescriptor, atoms: List[CheckedRule]): Boolean =
    candidates(field, atoms) match
      case Some(values) => values.exists(v => atoms.forall(holds(_, v)))
      case None =>
        field.`type` match
          case FieldType.IntType | FieldType.DateType => !emptyDiscrete(numbers(atoms))
          case FieldType.DoubleType                   => !empty(numbers(atoms))
          case FieldType.StringType                   => stringSatisfiable(atoms)
          case _                                      => true // list contains: a list can hold every element

  /** Strings: contradicting prefixes or suffixes, an empty range of strings or of versions. Anything else is taken as
    * possible. */
  private def stringSatisfiable(atoms: List[CheckedRule]): Boolean =
    def compatible(texts: List[String], fits: (String, String) => Boolean) =
      texts.sortBy(-_.length).headOption.forall(longest => texts.forall(fits(longest, _)))
    val prefixes = atoms.collect { case CheckedRule.StringMatch(_, StringOp.StartsWith, t) => t }
    val suffixes = atoms.collect { case CheckedRule.StringMatch(_, StringOp.EndsWith, t) => t }
    compatible(prefixes, _.startsWith(_)) && compatible(suffixes, _.endsWith(_)) &&
      !empty(strings(atoms)) && !empty(versions(atoms))

  /** Whether every context meeting `conjunction` meets `atom` too: proven, or false. */
  private def implies(conjunction: Conjunction, atom: CheckedRule): Boolean =
    val field = fieldOf(atom)
    val same = conjunction.filter(fieldOf(_).qualifiedName == field.qualifiedName)
    conjunction.contains(atom) || candidates(field, same).exists(_.filter(v => same.forall(holds(_, v))).forall(holds(atom, _))) || {
      atom match
        case CheckedRule.Compare(_, op, literal) =>
          field.`type` match
            case FieldType.IntType | FieldType.DateType => emptyDiscrete(numbers(same) :+ (negate(op) -> number(literal)))
            case FieldType.DoubleType                   => empty(numbers(same) :+ (negate(op) -> number(literal)))
            case FieldType.StringType =>
              literal match
                case Literal.StringValue(s) => empty(strings(same) :+ (negate(op) -> s))
                case _                      => false
            case _ => false
        case CheckedRule.VersionCompare(_, op, v) if op != CompareOp.NotEq =>
          Versions.parse(v).exists(version => empty(versions(same) :+ (negate(op) -> version)))
        case CheckedRule.StringMatch(_, StringOp.StartsWith, p) =>
          same.exists { case CheckedRule.StringMatch(_, StringOp.StartsWith, q) => q.startsWith(p); case _ => false }
        case CheckedRule.StringMatch(_, StringOp.EndsWith, s) =>
          same.exists { case CheckedRule.StringMatch(_, StringOp.EndsWith, q) => q.endsWith(s); case _ => false }
        case CheckedRule.Contains(_, Literal.StringValue(s)) if field.`type` == FieldType.StringType =>
          same.exists {
            case CheckedRule.StringMatch(_, StringOp.StartsWith | StringOp.EndsWith, q) => q.contains(s)
            case CheckedRule.Contains(_, Literal.StringValue(q))                       => q.contains(s)
            case _                                                                     => false
          }
        case _ => false
    }

  private def negate(op: CompareOp): CompareOp =
    op match
      case CompareOp.Eq    => CompareOp.NotEq
      case CompareOp.NotEq => CompareOp.Eq
      case CompareOp.Gt    => CompareOp.Lte
      case CompareOp.Gte   => CompareOp.Lt
      case CompareOp.Lt    => CompareOp.Gte
      case CompareOp.Lte   => CompareOp.Gt

  // Ranges: bounds and excluded points, from comparisons

  private final case class Bound[T](value: T, inclusive: Boolean)
  private final case class Range[T](lo: Option[Bound[T]], hi: Option[Bound[T]], excluded: List[T])

  private def range[T](comparisons: List[(CompareOp, T)])(using o: Ordering[T]): Range[T] =
    def tighter(a: Option[Bound[T]], b: Bound[T], upper: Boolean): Option[Bound[T]] =
      a match
        case None => Some(b)
        case Some(x) =>
          val c = o.compare(b.value, x.value)
          if c == 0 then Some(Bound(x.value, x.inclusive && b.inclusive))
          else if (c > 0) != upper then Some(b)
          else a
    comparisons.foldLeft(Range[T](None, None, Nil)) { case (r, (op, v)) =>
      op match
        case CompareOp.Gt    => r.copy(lo = tighter(r.lo, Bound(v, false), upper = false))
        case CompareOp.Gte   => r.copy(lo = tighter(r.lo, Bound(v, true), upper = false))
        case CompareOp.Lt    => r.copy(hi = tighter(r.hi, Bound(v, false), upper = true))
        case CompareOp.Lte   => r.copy(hi = tighter(r.hi, Bound(v, true), upper = true))
        case CompareOp.NotEq => r.copy(excluded = v :: r.excluded)
        case CompareOp.Eq    =>
          r.copy(lo = tighter(r.lo, Bound(v, true), upper = false), hi = tighter(r.hi, Bound(v, true), upper = true))
    }

  /** No value in a dense range (doubles, strings, versions). */
  private def empty[T](comparisons: List[(CompareOp, T)])(using o: Ordering[T]): Boolean =
    val r = range(comparisons)
    (r.lo, r.hi) match
      case (Some(lo), Some(hi)) =>
        val c = o.compare(lo.value, hi.value)
        c > 0 || (c == 0 && (!lo.inclusive || !hi.inclusive || r.excluded.exists(o.equiv(_, lo.value))))
      case _ => false

  /** No whole value in a range (ints, dates as days). */
  private def emptyDiscrete(comparisons: List[(CompareOp, BigDecimal)]): Boolean =
    import BigDecimal.RoundingMode.{CEILING, FLOOR}
    val r = range(comparisons)
    val lo = r.lo.map(b => if b.inclusive then b.value.setScale(0, CEILING) else b.value.setScale(0, FLOOR) + 1)
    val hi = r.hi.map(b => if b.inclusive then b.value.setScale(0, FLOOR) else b.value.setScale(0, CEILING) - 1)
    (lo, hi) match
      case (Some(l), Some(h)) =>
        l > h || (h - l + 1) <= BigDecimal(r.excluded.distinct.count(x => x.isWhole && x >= l && x <= h))
      case _ => false

  private def number(literal: Literal): BigDecimal =
    literal match
      case Literal.IntValue(i)    => BigDecimal(i)
      case Literal.DoubleValue(d) => BigDecimal(d)
      case Literal.DateValue(d)   => BigDecimal(d.toEpochDay)
      case Literal.StringValue(_) => BigDecimal(0)

  private def numbers(atoms: List[CheckedRule]): List[(CompareOp, BigDecimal)] =
    atoms.collect { case CheckedRule.Compare(_, op, l) if !l.isInstanceOf[Literal.StringValue] => op -> number(l) }

  private def strings(atoms: List[CheckedRule]): List[(CompareOp, String)] =
    atoms.collect { case CheckedRule.Compare(_, op, Literal.StringValue(s)) => op -> s }

  private given Ordering[Versions.Version] = Versions.compare(_, _)

  private def versions(atoms: List[CheckedRule]): List[(CompareOp, Versions.Version)] =
    atoms.collect { case CheckedRule.VersionCompare(_, op, v) => Versions.parse(v).map(op -> _) }.flatten

  private def json(literal: Literal): Json =
    literal match
      case Literal.IntValue(i)    => Json.Num(i)
      case Literal.DoubleValue(d) => Json.Num(d)
      case Literal.StringValue(s) => Json.Str(s)
      case Literal.DateValue(d)   => Json.Str(d.toString)
