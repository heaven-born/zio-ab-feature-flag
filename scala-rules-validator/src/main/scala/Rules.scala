package org.bvakulenko.abff.rules

/** A breach of a rule, for people: where (a part of the value: "Rule 1 rollout"), which rule, and its detail
  * ("they sum to 90%"). "Rule 1 rollout: the weights sum to 100% (they sum to 90%)". */
final case class Breach(rule: String, detail: String = "", where: String = "") derives CanEqual:
  override def toString: String =
    (if where.isEmpty then "" else s"$where: ") + rule + (if detail.isEmpty then "" else s" ($detail)")

/** A business rule of a model type, named as people say it ("the weights sum to 100%"), with what breaks it in a
  * value (none: it holds). The rules of a type are listed with it, in its companion (`Rollout.rules`), so the model
  * reads with its rules. What one value can be is said by its type (Weight); a rule says what its parts must be
  * together; a rule that needs more than the value (the feature of a flag) checks a pair: (context, value). */
final case class Rule[-A](name: String, breaches: A => List[Breach])

object Rule:

  /** Holds when `holds` says so. */
  def that[A](name: String)(holds: A => Boolean): Rule[A] =
    Rule(name, a => if holds(a) then Nil else List(Breach(name)))

  /** Broken once for each detail `breaches` gives ("'x' has two weights"); holds when it gives none. */
  def forEach[A](name: String)(breaches: A => Iterable[String]): Rule[A] =
    Rule(name, a => breaches(a).toList.map(Breach(name, _)))

  /** Broken once for each part and detail `breaches` gives: (where, detail). */
  def forEachIn[A](name: String)(breaches: A => Iterable[(String, String)]): Rule[A] =
    Rule(name, a => breaches(a).toList.map((where, detail) => Breach(name, detail, where)))

  /** The rules of the parts of a value (its rollouts), each part named where it is ("Rule 1 rollout"). */
  def within[W, A](parts: W => Iterable[(String, A)])(rules: Rules[A]): Rule[W] =
    Rule("", w => parts(w).toList.flatMap((where, part) => rules.breaches(part).map(b => b.copy(where = Seq(where, b.where).filter(_.nonEmpty).mkString(" ")))))

/** The rules of a model type: all checked, every breach reported (not only the first). */
final case class Rules[A](all: List[Rule[A]]):
  def breaches(a: A): List[Breach] = all.flatMap(_.breaches(a))
  /** The breaches, for people; none when every rule holds. */
  def check(a: A): List[String] = breaches(a).map(_.toString)
  /** The same, each breach placed in `where` first ("Checkout: field customer.id is described once (...)"). */
  def check(a: A, where: String): List[String] =
    breaches(a).map(b => b.copy(where = Seq(where, b.where).filter(_.nonEmpty).mkString(" ")).toString)
  /** The names of the rules, as a list for people (README, UI). */
  def names: List[String] = all.map(_.name).filter(_.nonEmpty)
  def ++[B <: A](other: Rules[B]): Rules[B] = Rules(all ++ other.all)
  /** These rules, of a part of B: the metric of a definition. */
  def on[B](part: B => A): Rules[B] = Rules(all.map(r => Rule(r.name, (b: B) => r.breaches(part(b)))))

object Rules:
  def apply[A](rules: Rule[A]*): Rules[A] = Rules(rules.toList)
