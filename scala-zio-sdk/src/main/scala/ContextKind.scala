package org.bvakulenko.zio.abff

import scala.annotation.implicitNotFound

/** How to read one attribute of T. */
trait Attribute[T, R]:
  def function: T => R
  def attributeType: AttributeType[R]
  /** Whether it is the key of its kind (see KeyAttribute). */
  def isKey: Boolean = false

object Attribute:
  def apply[T, R](f: T => R)(using t: AttributeType[R]): Attribute[T, R] =
    new Attribute[T, R]:
      def function: T => R = f
      def attributeType: AttributeType[R] = t

/** The key attribute of a kind: a stable, unique id of what the context stands for (a customer id, an account id),
  * as LaunchDarkly's context key. It is an attribute like the others (`"id" -> KeyAttribute(_.id)` is `account.id`
  * in rules, e.g. for individual targeting: `account.id in ["a-1", "a-2"]`), marked as the key in the descriptions
  * for the server and UI, and it is what percentage rollouts bucket by. A kind has at most one; a cart or a request
  * may have none. */
object Key:

  def apply[T, R](f: T => R)(using t: AttributeType[R], keyType: KeyType[R]): Attribute[T, R] =
    new Attribute[T, R]:
      def function: T => R = f
      def attributeType: AttributeType[R] = t
      override def isKey: Boolean = true

  /** The types a key may have. */
  @implicitNotFound("A key attribute is a String or an Int, not ${R}")
  sealed trait KeyType[R]

  object KeyType:
    given KeyType[String] = new KeyType[String] {}
    given KeyType[Int] = new KeyType[Int] {}

/** T as a context of the kind KIND (a string literal type), with the attributes rules can use.
  * A context is what rules are evaluated against: an Account as the context of kind "account", a Cart of kind "cart".
  * In a rule, the attribute `age` of kind `account` is `account.age`, or `age` when no other kind of the check has an `age`.
  * Several types may be contexts of one kind (a union feature over them sees their common attributes).
  *
  * A type is a context of exactly one kind: give its ContextKind in the companion object of the type,
  * so that every feature, the ambient context and the server see it the same way. The macros reject
  * a ContextKind found anywhere else, and two of them for one type. A subtype passed to `variation` is read
  * with the ContextKind of the feature's type, not with its own.
  * Made only by `ContextKind(...)`, so the kind at run time is always the KIND of the type. */
final class ContextKind[T, KIND <: String] private (
  val kind: String,
  val fields: Map[String, Attribute[T, ?]]
):
  /** The name of the key attribute (see KeyAttribute), if the kind has one. */
  val keyName: Option[String] = fields.collectFirst { case (name, attribute) if attribute.isKey => name }

object ContextKind {

  /** The ContextKind of T, given in the companion object of T (checked at compile time). */
  inline def of[T]: ContextKind[T, ?] =
    ${ schema.MacroTypes.contextKindOf[T] }

  private val Identifier = "[A-Za-z_][A-Za-z0-9_]*".r

  def apply[T, KIND <: String : ValueOf](attributes: (String, Attribute[T,?]) *): ContextKind[T,KIND] =
    val kind0 = valueOf[KIND]
    require(Identifier.matches(kind0), s"Invalid attribute kind: '$kind0'")
    attributes.map(_._1).filterNot(Identifier.matches).foreach { name =>
      throw new IllegalArgumentException(s"Invalid attribute name '$name' of kind '$kind0'")
    }
    require(attributes.map(_._1).distinct.size == attributes.size, s"Duplicate attribute names of kind '$kind0'")
    val keys = attributes.collect { case (name, attribute) if attribute.isKey => name }
    require(keys.size <= 1, s"Kind '$kind0' has several key attributes: ${keys.mkString(", ")}")
    new ContextKind[T, KIND](kind0, attributes.toMap)

}
