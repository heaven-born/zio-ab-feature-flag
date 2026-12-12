package org.bvakulenko.abff.rules

import zio.json.{DeriveJsonCodec, JsonCodec}

/** The key attribute a kind of context declares (Organization → Contexts): its name and type, the same in every
  * feature that has it ("customer" → `id: string`). Segments and individual targets list values of it; features may
  * only mark this attribute as the key of the kind. Without it, the key of a kind would be whatever each feature says,
  * and a segment's values could not be checked. */
final case class KindKey(name: String, `type`: KindKey.Type) derives CanEqual:
  override def toString: String = s"$name (${`type`})"

object KindKey:

  /** The types a key may have (as `Key(...)` in the SDK allows): string or int. In JSON its name. */
  enum Type(val field: FieldType) derives CanEqual:
    case StringType extends Type(FieldType.StringType)
    case IntType extends Type(FieldType.IntType)
    override def toString: String = field.name

  object Type:
    /** The key type of a field type, if a key may have it. */
    def of(field: FieldType): Option[Type] = values.find(_.field == field)
    given JsonCodec[Type] = JsonCodec.string.transformOrFail(
      name => FieldType.parse(name).toOption.flatMap(of).toRight(s"A key is string or int, not '$name'"),
      _.field.name
    )

  given JsonCodec[KindKey] = DeriveJsonCodec.gen

  private val Name = "[A-Za-z_][A-Za-z0-9_]*".r
  private val IntValue = "-?[0-9]+".r

  def check(key: KindKey): List[String] =
    Option.unless(Name.matches(key.name))(s"'${key.name}' is not an attribute name: letters, digits, '_'").toList

  /** Whether a value, as segments and targets write it (an int as "42"), is one of a key of type `keyType`. */
  def fits(keyType: FieldType, value: String): Boolean =
    keyType != FieldType.IntType || (IntValue.matches(value) && value.length <= 19)

  /** The values that are not keys of that type: "'abc', 'x' are not int". */
  def misfits(keyType: FieldType, values: Iterable[String]): Option[String] =
    val bad = values.filterNot(fits(keyType, _)).toList
    Option.when(bad.nonEmpty)(s"${bad.take(5).map(v => s"'$v'").mkString(", ")}${if bad.size > 5 then s" and ${bad.size - 5} more" else ""} ${if bad.size == 1 then "is" else "are"} not $keyType")

  /** Errors of features against the keys their kinds declare (`keys`: by kind, none when a kind declares no key;
    * kinds not in it are checked elsewhere, as not defined):
    *  - a field marked key: its kind declares that key (name and type);
    *  - the attribute named as the key of its kind: marked key (else rules target it as a plain attribute);
    *  - at most one key per kind in a feature. */
  def checkFeatures(features: List[FeatureDescription], keys: Map[KindName, Option[KindKey]]): List[String] =
    features.flatMap { f =>
      val what = f.feature.value
      val several = f.fields.filter(_.key).groupBy(_.kind).collect {
        case (kind, ks) if ks.size > 1 => s"$what: several keys of $kind: ${ks.map(_.qualifiedName).mkString(", ")}"
      }
      several.toList ++ f.fields.flatMap { field =>
        keys.get(field.kind).toList.flatMap {
          case None if field.key =>
            List(s"$what: ${field.qualifiedName} is marked as the key of ${field.kind}, but ${field.kind} declares no key: declare it in Organization → Contexts")
          case None => Nil
          case Some(key) if field.key && (field.name != key.name || field.`type` != key.`type`.field) =>
            List(s"$what: the key of ${field.kind} is ${key}, not ${field.name} (${field.`type`}): use that attribute as its Key")
          case Some(key) if !field.key && field.name == key.name =>
            List(s"$what: ${field.qualifiedName} is the key of ${field.kind}: declare it with Key(...)")
          case _ => Nil
        }
      }
    }
