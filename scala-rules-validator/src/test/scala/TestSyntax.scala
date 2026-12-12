package org.bvakulenko.abff.rules

import scala.language.implicitConversions

/** Names and types written as their JSON strings in the specs ("customer", "int"): checked, a typo fails the spec. */
object TestSyntax:
  private def ok[A](e: Either[String, A]): A = e.fold(error => throw IllegalArgumentException(error), identity)
  given Conversion[String, KindName] = s => ok(KindName.parse(s))
  given Conversion[String, FieldType] = s => ok(FieldType.parse(s))
  given Conversion[String, VariationTypeName] = s => ok(VariationTypeName.parse(s))
  given Conversion[String, KindKey.Type] = s => ok(FieldType.parse(s).flatMap(t => KindKey.Type.of(t).toRight(s"No key type $s")))
