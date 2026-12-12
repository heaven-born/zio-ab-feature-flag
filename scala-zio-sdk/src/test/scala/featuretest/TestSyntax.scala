package org.bvakulenko.zio.abff.featuretest

import org.bvakulenko.zio.abff.{FieldType, KindName, VariationTypeName}

import scala.language.implicitConversions

/** Names and types written as their JSON strings in the specs ("account", "int"): checked, a typo fails the spec. */
object TestSyntax:
  private def ok[A](e: Either[String, A]): A = e.fold(error => throw IllegalArgumentException(error), identity)
  given Conversion[String, KindName] = s => ok(KindName.parse(s))
  given Conversion[String, FieldType] = s => ok(FieldType.parse(s))
  given Conversion[String, VariationTypeName] = s => ok(VariationTypeName.parse(s))
