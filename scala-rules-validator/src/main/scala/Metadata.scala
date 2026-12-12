package org.bvakulenko.abff.rules

import zio.json.{DeriveJsonCodec, JsonCodec}

/** How a publication treats a feature the server already has with another description. A feature it has with the
  * same description is left as it is, either way. */
enum PublishMode derives CanEqual:
  /** Refuse the whole publication: nothing is written. */
  case Fail
  /** Replace the server's description. Flags made for the old one may no longer fit (PublishResult.problems). */
  case Override

object PublishMode:
  given JsonCodec[PublishMode] = JsonCodec.string.transformOrFail(
    {
      case "fail"     => Right(Fail)
      case "override" => Right(Override)
      case other      => Left(s"Unknown publish mode '$other': fail or override")
    },
    {
      case Fail     => "fail"
      case Override => "override"
    }
  )

/** Feature descriptions to publish for a project in an environment. `prune`: mark the project's features that are
  * not in `features` as removed from the code (the UI shows them as "not in code"): for a publication of all of them. */
final case class Publication(features: List[FeatureDescription], mode: PublishMode = PublishMode.Fail, prune: Boolean = false) derives CanEqual

object Publication:
  given JsonCodec[Publication] = DeriveJsonCodec.gen

/** What a publication did, by feature name. `problems`: what is wrong with existing flags against the descriptions
  * it changed. */
final case class PublishResult(
  created: List[FeatureName] = Nil,
  updated: List[FeatureName] = Nil,
  unchanged: List[FeatureName] = Nil,
  removed: List[FeatureName] = Nil,
  problems: List[String] = Nil
) derives CanEqual

object PublishResult:
  given JsonCodec[PublishResult] = DeriveJsonCodec.gen

/** Whether the code can serve the flags of features as the server describes them. Flags are made and checked for the
  * server's descriptions, so what the server has must be in the code: the variation type, the enum values, every
  * field with its type and key mark. The code may have more (fields, enum values) than the server. */
object FeatureCompatibility:

  /** Why the code's description of a feature cannot serve flags made for the server's one; empty if it can. */
  def problems(code: FeatureDescription, server: FeatureDescription): List[String] =
    val name = code.feature
    val variation =
      if code.variation.`type` != server.variation.`type` then
        List(s"$name: its variations are ${server.variation.`type`} on the server, ${code.variation.`type`} in the code")
      else
        val unknown = server.variation.values.filterNot(code.variation.values.contains)
        Option.when(unknown.nonEmpty)(s"$name: the enum in the code has no ${unknown.mkString(", ")}").toList
    val fields = server.fields.flatMap { s =>
      code.fields.find(c => c.kind == s.kind && c.name == s.name) match
        case None =>
          List(s"$name: the code has no field ${s.qualifiedName} (${s.`type`})")
        case Some(c) if c.`type` != s.`type` =>
          List(s"$name: ${s.qualifiedName} is ${s.`type`} on the server, ${c.`type`} in the code")
        case Some(c) if c.key != s.key =>
          def mark(key: Boolean) = if key then "the key attribute" else "not the key attribute"
          List(s"$name: ${s.qualifiedName} is ${mark(s.key)} on the server, ${mark(c.key)} in the code")
        case _ => Nil
    }
    variation ++ fields

  /** The problems of every feature of the code that the server has; and the features the server does not have. */
  def check(code: List[FeatureDescription], server: List[FeatureDescription]): (List[String], List[FeatureName]) =
    val byName = server.map(f => f.feature -> f).toMap
    val all = code.flatMap(c => byName.get(c.feature).toList.flatMap(problems(c, _)))
    val unpublished = code.map(_.feature).filterNot(byName.contains)
    (all, unpublished)
