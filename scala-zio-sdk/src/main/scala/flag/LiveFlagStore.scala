package org.bvakulenko.zio.abff
package flag

import schema.FeatureSchemas

import java.util.concurrent.atomic.AtomicReference

/** A FlagStore whose flags are replaced while the app runs (from a stream of the flag server).
  * Reads are a volatile read: evaluations never wait for an update. `initial`: its state until told another
  * (RemoteFlags starts with NotReady and follows its connection). */
final class LiveFlagStore[F[_, _]](initial: FlagState = FlagState.Live) extends FlagStore[F]:

  private val flags = AtomicReference(Map.empty[Int, CompiledFlag])
  @volatile private var current: FlagState = initial

  def flag(featureIndex: Int): Option[CompiledFlag] = flags.get.get(featureIndex)

  override def state: FlagState = current
  private[abff] def setState(state: FlagState): Unit = current = state

  /** Replaces every flag with those of a snapshot. A flag that fails to compile keeps its previous version
    * (the snapshot came from a server checking flags against another version of the code, say); flags of
    * features this app does not have (removed from its code since) are skipped. Returns the problems. */
  def update[C](schemas: FeatureSchemas[F, C], snapshot: List[FlagConfig], segments: List[Segment] = Nil): List[String] =
    val previous = flags.get
    val results = snapshot.flatMap { config =>
      schemas.indexOf(config.feature).map { index =>
        schemas.compileFlag(config, segments) match
          case Right(entry)  => Right(entry)
          case Left(errors) =>
            Left(index -> s"Flag ${config.feature} is invalid, ${
                if previous.contains(index) then "keeping its previous version" else "serving the fallback"
              }: ${errors.mkString("; ")}")
      }
    }
    val kept = results.collect { case Left((index, _)) => previous.get(index).map(index -> _) }.flatten
    flags.set(results.collect { case Right(entry) => entry }.toMap ++ kept)
    results.collect { case Left((_, problem)) => problem }
