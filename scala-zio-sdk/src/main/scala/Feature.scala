package org.bvakulenko.zio.abff

import `macro`.{FeatureCaseInfo, FeatureValuesOf}
import asm.{CompiledPredicate, ExprCompiler}

import zio.{Ref, Tag, TagK, ULayer, ZIO, ZLayer}
import org.objectweb.asm.{Opcodes, Type}

import scala.compiletime.summonFrom
import scala.util.NotGiven



trait AttributeType[A]:
  /** The type's name for rule authors: int, double, string, list[...]. */
  def name: String
  /** JVM type of the context getter. */
  def asmType: Type
  /** Return instruction of the context getter. */
  def returnOpcode: Int
  /** Called by compiled predicates (see ExprCompiler). */
  def compare(left: A, right: A): Int

object AttributeType:

  given AttributeType[Int] with
    def name = FieldType.IntType
    def asmType: Type = Type.INT_TYPE
    def returnOpcode: Int = Opcodes.IRETURN
    def compare(a: Int, b: Int): Int = a.compare(b)


  given AttributeType[Double] with
    def name = FieldType.DoubleType
    def asmType: Type = Type.DOUBLE_TYPE
    def returnOpcode: Int = Opcodes.DRETURN
    def compare(a: Double, b: Double): Int = a.compare(b)

  given AttributeType[String] with
    def name = FieldType.StringType
    def asmType: Type = Type.getType(classOf[String])
    def returnOpcode: Int = Opcodes.ARETURN
    def compare(a: String, b: String): Int = a.compareTo(b)


  given [A](using elementType: AttributeType[A] ): AttributeType[List[A]] with

    def name = FieldType.listOf(elementType.name)
    def asmType: Type = Type.getType(classOf[List[?]])
    def returnOpcode: Int = Opcodes.ARETURN
    def compare(a: List[A], b: List[A]): Int =
      throw new UnsupportedOperationException(
        "Lists are not comparable"
      )

trait Call[T,R] {
  def function:T=>R
  def tpe: AttributeType[R]
}

object Call {
  def apply[T,R](f: T => R)(using t: AttributeType[R]): Call[T,R] =
    new Call{
      def function: T => R = f
      def tpe: AttributeType[R] = t
    }
}

/** Attributes of T. KIND (a string literal type) is the namespace of the attributes:
  * in a tuple context the field `name` of kind `user` is addressed as `user.name`. */
trait FeatureAttributes[T,KIND<:String] {
  def kind: String
  val fields: Map[String, Call[T,?] ]
}

object FeatureAttributes {

  private val Identifier = "[A-Za-z_][A-Za-z0-9_]*".r

  def apply[T, KIND <: String : ValueOf](attributes: (String, Call[T,?]) *): FeatureAttributes[T,KIND] =
    val kind0 = valueOf[KIND]
    require(Identifier.matches(kind0), s"Invalid attribute kind: '$kind0'")
    attributes.map(_._1).filterNot(Identifier.matches).foreach { name =>
      throw new IllegalArgumentException(s"Invalid attribute name '$name' of kind '$kind0'")
    }
    require(attributes.map(_._1).distinct.size == attributes.size, s"Duplicate attribute names of kind '$kind0'")
    new FeatureAttributes[T,KIND] {
      val kind: String = kind0
      val fields: Map[String, Call[T,?]] = attributes.toMap
    }

}

trait FeatureService[T[_],C] {

  def apply[K <: T[F], F](v: K)(using info: FeatureCaseInfo[v.type, F]
  ): FeatureOps[F]

  trait FeatureOps[F]:

    inline def check[G <: F, R, E, A](gate: G)(
      control: ZIO[R, E, A],
      treatment: ZIO[R, E, A]
    ): ZIO[R & C, E, A] = {
      summonFrom {
        case tuple: (G <:< Tuple) =>
          checkTupleImpl(gate)(control, treatment)(
            using tuple, FeatureValuesOf.derived[T, F, F, C]
          )
        case feature: (G <:< F) =>
          checkFeatureImpl(gate)(control, treatment)(
            using feature, FeatureValuesOf.derived[T, F, G, C]
          )
        case _ =>
          scala.compiletime.error("Context must be either a Tuple or a subtype of F")
      }
    }

    protected def checkTupleImpl[G <: F, R, E, A](gate: G)(
      control: ZIO[R, E, A],
      treatment: ZIO[R, E, A]
    )(using
      G <:< Tuple,
      FeatureValuesOf[T, F, F]
                                            ): ZIO[R & C, E, A]

    protected def checkFeatureImpl[G <: F, R, E, A](gate: G)(
      control: ZIO[R, E, A],
      treatment: ZIO[R, E, A]
    )(using
      G <:< F,
      FeatureValuesOf[T, F, G]
                                              ): ZIO[R & C, E, A]
    
}

trait PredicateCache[F[_]]:
  def predicates(futureCaseIndex: Int): List[CompiledPredicate]
  //def setPredicates(futureCaseIndex: Int, predicates: List[CompiledPredicate]): List[CompiledPredicate]

extension [F[_], A](storage: PredicateCache[F])
  def predicates[K <: F[A]](using fi: FeatureCaseInfo[K, A]): List[CompiledPredicate] =
    storage.predicates(fi.index)
  //def setPredicates[K <: F[A]](predicates: List[CompiledPredicate])(using fi: FeatureCaseInfo[K, A]): List[CompiledPredicate] =
    //storage.setPredicates(fi.index,predicates)



case class PredicateCacheLive[F[_]](ref : Ref[Map[Int, List[CompiledPredicate]]]) extends PredicateCache [F]{
  def predicates(futureCaseIndex: Int): List[CompiledPredicate] = {
    List()
  }
}

object PredicateCacheLive {

  def layer[F[_]:TagK]: ZLayer[DataService[F], Nothing, PredicateCache[F]] =
    ZLayer.fromZIO {
      for
        ref <- Ref.make(Map.empty[Int, List[CompiledPredicate]])
        loader <- ZIO.service[DataService[F]]
        loaded = loader.allPredicates()
        _ <- ref.set(loaded)
      yield PredicateCacheLive[F](ref)
    }
}

trait DataService[F[_]]:
  def allPredicates(): Map[Int,List[CompiledPredicate]]


case class DataServiceLive[F[_]]() extends DataService[F]{
  def allPredicates(): Map[Int,List[CompiledPredicate]] = {
    //summon[FeatureValuesOf[F]]
    /*val compiler = new ExprCompiler(schema)
    val age = TypedField[Int]("age")
    val name = TypedField[String]("name")
    List(compiler.compile(
      Expr.And(
        Expr.Compare(age, CompareOp.Gt, 18),
        Expr.Compare(name, CompareOp.Eq, "IT"),
      )
    ))*/
    Map()
  }
}

object DataServiceLive {
   def layer[F[_]:TagK]: ULayer[DataServiceLive[F]] = ZLayer.succeed(DataServiceLive[F]())
}

trait ExternalStorage {

}


/** Checks features of the family FF; their contexts include the service context C, taken from the environment. */
final class FeatureServiceLive[FF[_], C: Tag](
  contexts: FeatureContexts[FF, C],
  localStorage: PredicateCache[FF]
) extends FeatureService[FF, C] {

  def apply[K <: FF[F], F] (v: K) (using info: FeatureCaseInfo[v.type, F]):FeatureOps[F] = new FeatureOps[F] {

    protected def checkTupleImpl[G <: F, R, E, A](gate: G)(
      control: ZIO[R, E, A],
      treatment: ZIO[R, E, A]
    )(using ev: G <:< Tuple, valuesOf: FeatureValuesOf[FF, F, F]): ZIO[R & C, E, A] =
      // G <: F, so the tuple can be read as the whole case type F.
      choose(valuesOf.values(gate))(control, treatment)


    protected def checkFeatureImpl[G <: F, R, E, A](gate: G)(
      control: ZIO[R, E, A],
      treatment: ZIO[R, E, A]
    )(using ev: G <:< F, valuesOf: FeatureValuesOf[FF, F, G]): ZIO[R & C, E, A] =
      //TODO: add experiment info to open and closed ZIOs
      choose(valuesOf.values(gate))(control, treatment) //TODO: performance improvement is needed inside values/create.

    private def choose[R, E, A](values: List[(String, Any)])(
      control: ZIO[R, E, A],
      treatment: ZIO[R, E, A]
    ): ZIO[R & C, E, A] =
      ZIO.serviceWithZIO[C] { serviceContext =>
        val context = contexts.create(info.index, values, serviceContext)
        val pass = localStorage.predicates[v.type].exists(_.test(context))
        if (pass) control else treatment
      }

  }

}

object FeatureServiceLive {
  def layer[F[_]: TagK, C: Tag]: ZLayer[FeatureContexts[F, C] & PredicateCache[F], Nothing, FeatureService[F, C]] =
    ZLayer.fromFunction(FeatureServiceLive[F, C](_, _))
}


//object FeatureServiceLive {
  //def layer[F[_]]: ULayer[PredicateLoaderLive[F]] = ZLayer.succeed(
    //new PredicateLoaderLive[F]()
  //
// )
//}

//type U = Test | User

//val attributes: List[Attributes[?]] =
//Summoned.derived[U].values


//inline def summonUnionAttributes[U]: List[Attributes[?]] =
//${ summonUnionAttributesImpl[U] }


//import scala.quoted.*
