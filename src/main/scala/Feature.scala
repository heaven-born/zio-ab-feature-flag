package org.bvakulenko.zio.abff

import `macro`.{ContextSchemas, FeatureCaseInfo, FeatureSchemaOf, TupleIntersection}
import asm.{CompiledPredicate, ExprCompiler}

import zio.{Ref, Tag, TagK, ULayer, ZIO, ZLayer}
import org.objectweb.asm.{Opcodes, Type}

import scala.compiletime.{summonFrom, summonInline}
import scala.util.NotGiven



trait AttributeType[A]:
  def runtimeClass: Class[?]
  def asmType: Type
  def loadOpcode: Int
  def returnOpcode: Int
  def decode(value: Literal): Either[String, A]
  def compare(left: A, right: A): Int
  def ordering: Option[Ordering[A]]

object AttributeType:

  given AttributeType[Int] with
    def runtimeClass = classOf[Int]
    def asmType = Type.INT_TYPE
    def loadOpcode = Opcodes.ILOAD
    def returnOpcode = Opcodes.IRETURN
    def decode(value: Literal) =
      value match
        case Literal.IntValue(v) => Right(v)
        case _ => Left("Expected Int")
    def compare(a: Int, b: Int) = a.compare(b)
    def ordering = Some(Ordering.Int)


  given AttributeType[Double] with
    def runtimeClass = classOf[Double]
    def asmType = Type.DOUBLE_TYPE
    def loadOpcode = Opcodes.DLOAD
    def returnOpcode = Opcodes.DRETURN
    def decode(value: Literal) =
      value match
        case Literal.IntValue(v)    => Right(v.toDouble)
        case Literal.DoubleValue(v) => Right(v)
        case _ => Left("Expected Double")
    def compare(a: Double, b: Double) = a.compare(b)
    def ordering: Option[Ordering[Double]] =
      Some(summon[Ordering[Double]])

  given AttributeType[String] with
    def runtimeClass = classOf[String]
    def asmType = Type.getType(classOf[String])
    def loadOpcode = Opcodes.ALOAD
    def returnOpcode = Opcodes.ARETURN
    def decode(value: Literal) =
      value match
        case Literal.StringValue(v) => Right(v)
        case _ => Left("Expected String")
    def compare(a: String, b: String) = a.compareTo(b)
    def ordering = Some(Ordering.String)


  given [A](using elementType: AttributeType[A] ): AttributeType[List[A]] with

    def runtimeClass = classOf[List[?]]
    def asmType = Type.getType(classOf[List[?]])
    def loadOpcode = Opcodes.ALOAD
    def returnOpcode = Opcodes.ARETURN
    def decode(value: Literal) =
      Left("List decoding is not supported here")
    def compare(a: List[A], b: List[A]) =
      throw new UnsupportedOperationException(
        "Lists are not comparable"
      )
    def ordering = None

case class Test(name: String, list: List[String])
case class User(name: String, age: Int)
case class Order(total: String, id: Long)
case class Product(price: String, sku: String)

case class DefaultContext(nodeId:String = "default")

given FeatureAttributes[Test,"test"] = FeatureAttributes[Test,"test"](
  "name" -> Call(_.name),
  "list" -> Call(_.list)
)

given FeatureAttributes[User,"user"] = FeatureAttributes[User,"user"](
  "name" -> Call(_.name),
)

given FeatureAttributes[Product,"product"] = FeatureAttributes[Product,"product"](
  "price" -> Call(_.price),
)

given FeatureAttributes[DefaultContext,"node"] = FeatureAttributes[DefaultContext,"node"](
  "nodeId" -> Call(_.nodeId),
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

trait FeatureAttributes[T,KIND<:String] {
  val fields: Map[String, Call[T,?] ]
}

object FeatureAttributes {
  def apply[T,KIND<:String](attributes: (String, Call[T,?]) *): FeatureAttributes[T,KIND] =
    new FeatureAttributes[T,KIND] {
      val fields: Map[String, Call[T,?]] = attributes.toMap
    }
}

enum Features[T] {
  case NewUser extends Features[Test | User]
  case NewUser2 extends Features[User]
  case NewUser3 extends Features[(User , Product)]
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
            using tuple, summonInline[FeatureSchemaOf[T, F, F]]
          )
        case feature: (G <:< F) =>
          checkFeatureImpl(gate)(control, treatment)(
            using feature, summonInline[FeatureAttributes[G, ?]], summonInline[FeatureSchemaOf[T, F, G]]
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
      FeatureSchemaOf[T, F, F]
                                            ): ZIO[R & C, E, A]

    protected def checkFeatureImpl[G <: F, R, E, A](gate: G)(
      control: ZIO[R, E, A],
      treatment: ZIO[R, E, A]
    )(using
      G <:< F,
      FeatureAttributes[G, ?],
      FeatureSchemaOf[T, F, G]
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
    //summon[FeatureSchemaOf[F]]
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


final class FeatureServiceLive[FF[_],C](localStorage: PredicateCache[FF])(using ContextSchemas[FF], FeatureAttributes[C,?]) extends FeatureService[FF,C] {

  def apply[K <: FF[F], F] (v: K) (using info: FeatureCaseInfo[v.type, F]):FeatureOps[F] = new FeatureOps[F] {
    //def check[G <: F,R, E, A](gate: G)(control: ZIO[R, E, A], treatment: ZIO[R, E, A])(using  fa: FeatureAttributes[G,?], ss: FeatureSchemaOf[FF,F,G]): ZIO[R & C, E, A] = {
    //}

    protected def checkTupleImpl[G <: F, R, E, A](gate: G)(
      control: ZIO[R, E, A],
      treatment: ZIO[R, E, A]
    )(using ev: G <:< Tuple, ss: FeatureSchemaOf[FF, F, F] ): ZIO[R & C, E, A] = {
      ???
    }


    protected def checkFeatureImpl[G <: F, R, E, A](gate: G)(
      control: ZIO[R, E, A],
      treatment: ZIO[R, E, A]
    )(using ev: G <:< F, fa: FeatureAttributes[G, ?], ss: FeatureSchemaOf[FF, F, G] ): ZIO[R & C, E, A] = {

      //FIXME: add  C (context) to FeatureSchemaOf or something like this.
      //TODO: add experiment info to open and closed ZIOs

      println(s"index ${info.index}")
      val context = ss.create(gate) //TODO: performance improvement is needed inside create.
      val predicates = localStorage.predicates[v.type]
      val pass = predicates.map(_.test(context)).exists(identity)
      if (pass) control else treatment
    }

  }



}

object FeatureServiceLive {
  def layer[F[_]: {TagK, ContextSchemas},C:{Tag}](using FeatureAttributes[C,?]): ZLayer[PredicateCache[F], Nothing, FeatureService[F, C]] = ZLayer.fromZIO( for {
      cache <- ZIO.service[PredicateCache[F]]
    } yield FeatureServiceLive[F,C](cache)
  )

}


//object FeatureServiceLive {
  //def layer[F[_]]: ULayer[PredicateLoaderLive[F]] = ZLayer.succeed(
    //new PredicateLoaderLive[F]()
  //
// )
//}

import zio.*
import Features.*

object MainZio extends ZIOAppDefault {

  def run: ZIO[Any, Any, Unit] = {

    given schemas: ContextSchemas[Features] = ContextSchemas.derived

    val layer =  DataServiceLive.layer[Features] >>> PredicateCacheLive.layer[Features] >>> FeatureServiceLive.layer[Features,DefaultContext]

    //val feature = FeatureServiceLive[Features,DefaultContext](predicateCache)
    import scala.compiletime.testing.{typeChecks, typeCheckErrors}

    val user: User = User("", 6)
    val test: Test = Test("",List())
    val product: Product = Product("d", "d")

    //assert(!typeChecks("""val x: Int = "строка" """))

     val kk = for {
       feature <- ZIO.service[FeatureService[Features, DefaultContext]]
       kk = feature(NewUser3)
         .check(user,product)(
           ZIO.succeed(""),
           ZIO.succeed("")
         )
     } yield ()

    kk.unit.provide(layer)
  }
}

//type U = Test | User

//val attributes: List[Attributes[?]] =
//Summoned.derived[U].values


//inline def summonUnionAttributes[U]: List[Attributes[?]] =
//${ summonUnionAttributesImpl[U] }


//import scala.quoted.*
