package org.bvakulenko.zio.abff

import `macro`.{ContextSchemas, FeatureCaseInfo, FeatureSchemaOf}
import asm.{CompiledPredicate, ExprCompiler}
import zio.ZIO
import org.objectweb.asm.{Opcodes, Type}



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

given FeatureAttributes[Test] = FeatureAttributes[Test](
  "name" -> Call(_.name),
  "list" -> Call(_.list)
)

given FeatureAttributes[User] = FeatureAttributes[User](
  "name" -> Call(_.name),
)

given FeatureAttributes[Product] = FeatureAttributes[Product](
  "price" -> Call(_.price),
)

given FeatureAttributes[DefaultContext] = FeatureAttributes[DefaultContext](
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

trait FeatureAttributes[T] {
  val fields: Map[String, Call[T,?] ]
}

object FeatureAttributes {
  def apply[T](attributes: (String, Call[T,?]) *): FeatureAttributes[T] =
    new FeatureAttributes[T] {
      val fields: Map[String, Call[T,?]] = attributes.toMap
    }
}

enum Features[T] {
  case NewUser extends Features[Test | User]
  case NewUser2 extends Features[User]
}

trait FeatureService[T[_],C] {
  def apply[K<:T[F],F](v: K)(using info: FeatureCaseInfo[v.type ,F] ): FeatureOps[F]

  trait FeatureOps[F] {
    def check[G <: F, R, E, A](gate: G)(open: ZIO[R, E, A], close: ZIO[R, E, A])(using FeatureAttributes[G], FeatureSchemaOf[T,F,G]): ZIO[R & C, E, A]
  }
}

trait PredicateCache[F[_]]:
  def predicates(futureCaseIndex: Int): List[CompiledPredicate]
  def setPredicates(futureCaseIndex: Int, predicates: List[CompiledPredicate]): List[CompiledPredicate]

extension [F[_], A](storage: PredicateCache[F])
  def predicates[K <: F[A]](using fi: FeatureCaseInfo[K, A]): List[CompiledPredicate] =
    storage.predicates(fi.index)
  def setPredicates[K <: F[A]](predicates: List[CompiledPredicate])(using fi: FeatureCaseInfo[K, A]): List[CompiledPredicate] =
    storage.setPredicates(fi.index,predicates)



case class PredicateCacheLive[F[_]](loader: PredicateLoader[F]) extends PredicateCache [F]{
  def predicates(futureCaseIndex: Int): List[CompiledPredicate] = {
    ???
  }

  def setPredicates (futureCaseIndex: Int, predicates: List[CompiledPredicate]): List[CompiledPredicate] =
    ???
}

trait PredicateLoader[F[_]]:
  def predicates(futureCaseIndex: Int): List[CompiledPredicate]


case class PredicateLoaderLive[F[_]]() extends PredicateLoader[F]{
  def predicates(futureCaseIndex: Int): List[CompiledPredicate] = {
    /*FeatureSchemaOf[].
    val compiler = new ExprCompiler(schema)
    val age = TypedField[Int]("age")
    val name = TypedField[String]("name")
    List(compiler.compile(
      Expr.And(
        Expr.Compare(age, CompareOp.Gt, 18),
        Expr.Compare(name, CompareOp.Eq, "IT"),
      )
    ))*/
    ???
  }
}

trait ExternalStorage {

}


final class FeatureServiceLive[FF[_],C: FeatureAttributes](localStorage: PredicateCache[FF])(using ContextSchemas[FF]) extends FeatureService[FF,C] {

  def apply[K <: FF[F], F] (v: K) (using info: FeatureCaseInfo[v.type, F]):FeatureOps[F] = new FeatureOps[F] {
    def check[G <: F,R, E, A](gate: G)(control: ZIO[R, E, A], treatment: ZIO[R, E, A])(using fa: FeatureAttributes[G], ss: FeatureSchemaOf[FF,F,G]): ZIO[R & C, E, A] = {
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

import zio.*
import Features.*

object MainZio extends ZIOAppDefault {

  def run: ZIO[Any, Any, Unit] = {

    given schemas: ContextSchemas[Features] = ContextSchemas.derived

    val predicateCache = new PredicateCacheLive[Features](new PredicateLoaderLive[Features]())

    val feature = FeatureServiceLive[Features,DefaultContext](predicateCache)


    val test: User = User("", 6)
    val product: Product = Product("d", "d")

    val kk = feature(NewUser)
      .check(test)(
        ZIO.succeed(""),
        ZIO.succeed("")
      )

    kk.unit.provide(ZLayer.succeed(DefaultContext()))
  }
}

//type U = Test | User

//val attributes: List[Attributes[?]] =
//Summoned.derived[U].values


//inline def summonUnionAttributes[U]: List[Attributes[?]] =
//${ summonUnionAttributesImpl[U] }


//import scala.quoted.*
