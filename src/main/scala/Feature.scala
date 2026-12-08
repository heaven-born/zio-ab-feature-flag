package org.bvakulenko.zio.abff

import `macro`.{ContextSchemas, FeatureInfo, FeatureSchemaOf}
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
}

trait FeatureService[T[_],C] {
  def apply[K<:T[F],F](v: K)(using info: FeatureInfo[K,F] ): FeatureOps[F]

  trait FeatureOps[F] {
    def check[G <: F, R, E, A](gate: G)(open: ZIO[R, E, A], close: ZIO[R, E, A])(using FeatureAttributes[G], FeatureSchemaOf[T,F,G]): ZIO[R & C, E, A]
  }
}

trait PredicateCache:
  def predicates(featureName:String): List[CompiledPredicate]

trait ExternalStorage {

}


final class FeatureServiceLive[FF[_],C: FeatureAttributes](localStorage: PredicateCache)(using cs: ContextSchemas[FF]) extends FeatureService[FF,C] {

  def apply[K <: FF[F], F] (v: K) (using info: FeatureInfo[K, F]):FeatureOps[F] = new FeatureOps[F] {
    def check[G <: F,R, E, A](gate: G)(open: ZIO[R, E, A], close: ZIO[R, E, A])(using fa: FeatureAttributes[G], ss: FeatureSchemaOf[FF,F,G]): ZIO[R & C, E, A] = {
      //FIXME: add  C (context) to FeatureSchemaOf or something like this.

      val context = ss.create(gate) //TODO: performance improvement is needed inside create.
      val predicates = localStorage.predicates(info.name)
      val pass = predicates.map(_.test(context)).exists(identity)
      if (pass) open else close
    }
  }

}

def commonFields(attrList: List[FeatureAttributes[?]]):Set[String] = {

  val commonFieldNames = attrList.map(_.fields.keySet).reduceOption(_ intersect _).getOrElse(Set.empty).toList
  //println(commonFieldNames) ?

  val kk = commonFieldNames.flatMap(name=>attrList.map(f=>(name,f.fields(name))))

  val kk2 = (for {
     name <- commonFieldNames
     commonCalls = attrList.map(a=>a.fields(name))
     commonAttributeTypes = commonCalls.map(_.tpe).toSet
  } yield (name,commonAttributeTypes)).toMap

  val sameNameDifferentType = kk2.map(v => (v._1, v._2.size)).filter(_._2 > 1).keys.toList

  if(sameNameDifferentType.nonEmpty){
    throw new RuntimeException(s"Attribute can't have different types on different objects. Check types for attributes: ${sameNameDifferentType.mkString(" ")} ")
  }

  kk2.keySet
}

import zio.*
import Features.*

object MainZio extends ZIOAppDefault {

  def run: ZIO[Any, Any, Unit] = {
    val feature = FeatureServiceLive[Features,DefaultContext]((featureName: String) => ???)

    val test: User = User("", 6)
    val product: Product = Product("d","d")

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
