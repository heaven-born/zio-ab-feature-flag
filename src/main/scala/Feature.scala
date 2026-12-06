package org.bvakulenko.zio.abff

import org.objectweb.asm.Type
import zio.ZIO


trait AttributeType[A]:
  def runtimeClass: Class[?]
  def asmType: org.objectweb.asm.Type
  def loadOpcode: Int
  def returnOpcode: Int

object AttributeType:

  given AttributeType[Int] with
    def runtimeClass: Class[?] = classOf[Int]
    def asmType: Type = org.objectweb.asm.Type.INT_TYPE
    def loadOpcode: Int = org.objectweb.asm.Opcodes.ILOAD
    def returnOpcode: Int = org.objectweb.asm.Opcodes.IRETURN

  given AttributeType[Double] with
    def runtimeClass: Class[?] = classOf[Double]
    def asmType: Type = org.objectweb.asm.Type.DOUBLE_TYPE
    def loadOpcode: Int = org.objectweb.asm.Opcodes.DLOAD
    def returnOpcode: Int = org.objectweb.asm.Opcodes.DRETURN

  given AttributeType[String] with
    def runtimeClass: Class[?] = classOf[String]
    def asmType: Type = org.objectweb.asm.Type.getType(classOf[String])
    def loadOpcode: Int = org.objectweb.asm.Opcodes.ALOAD
    def returnOpcode: Int = org.objectweb.asm.Opcodes.ARETURN

  given [A]: AttributeType[List[A]] with
    def runtimeClass: Class[?] = classOf[List[A]]
    def asmType: Type = org.objectweb.asm.Type.getType(classOf[List[A]])
    def loadOpcode: Int = org.objectweb.asm.Opcodes.ALOAD
    def returnOpcode: Int = org.objectweb.asm.Opcodes.ARETURN

case class Test(name: String, list: List[String])
case class User(name: String, age: Int)
case class Order(total: String, id: Long)
case class Product(price: String, sku: String)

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

trait FeatureService[T[_]] {
  def apply[K<:T[F],F](v: K)(using info: FeatureInfo[K,F] ): FeatureOps[F]

  trait FeatureOps[F] {
    def check[G <: F, R, E, A](gate: G)(open: ZIO[R, E, A], close: ZIO[R, E, A])(using AllAttributes[F], FeatureAttributes[G]): ZIO[R, E, A]
  }
}


trait FeatureLocalStorage {
}


trait ExternalStorage {

}


final class FeatureServiceLive(localStorage: FeatureLocalStorage) extends FeatureService[Features] {

  def apply[K <: Features[F], F] (v: K) (using info: FeatureInfo[K, F]):FeatureOps[F] = new FeatureOps[F] {
    def check[G <: F,R, E, A](gate: G)(open: ZIO[R, E, A], close: ZIO[R, E, A])(using ev:  AllAttributes[F], fa: FeatureAttributes[G]): ZIO[R, E, A] = {
      ZIO.debug(fa.fields.keySet) *> open
    }
  }

}


import zio.*
import Features.*

object Main extends ZIOAppDefault {

  def run: ZIO[Any, Any, Unit] = {
    val feature: FeatureService[Features] = FeatureServiceLive(new FeatureLocalStorage {})

    val test: User = User("", 6)

    val kk = feature(NewUser)
      .check(test)(
        ZIO.succeed(""),
        ZIO.succeed("")
      )

    kk.unit
  }
}

//type U = Test | User

//val attributes: List[Attributes[?]] =
  //Summoned.derived[U].values


//inline def summonUnionAttributes[U]: List[Attributes[?]] =
  //${ summonUnionAttributesImpl[U] }


//import scala.quoted.*
