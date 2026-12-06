package org.bvakulenko.zio.abff

import zio.ZIO

case class Test(name: String, list: List[String])
case class User(name: String, age: Int)
case class Order(total: String, id: Long)
case class Product(price: String, sku: String)

given FeatureAttributes[Test] = FeatureAttributes[Test](
  _.name,
  "list" -> (_.list)
)

given FeatureAttributes[User] = FeatureAttributes[User](
  _.name,
)

given FeatureAttributes[Product] = FeatureAttributes[Product](
  _.price,
)


trait FeatureAttributes[T] {
  val fields: List[(String, T => Any) | (T => Any)]
}

object FeatureAttributes {
  def apply[T](attributes: (String, T => Any) | (T=>Any)*): FeatureAttributes[T] =
    new FeatureAttributes[T] {
      val fields: List[(String, T => Any) | (T=>Any)] = attributes.toList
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
        ZIO.debug(fa.fields)
    }
  }

}


object tt {
  def main() = {
    //getAttributeSetsByType[Features]
    val fs:FeatureService[Features] = ??? //FeatureServiceLive("test")

    val test:User = ???
    val kk = fs(Features.NewUser).check(test)(ZIO.succeed(""),ZIO.succeed(""))

  }
}

//type U = Test | User

//val attributes: List[Attributes[?]] =
  //Summoned.derived[U].values


//inline def summonUnionAttributes[U]: List[Attributes[?]] =
  //${ summonUnionAttributesImpl[U] }


//import scala.quoted.*
