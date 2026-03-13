import play.api.libs.json._
import play.api.libs.functional.syntax._
import org.scalatest.funsuite.AnyFunSuite

case class Product(id: Long, name: String, price: Double, tags: List[String])

object Product {
  implicit val format: Format[Product] = (
    (__ \ "id").format[Long] and
    (__ \ "name").format[String] and
    (__ \ "price").format[Double] and
    (__ \ "tags").format[List[String]]
  )(Product.apply, unlift(Product.unapply))
}

class ProductTest extends AnyFunSuite {
  test("Product JSON serialization/deserialization with price increase") {
    val jsonStr = """{"id":1,"name":"Laptop","price":999.99,"tags":["tech","work"]}"""
    val product = Json.parse(jsonStr).as[Product]
    val updated = product.copy(price = product.price * 1.1)
    val updatedJson = Json.toJson(updated)
    val expectedJson = Json.parse("""{"id":1,"name":"Laptop","price":1099.989,"tags":["tech","work"]}""")
    assert(updatedJson == expectedJson)
  }
}

@main def runProductExample(): Unit = {
  val jsonStr = """{"id":1,"name":"Laptop","price":999.99,"tags":["tech","work"]}"""
  val product = Json.parse(jsonStr).as[Product]
  val updated = product.copy(price = product.price * 1.1)
  val updatedJson = Json.prettyPrint(Json.toJson(updated))
  println(s"$jsonStr")
  println(s"$updatedJson")
}