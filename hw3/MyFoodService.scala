object FoodService {

  case class User(id: Int)
  case class Order(amount: Double)

  def findUser(id: Int): Option[User] =
    if (id == 1) Some(User(1)) else None

  def getActiveOrder(user: User): Option[Order] =
    Some(Order(600))

  def calculateDiscount(order: Order): Either[String, Double] =
    if (order.amount < 500)
      Left("Слишком маленькая сумма для скидки")
    else
      Right(order.amount * 0.1)

  def getUserDiscount(userId: Int): Either[String, Double] = {
    for {
      user <- findUser(userId).toRight("Пользователь не найден")
      order <- getActiveOrder(user).toRight("Активный заказ не найден")
      discount <- calculateDiscount(order)
    } yield discount
  }

  @main
  def runFoodService(): Unit = {

    println(getUserDiscount(1))
    println(getUserDiscount(2))

  }
}