object MyRange {

  def MyRange(n: Int, m: Int): List[Int] = {
    (n, m) match {
      case (x, y) if x > y => Nil
      case (x, y) if x == y => List(x)
      case (x, y) => x :: MyRange(x + 1, y)
    }
  }

  @main
  def runMyRange(): Unit = {

    println(MyRange(1, 5))
    println(MyRange(3, 3))
    println(MyRange(5, 1))
    println(MyRange(-2, 2))
    println(MyRange(0, 4))
    println(MyRange(7, 10))

  }
}