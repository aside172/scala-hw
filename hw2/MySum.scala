object MySum {

  def MySum(a: List[Int]): Int = {
    a.foldLeft(0)((acc, x) => acc + x)
  }

  @main
  def runMySum(): Unit = {

    println(MySum(List(1, 2, 3, 4)))
    println(MySum(List(-2, 5, 0)))
    println(MySum(List(10, 20, 30)))
    println(MySum(List(-5, -3, -2)))
    println(MySum(List(100)))
    println(MySum(List()))

  }
}