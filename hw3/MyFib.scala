object MyFib {

  private def fib: LazyList[BigInt] = {
    def loop(a: BigInt, b: BigInt): LazyList[BigInt] =
      a #:: loop(b, a + b)

    loop(0, 1)
  }

  @main
  def myFibRun(): Unit = {
    println(fib.filter(_ % 3 == 0).take(10).toVector)
  }
}