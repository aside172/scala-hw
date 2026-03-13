object MergeSort {

  def mergeSort(xs: Vector[Int]): Vector[Int] = {
    if (xs.length <= 1) xs
    else {
      val mid = xs.length / 2
      val left = mergeSort(xs.take(mid))
      val right = mergeSort(xs.drop(mid))
      merge(left, right)
    }
  }

  private def merge(left: Vector[Int], right: Vector[Int]): Vector[Int] = {
    @annotation.tailrec
    def loop(l: Vector[Int], r: Vector[Int], acc: Vector[Int]): Vector[Int] = {
      if (l.isEmpty) acc ++ r
      else if (r.isEmpty) acc ++ l
      else if (l.head <= r.head) loop(l.tail, r, acc :+ l.head)
      else loop(l, r.tail, acc :+ r.head)
    }

    loop(left, right, Vector.empty)
  }

  @main
  def runMergeSort(): Unit = {

    val ex1 = Vector(5, 2, 8, 1, 3, 7, 6, 4)
    val ex2 = Vector(12, 4, 9, 4, 6, 2, 12)
    val ex3 = Vector(-5, -10, 0, 3, -2)
    val ex4 = Vector(100, 50, 75, 25, 0)
    val ex5 = Vector(8, 3, 8, 3, 8, 3)
    val ex6 = Vector(15, 7, 2, 9, 7, 2, 15)

    println(mergeSort(ex1))
    println(mergeSort(ex2))
    println(mergeSort(ex3))
    println(mergeSort(ex4))
    println(mergeSort(ex5))
    println(mergeSort(ex6))

  }
}