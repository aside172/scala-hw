object UniqueMergeSort {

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
      if (l.isEmpty) appendUnique(acc, r)
      else if (r.isEmpty) appendUnique(acc, l)
      else if (l.head < r.head) loop(l.tail, r, addIfNew(acc, l.head))
      else if (l.head > r.head) loop(l, r.tail, addIfNew(acc, r.head))
      else loop(l.tail, r.tail, addIfNew(acc, l.head))
    }

    loop(left, right, Vector.empty)
  }

  private def addIfNew(acc: Vector[Int], x: Int): Vector[Int] = {
    if (acc.lastOption.contains(x)) acc else acc :+ x
  }

  private def appendUnique(acc: Vector[Int], rest: Vector[Int]): Vector[Int] = {
    rest.foldLeft(acc)((cur, x) => addIfNew(cur, x))
  }

  @main
  def runUniqueMergeSort(): Unit = {

    println(mergeSort(Vector(12, 4, 9, 4, 6, 2, 12)))
    println(mergeSort(Vector(30, 10, 20, 10, 30, 40)))
    println(mergeSort(Vector(-5, -10, -5, 0, 3)))
    println(mergeSort(Vector(100, 1, 50, 1, 100, 75)))
    println(mergeSort(Vector(8, 3, 8, 3, 8, 3)))
    println(mergeSort(Vector(15, 7, 2, 9, 7, 2, 15)))
    
  }
}