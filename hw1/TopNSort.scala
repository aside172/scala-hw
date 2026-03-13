import scala.collection.mutable

object TopNSort {

  def topN(input: Vector[Int], n: Int): Vector[Int] = {
    if (n <= 0 || input.isEmpty) Vector.empty
    else {
      val pq = mutable.PriorityQueue.empty[Int]

      input.foreach { x =>
        if (pq.size < n) {
          pq.enqueue(x)
        } else if (x < pq.head) {
          pq.dequeue()
          pq.enqueue(x)
        }
      }

      pq.dequeueAll.reverse.toVector
    }
  }

  @main
  def topNSortRun(): Unit = {
    println(topN(Vector(5, 2, 8, 1, 3, 7, 6, 4), 3))
    println(topN(Vector(4, 1, 1, 2, 3), 3))
    println(topN(Vector(10, 9, 8), 5))
    println(topN(Vector(), 3))
    println(topN(Vector(5, 5, 5, 1, 1), 4))
    println(topN(Vector(3, -1, 7, -1, 2), 2))
  }
}