// later blocks redefine things of earlier ones, like REPL commands can
val first = 1
val redefined = "first"
def twice(n: Int = 2) = n * 2
case class Point(x: Int, y: Int)
@
val second = first + 1
val redefined = 2
implicit val pointOrdering: Ordering[Point] = Ordering.by(p => (p.x, p.y))
@
val third = second + 1
object Nested {
  val nestedValue = 3
}
