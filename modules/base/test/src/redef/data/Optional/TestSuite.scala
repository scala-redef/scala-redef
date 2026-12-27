package redef.testing

import redef.data.{Optional, Present, maybe}
import utest.*

object OptionalTestSuite extends TestSuite:
  val tests = Tests:
    test("maps present optional values"):
      val mapped = Optional(2).map(_ + 1)
      val empty = Optional[String](null)
      assert(mapped == Present(3))
      assert(empty == null)

    test("ordinary references pass through construction and map unchanged"):
      final case class Item(id: Int)
      val item = Item(1)
      val replacement = Item(1)
      val p = Present(item)
      var calls = 0
      val same = p.map[AnyRef](x => { calls += 1; x })
      val changed = p.map(_ => replacement)
      val unchanged = same.nn eq item
      val replaced = changed.nn eq replacement
      assert(calls == 1, p eq item, unchanged, replaced)

    test("guarded comprehensions and direct style short-circuit"):
      def sum(a: Optional[Int], b: Optional[Int]): Optional[Int] =
        for x <- a if x > 0; y <- b yield x + y
      assert(sum(Present(2), Present(3)) == Present(5), sum(Present(0), Present(3)) == null)
      val empty: Optional[Int] = null
      var visited = false
      val stopped = maybe:
        val x = empty.?
        visited = true
        x + 1
      val total = maybe { Present(2).? + Present(3).? }
      val nullable = maybe { Present(null).? }
      assert(stopped == null, !visited, total == Present(5), nullable.toOption == Some(null))
