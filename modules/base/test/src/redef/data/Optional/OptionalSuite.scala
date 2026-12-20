package redef.testing

import redef.data.{Optional, Present}
import utest.*

object OptionalSuite extends TestSuite:
  val tests = Tests:
    test("maps present optional values"):
      val mapped = Optional(2).map(_ + 1)
      val empty = Optional[String](null)
      assert(mapped == Present(3))
      assert(empty.isEmpty)

    test("optional map reuses a product only for the same reference"):
      final case class Item(id: Int)
      val item = Item(1)
      val replacement = Item(1)
      val p = Present(item)
      var calls = 0
      val same = p.map[AnyRef](x => { calls += 1; x })
      val changed = p.map(_ => replacement)
      assert(calls == 1, same.asInstanceOf[AnyRef] eq p, changed.exists(_ eq replacement))
