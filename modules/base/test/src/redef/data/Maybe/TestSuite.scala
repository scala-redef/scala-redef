package redef.testing

import scala.Conversion.into
import redef.data.{Err, FromMaybe, Maybe, Ok, Result, ToMaybe, maybe}
import utest.*

object MaybeTestSuite extends TestSuite:
  val tests = Tests:
    test("maps present optional values"):
      val mapped = Maybe(2).map(_ + 1)
      val empty = Maybe[String](null)
      assert(mapped == Ok(3))
      assert(empty == Err(null))

    test("custom Maybe adapters distinguish a present null from absence"):
      case class Cell(value: Option[String | Null])
      given ToMaybe[String | Null, Cell] = cell => Maybe.from(cell.value)
      given FromMaybe[String | Null, Cell] = m => Cell(m.toOption)
      def read(c: into[Cell]): Cell = c
      val present = Maybe.from(Cell(Some(null)))
      val absent = Maybe.from(Cell(None))
      assert(present.isDefined, read(present).value.contains(null))
      assert(absent.isEmpty, absent.to[Cell].value.isEmpty)

    test("withFilter defers each guard until use and stops at the first rejection"):
      var first, second, seen = 0
      val view = Maybe(3).withFilter { _ => first += 1; first != 2 }
        .withFilter { n => second += 1; n > 0 }
      assert(first == 0, second == 0)
      assert(view.map(_ + 1) == Ok(4))
      assert(view.flatMap(_ => sys.error("rejected")).isEmpty)
      view.foreach(n => seen += n)
      assert(first == 3, second == 2, seen == 3)
      val absent = Maybe.empty[Int].withFilter(_ => sys.error("empty"))
      assert(absent.map(identity).isEmpty)

    test("guards and collect preserve present nulls and nested absence"):
      val present: Maybe[String | Null] = Ok(null)
      val guarded = for x <- present if true yield x
      var calls = 0
      val nested = present.collect { case _ if { calls += 1; true } => Maybe.empty[Int] }
      assert(guarded.toOption.contains(null), nested.toOption == Some(Maybe.empty[Int]), calls == 1)

    test("map preserves the exact reference returned by the callback"):
      final case class Item(id: Int)
      val item = Item(1)
      val replacement = Item(1)
      val p = Ok(item)
      var calls = 0
      val same = p.map[AnyRef](x => { calls += 1; x })
      val changed = p.map(_ => replacement)
      assert(calls == 1, same.exists(_ eq item), changed.exists(_ eq replacement))

    test("guarded comprehensions and direct style short-circuit"):
      def sum(a: Maybe[Int], b: Maybe[Int]): Maybe[Int] =
        for x <- a if x > 0; y <- b yield x + y
      assert(sum(Ok(2), Ok(3)) == Ok(5), sum(Ok(0), Ok(3)).isEmpty)
      val empty = Maybe.empty[Int]
      var visited = false
      val stopped = maybe:
        val x = empty.ok
        visited = true
        x + 1
      val total = maybe { Ok(2).ok + Ok(3).ok }
      val nullable = maybe { Ok(null).ok }
      assert(stopped == Err(null), !visited, total == Ok(5), nullable.toOption == Some(null))

    test("Result.ok retains the first error and skips later work"):
      val empty = Maybe.empty[Int]
      val result = Result[Int, String]:
        val x = empty.withErr("missing").ok
        x + empty.withErr(sys.error("unexpected evaluation")).ok
      assert(result == Err("missing"))
