package redef.testing

import scala.annotation.tailrec
import scala.language.implicitConversions
import scala.util.boundary.Label
import scala.caps.Mutable

import redef.data.{Err, Ok, Result, Try}
import redef.data.Result.*
import utest.*

// Adapted from lampepfl/steps result tests (Apache-2.0), using redef's error projections.
object ResultControlSuite extends TestSuite:
  private case object NoLog extends Exception
  private case class LogError(cause: NoLog.type)
  private given Conversion[NoLog.type, LogError] = LogError(_)

  private def log2(n: Int): Result[Int, LogError] = Result[Int, LogError]:
    if n < 1 then raise(NoLog)
    else if n == 1 then 0
    else log2(n / 2).bind + 1

  @tailrec
  private def tryFoldDirect[T, U, E](initial: U, f: (U, T) => Result[U, E])(
      xs: List[T]
  ): Result[U, E] = Result[U, E]:
    xs match
      case Nil    => initial
      case h :: t => Result.break(tryFoldDirect(f(initial, h).ok, f)(t))

  private def tryFold[T, U, E](initial: U, f: (U, T) => Result[U, E])(
      xs: List[T]
  ): Result[U, E] = Result[U, E]:
    // A single boundary keeps the recursive call in tail position after union erasure.
    @tailrec def loop(acc: U, rest: List[T]): U = rest match
      case Nil    => acc
      case h :: t => loop(f(acc, h).bind, t)
    loop(initial, xs)

  private case class AnyErr(error: Any) extends Throwable(error.toString)
  private type Anyhow[T] = Result[T, AnyErr]
  private inline def anyhow[T](
      inline body: (Label[Anyhow[T]], Result.EvalOps) ?=> T
  ): Anyhow[T] =
    Result[T, AnyErr](body)

  private def countTo(n: Int): Anyhow[Int] = anyhow[Int]:
    @tailrec def loop(current: Int): Int =
      if n == current then raise(AnyErr(s"noooo $current"))
      else loop(current + 1)
    loop(0)

  private enum Tree[+A]:
    case Leaf(value: A)
    case Node(value: A, children: List[Tree[A]])

    def map[B](f: A => B): Tree[B] = this match
      case Leaf(v)     => Leaf(f(v))
      case Node(v, cs) => Node(f(v), cs.map(_.map(f)))

    def tryMap[B, E](f: A => Result[B, E]): Result[Tree[B], E] =
      Result[Tree[B], E](map(a => f(a).bind))

  private def even(n: Int): Result[Int, String] =
    Result.cond(n % 2 == 0, n, "not even number")

  private inline def inner[E](r: Result[String, E])(using
      Label[Err[E]]
  ): String =
    val value = r match
      case Ok(s)     => s
      case e: Err[E] => breakErr(e)
    s"Outer($value)"

  private case class CheckErr(message: String, index: Int)
  private class Checker(input: String) extends caps.Mutable:
    private var index = 0
    private update def expect(c: Char): Result[Unit, CheckErr] = Result.task[CheckErr]:
      if input(index) != c then raise(CheckErr(s"expected '$c'", index))
      index += 1

    update def ordinary(c: Char): Result[Unit, CheckErr] = Result[Unit, CheckErr]:
      while index < input.length do expect(c).bind

    update def task(c: Char): Result[Unit, CheckErr] = Result.task[CheckErr]:
      while index < input.length do expect(c).check

  val tests = Tests:
    test("finally runs exactly once on success and early exit"):
      def run(input: Result[Int, String]): Result[Int, String] =
        var closed = 0
        val result = Result[Int, String]:
          try input.bind + 1
          finally closed += 1
        assert(closed == 1)
        result
      assert(run(Ok(1)) == Ok(2), run(Err("bad")) == Err("bad"))

    test("constructors"):
      val ex = new Exception("bleh")
      val failure = scala.util.Failure(ex)
      assert(Try.catchException { case e => e }(1) == Ok(1))
      assert(Try.catchException { case e: Exception =>
        e
      }(failure.get) == Err(ex))
      assert(Try(Try.catchException { case NoLog =>
        1
      }(failure.get)) == Err(ex))
      val converted = Result[Int, Exception](log2(5).mapErr(_.cause).ok)
      assert(
        converted == Ok(2),
        log2(4) == Ok(2),
        log2(-1) == Err(LogError(NoLog))
      )

    test("catching"):
      val ex = new Exception("bleh")
      assert(Try(1) == Ok(1), Try(scala.util.Failure(ex).get) == Err(ex))
      val fatal = new InterruptedException("fatal")
      try
        Try(scala.util.Failure(fatal).get)
        sys.error("expected interruption")
      catch case actual: InterruptedException => assert(actual eq fatal)

    test("capture throwing"):
      ResultCapture.run()

    test("tailrec"):
      def add(x: Int, y: Int): Result[Int, String] =
        Result.cond(y >= 0, x + y, "negative")
      assert(tryFold(0, add)(List.fill(10000)(1)) == Ok(10000))
      assert(tryFold(0, add)(List(1, -2, 3)) == Err("negative"))
      assert(tryFoldDirect(0, add)(List.fill(10000)(1)) == Ok(10000))
      assert(tryFoldDirect(0, add)(List(1, -2, 3)) == Err("negative"))

    test("implicit upcasting"):
      import Result.Conversions.Lift.given
      val lifted: Result[Int, String] = 1
      val result = Result[Int, Nothing](break[Int, Nothing](1))
      assert(lifted == Ok(1), result == Ok(1))

    test("scoping 2"):
      case class Bar(x: Int)
      case class Foo(x: Int)
      val result = Result[Int, Bar]: (outer, _) ?=>
        val inner = Result[String, Foo]:
          val r: Result[String, Int] = Err(1)
          r.mapErr(Bar(_)).bind(using outer)
        sys.error(s"the outer label must bypass $inner")
      assert(result == Err(Bar(1)))

    test("break error"):
      val err: Result[Int, String] = Err("bad")
      val result = Result[Int, Int]:
        break(err.mapErr(_.length))
        1
      assert(result == Err(3))

    test("break err"):
      val failed = Result[String, String](inner[String](Err("err")))
      val passed = Result[String, String](inner[String](Ok("inner")))
      assert(failed == Err("err"), passed == Ok("Outer(inner)"))

    test("anyhow"):
      given Conversion[String, AnyErr] = AnyErr(_)
      val err = anyhow[Int](raise("noooo"))
      assert(
        err == Err(AnyErr("noooo")),
        countTo(10) == Err(AnyErr("noooo 10"))
      )

    test("tryMap on iterable"):
      extension [T](xs: Iterable[T])
        def tryMap[U, E](f: T => Result[U, E]): Result[Iterable[U], E] =
          Result[Iterable[U], E](xs.iterator.map(x => f(x).bind).toList)
      val numbers = 1 to 5
      assert(numbers.tryMap(even).map(_.toSeq) == Err("not even number"))
      assert(numbers.map(even).flatMap(_.toOption) == Seq(2, 4))

    test("tryMap on tree"):
      import Tree.*
      val tree = Node(2, List(Leaf(4), Leaf(6)))
      assert(tree.tryMap(even) == Ok(tree))
      assert(Node(2, List(Leaf(3))).tryMap(even) == Err("not even number"))

    test("successful scan with bind"):
      assert(Checker("aaa").ordinary('a') == Ok.unit)
    test("successful scan with check"):
      assert(Checker("aaa").task('a') == Ok.unit)
    test("failed scan with bind"):
      assert(Checker("abc").ordinary('a') == Err(CheckErr("expected 'a'", 1)))
    test("failed scan with check"):
      assert(Checker("abc").task('a') == Err(CheckErr("expected 'a'", 1)))
