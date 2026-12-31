package redef.negative

import redef.typeclass.Semigroup.given
import redef.data.*
import redef.data.Result.Conversions.*

object SafeTryOptIn:
  val stable: Result[Int, String] = Result.ok[Int, String](42).map(_ + 1)
  val ordinary: Try[Int] = Try(42)
  type Hidden = SafeTry[Int, Exception] // Error
  val attempt: Any = SafeTry.ok[Int, Exception](42) // Error
  val accumulated = stable.toErr(List).product(stable.toErr(List))
  val validated = Result.traverseAll(List(stable))(identity)
  val dependent = stable.andThen(n => Ok(n + 1))
  val sequential = stable.zip(stable) // Error
  val sequentialUnion = stable.zipUnion(stable) // Error
  val traced = stable.andTrace(stable) // Error
  val bound = stable.flatMap(n => Ok(n + 1)) // Error
  val boundUnion = stable.flatMapUnion(n => Ok(n + 1)) // Error
  val joined = stable.map(_ => stable).joinOk // Error
  val flattened = stable.map(_ => stable).flatten // Error
  val consed = stable cons Ok(EmptyTuple) // Error
  val prepended = stable *: Ok(EmptyTuple) // Error
  val success = unsafe.get(stable) // Error
  val failureValue = unsafe.getErr(stable) // Error

  import redef.data.Try.*
  val original = ordinary.get
  val unguarded = for n <- ordinary yield n + 1
  val multiFor = for a <- ordinary; b <- ordinary yield a + b // Error
  val filtered = ordinary.filter(_ > 0) // Error
  val collected = ordinary.collect { case n if n > 0 => n } // Error
  val guarded = for n <- ordinary if n > 0 yield n // Error
  val empty = Maybe.empty[Int]
  val unitError = empty.withErr(())
  import redef.data.unsafe.toTry
  val exceptionError = empty.toTry // Error
  val explicit = Option.empty[Int].okOr(())
  import scala.language.implicitConversions
  import Try.FromOption.given // Error
  val conversion: Result[Int, NoSuchElementException] = Option.empty[Int] // Error
