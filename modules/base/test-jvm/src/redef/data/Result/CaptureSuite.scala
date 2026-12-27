package redef.testing

import redef.data.{Result, Try}
import scala.caps
import scala.util.Failure
import utest.*

object ResultCaptureSuite extends TestSuite:
  class Logger extends caps.Mutable:
    var messages = List.empty[String]

  val tests = Tests:
    test("capture throwing")(run())

  private def run(): Unit =
    val error = new Exception("oops")
    def exec(using log: Logger^): () ->{log} Result[Any, Exception] = () =>
      Try.catchException { case ex: Exception =>
        log.messages = ex.getMessage :: log.messages
        ex
      }(Failure(error).get)
    val logger = new Logger
    assert(exec(using logger)().errOption.exists(_ eq error))
    assert(logger.messages == List("oops"))
