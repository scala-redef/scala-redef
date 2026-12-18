package redef.testing

import redef.data.{Err, Result, Try}

object ResultCapture:
  class Logger:
    var messages = List.empty[String]

  def run(): Unit =
    val error = new Exception("oops")
    def exec(using log: Logger^): () ->{log} Result[Any, Exception] = () =>
      Try.catchException { case ex: Exception =>
        log.messages = ex.getMessage :: log.messages
        ex
      }(scala.util.Failure(error).get)
    val logger = new Logger
    assert(exec(using logger)() == Err(error))
    assert(logger.messages == List("oops"))
