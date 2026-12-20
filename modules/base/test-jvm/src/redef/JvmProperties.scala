import redef.{OptionalJvmProperties, SafeTryProperties, TryProperties}

object JvmProperties:
  val suites = List(OptionalJvmProperties, SafeTryProperties, TryProperties, ArithmeticProperties)

  def main(args: Array[String]): Unit =
    AllProperties.check(AllProperties.shared ++ suites)
