import redef.{MaybeJvmProperties, SafeTryProperties, TryProperties}

object JvmProperties:
  val suites = List(MaybeJvmProperties, SafeTryProperties, TryProperties, ArithmeticProperties)

  def main(args: Array[String]): Unit =
    AllProperties.check(AllProperties.shared ++ suites)
