"""Language checks shared by Scala libraries and tests."""

CHECKED_LANGUAGE = [
    "-source:future",
    "-preview",
    "-Wsafe-init",
    "-Werror",
    "-Yexplicit-nulls",
    "-language:strictEquality",
    "-language:experimental.captureChecking",
    "-language:experimental.separationChecking",
    "-language:experimental.modularity",
    "-language:experimental.erasedDefinitions",
    "-language:experimental.pureFunctions",
    "-language:experimental.inlineTraits",
    "-language:experimental.specializedTraits",
    "-language:experimental.saferExceptions",
]
