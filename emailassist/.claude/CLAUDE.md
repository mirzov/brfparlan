# Agent instructions for Scala code

Prefer "idiomatic" or, alternatively, direct-style Scala, rather than pure functional like Typelevel or ZIO.

Try writing DRY code.

## Building and testing

This is a scala-cli project (directives in `project.scala`, tests use munit). Run the tests from the `emailassist/` directory with:

```
JAVA_HOME=/usr/lib/jvm/java-25-openjdk-amd64 scala-cli test .
```
