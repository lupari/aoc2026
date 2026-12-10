name := "aoc2026"

version := "0.1"

scalaVersion := "3.7.4"

resolvers += "jitpack" at "https://jitpack.io"

libraryDependencies += "com.github.lupari" % "aoc-lib" % "1.0.0"

libraryDependencies += "org.scalatest" %% "scalatest" % "3.2.19" % "test"

scalacOptions += "-deprecation"
