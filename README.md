# aoc2026

[![Scala 
CI](https://github.com/lupari/aoc2026/actions/workflows/scala.yml/badge.svg?branch=main)](https://github.com/lupari/aoc2026/workfows/actions?query=workflow%3A%22tests%23)

Advent of Code 2026 (http://adventofcode.com/2026) personal exercises in
Scala

For running these you need SBT (http://scala-sbt.org) installed.

## Running

Each day's solutions are checked by its test, e.g. `sbt "testOnly Test11"`, or all of them with
`sbt test`.

## Benchmarking

The `bench` project measures them with [JMH](https://github.com/openjdk/jmh):

```
sbt benchmark                   # every day that has a DayNN.scala
sbt "benchmark 11"              # day 11 only
sbt "benchmark 4 10 -i 10"      # days 4 and 10, with 10 measured rounds each
sbt "benchmark -i 10 partTwo"   # part two of every day
```

Each benchmark runs in a fresh JVM with 5 one-second warm-up rounds and 5 one-second measured rounds,
so all days take several minutes. The result is the average time per call once the JVM is warm, with a 99.9% error margin. Parsing the input is not included, and neither is any work a day does in a `val` of its object.
