JSON Performance
================

_borer_ comes with a fast JSON parser optimized for modern superscalar 64-bit CPUs, which performs quite well when
compared to other popular JSON libraries in the scala eco-system when it comes to transforming raw JSON-bytes into a
case-class based data model.

A @github[benchmark against 18 real-world JSON data examples](/benchmarks/src/main/resources/) from a diverse set of
sources shows that _borer_'s JSON parsing infrastructure outperforms [Circe] and [µPickle] by more than a factor of two
and [Jackson] by about 37%, on average. Only [jsoniter-scala], which is laser-focused on raw speed, is faster:

@@@ div { #benchmark-results }

![Benchmark Results](.../benchmark-results.svg)

@@@

This is the benchmark setup:

Task
: Decode 18 files from raw [JSON] bytes into a respective
  @github[case-class based data model](/benchmarks/src/main/scala/io/bullet/borer/benchmarks/Model.scala)

Libraries
: _borer_ 2.0.0 (pre-release snapshot at commit `2ede96a`), [Circe] 0.14.17, [µPickle] 4.4.3,
  [Jackson] (`jackson-module-scala` with the Afterburner module) 3.3.0, [jsoniter-scala] 2.43.0

JMH Parameters
: `-f 3 -t 1 -wi 15 -w 2s -i 8 -r 2s`

JVM
: OpenJDK 64-Bit Server VM Temurin-26.0.2.1+1

JVM Settings
: `-Xms2g -Xmx2g -XX:NewSize=1g -XX:MaxNewSize=1g -XX:MaxInlineLevel=18 -XX:+UseParallelGC -XX:+AlwaysPreTouch`
  (see @github[AbstractBenchmarks.scala](/benchmarks/src/main/scala/io/bullet/borer/benchmarks/AbstractBenchmarks.scala))

Scala Version
: 3.9.0

Operating System
: Debian 13 (KVM virtual machine)

CPU
: AMD EPYC-Milan, 2 vCPUs (one physical core with SMT)

Raw Results
: @github[2026-12-08_2ede96a-borer-only.json](/benchmarks/results/2026-12-08_2ede96a-borer-only.json) (_borer_) and
  @github[2026-11-17_6b921a8.json](/benchmarks/results/2026-11-17_6b921a8.json) (all other libraries), each with a
  `.meta.txt` file describing the exact setup

The `benchmarks` SBT sub project contains everything you need to run the benchmarks yourself.
This SBT command runs the model benchmarks (the basis of the chart above) for all libraries and produces a JSON file
holding all results in the `benchmarks/results` folder:

    sbt "benchmarks/Jmh/run -f 3 -t 1 -wi 15 -w 2s -i 8 -r 2s -rf json -rff benchmarks/results/my_results.json io\.bullet\.borer\.benchmarks\.[A-Za-z]+ModelBenchmark\."

@@@ note

This benchmark will run for about 11 hours!

@@@

Since interpreting the results can be a bit tedious _borer_ comes with some simple analysis logic that can be invoked
with the `benchmarkResults` SBT command. It computes the speed-up factors of _borer_ over the other libraries
(for encoding as well as decoding) from the result files in the `benchmarks/results` folder:

    sbt "project benchmarks;benchmarkResults;project /"                  # newest result file only
    sbt "project benchmarks;benchmarkResults my_results;project /"       # a specific result file
    sbt "project benchmarks;benchmarkResults 2026-*;project /"           # several files (results are combined)

@@@ warning

The `benchmarks/results` folder already contains the results of the last "official" benchmarking runs
(@github[here](/benchmarks/results/)).<br>
Benchmark results are not comparable when run on non-identical machines (or with a different JVM or different JMH
settings), so don't combine your own results with the "official" ones!

@@@

  [JSON]: http://json.org/
  [Circe]: https://circe.github.io/circe/
  [µPickle]: https://com-lihaoyi.github.io/upickle/
  [Jackson]: https://github.com/FasterXML/jackson-module-scala
  [jsoniter-scala]: https://github.com/plokhotnyuk/jsoniter-scala
