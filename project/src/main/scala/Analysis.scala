import sbt.*
import _root_.io.bullet.borer.Json

object Analysis {
  import JmhJsonModel.*

  final case class Score(library: String, method: String, param: String, score: Double)

  def apply(jsonFiles: Vector[File]): Unit = {

    val fileModels =
      jsonFiles
        .sortBy(_.name)
        .flatMap(Json.decode(_).to[List[RootInterface]].value)
        .filter(_.benchmark.contains("ModelBenchmark"))

    val results =
      fileModels.map { model =>
        val libary = {
          val s = model.benchmark.drop("io.bullet.borer.benchmarks.".length)
          s.substring(0, s.indexOf("ModelBenchmark"))
        }
        val method = model.benchmark.substring(model.benchmark.lastIndexOf('.') + 1)
        val param  = model.params.get.fileName
        val score  = model.primaryMetric.score
        Score(libary, method, param, score)
      }

    def showResults(method: String, base: String, others: Seq[String], format: String) = {
      def perf(library: String): Map[String, Double] =
        results.filter(x => x.library == library && x.method == method).map(x => x.param -> x.score).toMap

      val basePerf = perf(base).toList

      def showLibraryResult(library: String): Unit = {
        val libPerf = perf(library)
        val factors = basePerf.collect {
          case (param, baseScore) if libPerf.contains(param) => param -> (baseScore / libPerf(param))
        }
        if (factors.nonEmpty) {
          val avg    = factors.map(_._2).sum / factors.size
          val median = {
            val sorted = factors.sortBy(_._2)
            val mid    = factors.size / 2
            if ((factors.size & 1) == 1) sorted(mid)._2
            else (sorted(mid - 1)._2 + sorted(mid)._2) / 2
          }
          val (minParam, minFactor) = factors.minBy(_._2)
          val (maxParam, maxFactor) = factors.maxBy(_._2)
          println(
            f"""$library:
               |  min: $minFactor%.2f ($minParam)
               |  avg: $avg%.2f
               |  max: $maxFactor%.2f ($maxParam)
               |  median: $median%.2f
            """.stripMargin
          )
        }
      }

      if (basePerf.nonEmpty) {
        println()
        println(s"$base performance factors (i.e. by what factor does $base outperform the ")
        println(s"respective lib over a set of ${basePerf.size} diverse, real-world $format data files):")
        println()
        others.foreach(showLibraryResult)
      }
    }

    def showComparison(title: String, base: String, others: Seq[String], format: String): Unit =
      if (results.exists(_.library == base)) {
        println()
        println(title)
        println("=" * title.length)
        for ((label, method) <- Seq("ENCODING" -> "encodeModel", "DECODING" -> "decodeModel")) {
          println()
          println(label)
          println("-" * label.length)
          showResults(method, base, others, format)
        }
      }

    // the libraries' JSON benchmarks, compared to Borer's
    showComparison("JSON", "Borer", Seq("Circe", "Jackson", "JsoniterScala", "UPickle"), "JSON")

    // the CBOR benchmarks: Borer (with default settings, and with Jackson-compatible settings: no float compression,
    // `None` as `null`, see `BorerCborJacksonCompat` in the benchmarks module) compared to Jackson's CBOR module
    showComparison("CBOR", "BorerCbor", Seq("JacksonCbor"), "CBOR-encoded JSON")
    showComparison(
      "CBOR (Borer with Jackson-compatible settings)",
      "BorerCborJacksonCompat",
      Seq("JacksonCbor"),
      "CBOR-encoded JSON")
  }
}
