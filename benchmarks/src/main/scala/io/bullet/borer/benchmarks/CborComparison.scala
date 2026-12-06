/*
 * Copyright (c) 2019-2026 Mathias Doenitz
 *
 * This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/.
 */

package io.bullet.borer.benchmarks

import io.bullet.borer.*

import scala.util.{Failure, Success, Try}

/**
 * Not a benchmark: prints the CBOR encoding sizes of the models of all `DomBenchmark` files for borer (default and
 * Jackson-compatible settings, see `BorerCborJacksonCompat`) and Jackson, and checks whether the libraries can decode
 * each other's encodings to the same model. Helps to interpret the CBOR Model benchmark results (each library decodes
 * its own encoding).
 *
 * Columns `X(Y)`: library/variant X decodes the encoding of Y. Expected failures (wire-format differences, not bugs):
 * - `borer(jackson)`: Jackson writes `None` members as `null`, borer's default `Option` codec doesn't accept that.
 * - `compat(jackson)` on temp-anomaly: Jackson writes `Float`s as doubles, borer's `Float` decoder doesn't accept them.
 *
 * > sbt "benchmarks/runMain io.bullet.borer.benchmarks.CborComparison"
 */
object CborComparison:

  def main(args: Array[String]): Unit =
    val fileNames = classOf[DomBenchmark]
      .getDeclaredField("fileName")
      .getAnnotation(classOf[org.openjdk.jmh.annotations.Param])
      .value()
      .toList

    val failures = List.newBuilder[String]

    def check(fileName: String, direction: String, result: => Product, expected: Product): String =
      Try(result) match
        case Success(x) if x == expected => "ok"
        case Success(_)                  => "DIFF"
        case Failure(e)                  =>
          failures += s"$fileName $direction: ${e.getMessage}"
          "FAIL"

    println(
      f"${"file"}%-35s ${"JSON"}%9s ${"borer"}%9s ${"compat"}%9s ${"jackson"}%9s " +
        f"${"borer(jackson)"}%15s ${"compat(jackson)"}%16s ${"jackson(borer)"}%15s ${"jackson(compat)"}%16s")

    for (fileName <- fileNames)
      val borer = new BorerCborModelBenchmark
      borer.fileName = fileName
      borer.load()
      val compat = new BorerCborJacksonCompatModelBenchmark
      compat.fileName = fileName
      compat.load()
      val jackson = new JacksonCborModelBenchmark
      jackson.fileName = fileName
      jackson.load()

      val model        = borer.decodeModel
      val borerBytes   = borer.encodeModel
      val compatBytes  = compat.encodeModel
      val jacksonBytes = jackson.encodeModel
      val typeRef      = JacksonCodecs.modelTypeRef(fileName)

      def jacksonDecode(bytes: Array[Byte]): Product = JacksonCborCodecs.mapper.readValue(bytes, typeRef)

      val borerReadsJackson  = check(fileName, "borer(jackson)", borer.decode(jacksonBytes), model)
      val compatReadsJackson = check(fileName, "compat(jackson)", compat.decode(jacksonBytes), model)
      val jacksonReadsBorer  = check(fileName, "jackson(borer)", jacksonDecode(borerBytes), model)
      val jacksonReadsCompat = check(fileName, "jackson(compat)", jacksonDecode(compatBytes), model)

      println(
        f"$fileName%-35s ${borer.fileBytes.length}%9d ${borerBytes.length}%9d ${compatBytes.length}%9d " +
          f"${jacksonBytes.length}%9d $borerReadsJackson%15s $compatReadsJackson%16s $jacksonReadsBorer%15s " +
          f"$jacksonReadsCompat%16s")

    println()
    failures.result().foreach(println)
